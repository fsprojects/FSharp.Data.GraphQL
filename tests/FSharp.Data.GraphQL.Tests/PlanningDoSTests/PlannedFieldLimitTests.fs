/// The number of fields that the plan of an operation may hold is limited
module FSharp.Data.GraphQL.Tests.PlanningDoSTests.PlannedFieldLimitTests

open System
open System.Text.Json
open System.Text.Json.Serialization
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Tests
open FSharp.Data.GraphQL.Types

/// The bytes that planning the first operation of the document allocates before its plan is rejected as too large
let private bytesAllocatedUntilRejected (schema : #ISchema) (document : string) =
    let context = planningContextOf schema document
    runOnSmallStack timeout (fun () ->
        let allocatedBefore = GC.GetAllocatedBytesForCurrentThread ()
        try
            Planning.planOperation context |> ignore
            failwith "Expected the plan to be too large, but it was made"
        with :? Planning.PlanTooLargeException ->
            GC.GetAllocatedBytesForCurrentThread () - allocatedBefore
    )

/// The field child nested to the depth, selecting id at the bottom, with the selection of one level under a type condition
let private chainWithCondition (depth : int) (conditionLevel : int) =
    let rec selectionAt (level : int) =
        if level = depth then
            "id"
        else
            let field = $"child {{ %s{selectionAt (level + 1)} }}"
            if level = conditionLevel then $"... on A {{ %s{field} }}" else field
    selectionAt 0

/// The message of the error of a plan that needs more fields than the limit allows
let private planIsTooLargeFor (maxPlannedFields : int) = (Planning.PlanTooLargeException maxPlannedFields).Message

let private planIsTooLarge = planIsTooLargeFor DocumentLimitsDefaults.MaxPlannedFields

/// Plans a valid document whose plan holds too many fields, which takes far less than the timeout
let private rejectedPlanErrors (executor : Executor<obj>) (query : string) =
    match runOnSmallStack timeout (fun () -> executor.CreateExecutionPlan query) with
    | Ok _ -> failwith "Expected the plan to be too large, but it was made"
    | Error (struct (_, errors)) -> errors

/// The operation selecting the aliased fields hello, all of them in the fragments without a type condition nested to the depth
let private helloFieldsInFragments (fieldCount : int) (depth : int) =
    let fields = String.Join (" ", Seq.init fieldCount (fun i -> $"a%i{i}: hello"))
    let fragmentsOpened = String.replicate depth "... { "
    let fragmentsClosed = String.replicate depth "} "
    $"{{ %s{fragmentsOpened}%s{fields} %s{fragmentsClosed}}}"

/// The deferred fragments of the object node, each selecting the chain of the depth with the type condition at another level,
/// which are disabled by the variable f when it is false
let private deferredFragments (depth : int) =
    String.Join (" ", Seq.init depth (fun level -> $"... @defer(if: $f) {{ %s{chainWithCondition depth level} }}"))

/// The variables that disable the deferred fragments
let private fragmentsDisabled = noVariables.Add ("f", JsonDocument.Parse("false").RootElement)

[<Fact>]
let ``Planning a field selected under type conditions at many levels is rejected`` () =
    // Whether each level is of the type of its condition decides which of the selections are merged under it, so the plan
    // has 2^40 different selection sets
    let depth = 40
    let chains = String.Join (" ", Seq.init depth (chainWithCondition depth))
    let error = rejectedPlanErrors executor $"{{ node {{ %s{chains} }} }}" |> Assert.Single
    Assert.Equal (planIsTooLarge, error.Message)
    match error.Extensions with
    | Include extensions -> Assert.Equal (box ErrorKind.Validation, extensions[CustomErrorFields.Kind])
    | Skip -> fail "Expected the kind of the error among its extensions"

[<Fact>]
let ``Planning many fields in nested fragments takes the room of the same fields selected directly`` () =
    // A field is put into the selection set of its object once, however many fragments nest around it: the fields below are
    // more than the plan may hold if a fragment that a field is moved up through counts it again (20 000 times 21)
    let fieldCount = 20_000
    let nested = helloFieldsInFragments fieldCount 20
    let direct = helloFieldsInFragments fieldCount 0

    (planIsolated executor direct).Fields.Length |> equals fieldCount
    (planIsolated executor nested).Fields.Length |> equals fieldCount

[<Fact>]
let ``Planning many fields of an interface with many implementations is rejected`` () =
    // Every field is planned for each of the implementations
    let nodeType = nodeInterface ()
    let implementations = Seq.init 50 (fun i -> implementation nodeType (Nullable nodeType) $"T%i{i}")
    let executor = Executor (schemaOf nodeType implementations root)
    let fields = String.Join (" ", Seq.init 10_000 (fun i -> $"a%i{i}: id"))
    let error = rejectedPlanErrors executor $"{{ node {{ %s{fields} }} }}" |> Assert.Single
    Assert.Equal (planIsTooLarge, error.Message)

[<Fact>]
let ``Planning many fields of an interface with many implementations takes room for the fields that the plan may hold only`` () =
    // The room for the fields of an implementation was reserved for every field of the selection set when the first of them was
    // planned, before the plan was charged for more than one field of each implementation, so the memory that was taken before
    // the document was rejected grew with the number of implementations times that of the fields
    let nodeType = nodeInterface ()
    let implementations = Seq.init 200 (fun i -> implementation nodeType (Nullable nodeType) $"T%i{i}")
    let schema = schemaOf nodeType implementations root
    let fields = String.Join (" ", Seq.init 20_000 (fun i -> $"a%i{i}: id"))

    let allocated = bytesAllocatedUntilRejected schema $"{{ node {{ %s{fields} }} }}"

    // The fields that the plan may hold take about 34 MB, and the room that was reserved for the fields of every implementation
    // took more than 200 MB on top of them
    Assert.InRange (allocated, 0L, 100L * 1024L * 1024L)

[<Theory>]
[<InlineData("{0}")>]
[<InlineData("id ... @defer {{ {0} }}")>]
let ``An operation is rejected when merging the fragments that a variable disables makes its plan too large`` (selectionFormat : string) =
    // Each fragment is planned on its own, so the selections are merged only when the variable disables the fragments. Nothing is
    // executed then, whichever object or deferred fragment holds the fragments
    let selection = String.Format (selectionFormat, deferredFragments 40)
    let plan = planIsolated executor $"query Q($f: Boolean!) {{ node {{ %s{selection} }} }}"
    let plan = { plan with Metadata = plan.Metadata.Add ("key", "value") }
    let result = executeIsolated executor plan fragmentsDisabled
    ensureRequestError result
    <| fun errors ->
        let error = Assert.Single errors
        Assert.Equal (planIsTooLarge, error.Message)
        match error.Extensions with
        | Include extensions -> Assert.Equal (box ErrorKind.Validation, extensions[CustomErrorFields.Kind])
        | Skip -> fail "Expected the kind of the error among its extensions"
    result.Metadata.TryFind<string> "key" |> equals (ValueSome "value")

/// Fragments that spread the next one twice, each time under another condition, with the selection at the end of the chain
let private conditionalChain (depth : int) (typeName : string) (bottom : string) =
    let fragments =
        Seq.init depth (fun level -> $"fragment F%i{level} on %s{typeName} {{ ...F%i{level + 1} @include(if: $a) ...F%i{level + 1} @include(if: $b) }}")
    String.Join (" ", fragments)
    + $" fragment F%i{depth} on %s{typeName} {{ %s{bottom} }}"

[<Fact>]
let ``Planning fragments that apply to none of the possible types completes quickly`` () =
    // Every level doubles the number of fragments to read, which select nothing, as no value is both an A and a B
    let query =
        "query ($a: Boolean!, $b: Boolean!) { node { id ... on A { ... on Node { ... on B { ...F0 } } } } } "
        + conditionalChain 100 "Node" "id"
    let plan = planWithoutValidation (nodeSchema ()) query
    plan.Fields
    |> fieldsUnder
    |> List.map _.Identifier
    |> equals [ "id" ]

[<Fact>]
let ``Planning fragments that select nothing is rejected when there are too many of them`` () =
    // Every level doubles the number of fragments to read, and the last one selects nothing for the type that they apply to
    let query =
        "query ($a: Boolean!, $b: Boolean!) { node { id ... on A { ...F0 } } } "
        + conditionalChain 100 "Node" "... on B { id }"
    let error =
        Assert.Throws<AggregateException>(fun () -> planWithoutValidation (nodeSchema ()) query |> ignore)
    let planningError = Assert.IsType<Planning.PlanTooLargeException>(error.GetBaseException ())
    Assert.Equal (planIsTooLarge, planningError.Message)
