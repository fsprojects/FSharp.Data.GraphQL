/// The number of fields that the plan of an operation may hold is limited
module FSharp.Data.GraphQL.Tests.PlanningDoSTests.PlannedFieldLimitTests

open System
open System.Text.Json
open System.Text.Json.Serialization
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Tests
open FSharp.Data.GraphQL.Types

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

/// An executor of the test schema that allows a plan the given number of fields
let private executorWithin (maxPlannedFields : int) = Executor (nodeSchema (), Seq.empty, maxPlannedFields = ValueSome maxPlannedFields)

/// Plans a valid document whose plan holds too many fields, which takes far less than the timeout
let private rejectedPlanErrors (executor : Executor<obj>) (query : string) =
    match runOnSmallStack timeout (fun () -> executor.CreateExecutionPlan query) with
    | Ok _ -> failwith "Expected the plan to be too large, but it was made"
    | Error (struct (_, errors)) -> errors

/// The operation selecting the aliased fields hello, all of them in the fragments without a type condition nested to the
/// depth: the plan puts each field into the selection set of every fragment it is moved up through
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

/// Plans the operation with the deferred fragments of the depth and executes it with the fragments disabled
let private executeWithFragmentsDisabled (executor : Executor<obj>) (depth : int) =
    let plan = planIsolated executor $"query Q($f: Boolean!) {{ node {{ %s{deferredFragments depth} }} }}"
    executeIsolated executor plan fragmentsDisabled

/// Expects the node to be null, because merging the disabled fragments is too complex, which is the only error
let private ensureNodeRejected (message : string) (result : GQLExecutionResult) =
    ensureDirect result
    <| fun data errors ->
        data |> equals (upcast NameValueLookup.ofList [ "node", null ])
        let error = Assert.Single errors
        Assert.Equal (message, error.Message)

/// Expects the disabled fragments to be merged without errors: the node selects its chain as far as the data of the test
/// schema goes, which is the node, its child, the child of the child and the missing child of that
let private ensureFragmentsMerged (result : GQLExecutionResult) =
    let child (value : obj) : obj = upcast NameValueLookup.ofList [ "child", value ]
    ensureDirect result
    <| fun data errors ->
        empty errors
        data |> equals (upcast NameValueLookup.ofList [ "node", child (child (child null)) ])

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
let ``Planning many fields in nested fragments is rejected`` () =
    // A field is put into the selection set of every fragment it is moved up through, which takes time and memory in
    // proportion to the nesting: the same fields selected directly are planned
    let fieldCount = 20_000
    let nested = helloFieldsInFragments fieldCount 20
    let direct = helloFieldsInFragments fieldCount 0

    (planIsolated executor direct).Fields.Length |> equals fieldCount
    let error = rejectedPlanErrors executor nested |> Assert.Single
    Assert.Equal (planIsTooLarge, error.Message)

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
let ``Executing fragments that a variable disables is rejected when merging them makes the plan too large`` () =
    // Each fragment is planned on its own, so the selections are merged only when the variable disables the fragments
    executeWithFragmentsDisabled executor 40 |> ensureNodeRejected planIsTooLarge

[<Fact>]
let ``Merging disabled fragments of a deferred fragment into a plan that is too large fails only the deferred fragment`` () =
    let plan = planIsolated executor $"query Q($f: Boolean!) {{ node {{ id ... @defer {{ %s{deferredFragments 40} }} }} }}"
    let result = executeIsolated executor plan fragmentsDisabled
    ensureDeferred result
    <| fun data errors deferred ->
        empty errors
        data
        |> equals (upcast NameValueLookup.ofList [ "node", upcast NameValueLookup.ofList [ "id", upcast "1" ] ])
        use sub = Observer.create deferred
        sub.WaitCompleted ()
        match List.ofSeq sub.Received with
        | [ DeferredFragmentResult (data, errors, path, fragmentId); completed ] ->
            data |> equals ValueNone
            path |> equals [ box "node" ]
            let error = Assert.Single errors
            Assert.Equal (planIsTooLarge, error.Message)
            completed |> equals (DeferredFragmentCompleted ([ "node" ], fragmentId))
        | events -> fail $"Expected the errors of the fragment and its end, but got %A{events}"

[<Fact>]
let ``A plan keeps the default number of fields when the executor is not configured with one`` () =
    let plan = planIsolated executor "{ hello }"
    plan.MaxPlannedFields |> equals DocumentLimitsDefaults.MaxPlannedFields

[<Theory>]
[<InlineData(0)>]
[<InlineData(-1)>]
[<InlineData(Int32.MinValue)>]
let ``Configuring the executor with a number of planned fields that is not positive is rejected`` (maxPlannedFields : int) =
    let error = throws<ArgumentOutOfRangeException> (fun () -> executorWithin maxPlannedFields |> ignore)
    Assert.Equal ("maxPlannedFields", error.ParamName)
    Assert.Equal (box maxPlannedFields, error.ActualValue)

[<Fact>]
let ``Planning fields in nested fragments is allowed as many fields as the executor is configured with`` () =
    // Each of the 22 000 fields is put into the selection set of the operation and into the one of each of the 11 fragments
    // it is moved up through, which makes 264 000 placements: more than the default limit allows
    let fieldCount = 22_000
    let maxPlannedFields = 300_000
    let query = helloFieldsInFragments fieldCount 11

    // The default limit rejects the fields
    let error = rejectedPlanErrors executor query |> Assert.Single
    Assert.Equal (planIsTooLarge, error.Message)

    // A limit that fits the placements plans them, and the plan keeps the limit for executing the operation
    let plan = planIsolated (executorWithin maxPlannedFields) query
    plan.Fields.Length |> equals fieldCount
    plan.MaxPlannedFields |> equals maxPlannedFields

[<Fact>]
let ``Planning more fields than the executor is configured with is rejected`` () =
    // Selected directly, each field is put into the selection set of the operation only
    let fieldCount = 20_000
    let maxPlannedFields = 10_000
    let query = helloFieldsInFragments fieldCount 0

    // The default limit allows the fields
    (planIsolated executor query).Fields.Length |> equals fieldCount

    // The configured limit rejects them and names itself
    let error = rejectedPlanErrors (executorWithin maxPlannedFields) query |> Assert.Single
    Assert.Equal (planIsTooLargeFor maxPlannedFields, error.Message)

[<Fact>]
let ``Executing fragments that a variable disables is allowed as many fields as the executor is configured with`` () =
    // Planned on its own, each of the 14 fragments needs a few dozens of fields, but merged into the selection set of the
    // node they need about 380 000, more than the default limit allows
    let depth = 14
    let maxPlannedFields = 500_000

    // The default limit rejects merging the fragments
    executeWithFragmentsDisabled executor depth |> ensureNodeRejected planIsTooLarge

    // A limit that fits the merged fragments allows it
    executeWithFragmentsDisabled (executorWithin maxPlannedFields) depth |> ensureFragmentsMerged

[<Fact>]
let ``Executing fragments that a variable disables is rejected when merging them needs more fields than the executor is configured with`` () =
    // Planned on its own, each of the 12 fragments needs a few dozens of fields, but merged into the selection set of the
    // node they need about 80 000: the default limit allows it, the configured one does not
    let depth = 12
    let maxPlannedFields = 10_000

    // The default limit allows merging the fragments
    executeWithFragmentsDisabled executor depth |> ensureFragmentsMerged

    // The configured limit rejects it and names itself, although it planned the fragments
    executeWithFragmentsDisabled (executorWithin maxPlannedFields) depth
    |> ensureNodeRejected (planIsTooLargeFor maxPlannedFields)
