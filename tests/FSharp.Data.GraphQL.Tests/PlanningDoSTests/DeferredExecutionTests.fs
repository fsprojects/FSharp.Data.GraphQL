/// Executing an operation merges the fragments that are not deferred into the selections once, and collects many fields quickly
module FSharp.Data.GraphQL.Tests.PlanningDoSTests.DeferredExecutionTests

open System
open System.Text.Json
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Tests
open FSharp.Data.GraphQL.Types

[<Fact>]
let ``Executing fragments deferred conditionally on a variable completes quickly when the variable disables them`` () =
    // A disabled fragment is merged into the selection of its object when the object is executed, so merging two
    // fragments that select the same nested fields must not be exponential either
    let chain = nestedChain 20 "child"
    let plan =
        planIsolated executor $"query Q($f: Boolean!) {{ node {{ ... @defer(if: $f) {{%s{chain} }} ... @defer(if: $f) {{%s{chain} }} }} }}"
    let variables = noVariables.Add ("f", JsonDocument.Parse("false").RootElement)
    let result = executeIsolated executor plan variables
    let expected =
        NameValueLookup.ofList [
            "node",
            upcast
                NameValueLookup.ofList [
                    "child", upcast NameValueLookup.ofList [ "child", upcast NameValueLookup.ofList [ "child", null ] ]
                ]
        ]
    ensureDirect result
    <| fun data errors ->
        empty errors
        data |> equals (upcast expected)

[<Fact>]
let ``Executing many fields completes quickly`` () =
    // Collecting the fields of an object one after another is quadratic in the number of fields
    let fields = String.Join (" ", Seq.init 100_000 (fun i -> $"a%i{i}: hello"))
    let plan = planWithoutValidation (nodeSchema ()) $"{{ %s{fields} }}"
    let result = executeIsolated executor plan noVariables
    ensureDirect result
    <| fun data errors ->
        empty errors
        data.Count |> equals 100_000

[<Fact>]
let ``Executing fragments deferred conditionally on a variable in the objects of a list completes quickly when the variable disables them`` () =
    // A disabled fragment is merged into the selection of every object executed, so merging the fields of the
    // fragments again for each object of a list multiplies the time by the number of objects
    let items = [ for i in 1..1_000 -> { Type = "B"; Id = string i; Child = ValueNone; Items = [] } ]
    let executor = Executor (nodeSchemaWith { root with Items = items })
    let aliases = String.Join (" ", Seq.init 2_000 (fun i -> $"a%i{i}: id"))
    let fragments = "... @defer(if: $f) { child { ...Big } } ... @defer(if: $f) { child { ...Big } }"
    let plan =
        planIsolated
            executor
            $"query Q($f: Boolean!) {{ node {{ ... on A {{ items {{ %s{fragments} }} }} }} }} fragment Big on Node {{ %s{aliases} }}"
    let variables = noVariables.Add ("f", JsonDocument.Parse("false").RootElement)
    let result = executeIsolated executor plan variables
    ensureDirect result
    <| fun data errors ->
        empty errors
        let node = data["node"] :?> Output
        node["items"] :?> obj seq
        |> Seq.map (fun item -> (item :?> Output)["child"])
        |> List.ofSeq
        |> equals (List.replicate 1_000 null)

/// Deferred fragments that defer the next one twice, each selecting a field of its own
let private deferredChain (depth : int) =
    let fragments =
        Seq.init depth (fun level ->
            $"fragment F%i{level} on Node {{ a%i{level}: id ...F%i{level + 1} @defer(if: $f) ... {{ ...F%i{level + 1} @defer(if: $f, label: \"l%i{level}\") }} }}"
        )
    "query Q($f: Boolean!) { node { ...F0 @defer(if: $f) } } "
    + String.Join (" ", fragments)
    + $" fragment F%i{depth} on Node {{ a%i{depth}: id }}"

[<Fact>]
let ``Deferred fragments that defer the next ones several times are planned and delivered quickly`` () =
    // Every level doubles the number of ways to the last fragment, which is planned and delivered once all the same
    let depth = 60
    let plan = planWithoutValidation (nodeSchema ()) (deferredChain depth)
    let variables = noVariables.Add ("f", JsonDocument.Parse("true").RootElement)
    let result = executeIsolated executor plan variables
    ensureDeferred result
    <| fun data errors deferred ->
        empty errors
        Assert.Empty (data["node"] :?> Output)
        use sub = Observer.create deferred
        sub.WaitCompleted ()
        sub.Received
        |> Seq.filter _.IsDeferredFragmentResult
        |> Seq.length
        |> equals (depth + 1)

[<Fact>]
let ``Deferred fragments that a variable disables at every level are merged quickly`` () =
    let depth = 60
    let plan = planWithoutValidation (nodeSchema ()) (deferredChain depth)
    let variables = noVariables.Add ("f", JsonDocument.Parse("false").RootElement)
    let result = executeIsolated executor plan variables
    ensureDirect result
    <| fun data errors ->
        empty errors
        (data["node"] :?> Output).Keys
        |> Seq.sort
        |> Seq.toArray
        |> equals (Array.init (depth + 1) (fun level -> $"a%i{level}") |> Array.sort)

[<Theory>]
[<InlineData("child")>]
[<InlineData("...")>]
[<InlineData("... on Node")>]
let ``Conditions at every level of the deepest document are applied on a small stack`` (selection : string) =
    // The condition of a fragment is a part of those of the fragments nested in it
    let depth = DocumentLimitsDefaults.MaxNestingDepth - 2
    let nested = nestedAround depth $"%s{selection} @include(if: $a) @skip(if: $b)" " id"
    let plan = planIsolated executor $"query Q($a: Boolean!, $b: Boolean!) {{ node {{ first: id%s{nested} }} }}"
    let variables =
        noVariables.Add("a", JsonDocument.Parse("true").RootElement).Add ("b", JsonDocument.Parse("false").RootElement)
    let result = executeIsolated executor plan variables
    ensureDirect result <| fun _ errors -> empty errors
