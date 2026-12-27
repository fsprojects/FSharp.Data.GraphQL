/// Planning reuses the plans of the selections that it plans alike, and merges them without copying them again and again
module FSharp.Data.GraphQL.Tests.PlanningDoSTests.PlanReuseTests

open System
open System.Threading.Tasks
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Server.Middleware
open FSharp.Data.GraphQL.Tests
open FSharp.Data.GraphQL.Types

[<Fact>]
let ``Planning fields nested under an interface completes quickly`` () =
    // Each level is planned for every implementation of the interface: 3^30 plans without reusing them
    let plan = planIsolated executor (nestedUnderNode 30 "child")
    plan.Fields |> List.map _.Identifier |> equals [ "node" ]

[<Fact>]
let ``Planning fields nested under covariant implementations with directives completes quickly`` () =
    // The implementations return different types, so each plans the next level with includers of its own unless
    // the includers built for the same directives are reused: 4^12 plans
    let plan = planIsolated covariantExecutor (nestedUnderNode 24 "child @include(if: true)")
    plan.Fields |> List.map _.Identifier |> equals [ "node" ]

[<Fact>]
let ``Plans reused for the implementations of an interface execute correctly`` () : Task = task {
    let query = "{ node { id child { id child { id __typename ... on C { leaf: id } } } } }"
    let! result = executor.AsyncExecute (query, getMockInputContext)
    let expected =
        NameValueLookup.ofList [
            "node",
            upcast
                NameValueLookup.ofList [
                    "id", upcast "1"
                    "child",
                    upcast
                        NameValueLookup.ofList [
                            "id", upcast "2"
                            "child", upcast NameValueLookup.ofList [ "id", upcast "3"; "__typename", upcast "C"; "leaf", upcast "3" ]
                        ]
                ]
        ]
    ensureDirect result
    <| fun data errors ->
        empty errors
        data |> equals (upcast expected)
}

[<Fact>]
let ``Planning a nested selection selected twice under an interface completes quickly`` () =
    // Merging the two plans walks the plans they share once for every implementation at every level: 3^20 merges
    let chain = nestedChain 20 "child"
    let throughFragment = planIsolated executor $"{{ node {{%s{chain} ... on Node {{%s{chain} }} }} }}"
    let twice = planIsolated executor $"{{ node {{%s{chain}%s{chain} }} }}"
    throughFragment.Fields
    |> List.map _.Identifier
    |> equals [ "node" ]
    twice.Fields |> List.map _.Identifier |> equals [ "node" ]

[<Fact>]
let ``Planning a field selected many times with different selections completes quickly`` () =
    // Merging the selections of the field one after another copies its growing selection set every time
    let count = 20_000
    let aliases = [| for i in 1..count -> $"x%i{i}" |]
    let selectedWith (wrap : string -> string) =
        String.Join (" ", aliases |> Seq.map (fun alias -> wrap $"{{ %s{alias}: id }}"))
    let schema = nodeSchema ()

    let underInterface = selectedWith (fun selection -> $"child %s{selection}")
    let plan = planWithoutValidation schema $"{{ node {{ %s{underInterface} }} }}"
    Assert.Equal<string> (
        aliases,
        plan.Fields
        |> fieldsUnder
        |> fieldsUnder
        |> Seq.map _.Identifier
    )

    let underObject = selectedWith (fun selection -> $"... {{ node %s{selection} }}")
    let plan = planWithoutValidation schema $"{{ %s{underObject} }}"
    Assert.Equal<string> (aliases, plan.Fields |> fieldsUnder |> Seq.map _.Identifier)

[<Fact>]
let ``Planning many aliased fields completes quickly`` () =
    // Searching the fields planned so far for every field is quadratic in the number of fields
    let fields = String.Join (" ", Seq.init 100_000 (fun i -> $"a%i{i}: hello"))
    let plan = planWithoutValidation (nodeSchema ()) $"{{ %s{fields} }}"
    plan.Fields |> List.length |> equals 100_000

[<Fact>]
let ``Planning many deferred fragments completes quickly`` () =
    // Appending every deferred fragment to the fields planned so far is quadratic in the number of fragments
    let fragments = String.Join (" ", Seq.init 50_000 (fun i -> $"... @defer {{ d%i{i}: hello }}"))
    let plan = planWithoutValidation (nodeSchema ()) $"{{ hello %s{fragments} }}"
    plan.Fields |> List.length |> equals 50_001

[<Fact>]
let ``Merging the plans of a field selected under many different concrete types completes quickly`` () =
    // Each plan holds the fields of another concrete type, as when a field is selected in fragments on thousands of the
    // implementations of an interface. Looking every type up in every plan again takes time quadratic in their number
    let count = 40_000
    let kinds = [ for i in 0 .. count - 1 -> ResolveAbstraction (Map.ofList [ $"T%i{i}", [] ]) ]
    let merger = Planning.PlanMerger (Planning.PlanBudget DocumentLimitsDefaults.MaxPlannedFields)
    match runOnSmallStack timeout (fun () -> merger.MergeKinds ("node", kinds)) with
    | ResolveAbstraction typeFields -> typeFields.Count |> equals count
    | other -> fail $"Expected the plans to merge into the plan of an abstraction, but they merged into %A{other}"
