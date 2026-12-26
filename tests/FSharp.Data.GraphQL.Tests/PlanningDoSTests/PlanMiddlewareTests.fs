/// The middlewares walk each of the plans that selections share once
module FSharp.Data.GraphQL.Tests.PlanningDoSTests.PlanMiddlewareTests

open System
open System.Collections.Immutable
open System.Text.Json
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Server.Middleware
open FSharp.Data.GraphQL.Tests
open FSharp.Data.GraphQL.Types

[<Fact>]
let ``Query weight middleware measures fields nested under an interface quickly`` () =
    // The middleware walked the plan as a tree, visiting the plans shared by the implementations once per path to them
    let executor = Executor (nodeSchema (), [ Define.QueryWeightMiddleware (1000.0, true) ])
    let plan = planIsolated executor (nestedUnderNode 25 "child")
    let result = executeIsolated executor plan noVariables
    ensureDirect result <| fun _ errors -> empty errors
    result.Metadata.TryFind<float> "queryWeight"
    |> equals (ValueSome 0.0)

[<Fact>]
let ``Object list filter middleware collects the filters under an interface quickly`` () =
    // The middleware walked the plan as a tree, visiting the plans shared by the implementations once per path to them
    let executor = Executor (nodeSchema (), [ Define.ObjectListFilterMiddleware<Node, Node>(true) ])
    let chain = nestedChain 25 "child"
    let plan =
        planIsolated executor $"{{ node {{%s{chain} ... on A {{ items(filter: {{ id: 1 }}) {{ id }} }} }} }}"
    let result = executeIsolated executor plan noVariables
    ensureDirect result <| fun _ errors -> empty errors
    reportedFilters result
    |> equals [ struct ([ "node"; "items" ], Equals ({ FieldName = "id"; Value = 1L }, null)) ]

[<Fact>]
let ``Object list filter middleware collects the filters under covariant implementations quickly`` () =
    // The implementations return different types, so the plans under them differ while their paths are the same:
    // walking every plan under every path to it multiplies the walks by about 5 at every level
    let executor =
        Executor (covariantSchema { root with Type = "A0"; Child = ValueNone }, [ Define.ObjectListFilterMiddleware<Node, Node>(true) ])
    let chain = nestedAround 20 "child" " ... on B0 { items(filter: { id: 1 }) { id } }"
    let plan = planIsolated executor $"{{ node {{%s{chain} }} }}"
    let result = executeIsolated executor plan noVariables
    ensureDirect result <| fun _ errors -> empty errors
    reportedFilters result
    |> equals [
        struct ([ "node"; yield! List.replicate 20 "child"; "items" ], Equals ({ FieldName = "id"; Value = 1L }, null))
    ]

[<Fact>]
let ``Object list filter middleware collects many filters nested deeply quickly`` () =
    // Hashing the whole path of every filter at every level takes time quadratic in the nesting. The document has more
    // selections than validation allows, so it is planned without validation
    let schema = nodeSchema ()
    let executor = Executor (schema, [ Define.ObjectListFilterMiddleware<Node, Node>(true) ])
    let lists = String.Join (" ", Seq.init 24_000 (fun i -> $"l%i{i}: items(filter: {{ id: 1 }}) {{ id }}"))
    let chain = nestedAround 120 "child" $" ... on A {{ %s{lists} }}"
    let plan = planWithoutValidation schema $"{{ node {{%s{chain} }} }}"
    let result = executeIsolated executor plan noVariables
    ensureDirect result <| fun _ errors -> empty errors
    let filters = result.Metadata.TryFind<ObjectListFilters> "filters" |> wantValueSome
    filters.Count |> equals 24_000

[<Fact>]
let ``Object list filter middleware reports the first filter of a list field filtered differently under different types`` () =
    // The filters are reported by path, and the field has the same path under both types. In the second document, the
    // plan of A's child is reached again under C after the merged plan of B's child, whose last filter is the second one
    let filtersOf (query : string) =
        let executor = Executor (nodeSchema (), [ Define.ObjectListFilterMiddleware<Node, Node>(true) ])
        let result = executeIsolated executor (planIsolated executor query) noVariables
        ensureDirect result <| fun _ errors -> empty errors
        reportedFilters result
    filtersOf "{ node { ... on A { items(filter: { id: 1 }) { id } } ... on B { items(filter: { id: 2 }) { id } } } }"
    |> equals [ struct ([ "node"; "items" ], Equals ({ FieldName = "id"; Value = 1L }, null)) ]
    filtersOf
        "{ node { child { ... on A { items(filter: { id: 1 }) { id } } } ... on B { child { ... on C { items(filter: { id: 2 }) { id } } } } } }"
    |> equals [ struct ([ "node"; "child"; "items" ], Equals ({ FieldName = "id"; Value = 1L }, null)) ]

[<Fact>]
let ``Object list filter middleware reports no filter for a variable that is null or omitted`` () =
    // A nullable variable that the request omits or sets to null holds null, which is no filter, and must not take the
    // place of the filter that the list field has under another type, as the field has the same path under both
    let filtersOf (query : string) (variables : ImmutableDictionary<string, JsonElement>) =
        let executor = Executor (nodeSchema (), [ Define.ObjectListFilterMiddleware<Node, Node>(true) ])
        let result = executeIsolated executor (planIsolated executor query) variables
        ensureDirect result <| fun _ errors -> empty errors
        reportedFilters result
    let nullVariable = noVariables.Add ("f", JsonDocument.Parse("null").RootElement)
    for variables in [| noVariables; nullVariable |] do
        filtersOf "query ($f: ObjectListFilter) { node { ... on A { items(filter: $f) { id } } } }" variables
        |> equals []
        filtersOf
            "query ($f: ObjectListFilter) { node { ... on A { items(filter: $f) { id } } ... on B { items(filter: { id: 2 }) { id } } } }"
            variables
        |> equals [ struct ([ "node"; "items" ], Equals ({ FieldName = "id"; Value = 2L }, null)) ]

[<Fact>]
let ``Object list filter middleware accepts a deferred fragment at the root`` () =
    // The entry of a deferred fragment at the root has no field of the document, whose name the middleware read
    let executor = Executor (nodeSchema (), [ Define.ObjectListFilterMiddleware<Node, Node>(true) ])
    let plan = planIsolated executor "{ ... @defer { hello } }"
    let result = executeIsolated executor plan noVariables
    ensureDeferred result <| fun _ errors _ -> empty errors
    reportedFilters result |> empty
