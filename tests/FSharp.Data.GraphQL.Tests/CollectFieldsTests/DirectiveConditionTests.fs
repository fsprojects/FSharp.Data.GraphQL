/// The <c>@skip</c> and <c>@include</c> directives at any level of the selections
module FSharp.Data.GraphQL.Tests.CollectFieldsTests.DirectiveConditionTests

open System.Threading.Tasks
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Tests
open FSharp.Data.GraphQL.Types

let excludedSelections : TheoryData<string, string> =
    TheoryData<string, string> [|
        struct ("{ node { x y @skip(if: true) } }", """{"node":{"x":11}}""")
        struct ("{ node { x y @skip(if: false) } }", """{"node":{"x":11,"y":12}}""")
        struct ("{ node { x y @include(if: false) } }", """{"node":{"x":11}}""")
        struct ("{ node { x y @include(if: true) } }", """{"node":{"x":11,"y":12}}""")
        struct ("{ node { x y @include(if: true) @skip(if: true) } }", """{"node":{"x":11}}""")
        struct ("{ node { x ... @skip(if: true) { y } } }", """{"node":{"x":11}}""")
        struct ("{ node { x ...Y @include(if: false) } } fragment Y on Node { y }", """{"node":{"x":11}}""")
        struct ("{ node { x ...Y } } fragment Y on Node { y @skip(if: true) }", """{"node":{"x":11}}""")
        struct ("{ node { x node @skip(if: true) { x } } }", """{"node":{"x":11}}""")
        struct ("{ node { x @skip(if: true) } }", """{"node":{}}""")
        struct ("{ nodes { x y @skip(if: true) } }", """{"nodes":[{"x":11},{"x":21}]}""")
        struct ("{ pets { name home @skip(if: true) } }", """{"pets":[{"name":"Rex"},{"name":"Tom"}]}""")
        struct ("{ pets { name ... on Dog @skip(if: true) { home } } }", """{"pets":[{"name":"Rex"},{"name":"Tom"}]}""")
    |]

[<Theory>]
[<MemberData(nameof excludedSelections)>]
let ``A selection that a directive excludes is not executed at any level`` (query : string) (expected : string) : Task = task {
    let! result = execute query [||]

    Assert.Equal (expected, dataOf result)
}

[<Fact>]
let ``A nested field that a directive excludes is not resolved`` () : Task = task {
    calls <- 0

    let! result = execute "query ($skip: Boolean!) { nodes { x counted @skip(if: $skip) } }" [| struct ("skip", "true") |]

    Assert.Equal ("""{"nodes":[{"x":11},{"x":21}]}""", dataOf result)
    Assert.Equal (0, calls)
}

let selectionsWithDifferentConditions : TheoryData<string, string, string, string> =
    let query (selections : string) = $"query ($a: Boolean!, $b: Boolean!) {{ %s{selections} }}"
    let objects = query "node @include(if: $a) { x } node @include(if: $b) { y }"
    let nested = query "node { node @include(if: $a) { x } node @include(if: $b) { y } }"
    let leaves = query "node { x @include(if: $a) x @include(if: $b) }"
    let spreads =
        query "node { ...X @include(if: $a) ...X @include(if: $b) }"
        + " fragment X on Node { x }"
    let ordered = query "node @include(if: $a) { x } node @include(if: $b) { y } node @include(if: $a) { z: x }"
    let orderedLists = query "nodes @include(if: $a) { x } nodes @include(if: $b) { y } nodes @include(if: $a) { z: x }"
    TheoryData<string, string, string, string> [|
        struct (objects, "true", "true", """{"node":{"x":11,"y":12}}""")
        struct (objects, "true", "false", """{"node":{"x":11}}""")
        struct (objects, "false", "true", """{"node":{"y":12}}""")
        struct (objects, "false", "false", "{}")
        // The selections of a field stay in the order of the document: one that shares its conditions with an earlier selection is not
        // moved before the selections between them, which are under other conditions
        struct (ordered, "true", "true", """{"node":{"x":11,"y":12,"z":11}}""")
        struct (ordered, "true", "false", """{"node":{"x":11,"z":11}}""")
        struct (ordered, "false", "true", """{"node":{"y":12}}""")
        struct (orderedLists, "true", "true", """{"nodes":[{"x":11,"y":12,"z":11},{"x":21,"y":22,"z":21}]}""")
        struct (nested, "true", "true", """{"node":{"node":{"x":21,"y":22}}}""")
        struct (nested, "true", "false", """{"node":{"node":{"x":21}}}""")
        struct (nested, "false", "true", """{"node":{"node":{"y":22}}}""")
        struct (nested, "false", "false", """{"node":{}}""")
        struct (leaves, "true", "false", """{"node":{"x":11}}""")
        struct (leaves, "false", "true", """{"node":{"x":11}}""")
        struct (leaves, "false", "false", """{"node":{}}""")
        struct (spreads, "true", "false", """{"node":{"x":11}}""")
        struct (spreads, "false", "true", """{"node":{"x":11}}""")
        struct (spreads, "false", "false", """{"node":{}}""")
    |]

[<Theory>]
[<MemberData(nameof selectionsWithDifferentConditions)>]
let ``A field selected under several conditions is executed with the selections whose condition holds``
    (query : string)
    (a : string)
    (b : string)
    (expected : string)
    : Task =
    task {
        let! result = execute query [| struct ("a", a); struct ("b", b) |]

        Assert.Equal (expected, dataOf result)
    }

[<Theory>]
[<InlineData("mutation { first: change @skip(if: true) { counted } second: change { counted } first: change { counted } }")>]
[<InlineData("mutation ($skip: Boolean!) { first: change @skip(if: $skip) { counted } second: change { counted } first: change { counted } }")>]
let ``An excluded selection of a field does not decide when the field is executed`` (query : string) : Task = task {
    calls <- 0

    let! result = execute query [| struct ("skip", "true") |]

    // The resolver of a mutation field is called right before the one of the field selected under it
    Assert.Equal ("""{"second":{"counted":2},"first":{"counted":4}}""", dataOf result)
}

[<Theory>]
[<InlineData("{ x x @live @skip(if: true) }")>]
[<InlineData("query ($skip: Boolean!) { x x @live @skip(if: $skip) }")>]
let ``An excluded selection of a field does not make the field live`` (query : string) : Task = task {
    // The schema has no provider of live updates for the field, so it could not be executed as a live one
    let! result = execute query [| struct ("skip", "true") |]

    Assert.Equal ("""{"x":1}""", dataOf result)
}

[<Fact>]
let ``A condition that an execution middleware gives to a field decides whether the field is executed`` () : Task = task {
    let excludeAliased =
        ExecutorMiddleware (
            execute =
                fun _ ctx next ->
                    let fields =
                        ctx.ExecutionPlan.Fields
                        |> List.map (fun field ->
                            if field.Ast.Alias.IsSome then
                                { field with Include = (fun _ -> Ok false) }
                            else
                                field
                        )
                    next { ctx with ExecutionPlan = { ctx.ExecutionPlan with Fields = fields } }
        )
    let executor = Executor<int>(Schema (nodeType, config = config), [ excludeAliased ])

    let! result = executor.AsyncExecute ("{ x y aliased: y }", getMockInputContext, data = 0)

    Assert.Equal ("""{"x":1,"y":2}""", dataOf result)
}
