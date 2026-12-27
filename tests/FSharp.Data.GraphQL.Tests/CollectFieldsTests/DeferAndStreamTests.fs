/// Fields and fragments that are deferred or streamed, of a field that is selected more than once
module FSharp.Data.GraphQL.Tests.CollectFieldsTests.DeferAndStreamTests

open System
open System.Threading.Tasks
open Xunit

open FSharp.Data.GraphQL.Tests

[<Fact>]
let ``A field that every selection defers is delivered later with everything selected under it`` () : Task = task {
    let! result = execute "{ x nullableNode @defer { x } nullableNode @defer { y } }" [||]

    let struct (data, payloads) = deliveriesOf result

    Assert.Equal ("""{"x":1,"nullableNode":null}""", data)
    Assert.Equal<string>([| """nullableNode {"x":11,"y":12}""" |], payloads)
}

[<Theory>]
[<InlineData("{ nullableNode @defer { x } nullableNode { y } }")>]
[<InlineData("{ nullableNode { x } nullableNode @defer { y } }")>]
[<InlineData("{ ... { nullableNode @defer { x } } ... { nullableNode { y } } }")>]
[<InlineData("{ nullableNode @defer(label: \"first\") { x } nullableNode @defer(label: \"second\") { y } }")>]
let ``A field that some selection does not defer alike is delivered with its object`` (query : string) : Task = task {
    let! result = execute query [||]

    Assert.Equal ("""{"nullableNode":{"x":11,"y":12}}""", dataOf result)
}

[<Fact>]
let ``A list that every selection streams is streamed with everything selected under it`` () : Task = task {
    let! result = execute "{ nodes @stream { x } nodes @stream { y } }" [||]

    let struct (data, payloads) = deliveriesOf result

    Assert.Equal ("""{"nodes":[]}""", data)
    Assert.Equal<string>([| """nodes/0 [{"x":11,"y":12}]"""; """nodes/1 [{"x":21,"y":22}]""" |], payloads)
}

[<Fact>]
let ``A list that some selection does not stream is delivered with its object`` () : Task = task {
    let! result = execute "{ nodes @stream { x } nodes { y } }" [||]

    Assert.Equal ("""{"nodes":[{"x":11,"y":12},{"x":21,"y":22}]}""", dataOf result)
}

[<Fact>]
let ``A list is streamed when every selection of it names the arguments of the directive in another order`` () : Task = task {
    // The labels of deferred and streamed fields must be unique, so the arguments that tell the order are those of @stream
    let query = "{ nodes @stream(if: true, initialCount: 0) { x } nodes @stream(initialCount: 0, if: true) { y } }"

    let! result = execute query [||]

    let struct (data, payloads) = deliveriesOf result

    Assert.Equal ("""{"nodes":[]}""", data)
    Assert.Equal<string>([| """nodes/0 [{"x":11,"y":12}]"""; """nodes/1 [{"x":21,"y":22}]""" |], payloads)
}

let selectionsUnderOtherConditions : TheoryData<string, string, string, string> =
    let query (selections : string) = $"query ($a: Boolean!, $b: Boolean!) {{ %s{selections} }}"
    // One of the selections under $a does not defer or stream the field, so what they are merged into has no delivery, and the
    // selection under $b must not give it back
    let deferred =
        query "nullableNode @include(if: $b) @defer { x } nullableNode @include(if: $a) @defer { y } nullableNode @include(if: $a) { z: x }"
    let streamed =
        query "nodes @include(if: $b) @stream { x } nodes @include(if: $a) @stream { y } nodes @include(if: $a) { z: x }"
    TheoryData<string, string, string, string> [|
        struct (deferred, "true", "true", """{"nullableNode":{"x":11,"y":12,"z":11}}""")
        struct (deferred, "true", "false", """{"nullableNode":{"y":12,"z":11}}""")
        struct (streamed, "true", "true", """{"nodes":[{"x":11,"y":12,"z":11},{"x":21,"y":22,"z":21}]}""")
        struct (streamed, "true", "false", """{"nodes":[{"y":12,"z":11},{"y":22,"z":21}]}""")
    |]

[<Theory>]
[<MemberData(nameof selectionsUnderOtherConditions)>]
let ``A field is delivered with its object when a selection of it under another condition does not defer or stream it``
    (query : string)
    (a : string)
    (b : string)
    (expected : string)
    : Task =
    task {
        let! result = execute query [| struct ("a", a); struct ("b", b) |]

        Assert.Equal (expected, dataOf result)
    }

let deliveredUnderOtherConditions : TheoryData<string, string, string[]> =
    let query (selections : string) = $"query ($a: Boolean!, $b: Boolean!) {{ %s{selections} }}"
    TheoryData<string, string, string[]> [|
        struct (
            query "nullableNode @include(if: $b) @defer { x } nullableNode @include(if: $a) @defer { y }",
            """{"nullableNode":null}""",
            [| """nullableNode {"x":11,"y":12}""" |]
        )
        struct (
            query "nodes @include(if: $b) @stream { x } nodes @include(if: $a) @stream { y }",
            """{"nodes":[]}""",
            [| """nodes/0 [{"x":11,"y":12}]"""; """nodes/1 [{"x":21,"y":22}]""" |]
        )
    |]

[<Theory>]
[<MemberData(nameof deliveredUnderOtherConditions)>]
let ``A field that every selection of it under any condition defers or streams is delivered later``
    (query : string)
    (expectedData : string)
    (expectedPayloads : string[])
    : Task =
    task {
        let! result = execute query [| struct ("a", "true"); struct ("b", "true") |]

        let struct (data, payloads) = deliveriesOf result

        Assert.Equal (expectedData, data)
        Assert.Equal<string>(expectedPayloads, payloads)
    }

[<Fact>]
let ``The deferred fragments of every selection of a field are delivered`` () : Task = task {
    let query = "{ node { ... @defer { x } } node { ... @defer { y } ... @defer { node { x } } } }"

    let! result = execute query [||]

    let struct (data, payloads) = deliveriesOf result

    Assert.Equal ("""{"node":{}}""", data)
    Assert.Equal<string>([| """node {"node":{"x":21}}"""; """node {"x":11}"""; """node {"y":12}""" |], payloads)
}

[<Fact>]
let ``A deferred fragment delivers only what no selection of its field selects directly`` () : Task = task {
    let query = "{ node { x } node { ... @defer { x y } } }"

    let! result = execute query [||]

    let struct (data, payloads) = deliveriesOf result

    Assert.Equal ("""{"node":{"x":11}}""", data)
    Assert.Equal<string>([| """node {"y":12}""" |], payloads)
}

let overlappingFragments : TheoryData<string, string[]> =
    TheoryData<string, string[]> [|
        // A field that the object selects is delivered with it, wherever else the field is selected
        struct ("{ node { x ... @defer { x ... @defer { x y } } } }", [| """node {"y":12}""" |])
        struct ("{ node { ... @defer { ...X y } ...X } } fragment X on Node { x }", [| """node {"y":12}""" |])
        struct ("{ node { ... @defer { ...X @defer y } ...X } } fragment X on Node { x }", [| """node {"y":12}""" |])
        // A field that a deferred fragment delivers is not delivered by the fragments nested in it
        struct ("{ node { x ... @defer { y ... @defer { y nodes { x } } } } }", [| """node {"nodes":[{"x":21},{"x":31}]}"""; """node {"y":12}""" |])
    |]

[<Theory>]
[<MemberData(nameof overlappingFragments)>]
let ``A field is delivered with the first delivery that selects it`` (query : string) (expected : string[]) : Task = task {
    let! result = execute query [||]

    let struct (data, payloads) = deliveriesOf result

    Assert.Equal ("""{"node":{"x":11}}""", data)
    Assert.Equal<string>(expected, payloads)
}

[<Theory>]
[<InlineData("{ node { ...C } node { ...C } } fragment C on Node { ... @defer { counted } }")>]
[<InlineData("{ node { ...C @defer } node { ...C @defer } } fragment C on Node { counted }")>]
[<InlineData("{ node { ...C @defer ... @defer { x ...C @defer } ... @defer { y ...C @defer } } } fragment C on Node { counted }")>]
[<InlineData("query ($a: Boolean!, $b: Boolean!) { node { ...C @include(if: $a) ...C @include(if: $b) } } fragment C on Node { ... @defer { counted } }")>]
[<InlineData("query ($a: Boolean!, $b: Boolean!) { node { ...C @defer(if: $a) ...C @defer(if: $b) } } fragment C on Node { counted }")>]
let ``A deferred fragment that an object holds several times is resolved and delivered once`` (query : string) : Task = task {
    calls <- 0

    let! result = execute query [| struct ("a", "true"); struct ("b", "true") |]

    let struct (data, payloads) = deliveriesOf result

    Assert.Equal ("""{"node":{}}""", data)
    Assert.Single (payloads |> Seq.filter _.Contains("counted", StringComparison.Ordinal))
    |> equals """node {"counted":1}"""
    Assert.Equal (1, calls)
}

[<Theory>]
[<InlineData("true", "false")>]
[<InlineData("false", "true")>]
[<InlineData("false", "false")>]
let ``A fragment that some spread does not defer is delivered with its object`` (a : string) (b : string) : Task = task {
    let query =
        "query ($a: Boolean!, $b: Boolean!) { node { ...X @defer(if: $a) ...X @defer(if: $b) } } fragment X on Node { x }"

    let! result = execute query [| struct ("a", a); struct ("b", b) |]

    Assert.Equal ("""{"node":{"x":11}}""", dataOf result)
}

[<Theory>]
[<InlineData("{ node { x @skip(if: true) ... @defer { x } } }")>]
[<InlineData("query ($skip: Boolean!) { node { x @skip(if: $skip) ... @defer { x } } }")>]
[<InlineData("query ($skip: Boolean!) { node { ...X @skip(if: $skip) ...X @defer } } fragment X on Node { x }")>]
let ``A deferred fragment delivers a field whose direct selection is excluded`` (query : string) : Task = task {
    let! result = execute query [| struct ("skip", "true") |]

    let struct (data, payloads) = deliveriesOf result

    Assert.Equal ("""{"node":{}}""", data)
    Assert.Equal<string>([| """node {"x":11}""" |], payloads)
}

[<Theory>]
[<InlineData("{ node { node { x } ... @defer @skip(if: true) { node { y } } } }")>]
[<InlineData("query ($skip: Boolean!) { node { node { x } ... @defer @skip(if: $skip) { node { y } } } }")>]
[<InlineData("query ($skip: Boolean!) { node { node { x } ... @defer { node { y @skip(if: $skip) } } } }")>]
let ``What an excluded part of a deferred fragment selects under a field of the object is not executed`` (query : string) : Task = task {
    let! result = execute query [| struct ("skip", "true") |]

    Assert.Equal ("""{"node":{"node":{"x":21}}}""", dataOf result)
}

[<Fact>]
let ``An excluded field of a deferred fragment is not delivered`` () : Task = task {
    let! result = execute "{ node { ... @defer { x y @skip(if: true) } } }" [||]

    let struct (data, payloads) = deliveriesOf result

    Assert.Equal ("""{"node":{}}""", data)
    Assert.Equal<string>([| """node {"x":11}""" |], payloads)
}
