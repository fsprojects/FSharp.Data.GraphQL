/// A field that is selected more than once
module FSharp.Data.GraphQL.Tests.CollectFieldsTests.RepeatedFieldTests

open System.Threading.Tasks
open Xunit

open FSharp.Data.GraphQL.Tests

let selectionsOfOneField : TheoryData<string, string> =
    TheoryData<string, string> [|
        struct ("{ node { x } node { y } }", """{"node":{"x":11,"y":12}}""")
        struct ("{ node { y } node { x } }", """{"node":{"y":12,"x":11}}""")
        struct ("{ x x node { x x } }", """{"x":1,"node":{"x":11}}""")
        struct ("{ node { x } ... { node { y } } }", """{"node":{"x":11,"y":12}}""")
        struct ("{ ... { node { x } } node { y } }", """{"node":{"x":11,"y":12}}""")
        struct ("{ node { node { x } } node { node { y } } }", """{"node":{"node":{"x":21,"y":22}}}""")
        struct ("{ nodes { x } nodes { y } }", """{"nodes":[{"x":11,"y":12},{"x":21,"y":22}]}""")
        struct ("{ nullableNode { x } nullableNode { y } }", """{"nullableNode":{"x":11,"y":12}}""")
        struct ("{ pets { name } pets { home } }", """{"pets":[{"name":"Rex","home":"Kennel"},{"name":"Tom","home":"Sofa"}]}""")
        struct ("{ n: node { x } node { x } n: node { y } }", """{"n":{"x":11,"y":12},"node":{"x":11}}""")
        struct ("{ node { ...X } node { ...Y } } fragment X on Node { x } fragment Y on Node { y }", """{"node":{"x":11,"y":12}}""")
        struct ("{ node { ...X } node { ...X y } } fragment X on Node { x }", """{"node":{"x":11,"y":12}}""")
    |]

[<Theory>]
[<MemberData(nameof selectionsOfOneField)>]
let ``A field selected more than once is executed with everything selected under it`` (query : string) (expected : string) : Task = task {
    let! result = execute query [||]

    Assert.Equal (expected, dataOf result)
}

[<Fact>]
let ``A field selected more than once is resolved once`` () : Task = task {
    calls <- 0

    let! result = execute "mutation { change { x } change { y } }" [||]

    Assert.Equal ("""{"change":{"x":1,"y":2}}""", dataOf result)
    Assert.Equal (1, calls)
}
