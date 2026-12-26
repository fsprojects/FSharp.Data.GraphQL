/// The type conditions of fragments nested in one another
module FSharp.Data.GraphQL.Tests.CollectFieldsTests.TypeConditionTests

open System.Threading.Tasks
open Xunit

open FSharp.Data.GraphQL.Tests

let nestedTypeConditions : TheoryData<string, string> =
    TheoryData<string, string> [|
        struct ("{ pets { ... on Dog { name } } }", """{"pets":[{"name":"Rex"},{}]}""")
        struct ("{ pets { ... on Dog { ... { name } } } }", """{"pets":[{"name":"Rex"},{}]}""")
        struct ("{ pets { ... on Dog { ... on Pet { name } } } }", """{"pets":[{"name":"Rex"},{}]}""")
        struct ("{ pets { ... on Loud { ... on Pet { home } } } }", """{"pets":[{"home":"Kennel"},{}]}""")
        struct ("{ pets { ... on Pet { ... on Loud { volume } } } }", """{"pets":[{"volume":11},{}]}""")
        struct ("{ pets { ...D } } fragment D on Dog { ...P } fragment P on Pet { name }", """{"pets":[{"name":"Rex"},{}]}""")
        struct ("{ pets { home ... on Dog { ... { name } } } }", """{"pets":[{"home":"Kennel","name":"Rex"},{"home":"Sofa"}]}""")
        struct ("{ pets { ... on Dog { ... on Pet { ... on Cat { name } } } } }", """{"pets":[{},{}]}""")
    |]

[<Theory>]
[<MemberData(nameof nestedTypeConditions)>]
let ``A fragment selects only for the types that every fragment around it applies to`` (query : string) (expected : string) : Task = task {
    let! result = execute query [||]

    Assert.Equal (expected, dataOf result)
}

let sameFragmentUnderSeveralTypes : TheoryData<string> =
    TheoryData<string> [|
        "{ pets { ... on Dog { ...N } ... on Cat { ...N } } } fragment N on Pet { name }"
        "{ pets { ... on Loud { ...N } ...N } } fragment N on Pet { name }"
        "{ pets { ... on Cat { ...M } ...N } } fragment M on Pet { ...N } fragment N on Pet { name }"
    |]

[<Theory>]
[<MemberData(nameof sameFragmentUnderSeveralTypes)>]
let ``A fragment spread under several types selects for each of them`` (query : string) : Task = task {
    let! result = execute query [||]

    Assert.Equal ("""{"pets":[{"name":"Rex"},{"name":"Tom"}]}""", dataOf result)
}
