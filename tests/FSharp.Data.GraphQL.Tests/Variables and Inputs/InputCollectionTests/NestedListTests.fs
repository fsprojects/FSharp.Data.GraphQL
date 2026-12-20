module FSharp.Data.GraphQL.Tests.InputCollectionTests.NestedListTests

open System
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Types

let private arrayType : ListOfDef<int, int[]> = ListOf IntType

// Lazy so that a type that cannot be converted fails the tests instead of the initialization of the module
let private schema =
    lazy
        createSchema [
            Define.Field (
                "jagged",
                StringType,
                "",
                [ Define.Input ("values", (ListOf arrayType : ListOfDef<int[], int[][]>)) ],
                fun ctx _ ->
                    let values = ctx.Arg<int[][]> "values"
                    $"""%s{values.GetType().Name}: %s{String.Join (" | ", values |> Seq.map describe)}"""
            )
            Define.Field (
                "nullableJagged",
                StringType,
                "",
                [
                    Define.Input ("values", (ListOf (Nullable arrayType) : ListOfDef<option<int[]>, option<int[]>[]>))
                ],
                fun ctx _ ->
                    let values = ctx.Arg<option<int[]>[]> "values"
                    let items =
                        values
                        |> Seq.map (Option.map describe >> Option.defaultValue "null")
                    $"""%s{values.GetType().Name}: %s{String.Join (" | ", items)}"""
            )
        ]

[<Fact>]
let ``Nested lists must be built as the collection types of their definitions from literals and variables`` () =
    let query = "query Nested($values: [[Int!]!]!) { jagged(values: $values) }"
    let expected = NameValueLookup.ofList [ "jagged", upcast "Int32[][]: Int32[]: 1, 2 | Int32[]: 3" ]

    executeOn schema.Value "{ jagged(values: [[1, 2], [3]]) }" "{}"
    |> ensureData expected
    executeOn schema.Value query """{ "values": [[1, 2], [3]] }"""
    |> ensureData expected

[<Fact>]
let ``Nested lists of nullable lists must be built as the collection types of their definitions from literals and variables`` () =
    let query = "query Nested($values: [[Int!]]!) { nullableJagged(values: $values) }"
    let expected =
        NameValueLookup.ofList [ "nullableJagged", upcast "FSharpOption`1[]: Int32[]: 1, 2 | null | Int32[]: 3" ]

    executeOn schema.Value "{ nullableJagged(values: [[1, 2], null, [3]]) }" "{}"
    |> ensureData expected
    executeOn schema.Value query """{ "values": [[1, 2], null, [3]] }"""
    |> ensureData expected
