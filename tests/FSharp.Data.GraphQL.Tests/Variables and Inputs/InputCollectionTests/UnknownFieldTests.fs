/// A field that an input object does not define is rejected in a variable as it is in a literal, so that a misspelled field
/// does not look as if it had been accepted
module FSharp.Data.GraphQL.Tests.InputCollectionTests.UnknownFieldTests

open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Types
open ErrorHelpers

type Item = { Name : string }
type Filter = { Limit : int; Items : option<list<Item>> }

let private itemType = Define.InputObject<Item> ("Item", [ Define.Input ("name", StringType) ])

let private filterType =
    Define.InputObject<Filter> (
        "Filter",
        [ Define.Input ("limit", IntType); Define.Input ("items", Nullable (ListOf itemType : InputDef<list<Item>>)) ]
    )

// Lazy so that a type that cannot be converted fails the tests instead of the initialization of the module
let private schema =
    lazy
        createSchema [
            Define.Field ("search", StringType, "", [ Define.Input ("filter", filterType) ], fun _ _ -> "found")
            Define.Field (
                "searchMany",
                StringType,
                "",
                [ Define.Input ("filters", (ListOf filterType : InputDef<list<Filter>>)) ],
                fun _ _ -> "found"
            )
        ]

let private ensureUnknownField (variable : string) (path : FieldPath) (field : string) (objectName : string) =
    ensureCoercionErrorAt (ErrorSource.Variable variable) path $"A field '%s{field}' is not defined in input object '%s{objectName}'."

[<Fact>]
let ``Unknown field of an input object in a variable must be rejected with its place`` () =
    let result =
        executeOn schema.Value "query ($filter: Filter!) { search(filter: $filter) }" """{ "filter": { "limit": 1, "limits": 2 } }"""

    ensureRequestError result <| fun errors ->
        Assert.Single errors |> ensureUnknownField "filter" [ "limits" ] "limits" "Filter"

[<Fact>]
let ``Every unknown field must be rejected, of nested input objects and items of lists as well`` () =
    let result =
        executeOn
            schema.Value
            "query ($filters: [Filter!]!) { searchMany(filters: $filters) }"
            """{ "filters": [ { "limit": 1 }, { "limit": 2, "items": [ { "name": "a", "extra": 1 } ], "other": null, "more": {} } ] }"""

    ensureRequestError result <| fun errors ->
        Assert.Collection (
            errors,
            ensureUnknownField "filters" [ 1; "items"; 0; "extra" ] "extra" "Item",
            ensureUnknownField "filters" [ 1; "other" ] "other" "Filter",
            ensureUnknownField "filters" [ 1; "more" ] "more" "Filter"
        )

[<Fact>]
let ``Field whose name differs in case only must be unknown and leave the required field missing`` () =
    let result =
        executeOn schema.Value "query ($filter: Filter!) { search(filter: $filter) }" """{ "filter": { "Limit": 1 } }"""

    ensureRequestError result <| fun errors ->
        Assert.Collection (
            errors,
            ensureCoercionErrorAt
                (ErrorSource.Variable "filter")
                [ "limit" ]
                "Non-nullable field 'limit' expected value of type 'Int!', but got 'null'.",
            ensureUnknownField "filter" [ "Limit" ] "Limit" "Filter"
        )

[<Fact>]
let ``Unknown field of a variable that a literal has inside must be rejected`` () =
    let result =
        executeOn
            schema.Value
            "query ($item: Item!) { search(filter: { limit: 1, items: [$item] }) }"
            """{ "item": { "name": "a", "nmae": "b" } }"""

    ensureRequestError result <| fun errors ->
        Assert.Single errors |> ensureUnknownField "item" [ "nmae" ] "nmae" "Item"
