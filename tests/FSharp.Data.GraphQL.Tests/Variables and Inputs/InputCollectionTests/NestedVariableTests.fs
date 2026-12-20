/// The variables that are items of a literal list or fields of a literal input object. Validation does not compare their types
/// with the types of the places that they are used in, so a wrong value has to be rejected when the request is executed
module FSharp.Data.GraphQL.Tests.InputCollectionTests.NestedVariableTests

open System
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Types
open ErrorHelpers

type Numbers<'Collection> = { Items : 'Collection }

let private numbersField<'Collection, 'FieldCollection when 'Collection :> seq<int>>
    (name : string)
    (typeName : string)
    (listType : InputDef<'FieldCollection>)
    =
    let inputType = Define.InputObject<Numbers<'Collection>>(typeName, [ Define.Input ("items", listType) ])
    Define.Field (name, StringType, "", [ Define.Input ("input", inputType) ], fun ctx _ -> describe (ctx.Arg<Numbers<'Collection>> "input").Items)

let private arrayType : ListOfDef<int, int[]> = ListOf IntType

let private schema =
    createSchema [
        numbersField<list<int>, list<int>> "list" "ListNumbers" (ListOf IntType : ListOfDef<int, list<int>>)
        numbersField<int[], int[]> "array" "ArrayNumbers" arrayType
        // The field has the F# list, which the parameter of another collection type gets the items copied into
        numbersField<ResizeArray<int>, list<int>> "converted" "ConvertedNumbers" (ListOf IntType : ListOfDef<int, list<int>>)
        Define.Field ("numbers", StringType, "", [ Define.Input ("values", arrayType) ], (fun ctx _ -> describe (ctx.Arg<int[]> "values")))
        Define.Field (
            "nullableNumbers",
            StringType,
            "",
            [ Define.Input ("values", (ListOf (Nullable IntType) : ListOfDef<option<int>, option<int>[]>)) ],
            fun ctx _ -> describeOptions (ctx.Arg<option<int>[]> "values")
        )
        Define.Field (
            "jagged",
            StringType,
            "",
            [ Define.Input ("values", (ListOf arrayType : ListOfDef<int[], int[][]>)) ],
            fun ctx _ -> String.Join (" | ", ctx.Arg<int[][]> "values" |> Seq.map describe)
        )
    ]

let private execute (query : string) (variables : string) = executeOn schema query variables

let private numbersFields = [| "list"; "array"; "converted" |]

let private nullItemMessage (itemType : string) =
    $"Non-nullable list item expected value of type '%s{itemType}', but got 'null'."
let private otherItemMessage =
    "List item expected value of type 'Int!', but got a value of another type."

/// Ensures that a request gives a single error, which reports an input value that cannot be coerced, with its place
let private ensureRejected (source : ErrorSource) (path : FieldPath) (message : string) (result : GQLExecutionResult) =
    ensureRequestError result
    <| fun errors ->
        Assert.Single errors
        |> ensureCoercionErrorAt source path message

[<Fact>]
let ``Variable list of nullable items must be accepted by a list of mandatory items unless one of them is null`` () =
    for field in numbersFields do
        let query = $"query Numbers($items: [Int]!) {{ %s{field}(input: {{ items: $items }}) }}"

        ensureDirect (execute query """{ "items": [3, 1] }""")
        <| fun data errors ->
            empty errors
            Assert.EndsWith (": 3, 1", string data[field], StringComparison.Ordinal)

        execute query """{ "items": [3, null] }"""
        |> ensureRejected (Argument "input") [ "items"; 1 ] (nullItemMessage "Int!")

[<Fact>]
let ``Variable list of items of another type must be rejected by a list`` () =
    for field in numbersFields do
        execute $"query Numbers($items: [String!]!) {{ %s{field}(input: {{ items: $items }}) }}" """{ "items": ["a"] }"""
        |> ensureRejected (Argument "input") [ "items"; 0 ] otherItemMessage

[<Fact>]
let ``Variable that is not a list must be rejected by a list`` () =
    // A string is a sequence of characters, but not a list
    for struct (variableType, value) in [| struct ("Int!", "3"); struct ("String!", "\"ab\"") |] do
        for field in numbersFields do
            execute $"query Numbers($items: %s{variableType}) {{ %s{field}(input: {{ items: $items }}) }}" $"""{{ "items": %s{value} }}"""
            |> ensureRejected (Argument "input") [ "items" ] "A variable '$items' is not a list"

        execute $"query Numbers($row: %s{variableType}) {{ jagged(values: [[1], $row]) }}" $"""{{ "row": %s{value} }}"""
        |> ensureRejected (Argument "values") [ 1 ] "A variable '$row' is not a list"

[<Fact>]
let ``Null variable must be rejected as a mandatory item of a literal list`` () =
    for variables in [| """{ "item": null }"""; "{}" |] do
        execute "query Numbers($item: Int) { numbers(values: [1, $item]) }" variables
        |> ensureRejected (Argument "values") [ 1 ] (nullItemMessage "Int!")

        execute "query Numbers($item: [Int!]) { jagged(values: [[1], $item]) }" variables
        |> ensureRejected (Argument "values") [ 1 ] (nullItemMessage "[Int!]!")

[<Fact>]
let ``Null variable must be a missing item of a literal list of nullable items`` () =
    let query = "query Numbers($item: Int) { nullableNumbers(values: [1, $item]) }"
    let expected (items : string) =
        NameValueLookup.ofList [ "nullableNumbers", upcast $"FSharpOption`1[]: %s{items}" ]

    execute query """{ "item": 2 }"""
    |> ensureData (expected "Some(1), Some(2)")
    execute query """{ "item": null }"""
    |> ensureData (expected "Some(1), None")
    execute query "{}" |> ensureData (expected "Some(1), None")

[<Fact>]
let ``Wrong item of a variable list in a literal list must be reported with the indexes in both`` () =
    execute "query Numbers($row: [Int]!) { jagged(values: [[1], $row]) }" """{ "row": [3, 2, null] }"""
    |> ensureRejected (Argument "values") [ 1; 2 ] (nullItemMessage "Int!")

    execute "query Numbers($row: [String!]!) { jagged(values: [[1], $row]) }" """{ "row": ["a"] }"""
    |> ensureRejected (Argument "values") [ 1; 0 ] otherItemMessage
