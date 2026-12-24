/// The variables that are items of a literal list or fields of a literal input object. Validation rejects those that the operation
/// does not declare. A variable may be of another type than its place takes: the specification rejects such a document at
/// validation, but a validation cache of the server can let any document through, so the coercion has to take or reject the
/// value of the variable by itself
module FSharp.Data.GraphQL.Tests.InputCollectionTests.NestedVariableTests

open System
open System.Collections
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Types
open ErrorHelpers

type Numbers<'Collection> = { Items : 'Collection }
type Bound = { Value : int }
type Bounds = { Low : int; High : Bound }

let private numbersField<'Collection, 'FieldCollection when 'Collection :> IEnumerable>
    (name : string)
    (typeName : string)
    (listType : InputDef<'FieldCollection>)
    =
    let inputType = Define.InputObject<Numbers<'Collection>>(typeName, [ Define.Input ("items", listType) ])
    Define.Field (name, StringType, "", [ Define.Input ("input", inputType) ], fun ctx _ -> describe (ctx.Arg<Numbers<'Collection>> "input").Items)

let private arrayType : ListOfDef<int, int[]> = ListOf IntType

/// Its values have no common type but the base of all types, which an option is assignable to as well
let private anyType : ScalarDefinition<obj> =
    let coerceInput (value : InputParameterValue) : Result<obj, string> =
        match value with
        | InputParameterValue.Variable json -> Ok (json.ToString ())
        | InlineConstant literal -> Ok (string literal)
    Define.Scalar ("Any", coerceInput, Some)

let private objectsType : ListOfDef<obj, seq<obj>> = ListOf anyType

/// Its values are collections of numbers, though a value of the scalar is not a list of GraphQL
let private seriesType : ScalarDefinition<ResizeArray<int>> =
    let coerceInput (value : InputParameterValue) : Result<ResizeArray<int>, string> =
        match value with
        | InputParameterValue.Variable json -> Ok (ResizeArray (json.EnumerateArray () |> Seq.map _.GetInt32()))
        | InlineConstant _ -> Error "A series is given by a variable only"
    Define.Scalar ("Series", coerceInput, tryUnbox<ResizeArray<int>>)

let private boundsType =
    let boundType = Define.InputObject<Bound>("Bound", [ Define.Input ("value", IntType) ])
    Define.InputObject<Bounds>("Bounds", [ Define.Input ("low", IntType); Define.Input ("high", boundType) ])

let private schema =
    createSchema [
        numbersField<list<int>, list<int>> "list" "ListNumbers" (ListOf IntType : ListOfDef<int, list<int>>)
        numbersField<int[], int[]> "array" "ArrayNumbers" arrayType
        // The field has the F# list, which the parameter of another collection type gets the items copied into
        numbersField<ResizeArray<int>, list<int>> "converted" "ConvertedNumbers" (ListOf IntType : ListOfDef<int, list<int>>)
        numbersField<seq<obj>, seq<obj>> "objects" "Objects" objectsType
        numbersField<list<obj>, list<obj>> "objectList" "ObjectList" (ListOf anyType : ListOfDef<obj, list<obj>>)
        numbersField<ResizeArray<obj>, obj[]> "convertedObjects" "ConvertedObjects" (ListOf anyType : ListOfDef<obj, obj[]>)
        numbersField<seq<seq<obj>>, seq<seq<obj>>> "objectRows" "ObjectRows" (ListOf objectsType : ListOfDef<seq<obj>, seq<seq<obj>>>)
        Define.Field (
            "bounds",
            StringType,
            "",
            [ Define.Input ("input", boundsType) ],
            fun ctx _ ->
                let bounds = ctx.Arg<Bounds> "input"
                $"%i{bounds.Low}..%i{bounds.High.Value}"
        )
        Define.Field ("series", StringType, "", [ Define.Input ("values", seriesType) ], (fun ctx _ -> describe (ctx.Arg<ResizeArray<int>> "values")))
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

/// Runs the request without validating its document, for the documents that use a variable in a place of another type
let private executeWithoutValidation = executeUnvalidatedOn schema

let private numbersFields = [| "list"; "array"; "converted" |]
let private objectsFields = [| "objects"; "objectList"; "convertedObjects" |]

let private nullFieldMessage (field : string) (fieldType : string) =
    $"Non-nullable field '%s{field}' expected value of type '%s{fieldType}', but got 'null'."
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
let ``Variable list of nullable items must be coerced into a list of mandatory items unless one of them is null`` () =
    for field in numbersFields do
        let query = $"query Numbers($items: [Int]!) {{ %s{field}(input: {{ items: $items }}) }}"

        ensureDirect (executeWithoutValidation query """{ "items": [3, 1] }""")
        <| fun data errors ->
            empty errors
            Assert.EndsWith (": 3, 1", string data[field], StringComparison.Ordinal)

        executeWithoutValidation query """{ "items": [3, null] }"""
        |> ensureRejected (Argument "input") [ "items"; 1 ] (nullItemMessage "Int!")

[<Fact>]
let ``Nullable items of a variable list must be unwrapped for a list of mandatory objects`` () =
    for field in objectsFields do
        let query = $"query Objects($items: [Any]!) {{ %s{field}(input: {{ items: $items }}) }}"

        ensureDirect (executeWithoutValidation query """{ "items": ["a", 1] }""")
        <| fun data errors ->
            empty errors
            // An option would be written as `Some(a)`
            Assert.EndsWith (": a, 1", string data[field], StringComparison.Ordinal)

        executeWithoutValidation query """{ "items": ["a", null] }"""
        |> ensureRejected (Argument "input") [ "items"; 1 ] (nullItemMessage "Any!")

[<Fact>]
let ``Nullable items of the nested lists of a variable must be unwrapped for lists of mandatory objects`` () =
    let query = "query Objects($rows: [[Any]!]!) { objectRows(input: { items: $rows }) }"

    ensureDirect (executeWithoutValidation query """{ "rows": [["a", 1], []] }""")
    <| fun data errors ->
        empty errors
        Assert.EndsWith (": [a; 1], []", string data["objectRows"], StringComparison.Ordinal)

    executeWithoutValidation query """{ "rows": [["a"], ["b", null]] }"""
    |> ensureRejected (Argument "input") [ "items"; 1; 1 ] (nullItemMessage "Any!")

[<Fact>]
let ``Variable list of items of another type must be rejected by a list`` () =
    for field in numbersFields do
        executeWithoutValidation $"query Numbers($items: [String!]!) {{ %s{field}(input: {{ items: $items }}) }}" """{ "items": ["a"] }"""
        |> ensureRejected (Argument "input") [ "items"; 0 ] otherItemMessage

[<Fact>]
let ``Variable that is not a list must be rejected by a list`` () =
    // A string is a sequence of characters, but not a list
    for struct (variableType, value) in [| struct ("Int!", "3"); struct ("String!", "\"ab\"") |] do
        for field in numbersFields do
            executeWithoutValidation
                $"query Numbers($items: %s{variableType}) {{ %s{field}(input: {{ items: $items }}) }}"
                $"""{{ "items": %s{value} }}"""
            |> ensureRejected (Argument "input") [ "items" ] "A variable '$items' is not a list"

        executeWithoutValidation $"query Numbers($row: %s{variableType}) {{ jagged(values: [[1], $row]) }}" $"""{{ "row": %s{value} }}"""
        |> ensureRejected (Argument "values") [ 1 ] "A variable '$row' is not a list"

[<Fact>]
let ``Variable of a scalar that is a collection must be rejected by a list`` () =
    // The values of the scalar enumerate numbers, but a variable is a list by its type, and its type is a scalar
    let series = """{ "items": [3, 1] }"""
    ensureDirect (execute "query Series($items: Series!) { series(values: $items) }" series)
    <| fun data errors ->
        empty errors
        Assert.Equal ("List`1: 3, 1", string data["series"])

    for field in numbersFields do
        executeWithoutValidation $"query Numbers($items: Series!) {{ %s{field}(input: {{ items: $items }}) }}" series
        |> ensureRejected (Argument "input") [ "items" ] "A variable '$items' is not a list"

    executeWithoutValidation "query Numbers($items: Series!) { jagged(values: [[1], $items]) }" series
    |> ensureRejected (Argument "values") [ 1 ] "A variable '$items' is not a list"

[<Fact>]
let ``Variable that is not declared must be rejected as a mandatory field of a literal input object`` () =
    // A variable that the request omits has no entry among the variables, as the one that is not declared has none, so only
    // validation can tell them apart, and it looks for the variables inside a literal as well
    for field in numbersFields do
        execute $"{{ %s{field}(input: {{ items: $items }}) }}" "{}"
        |> ensureUndeclaredVariable "items" "input" field

[<Fact>]
let ``Variable that is not declared must be rejected as an item of a literal list`` () =
    // A declared variable that the request omits is a missing item of a list of nullable items, and the one that is not declared is not
    execute "{ nullableNumbers(values: [1, $item]) }" "{}"
    |> ensureUndeclaredVariable "item" "values" "nullableNumbers"
    execute "{ numbers(values: [1, $item]) }" "{}"
    |> ensureUndeclaredVariable "item" "values" "numbers"
    execute "{ jagged(values: [[1], [$item]]) }" "{}"
    |> ensureUndeclaredVariable "item" "values" "jagged"

[<Fact>]
let ``Variable that is not declared must be rejected in a fragment that the operation spreads`` () =
    // The operation that spreads a fragment is the one that declares the variables of the fragment, whatever the request gives for them
    let query = "query Numbers { ...numbers } fragment numbers on Query { nullableNumbers(values: [1, $item]) }"
    execute query "{}"
    |> ensureUndeclaredVariable "item" "values" "nullableNumbers"
    execute query """{ "item": 2 }"""
    |> ensureUndeclaredVariable "item" "values" "nullableNumbers"
    // The same goes for a fragment that another fragment spreads, and for the fields of a literal input object
    execute
        "query Bounds { ...first } fragment first on Query { ...second } fragment second on Query { bounds(input: { low: 1, high: { value: $value } }) }"
        "{}"
    |> ensureUndeclaredVariable "value" "input" "bounds"

[<Fact>]
let ``Variable that is declared by the operation must be an item of a literal list in a fragment that it spreads`` () =
    let query = "query Numbers($item: Int) { ...numbers } fragment numbers on Query { nullableNumbers(values: [1, $item]) }"
    ensureDirect (execute query """{ "item": 2 }""")
    <| fun data errors ->
        empty errors
        Assert.EndsWith (": Some(1), Some(2)", string data["nullableNumbers"], StringComparison.Ordinal)

[<Fact>]
let ``Variable that is not declared must be rejected whatever the request gives for it`` () =
    // The request has a value for the name, but it is the value of a variable, and the operation declares none
    execute "{ nullableNumbers(values: [1, $item]) }" """{ "item": 2 }"""
    |> ensureUndeclaredVariable "item" "values" "nullableNumbers"
    execute "{ nullableNumbers(values: [1, $item]) }" """{ "item": null }"""
    |> ensureUndeclaredVariable "item" "values" "nullableNumbers"

[<Fact>]
let ``Variable that is not declared must be rejected in a field of an input object in a literal input object`` () =
    execute "{ bounds(input: { low: 1, high: { value: $value } }) }" "{}"
    |> ensureUndeclaredVariable "value" "input" "bounds"

[<Fact>]
let ``Only the variable that is not declared must be rejected among the variables of a literal list`` () =
    let query = "query Numbers($item: Int) { nullableNumbers(values: [$item, $other]) }"
    execute query "{}"
    |> ensureUndeclaredVariable "other" "values" "nullableNumbers"
    execute query """{ "item": 1, "other": 2 }"""
    |> ensureUndeclaredVariable "other" "values" "nullableNumbers"

[<Fact>]
let ``Null variable must be rejected as a mandatory field of a literal input object`` () =
    for variables in [| """{ "value": null }"""; "{}" |] do
        for field in numbersFields do
            executeWithoutValidation $"query Numbers($value: [Int!]) {{ %s{field}(input: {{ items: $value }}) }}" variables
            |> ensureRejected (Argument "input") [ "items" ] (nullFieldMessage "items" "[Int!]!")

        executeWithoutValidation "query Bounds($value: Int) { bounds(input: { low: $value, high: { value: 2 } }) }" variables
        |> ensureRejected (Argument "input") [ "low" ] (nullFieldMessage "low" "Int!")
        executeWithoutValidation "query Bounds($value: Int) { bounds(input: { low: 1, high: { value: $value } }) }" variables
        |> ensureRejected (Argument "input") [ "high"; "value" ] (nullFieldMessage "value" "Int!")
        executeWithoutValidation "query Bounds($value: Bound) { bounds(input: { low: 1, high: $value }) }" variables
        |> ensureRejected (Argument "input") [ "high" ] (nullFieldMessage "high" "Bound!")

[<Fact>]
let ``Null variable must be rejected as a mandatory item of a literal list`` () =
    for variables in [| """{ "item": null }"""; "{}" |] do
        executeWithoutValidation "query Numbers($item: Int) { numbers(values: [1, $item]) }" variables
        |> ensureRejected (Argument "values") [ 1 ] (nullItemMessage "Int!")

        executeWithoutValidation "query Numbers($item: [Int!]) { jagged(values: [[1], $item]) }" variables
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
    executeWithoutValidation "query Numbers($row: [Int]!) { jagged(values: [[1], $row]) }" """{ "row": [3, 2, null] }"""
    |> ensureRejected (Argument "values") [ 1; 2 ] (nullItemMessage "Int!")

    executeWithoutValidation "query Numbers($row: [String!]!) { jagged(values: [[1], $row]) }" """{ "row": ["a"] }"""
    |> ensureRejected (Argument "values") [ 1; 0 ] otherItemMessage
