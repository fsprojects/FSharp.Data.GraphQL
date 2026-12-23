// The MIT License (MIT)
// Copyright (c) 2016 Bazinga Technologies Inc

module FSharp.Data.GraphQL.Tests.InputListTests

open Xunit
open System
open System.Collections.Immutable
open System.Text.Json

#nowarn "25"

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Types
open FSharp.Data.GraphQL.Parser
open FSharp.Data.GraphQL.Shared
open ErrorHelpers

let TestType =
    Define.Object<unit> (
        name = "TestType",
        fields =
            [ Define.Field ("list", StringType, "", [ Define.Input ("input", Nullable (ListOf (Nullable StringType))) ], stringifyInput)
              Define.Field ("nnList", StringType, "", [ Define.Input ("input", ListOf (Nullable StringType)) ], stringifyInput)
              Define.Field ("listNN", StringType, "", [ Define.Input ("input", Nullable (ListOf StringType)) ], stringifyInput)
              Define.Field ("nnListNN", StringType, "", [ Define.Input ("input", ListOf StringType) ], stringifyInput)
              Define.Field ("listOfLists", StringType, "", [ Define.Input ("input", Nullable (ListOf (Nullable (ListOf (Nullable StringType))))) ], stringifyInput) ]
    )

let schema = Schema (TestType)


let variablesWithInput inputName input = $"""{{"%s{inputName}":%s{input}}}"""

let paramsWithValueInput input =
    JsonDocument
        .Parse(variablesWithInput "input" input)
        .RootElement.Deserialize<ImmutableDictionary<string, JsonElement>> (serializerOptions)

// See https://spec.graphql.org/September2025/#sec-List.Input-Coercion
[<Theory>]
[<InlineData ("list", "\"A\"", "[\"A\"]")>]
[<InlineData ("nnList", "\"A\"", "[\"A\"]")>]
[<InlineData ("listNN", "\"A\"", "[\"A\"]")>]
[<InlineData ("nnListNN", "\"A\"", "[\"A\"]")>]
[<InlineData ("list", "null", "null")>]
[<InlineData ("listOfLists", "\"A\"", "[[\"A\"]]")>]
[<InlineData ("listOfLists", "[\"A\", null, \"B\"]", "[[\"A\"],null,[\"B\"]]")>]
let ``Execute handles a single value in place of a list as a list of one item`` (field : string, input : string, expected : string) =
    let query = $"{{ %s{field}(input: %s{input}) }}"
    let result = sync <| Executor(schema).AsyncExecute (query, getMockInputContext)
    ensureDirect result <| fun data errors ->
        empty errors
        data |> equals (upcast NameValueLookup.ofList [ field, upcast expected ])

[<Theory>]
[<InlineData "\"\"">]
[<InlineData "[\"\"]">]
let ``Execute keeps the only item of a list when its type coerces the value to null`` (input : string) =
    let blankAsNullType =
        Define.Scalar<string> (
            name = "BlankAsNull",
            coerceInput = (fun _ -> Ok Unchecked.defaultof<string> : Result<string, string>),
            coerceOutput = (string >> Some)
        )
    let queryType =
        Define.Object<unit> (
            name = "Query",
            fields = [ Define.Field ("list", StringType, "", [ Define.Input ("input", Nullable (ListOf (Nullable blankAsNullType))) ], stringifyInput) ]
        )
    let result =
        sync
        <| Executor(Schema queryType).AsyncExecute ($"{{ list(input: %s{input}) }}", getMockInputContext)
    ensureDirect result <| fun data errors ->
        empty errors
        data |> equals (upcast NameValueLookup.ofList [ "list", upcast "[null]" ])

[<Fact>]
let ``Execute handles list inputs and nullability and allows lists to be null`` () =
    let ast =
        parse
            """query q($input: [String]) {
          list(input: $input)
        }"""

    let testInputValue = "null"
    let params' = paramsWithValueInput testInputValue
    let result = sync <| Executor(schema).AsyncExecute (ast, getMockInputContext, variables = params')
    let expected = NameValueLookup.ofList [ "list", upcast testInputValue ]
    ensureDirect result <| fun data errors ->
        empty errors
        data |> equals (upcast expected)

[<Fact>]
let ``Execute handles list inputs and nullability and allows lists to contain values`` () =
    let ast =
        parse
            """query q($input: [String]) {
          list(input: $input)
        }"""

    let testInputList = "[\"A\"]"
    let params' = paramsWithValueInput testInputList
    let result = sync <| Executor(schema).AsyncExecute (ast, getMockInputContext, variables = params')
    let expected = NameValueLookup.ofList [ "list", upcast testInputList ]
    ensureDirect result <| fun data errors ->
        empty errors
        data |> equals (upcast expected)

[<Fact>]
let ``Execute handles list inputs and nullability and allows lists to contain null`` () =
    let ast =
        parse
            """query q($input: [String]) {
          list(input: $input)
        }"""

    let testInputList = "[\"A\",null,\"B\"]"
    let params' = paramsWithValueInput testInputList
    let result = sync <| Executor(schema).AsyncExecute (ast, getMockInputContext, variables = params')
    let expected = NameValueLookup.ofList [ "list", upcast testInputList ]
    ensureDirect result <| fun data errors ->
        empty errors
        data |> equals (upcast expected)

[<Fact>]
let ``Execute handles list inputs and nullability and does not allow non-null lists to be null`` () =
    let ast =
        parse
            """query q($input: [String]!) {
          nnList(input: $input)
        }"""

    let testInputList = "null"
    let params' = paramsWithValueInput testInputList
    let result = sync <| Executor(schema).AsyncExecute (ast, getMockInputContext, variables = params')
    ensureRequestError result <| fun [ error ] ->
        let message = "Non-nullable variable '$input' expected value of type '[String]!', but got 'null'."
        error |> ensureInputCoercionError (Variable "input") message "[String]!"

[<Fact>]
let ``Execute handles list inputs and nullability and allows non-null lists to contain values`` () =
    let ast =
        parse
            """query q($input: [String]!) {
          nnList(input: $input)
        }"""

    let testInputList = "[\"A\"]"
    let params' = paramsWithValueInput testInputList
    let result = sync <| Executor(schema).AsyncExecute (ast, getMockInputContext, variables = params')
    let expected = NameValueLookup.ofList [ "nnList", upcast testInputList ]
    ensureDirect result <| fun data errors ->
        empty errors
        data |> equals (upcast expected)

[<Fact>]
let ``Execute handles list inputs and nullability and allows non-null lists to contain null`` () =
    let ast =
        parse
            """query q($input: [String]!) {
          nnList(input: $input)
        }"""

    let testInputList = "[\"A\",null,\"B\"]"
    let params' = paramsWithValueInput testInputList
    let result = sync <| Executor(schema).AsyncExecute (ast, getMockInputContext, variables = params')
    let expected = NameValueLookup.ofList [ "nnList", upcast testInputList ]
    ensureDirect result <| fun data errors ->
        empty errors
        data |> equals (upcast expected)

[<Fact>]
let ``Execute handles list inputs and nullability and allows lists of non-nulls to be null`` () =
    let ast =
        parse
            """query q($input: [String!]) {
          listNN(input: $input)
        }"""

    let testInputList = "null"
    let params' = paramsWithValueInput testInputList
    let result = sync <| Executor(schema).AsyncExecute (ast, getMockInputContext, variables = params')
    let expected = NameValueLookup.ofList [ "listNN", upcast testInputList ]
    ensureDirect result <| fun data errors ->
        empty errors
        data |> equals (upcast expected)

[<Fact>]
let ``Execute handles list inputs and nullability and allows lists of non-nulls to contain values`` () =
    let ast =
        parse
            """query q($input: [String!]) {
          listNN(input: $input)
        }"""

    let testInputList = "[\"A\"]"
    let params' = paramsWithValueInput testInputList
    let result = sync <| Executor(schema).AsyncExecute (ast, getMockInputContext, variables = params')
    let expected = NameValueLookup.ofList [ "listNN", upcast testInputList ]
    ensureDirect result <| fun data errors ->
        empty errors
        data |> equals (upcast expected)

[<Fact>]
let ``Execute handles list inputs and nullability and does not allow lists of non-nulls to contain null`` () =
    let ast =
        parse
            """query q($input: [String!]) {
          listNN(input: $input)
        }"""

    let testInputList = "[\"A\",null,\"B\"]"
    let params' = paramsWithValueInput testInputList
    let result = sync <| Executor(schema).AsyncExecute (ast, getMockInputContext, variables = params')
    ensureRequestError result <| fun [ error ] ->
        let message = "Non-nullable variable '$input' expected value of type '[String!]', but got 'null'."
        error |> ensureInputCoercionError (Variable "input") message "[String!]"

[<Fact>]
let ``Execute handles list inputs and nullability and does not allow non-null lists of non-nulls to be null`` () =
    let ast =
        parse
            """query q($input: [String!]!) {
          nnListNN(input: $input)
        }"""

    let testInputList = "null"
    let params' = paramsWithValueInput testInputList
    let result = sync <| Executor(schema).AsyncExecute (ast, getMockInputContext, variables = params')
    ensureRequestError result <| fun [ error ] ->
        let message = "Non-nullable variable '$input' expected value of type '[String!]!', but got 'null'."
        error |> ensureInputCoercionError (Variable "input") message "[String!]!"

[<Fact>]
let ``Execute handles list inputs and nullability and does not allow non-null lists of non-nulls to contain values`` () =
    let ast =
        parse
            """query q($input: [String!]!) {
          nnListNN(input: $input)
        }"""

    let testInputList = "[\"A\"]"
    let params' = paramsWithValueInput testInputList
    let result = sync <| Executor(schema).AsyncExecute (ast, getMockInputContext, variables = params')
    let expected = NameValueLookup.ofList [ "nnListNN", upcast testInputList ]
    ensureDirect result <| fun data errors ->
        empty errors
        data |> equals (upcast expected)

[<Fact>]
let ``Execute handles list inputs and nullability and does not allow non-null lists of non-nulls to contain null`` () =
    let ast =
        parse
            """query q($input: [String!]!) {
          nnListNN(input: $input)
        }"""

    let testInputList = "[\"A\",null,\"B\"]"
    let params' = paramsWithValueInput testInputList
    let result = sync <| Executor(schema).AsyncExecute (ast, getMockInputContext, variables = params')
    ensureRequestError result <| fun [ error ] ->
        let message = "Non-nullable variable '$input' expected value of type '[String!]!', but got 'null'."
        error |> ensureInputCoercionError (Variable "input") message "[String!]!"
