// The MIT License (MIT)
// Copyright (mand) 2016 Bazinga Technologies Inc

module FSharp.Data.GraphQL.Tests.InputComplexTests

open Xunit
open System
open System.Collections.Immutable
open System.Text.Json
open System.Text.Json.Serialization

#nowarn "25"

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Ast
open FSharp.Data.GraphQL.Types
open FSharp.Data.GraphQL.Parser
open FSharp.Data.GraphQL.Execution
open FSharp.Data.GraphQL.Shared
open ErrorHelpers

let TestComplexScalar =
    Define.Scalar (
        name = "ComplexScalar",
        coerceInput =
            (fun i ->
                let value =
                    match i with
                    | InputParameterValue.Variable optArr -> optArr.GetString ()
                    | InputParameterValue.InlineConstant (StringValue s) -> s

                if value = "SerializedValue" then Ok "DeserializedValue"
                else Error { new IGQLError with member _.Message = "" }),
        coerceOutput =
            (fun value ->
                if value = upcast "DeserializedValue" then Some "SerializedValue"
                else None)
    )

type TestInput =
    { Mand : string
      Opt : string option
      GLCode : string option // for case-insensitive name match test
      optSeq : string option seq option
      voptSeq : string option seq voption // string voption seq voption is too hard to implement
      optArr : string option array option
      voptArr : string option array voption } // string voption array voption is too hard to implement

let InputArrayOf (innerDef : #InputDef<'Val>) : InputDef<'Val array> = ListOf (innerDef :> InputDef<'Val>)

let TestInputObject =
    Define.InputObject<TestInput> (
        name = "TestInputObject",
        fields =
            [ Define.Input ("mand", StringType)
              Define.Input ("opt", Nullable StringType)
              Define.Input ("glCode", Nullable TestComplexScalar)
              Define.Input ("optSeq", Nullable (ListOf (Nullable StringType)))
              Define.Input ("voptSeq", Nullable (ListOf (Nullable StringType)))
              Define.Input ("optArr", Nullable (InputArrayOf (Nullable StringType)))
              Define.Input ("voptArr", Nullable (InputArrayOf (Nullable StringType))) ]
    )

let TestType =
    Define.Object<unit> (
        name = "TestType",
        fields = [ Define.Field ("fieldWithObjectInput", StringType, "", [ Define.Input ("input", Nullable TestInputObject) ], stringifyInput) ]
    )

let schema = Schema (TestType)

[<Fact>]
let ``Execute handles objects and nullability using inline structs with complex input`` () =
    let ast =
        parse """{ fieldWithObjectInput(input: {mand: "baz", opt: "foo", optSeq: ["bar"], optArr: ["baf"]}) }"""
    let result = sync <| Executor(schema).AsyncExecute (ast, getMockInputContext)

    let expected =
        NameValueLookup.ofList
            [ "fieldWithObjectInput",
              upcast """{"mand":"baz","opt":"foo","glCode":null,"optSeq":["bar"],"voptSeq":null,"optArr":["baf"],"voptArr":null}""" ]

    ensureDirect result <| fun data errors ->
        empty errors
        data |> equals (upcast expected)

// See https://spec.graphql.org/October2021/#sec-List
[<Fact>]
let ``Execute handles objects and nullability using inline structs and properly parses single value to list`` () =
    let ast = parse """{ fieldWithObjectInput(input: {mand:"baz", opt: "foo", optSeq: "bar"}) }"""
    let result = sync <| Executor(schema).AsyncExecute (ast, getMockInputContext)
    let expected =
        NameValueLookup.ofList
            [ "fieldWithObjectInput",
              upcast """{"mand":"baz","opt":"foo","glCode":null,"optSeq":["bar"],"voptSeq":null,"optArr":null,"voptArr":null}""" ]
    ensureDirect result <| fun data errors ->
        empty errors
        data |> equals (upcast expected)

[<Fact>]
let ``Execute handles objects and nullability using inline structs and properly coerces complex scalar types`` () =
    let ast = parse """{ fieldWithObjectInput(input: {mand: "foo", glCode: "SerializedValue"}) }"""
    let result = sync <| Executor(schema).AsyncExecute (ast, getMockInputContext)
    let expected =
        NameValueLookup.ofList
            [ "fieldWithObjectInput",
              upcast """{"mand":"foo","opt":null,"glCode":"DeserializedValue","optSeq":null,"voptSeq":null,"optArr":null,"voptArr":null}""" ]

    ensureDirect result <| fun data errors ->
        empty errors
        data |> equals (upcast expected)

let variablesWithInput inputName input = $"""{{"%s{inputName}":%s{input}}}"""

let paramsWithValueInput input =
    JsonDocument
        .Parse(variablesWithInput "input" input)
        .RootElement.Deserialize<ImmutableDictionary<string, JsonElement>> (serializerOptions)

let testInputObject =
    """{"mand":"baz","opt":"foo","glCode":null,"optSeq":["bar"],"voptSeq":["bar"],"optArr":null,"voptArr":null}"""

[<Fact>]
let ``Execute handles variables with complex inputs`` () =
    let ast =
        parse
            """query q($input: TestInputObject) {
          fieldWithObjectInput(input: $input)
        }"""

    let params' = paramsWithValueInput testInputObject
    let result = sync <| Executor(schema).AsyncExecute (ast, getMockInputContext, variables = params')
    let expected = NameValueLookup.ofList [ "fieldWithObjectInput", upcast testInputObject ]
    ensureDirect result <| fun data errors ->
        empty errors
        data |> equals (upcast expected)

[<Fact>]
let ``Execute handles variables with default value when no value was provided`` () =
    let ast =
        parse
            """query q($input: TestInputObject = {mand:"baz", opt: "foo", optSeq: ["bar"], voptSeq:["bar"]}) {
            fieldWithObjectInput(input: $input)
          }"""

    let result = sync <| Executor(schema).AsyncExecute (ast, getMockInputContext)
    let expected = NameValueLookup.ofList [ "fieldWithObjectInput", upcast testInputObject ]
    ensureDirect result <| fun data errors ->
        empty errors
        data |> equals (upcast expected)

[<Fact>]
let ``Execute handles variables and errors on null for nested non-nulls`` () =
    let ast =
        parse
            """query q($input: TestInputObject) {
          fieldWithObjectInput(input: $input)
        }"""

    let testInputObject = """{"mand":null, "opt":"foo", "optSeq":["bar"], "voptSeq":["bar"]}"""
    let params' = paramsWithValueInput testInputObject
    let result = sync <| Executor(schema).AsyncExecute (ast, getMockInputContext, variables = params')
    ensureRequestError result <| fun [ error ] ->
        let message = "Non-nullable field 'mand' expected value of type 'String!', but got 'null'."
        // The variable has an object, and it is the field "mand" of that object that must not be null, so the path has the field
        error |> ensureInputObjectFieldCoercionError (Variable "input") message [ box "mand" ] "TestInputObject" "String!"

[<Fact>]
let ``Execute handles variables and errors on incorrect type`` () =
    let ast =
        parse
            """query q($input: TestInputObject) {
          fieldWithObjectInput(input: $input)
        }"""

    let testInputObject = "\"foo bar\""
    let params' = paramsWithValueInput testInputObject
    let result = sync <| Executor(schema).AsyncExecute (ast, getMockInputContext, variables = params')
    ensureRequestError result <| fun [ error ] ->
        let message = $"A variable '$input' expected to be '%O{JsonValueKind.Object}' but got '%O{JsonValueKind.String}'."
        error |> ensureInputCoercionError (Variable "input") message "TestInputObject"

let private ensureTextError (expectedType : string) (expectedPath : string) (errors : GQLProblemDetails list) =
    let error = Assert.Single errors
    error |> ensureInputCoercionError (Variable "input") "A variable '$input' contains text that is not valid Unicode." expectedType
    Assert.Equal (ValueNone, error.Exception)
    let path =
        match error.Extensions with
        | Include extensions when extensions.ContainsKey CustomErrorFields.Path -> unbox<FieldPath> extensions[CustomErrorFields.Path]
        | _ -> []
    Assert.Equal (expectedPath, String.Join ("/", path))

let private ensureTextCoercionError (expectedPath : string) (variables : ImmutableDictionary<string, JsonElement>) =
    let ast =
        parse
            """query q($input: TestInputObject) {
          fieldWithObjectInput(input: $input)
        }"""

    let result = sync <| Executor(schema).AsyncExecute (ast, getMockInputContext, variables = variables)
    ensureRequestError result <| ensureTextError "TestInputObject" expectedPath

// JSON allows the escape of a lone surrogate, but no string can be read from it
[<Theory>]
[<InlineData("a scalar", "{\"mand\":\"\\uD800\"}", "mand")>]
[<InlineData("a custom scalar", "{\"mand\":\"baz\",\"glCode\":\"\\uD800\"}", "glCode")>]
[<InlineData("an item of a list", "{\"mand\":\"baz\",\"optSeq\":[\"bar\",\"\\uD800\"]}", "optSeq/1")>]
[<InlineData("the name of a property", "{\"\\uD800 is no field\":1,\"mand\":\"baz\"}", "")>]
[<InlineData("several texts, only the first is reported", "{\"mand\":\"baz\",\"optSeq\":[\"\\uD800\",\"\\uD800\"]}", "optSeq/0")>]
[<InlineData("a high and a low surrogate, in the order of the fields", "{\"mand\":\"\\uD800\",\"opt\":\"\\uDC00\"}", "mand")>]
[<InlineData("a low and a high surrogate, in another order than the fields", "{\"opt\":\"\\uDC00\",\"mand\":\"\\uD800\"}", "mand")>]
[<InlineData("a value and the name of a property after it", "{\"mand\":\"\\uDC00\",\"\\uD800 is no field\":1}", "")>]
let ``Execute handles variables and errors on text that is not valid Unicode`` (_ : string, testInputObject : string, expectedPath : string) =
    paramsWithValueInput testInputObject |> ensureTextCoercionError expectedPath

[<Fact>]
let ``Execute handles variables and errors on text that is not valid UTF-8`` () =
    // The byte 0xFF never occurs in UTF-8, but JSON is parsed without checking the text
    let testInputObject = "{\"mand\":\"?\"}"B |> Array.map (function '?'B -> 0xFFuy | character -> character)
    ImmutableDictionary.Empty.Add ("input", JsonDocument.Parse(ReadOnlyMemory testInputObject).RootElement)
    |> ensureTextCoercionError "mand"

/// The exceptions that a scalar throws for values that are fine, as the failures of a backend that the scalar relies on would be.
/// One of them is the exception that reading the text "\uD800" of a variable throws too, but here the backend has read that text
let private unrelatedFailures =
    let readFailure =
        Assert.Throws<InvalidOperationException> (fun () -> JsonDocument.Parse("\"\\uD800\"").RootElement.GetString () |> ignore)
    readOnlyDict [ "boom", InvalidOperationException "The backend of the scalar has failed"; "backend JSON", readFailure ]

/// A scalar that throws an exception for some texts, whatever the rest of the variable is. It takes a text or an object, of which it
/// reads the field "lookup" only
let private ThrowingScalar =
    Define.Scalar<string> (
        name = "Throwing",
        coerceInput =
            (fun input ->
                let value =
                    match input with
                    | InputParameterValue.Variable element when element.ValueKind = JsonValueKind.Object -> element.GetProperty("lookup").GetString ()
                    | InputParameterValue.Variable element -> element.GetString ()
                    | InputParameterValue.InlineConstant (StringValue value) -> value

                match unrelatedFailures.TryGetValue value with
                | true, failure -> raise failure
                | false, _ -> (Ok value : Result<string, string>)),
        coerceOutput = (fun _ -> None)
    )

/// A scalar with texts inside of its value, as a scalar for any JSON would have them
let private TagsScalar =
    Define.Scalar<string> (
        name = "Tags",
        coerceInput =
            (fun input ->
                match input with
                | InputParameterValue.Variable element ->
                    element.EnumerateObject ()
                    |> Seq.collect (fun tag -> tag.Value.EnumerateArray () |> Seq.map (fun value -> $"%s{tag.Name}=%s{value.GetString ()}"))
                    |> String.concat ";"
                    |> Ok
                | InputParameterValue.InlineConstant _ -> (Error "Only a variable is supported" : Result<string, string>)),
        coerceOutput = (fun _ -> None)
    )

let private throwingExecutor =
    lazy
        Executor (
            Schema<unit> (
                query =
                    Define.Object (
                        "Query",
                        [ Define.Field ("echo", StringType, [ Define.Input ("values", ListOf ThrowingScalar) ], stringifyArg "values")
                          Define.Field ("tags", StringType, [ Define.Input ("value", TagsScalar) ], stringifyArg "value") ]
                    )
            )
        )

// A text that is not valid Unicode explains only the failure of reading it, so the exception that a scalar throws for another value
// stays the error of that exception, as masking and logging need it
[<Theory>]
[<InlineData("boom", "[\"boom\",\"\\uD800\"]")>]
[<InlineData("boom", "[\"boom\",\"\\uD800\",\"\\uDC00\"]")>]
[<InlineData("backend JSON", "[\"backend JSON\",\"\\uD800\"]")>]
[<InlineData("boom", "[{\"lookup\":\"boom\",\"unused\":\"\\uD800\"}]")>]
[<InlineData("boom", "[{\"\\uD800\":1,\"unused\":[\"\\uDC00\"],\"lookup\":\"boom\"}]")>]
let ``Execute handles variables and does not blame an exception of a scalar on text that is not valid Unicode in another place``
    (failingValue : string, values : string)
    =
    let ast = parse """query q($input: [Throwing!]!) { echo(values: $input) }"""
    let result = sync <| throwingExecutor.Value.AsyncExecute (ast, getMockInputContext, variables = paramsWithValueInput values)
    ensureRequestError result <| fun errors ->
        let error = Assert.Single errors
        let failure = unrelatedFailures[failingValue]
        Assert.Equal (failure.Message, error.Message)
        Assert.Equal<exn voption> (ValueSome (failure :> exn), error.Exception)

[<Theory>]
[<InlineData("{\"fine\":[\"a\"],\"broken\":[\"b\",\"\\uD800\"]}", "broken/1")>]
[<InlineData("{\"fine\":[\"a\"],\"\\uD800\":[\"b\"]}", "")>]
let ``Execute handles variables and errors on text that is not valid Unicode inside the value of a scalar`` (tags : string, expectedPath : string) =
    let ast = parse """query q($input: Tags!) { tags(value: $input) }"""
    let result = sync <| throwingExecutor.Value.AsyncExecute (ast, getMockInputContext, variables = paramsWithValueInput tags)
    ensureRequestError result <| ensureTextError "Tags!" expectedPath

let private echoLookup (unused : string) =
    let ast = parse """query q($input: [Throwing!]!) { echo(values: $input) }"""
    let variables = paramsWithValueInput $"[{{\"unused\":%s{unused},\"lookup\":\"\\uD800\"}}]"
    sync <| throwingExecutor.Value.AsyncExecute (ast, getMockInputContext, variables = variables)

[<Fact>]
let ``Execute handles variables and errors on the text that a scalar has read, not on another one before it`` () =
    let result = echoLookup "\"\\uDC00\""
    ensureRequestError result <| ensureTextError "[Throwing!]!" "0/lookup"

/// Looking at every such text costs an exception, so a client could keep the server busy with a long list of them
[<Fact>]
let ``Execute handles variables and looks for the text that a scalar has read among a limited number of texts`` () =
    let unused = Seq.replicate 100 "\"\\uDC00\"" |> String.concat ","
    let result = echoLookup $"[%s{unused}]"
    ensureRequestError result <| fun errors ->
        let error = Assert.Single errors
        Assert.IsType<InvalidOperationException> (wantValueSome error.Exception) |> ignore

[<Fact>]
let ``Execute handles variables and errors on omission of nested non-nulls`` () =
    let ast =
        parse
            """query q($input: TestInputObject) {
          fieldWithObjectInput(input: $input)
        }"""

    let testInputObject = """{"opt":"foo","optSeq":["bar"]}"""
    let params' = paramsWithValueInput testInputObject
    let result = sync <| Executor(schema).AsyncExecute (ast, getMockInputContext, variables = params')
    ensureRequestError result <| fun [ error ] ->
        let message = "Non-nullable field 'mand' expected value of type 'String!', but got 'null'."
        error |> ensureInputObjectFieldCoercionError (Variable "input") message [ box "mand" ] "TestInputObject" "String!"

[<Fact>]
let ``Execute handles list inputs and nullability and does not allow invalid types to be used as values`` () =
    let ast =
        parse
            """query q($input: TestInputObject!) {
          fieldWithObjectInput(input: $input)
        }"""
    // as that kind of an error inside of opt query is guaranteed to fail in every call, we're gonna to fail noisy here
    let testInputList = "[\"A\",\"B\"]"
    let params' = paramsWithValueInput testInputList
    let result = sync <| Executor(schema).AsyncExecute (ast, getMockInputContext, variables = params')
    ensureRequestError result <| fun [ error ] ->
        let message = $"A variable '$input' expected to be '%O{JsonValueKind.Object}' but got '%O{JsonValueKind.Array}'."
        error |> ensureInputCoercionError (Variable "input") message "TestInputObject!"
        match error.Extensions with
        | Include extensions -> equals (box "TestInputObject!") extensions[CustomErrorFields.ObjectType]
        | Skip -> fail $"extensions.{CustomErrorFields.ObjectType} is abset"

[<Fact>]
let ``Execute handles list inputs and nullability and does not allow unknown types to be used as values`` () =
    let ast =
        parse
            """query q($input: UnknownType!) {
          fieldWithObjectInput(input: $input)
        }"""
    // as that kind of an error inside of opt query is guaranteed to fail in every call, we're gonna to fail noisy here
    let testInputValue = "\"whoknows\""
    let params' = paramsWithValueInput testInputValue
    let result = sync <| Executor(schema).AsyncExecute (ast, getMockInputContext, variables = params')
    let expectedError =
        let message = "A variable '$input' in operation 'q' has a type that is not an input type defined by the schema (UnknownType!)."
        GQLProblemDetails.CreateWithKind (message, Validation)
    ensureRequestError result <| fun [ error ] -> error |> equals expectedError
