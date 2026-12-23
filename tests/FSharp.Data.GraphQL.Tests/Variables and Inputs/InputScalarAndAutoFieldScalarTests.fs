// The MIT License (MIT)

module FSharp.Data.GraphQL.Tests.InputScalarAndAutoFieldScalarTests

#nowarn "25"

open Xunit
open System
open System.Collections.Immutable
open System.Text.Json
open System.Text.Json.Serialization

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Types
open FSharp.Data.GraphQL.Parser
open FSharp.Data.GraphQL.Shared
open ErrorHelpers

type InputRecord = InputRecordTests.InputRecord

// Nullable cannot be set into non nullable
let ``InputRecord Nullable to Non-nullable Type`` =
    Define.InputObject<InputRecord> (
        "InputRecordNullableToNonNullable",
        [ Define.Input ("a", StringType)
          Define.Input ("b", Nullable StringType)
          Define.Input ("c", Nullable StringType) ]
    )

type InputRecordOptional = InputRecordTests.InputRecordOptional

let ``InputRecord Non-nullable to Nullable Type`` =
    Define.InputObject<InputRecordOptional> (
        "InputRecordNonNullableToNullable",
        [ Define.Input ("a", StringType); Define.Input ("b", StringType); Define.Input ("c", StringType) ]
    )

let ``Record Non-nullable to Nullable Type`` =
    Define.Object<InputRecord> (
        "RecordNonNullableToNullable",
        [ Define.AutoField ("a", StringType)
          Define.AutoField ("b", Nullable StringType)
          Define.AutoField ("c", Nullable StringType) ]
    )

let ``Record Nullable to Nullable Type`` =
    Define.Object<InputRecordOptional> (
        "RecordOptionalNullableToNullable",
        [ Define.AutoField ("a", StringType)
          Define.AutoField ("b", Nullable StringType)
          Define.AutoField ("c", Nullable StringType) ]
    )

type InputObject = InputRecordTests.InputObject

let ``InputObject Nullable to Non-nullable Type`` =
    Define.InputObject<InputObject> (
        "InputObjectNullableToNonNullable",
        [ Define.Input ("a", StringType)
          Define.Input ("b", Nullable StringType)
          Define.Input ("c", Nullable StringType) ]
    )

type InputObjectOptional = InputRecordTests.InputObjectOptional

let ``InputObject Non-nullable to Nullable Type`` =
    Define.InputObject<InputObjectOptional> (
        "InputObjectNonNullableToNullable",
        [ Define.Input ("a", StringType); Define.Input ("b", StringType); Define.Input ("c", StringType) ]
    )

let ``Object Non-nullable to Nullable Type`` =
    Define.Object<InputObject> (
        "ObjectNonNullableToNullable",
        [ Define.Field ("a", StringType)
          Define.Field ("b", Nullable StringType)
          Define.Field ("c", Nullable StringType) ]
    )

let ``Object Nullable to Nullable Type`` =
    Define.Object<InputObjectOptional> (
        "ObjectNullableToNullable",
        [ Define.Field ("a", StringType)
          Define.Field ("b", Nullable StringType)
          Define.Field ("c", Nullable StringType) ]
    )

[<Fact>]
let ``Schema can be created for unmatched input nullable fields on record`` () =
    Schema (
        query =
            DefineRec.Object (
                "Query",
                fun () ->
                    [ Define.Field (
                            "rightRecord",
                            ``Record Nullable to Nullable Type``,
                            [ Define.Input ("record", ``InputRecord Non-nullable to Nullable Type``) ],
                            (fun ctx _ -> ctx.Arg<InputRecordOptional> ("record"))
                        ) ]
            )
    ) |> Executor :> obj

[<Fact>]
let ``Schema cannot be created for unmatched input nullable fields on record`` () =
    Assert.Throws<InvalidInputTypeException> (fun () ->
        Schema (
            query =
                Define.Object (
                    "Query",
                        [ Define.Field (
                                "wrongRecord",
                                StringType,
                                [ Define.Input ("record", ``InputRecord Nullable to Non-nullable Type``) ],
                                stringifyInput
                            ) ]
                )
        ) |> Executor :> obj
    )

[<Fact>]
let ``Schema can be created for matched input nullable fields on class`` () =
    Schema (
        query =
            Define.Object (
                "Query",
                    [ Define.Field (
                            "rightObject",
                            ``Object Nullable to Nullable Type``,
                            [ Define.Input ("object", ``InputObject Non-nullable to Nullable Type``) ],
                            (fun ctx _ -> ctx.Arg<InputObjectOptional> ("object"))
                        ) ]
            )
    ) |> Executor :> obj

[<Fact>]
let ``Schema cannot be created for unmatched input nullable fields on class`` () =
    Assert.Throws<InvalidInputTypeException> (fun () ->
        Schema (
            query =
                Define.Object (
                    "Query",
                        [ Define.Field (
                                "wrongObject",
                                StringType,
                                [ Define.Input ("object", ``InputObject Nullable to Non-nullable Type``) ],
                                stringifyInput
                            ) ]
                )
        ) |> Executor :> obj
    )


let schema =
    lazy
        let schema =
            Schema<unit> (
                query =
                    Define.Object (
                        "Query",
                            [
                              Define.Field (
                                  "record",
                                  ``Record Nullable to Nullable Type``,
                                  [ Define.Input ("record", ``InputRecord Non-nullable to Nullable Type``) ],
                                  (fun ctx _ -> ctx.Arg<InputRecordOptional> ("record"))
                              )
                              Define.Field (
                                  "object",
                                  ``Object Nullable to Nullable Type``,
                                  [ Define.Input ("object", ``InputObject Non-nullable to Nullable Type``) ],
                                  (fun ctx _ -> ctx.Arg<InputObjectOptional> ("object"))
                              ) ]
                    )
            )

        Executor schema

[<Fact>]
let ``Execute handles nullable auto-fields in input and output record fields coercion`` () =
    let query =
        """{
      record(record: { a: "a", b: "b", c: "c" }) {
        a
        b
        c
      }
    }"""

    let result = sync <| schema.Value.AsyncExecute (parse query, getMockInputContext)
    let expected =
        NameValueLookup.ofList [ "record", upcast NameValueLookup.ofList [ "a", "a" :> obj; "b", "b"; "c", "c"] ]

    ensureDirect result <| fun data errors ->
        empty errors
        data |> equals (upcast expected)

[<Fact>]
let ``Execute handles nullable auto-fields in input and output object fields coercion`` () =
    let query =
        """{
      record(record: { a: "a", b: "b", c: "c" }) {
        a
        b
        c
      }
    }"""

    let result = sync <| schema.Value.AsyncExecute (parse query, getMockInputContext)
    let expected =
        NameValueLookup.ofList [ "record", upcast NameValueLookup.ofList [ "a", "a" :> obj; "b", "b"; "c", "c" ] ]

    ensureDirect result <| fun data errors ->
        empty errors
        data |> equals (upcast expected)


open FSharp.Data.GraphQL.Tests.OptionalsNormalizationTests

[<RequireQualifiedAccess>]
module ConsoleLoginProviders =

    let [<Literal>] Microsoft365 = "microsoft365"
    let [<Literal>] GoogleWorkspace = "google_workspace"

type ConsoleLoginProvider =
    | [<JsonName(ConsoleLoginProviders.Microsoft365)>] Microsoft365
    | [<JsonName(ConsoleLoginProviders.GoogleWorkspace)>] GoogleWorkspace
and ApplicationTenantId = ValidString<InputRecord>
and WrongInput = {
    Id : ApplicationTenantId
    /// Legal entity name
    Name : string
    LoginProvider : ConsoleLoginProvider
    AllowedDomains : string list
    /// Tenants visible to a management company
    AuthorizedTenants : ApplicationTenantId list
}

// Checks that IndexOutOfRangeException no longer happens in normalizeOptional
[<Fact>]
let ``Schema cannot be created for unmatched input field types on record`` () =

    let ``InputRecord without proper scalars Type`` =
        Define.InputObject<WrongInput> (
            "InputRecordWithoutProperScalars",
            [ Define.Input ("id", StringType)
              Define.Input ("name", StringType)
              Define.Input ("loginProvider", StringType)
              Define.Input ("allowedDomains", ListOf StringType)
              Define.Input ("authorizedTenants", ListOf GuidType) ]
        )

    Assert.Throws<InvalidInputTypeException> (fun () ->
        Schema (
            query =
                Define.Object (
                    "Query",
                    [ Define.Field (
                            "wrongRecord",
                            StringType,
                            [ Define.Input ("record", ``InputRecord without proper scalars Type``) ],
                            stringifyInput
                        ) ]
                )
        ) |> Executor :> obj
    )

/// The exception that a failing scalar reports, as the failure of the parser of a backend would be
let private scalarFailure = InvalidOperationException "The parser of the backend has failed"

/// A scalar that reports an error that an exception caused, for every value that is given to it
let private FailingScalar =
    Define.Scalar<string> (
        name = "Failing",
        coerceInput =
            (fun _ ->
                Error [
                    { new IGQLExceptionError with
                        member _.Message = scalarFailure.Message
                        member _.Exception = scalarFailure }
                    :> IGQLError
                ]
            ),
        coerceOutput = (fun _ -> None)
    )

type FailingInput = { Value : string }

let private FailingInputObject = Define.InputObject<FailingInput> ("FailingInput", [ Define.Input ("value", FailingScalar) ])

let private failingExecutor =
    lazy
        Executor (
            Schema<unit> (
                query =
                    Define.Object (
                        "Query",
                        [
                            Define.Field ("echo", StringType, [ Define.Input ("value", FailingScalar) ], stringifyArg "value")
                            Define.Field ("echoObject", StringType, [ Define.Input ("input", FailingInputObject) ], stringifyInput)
                        ]
                    )
            )
        )

// The error of a scalar is only a message, so the coercion of a variable wraps it into an error that tells where the value is,
// which must stay the error of the exception that caused it, as masking and logging need that exception
[<Theory>]
[<InlineData("a scalar", "query q($value: Failing!) { echo(value: $value) }", "{\"value\":\"x\"}", "value", "Failing!")>]
[<InlineData("a field of an input object", "query q($input: FailingInput!) { echoObject(input: $input) }", "{\"input\":{\"value\":\"x\"}}", "input", "FailingInput!")>]
let ``Execute handles variables and keeps the exception of the error that a custom scalar reports``
    (
        _ : string,
        query : string,
        variables : string,
        variableName : string,
        variableType : string
    ) =
    let variables =
        JsonDocument.Parse(variables).RootElement.Deserialize<ImmutableDictionary<string, JsonElement>> serializerOptions
    let result = sync <| failingExecutor.Value.AsyncExecute (parse query, getMockInputContext, variables = variables)
    ensureRequestError result <| fun errors ->
        let error = Assert.Single errors
        error |> ensureInputCoercionError (ErrorSource.Variable variableName) scalarFailure.Message variableType
        Assert.Equal<exn voption> (ValueSome (scalarFailure :> exn), error.Exception)
