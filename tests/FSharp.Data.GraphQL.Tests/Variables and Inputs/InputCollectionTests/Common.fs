/// What the tests of input collections share: the ways to run a query, to describe the collections that its resolvers get,
/// and to check the place of an error
[<AutoOpen>]
module internal FSharp.Data.GraphQL.Tests.InputCollectionTests.Common

open System
open System.Collections
open System.Collections.Immutable
open System.Text.Json
open System.Text.Json.Serialization
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Parser
open FSharp.Data.GraphQL.Types
open ErrorHelpers

/// Describes a collection as the name of its type and its items
let describe (collection : IEnumerable) =
    let items = collection |> Seq.cast<obj> |> Seq.map string
    $"""%s{collection.GetType().Name}: %s{String.Join (", ", items)}"""

/// The items are written with the case that they hold, as `string` of an option leaves a none out
let describeOptions (collection : seq<option<int>>) =
    let items =
        collection
        |> Seq.map (
            function
            | Some value -> $"Some(%i{value})"
            | None -> "None"
        )
    $"""%s{collection.GetType().Name}: %s{String.Join (", ", items)}"""

/// The items are written with the case that they hold, as `string` of a value option leaves the case out
let describeValueOptions (collection : seq<voption<int>>) =
    let items =
        collection
        |> Seq.map (
            function
            | ValueSome value -> $"ValueSome(%i{value})"
            | ValueNone -> "ValueNone"
        )
    $"""%s{collection.GetType().Name}: %s{String.Join (", ", items)}"""

/// Creates a schema whose query type has the fields
let createSchema (fields : FieldDef<unit> list) = Schema (Define.Object<unit>("Query", fields))

let executeWith (executor : Executor<unit>) (query : string) (variables : string) =
    use document = JsonDocument.Parse variables
    let variables =
        document.RootElement.Deserialize<ImmutableDictionary<string, JsonElement>>(serializerOptions)
    sync
    <| executor.AsyncExecute (parse query, getMockInputContext, variables = variables)

let executeOn (schema : Schema<unit>) (query : string) (variables : string) = executeWith (Executor schema) query variables

/// Ensures that a request gives the data without errors
let ensureData (expected : NameValueLookup) (result : GQLExecutionResult) =
    ensureDirect result
    <| fun data errors ->
        empty errors
        data |> equals (upcast expected)

/// Ensures that an error of an input value names the argument or the variable that has the value, and the path to it there
let ensureErrorPlace (source : ErrorSource) (path : FieldPath) (error : GQLProblemDetails) =
    match error.Extensions with
    | Skip -> fail "Expected extensions to be present"
    | Include extensions ->
        ensureInputPath path extensions
        match source with
        | Variable name ->
            equals name (unbox extensions[CustomErrorFields.VariableName])
            Assert.DoesNotContain (CustomErrorFields.ArgumentName, extensions)
        | Argument name ->
            equals name (unbox extensions[CustomErrorFields.ArgumentName])
            Assert.DoesNotContain (CustomErrorFields.VariableName, extensions)

/// Ensures that an error names the input object and the type of the field that it is about
let ensureFieldDetails (objectType : string) (fieldType : string) (error : GQLProblemDetails) =
    match error.Extensions with
    | Skip -> fail "Expected extensions to be present"
    | Include extensions ->
        equals objectType (unbox extensions[CustomErrorFields.ObjectType])
        equals fieldType (unbox extensions[CustomErrorFields.FieldType])

let private ensureCoercionKind (error : GQLProblemDetails) =
    match error.Extensions with
    | Skip -> fail "Expected extensions to be present"
    | Include extensions -> equals InputCoercion (unbox extensions[CustomErrorFields.Kind])

/// Ensures that an error reports an input value that cannot be coerced, with its place
let ensureCoercionErrorAt (source : ErrorSource) (path : FieldPath) (message : string) (error : GQLProblemDetails) =
    equals message error.Message
    ensureCoercionKind error
    ensureErrorPlace source path error

/// Ensures that an error reports a list that its collection type has refused because of a repeated key, with its place
let ensureRepeatedKeyError (source : ErrorSource) (path : FieldPath) (error : GQLProblemDetails) =
    Assert.StartsWith ("The items of the list cannot be collected: ", error.Message, StringComparison.Ordinal)
    // The dictionary types word the reason differently, but all of them name the key
    Assert.Contains ("same key", error.Message, StringComparison.Ordinal)
    ensureCoercionKind error
    ensureErrorPlace source path error

/// Ensures that an error reports that validation has rejected the request, and that the error has no place of its own. A rule that
/// looks at the whole operation, such as the one of the variables that it declares, does not tell a place in the value
let ensureValidationRejection (message : string) (error : GQLProblemDetails) =
    equals message error.Message
    equals Skip error.Path
    match error.Extensions with
    | Skip -> fail "Expected extensions to be present"
    | Include extensions -> equals Validation (unbox extensions[CustomErrorFields.Kind])

/// Ensures that validation rejects a request, with no other error, because an argument of a field has a variable that the
/// operation does not declare, wherever in the value of the argument the variable is
let ensureUndeclaredVariable (variable : string) (argument : string) (field : string) (result : GQLExecutionResult) =
    ensureRequestError result
    <| fun errors ->
        Assert.Single errors
        |> ensureValidationRejection
            $"A variable '$%s{variable}' is referenced in argument '%s{argument}' of field with alias or name '%s{field}', but that variable is not defined in the operation."
