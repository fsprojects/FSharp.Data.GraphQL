// The MIT License (MIT)

[<AutoOpen>]
module internal ErrorHelpers

open System
open System.Collections.Generic
open System.Text.Json.Serialization
open Xunit
open FSharp.Data.GraphQL

type ErrorSource =
    | Variable of Name : string
    | Argument of Name : string

let ensureDeferred
    (result : GQLExecutionResult)
    (onDeferred : Output -> GQLProblemDetails list -> IObservable<GQLDeferredResponseContent> -> unit)
    : unit =
    match result.Content with
    | Deferred (data, errors, deferred) -> onDeferred data errors deferred
    | response -> fail $"Expected a 'Deferred' GQLResponse but got\n{response}"

let ensureDirect (result : GQLExecutionResult) (onDirect : Output -> GQLProblemDetails list -> unit) : unit =
    match result.Content with
    | Direct (ValueSome data, errors) -> onDirect data errors
    | Direct (ValueNone, _) -> fail "Expected a 'Direct' GQLResponse with data but got null data"
    | response -> fail $"Expected a 'Direct' GQLResponse but got\n{response}"

let ensureDirectNullData (result : GQLExecutionResult) (onDirect : GQLProblemDetails list -> unit) : unit =
    match result.Content with
    | Direct (ValueNone, errors) -> onDirect errors
    | Direct (ValueSome _, _) -> fail "Expected a 'Direct' GQLResponse with null data but got data"
    | response -> fail $"Expected a 'Direct' GQLResponse but got\n{response}"

let ensureRequestError (result : GQLExecutionResult) (onRequestError : GQLProblemDetails list -> unit) : unit =
    match result.Content with
    | RequestError errors -> onRequestError errors
    | response -> fail $"Expected 'RequestError' GQLResponse but got\n{response}"

let ensureValidationError (message : string) (path : FieldPath) (error : GQLProblemDetails) =
    equals message error.Message
    equals (Include path) error.Path
    match error.Extensions with
    | Skip -> fail "Expected extensions to be present"
    | Include extensions -> equals Validation (unbox extensions[CustomErrorFields.Kind])

let ensureInputCoercionError (errorSource : ErrorSource) (message : string) (``type`` : string) (error : GQLProblemDetails) =
    equals message error.Message
    match error.Extensions with
    | Skip -> fail "Expected extensions to be present"
    | Include extensions ->
        equals InputCoercion (unbox extensions[CustomErrorFields.Kind])
        match errorSource with
        | Variable name ->
            equals name (unbox extensions[CustomErrorFields.VariableName])
            equals ``type`` (unbox extensions[CustomErrorFields.VariableType])
        | Argument name ->
            equals name (unbox extensions[CustomErrorFields.ArgumentName])
            equals ``type`` (unbox extensions[CustomErrorFields.ArgumentType])

/// Ensures that the extensions of an error of an input value have the path to the value within its argument or variable,
/// and no path when the value is the argument or the variable itself
let ensureInputPath (path : FieldPath) (extensions : IReadOnlyDictionary<string, obj>) =
    if path.IsEmpty then
        Assert.DoesNotContain (CustomErrorFields.Path, extensions)
    else
        equals path (unbox extensions[CustomErrorFields.Path])

let ensureInputObjectFieldCoercionError
    (errorSource : ErrorSource)
    (message : string)
    (inputObjectPath : FieldPath)
    (objectType : string)
    (fieldType : string)
    (error : GQLProblemDetails)
    =
    equals message error.Message
    match error.Extensions with
    | Skip -> fail "Expected extensions to be present"
    | Include extensions ->
        equals InputCoercion (unbox extensions[CustomErrorFields.Kind])
        match errorSource with
        | Variable name -> equals name (unbox extensions[CustomErrorFields.VariableName])
        | Argument name -> equals name (unbox extensions[CustomErrorFields.ArgumentName])
        ensureInputPath inputObjectPath extensions
        equals objectType (unbox extensions[CustomErrorFields.ObjectType])
        equals fieldType (unbox extensions[CustomErrorFields.FieldType])

let ensureInputObjectValidationError
    (errorSource : ErrorSource)
    (message : string)
    (inputObjectPath : FieldPath)
    (objectType : string)
    (error : GQLProblemDetails)
    =
    equals message error.Message
    match error.Extensions with
    | Skip -> fail "Expected extensions to be present"
    | Include extensions ->
        equals InputObjectValidation (unbox extensions[CustomErrorFields.Kind])
        match errorSource with
        | Variable name -> equals name (unbox extensions[CustomErrorFields.VariableName])
        | Argument name -> equals name (unbox extensions[CustomErrorFields.ArgumentName])
        ensureInputPath inputObjectPath extensions
        equals objectType (unbox extensions[CustomErrorFields.ObjectType])
