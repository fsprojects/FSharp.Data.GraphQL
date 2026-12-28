// The MIT License (MIT)
namespace FSharp.Data.GraphQL

open System
open System.Collections.Generic
open System.Runtime.InteropServices
open FsToolkit.ErrorHandling
open FSharp.Data.GraphQL.Errors
open FSharp.Data.GraphQL.Types


type InputSource =
    | Variable of VarDef : VarDef
    | Argument of ArgDef : InputFieldDef
    | Unknown

[<Struct>]
type internal ObjectFieldErrorDetails = { ObjectDef : InputDef; FieldDef : InputFieldDef voption }

/// <summary>
/// An error of an input value, which gets to know where the value is on its way up from the value to the request.
/// </summary>
/// <remarks>
/// <para>
/// An input type has a single function that coerces its values, compiled once for all the arguments, variables, input object
/// fields and list items of the type. When it fails, it knows what is wrong with the value, but not where the value is, so
/// everything that holds the value adds its part to the error: a list the index of the item, an input object the name and the
/// definition of the field, and the executor the argument or the variable that all of it belongs to.
/// </para>
/// <para>
/// The members can be set for that reason. An error is created for one request and only the result of the coercion refers to it,
/// so nobody can see it change, whereas a changed copy for each level would require a way to copy every type of these errors.
/// </para>
/// </remarks>
type internal IInputSourceError =
    inherit IGQLError
    /// The argument or the variable that has the value.
    abstract member InputSource : InputSource with get, set
    /// The path to the value that the error is about, with the innermost segment first.
    abstract member Path : FieldPath with get, set
    /// The input object field that has the value that the error is about, if any.
    abstract member FieldErrorDetails : ObjectFieldErrorDetails voption with get, set

type internal CoercionError = {
    mutable InputSource : InputSource
    Message : string
    mutable Path : FieldPath
    mutable FieldErrorDetails : ObjectFieldErrorDetails voption
} with

    /// <summary>
    /// Creates the error of a value that cannot be coerced.
    /// </summary>
    /// <param name="inputSource">The argument or the variable that has the value, if it is known already.</param>
    /// <param name="message">The message for the client.</param>
    /// <param name="path">The path to the value, with the innermost segment first.</param>
    /// <param name="fieldErrorDetails">The input object, and its field, that the error is about, if any.</param>
    static member Create
        (inputSource : InputSource, message : string, path : FieldPath, [<Optional>] fieldErrorDetails : ObjectFieldErrorDetails voption)
        : IGQLError
        =
        {
            InputSource = inputSource
            Message = message
            Path = path
            FieldErrorDetails = fieldErrorDetails
        }

    interface IGQLError with

        member this.Message = this.Message

    interface IGQLErrorExtensions with

        member this.Extensions =

            [
                yield KeyValuePair (CustomErrorFields.Kind, InputCoercion |> box)
                match this.Path with
                | [] -> ()
                | path -> yield KeyValuePair (CustomErrorFields.Path, normalizeErrorPath path)

                match this.InputSource with
                | Variable varDef ->
                    yield KeyValuePair (CustomErrorFields.VariableName, varDef.Name |> box)
                    yield KeyValuePair (CustomErrorFields.VariableType, (string varDef.TypeDef) |> box)
                | Argument argDef ->
                    yield KeyValuePair (CustomErrorFields.ArgumentName, argDef.Name |> box)
                    yield KeyValuePair (CustomErrorFields.ArgumentType, (string argDef.TypeDef) |> box)
                | Unknown -> ()

                match this.FieldErrorDetails with
                | ValueSome details ->
                    yield KeyValuePair (CustomErrorFields.ObjectType, (string details.ObjectDef) |> box)
                    match details.FieldDef with
                    | ValueSome fieldDef -> yield KeyValuePair (CustomErrorFields.FieldType, (string fieldDef.TypeDef) |> box)
                    | ValueNone -> ()
                | ValueNone -> ()
            ]
            |> Dictionary<_, _>
            :> IReadOnlyDictionary<string, obj>
            |> ValueSome

    interface IInputSourceError with

        member this.InputSource
            with get () = this.InputSource
            and set (value) = this.InputSource <- value

        member this.Path
            with get () = this.Path
            and set (value) = this.Path <- value

        member this.FieldErrorDetails
            with get () = this.FieldErrorDetails
            and set (value) = this.FieldErrorDetails <- value

type internal CoercionErrorWrapper = {
    mutable InputSource : InputSource
    InnerError : IGQLError
    ErrorKind : ErrorKind
    mutable Path : FieldPath
    mutable FieldErrorDetails : ObjectFieldErrorDetails voption
} with

    interface IGQLError with

        member this.Message = this.InnerError.Message

    interface IGQLWrapperError with

        member this.InnerError = this.InnerError

    interface IGQLErrorExtensions with

        member this.Extensions =

            [
                yield KeyValuePair (CustomErrorFields.Kind, this.ErrorKind |> box)
                match this.Path with
                | [] -> ()
                | path -> yield KeyValuePair (CustomErrorFields.Path, normalizeErrorPath path)

                match this.InputSource with
                | Variable varDef ->
                    yield KeyValuePair (CustomErrorFields.VariableName, varDef.Name |> box)
                    yield KeyValuePair (CustomErrorFields.VariableType, (string varDef.TypeDef) |> box)
                | Argument argDef ->
                    yield KeyValuePair (CustomErrorFields.ArgumentName, argDef.Name |> box)
                    yield KeyValuePair (CustomErrorFields.ArgumentType, (string argDef.TypeDef) |> box)
                | Unknown -> ()

                match this.FieldErrorDetails with
                | ValueSome details ->
                    yield KeyValuePair (CustomErrorFields.ObjectType, (string details.ObjectDef) |> box)
                    match details.FieldDef with
                    | ValueSome fieldDef -> yield KeyValuePair (CustomErrorFields.FieldType, (string fieldDef.TypeDef) |> box)
                    | ValueNone -> ()
                | ValueNone -> ()

                match this.InnerError with
                | :? IGQLErrorExtensions as ext ->
                    match ext.Extensions with
                    | ValueSome extensions -> yield! extensions
                    | ValueNone -> ()
                | _ -> ()
            ]
            // The inner error can have an extension of the same name, such as a kind, but it does not know where the value is
            |> Seq.distinctBy _.Key
            |> Dictionary<_, _>
            :> IReadOnlyDictionary<string, obj>
            |> ValueSome

    interface IInputSourceError with

        member this.InputSource
            with get () = this.InputSource
            and set (value) = this.InputSource <- value

        member this.Path
            with get () = this.Path
            and set (value) = this.Path <- value

        member this.FieldErrorDetails
            with get () = this.FieldErrorDetails
            and set (value) = this.FieldErrorDetails <- value
