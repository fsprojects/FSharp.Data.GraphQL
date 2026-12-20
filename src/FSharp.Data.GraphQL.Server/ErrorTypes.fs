// The MIT License (MIT)
namespace FSharp.Data.GraphQL

open System
open System.Collections.Generic
open FsToolkit.ErrorHandling
open FSharp.Data.GraphQL.Errors
open FSharp.Data.GraphQL.Types


type InputSource =
    | Variable of VarDef : VarDef
    | Argument of ArgDef : InputFieldDef
    | Unknown

[<Struct>]
type internal ObjectFieldErrorDetails = { ObjectDef : InputDef; FieldDef : InputFieldDef voption }

/// An error of an input value. The function that coerces the value does not know where the value is used, so those that
/// call the function add the source of the input, the path to the value and the input object field that has it.
type internal IInputSourceError =
    inherit IGQLError
    abstract member InputSource : InputSource with get, set
    /// The path to the value that the error is about, with the innermost segment first.
    abstract member Path : FieldPath with get, set
    abstract member FieldErrorDetails : ObjectFieldErrorDetails voption with get, set

type internal CoercionError = {
    mutable InputSource : InputSource
    Message : string
    ErrorKind : ErrorKind
    mutable Path : FieldPath
    mutable FieldErrorDetails : ObjectFieldErrorDetails voption
} with

    interface IGQLError with

        member this.Message = this.Message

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
