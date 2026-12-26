module FSharp.Data.GraphQL.Server.Ast

open System.Collections.Immutable
open FSharp.Data.GraphQL

/// A list of fields that are reserved for the GraphQL introspection system.
[<CompiledName "MetaTypeFields">]
let metaTypeFields =
    seq {
        "__type"
        "__schema"
        "__typename"
    }
    |> ImmutableHashSet.CreateRange

let private getOperation astDef =
    match astDef with
    | Ast.OperationDefinition odef -> ValueSome odef
    | _ -> ValueNone

/// Finds the operation of the given name or, when no name is given, the only operation of the document.
/// A document of several operations has none to find without a name.
[<CompiledName "TryFindOperationByName">]
let tryFindOperationByName operationName (astDoc: Ast.Document)  =
    let operations = astDoc.Definitions |> Seq.vchoose getOperation
    match operationName with
    | ValueSome _ -> operations |> Seq.vtryFind (fun operation -> operation.Name = operationName)
    | ValueNone -> operations |> Seq.tryExactlyOne |> ValueOption.ofOption

/// Determines if the operation contains fields beyond the allowed fields.
/// And executes actions based on the result.
[<CompiledName "ContainsFieldsBeyond">]
let internal containsFieldsBeyond
    (allowedFields: ImmutableHashSet<_>)
    (whenContains: Ast.Field -> unit)
    (whenNotContains: unit -> unit)
    (astOpDef: Ast.OperationDefinition)
    =
    astOpDef.SelectionSet
    |> List.exists (fun def ->
        match def with
        | Ast.Field fd ->
            whenContains fd
            not <| allowedFields.Contains fd.Name
        | _ ->
            whenNotContains ()
            false)
