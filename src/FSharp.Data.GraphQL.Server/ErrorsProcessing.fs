// The MIT License (MIT)

[<AutoOpen>]
module FSharp.Data.GraphQL.Errors

open System
open System.Collections.Generic
open System.Collections.Immutable
open System.Collections.ObjectModel
open System.Linq
open FsToolkit.ErrorHandling

let getObjectErrors (object: IReadOnlyDictionary<string, Result<'t, IGQLError>>) =
    object
    |> Seq.vchoose (fun kvp ->
        match kvp.Value with
        | Ok _ -> ValueNone
        | Error err -> ValueSome err)
    |> Seq.toList

let getObjectValues (object: IReadOnlyDictionary<string, Result<'t, IGQLError>>) =
    object
    |> Seq.map (fun kvp ->
        match kvp.Value with
        | Ok value -> KeyValuePair(kvp.Key, value)
        | Error _ -> raise <| ArgumentException())
    |> Dictionary
    |> ReadOnlyDictionary
    :> IReadOnlyDictionary<_,_>

let splitObjectErrors (object: IReadOnlyDictionary<string, Result<'t, IGQLError>>) =
    let errors = object |> getObjectErrors

    if not errors.IsEmpty then
        Error errors
    else
        let values = object |> getObjectValues
        Ok values

let getObjectErrorsList (object: IReadOnlyDictionary<string, Result<'t, IGQLError list>>) =
    object
    |> Seq.vchoose (fun kvp ->
        match kvp.Value with
        | Ok _ -> ValueNone
        | Error err -> ValueSome err)
    |> Seq.collect id
    |> Seq.toList

let getObjectValuesList (object: IReadOnlyDictionary<string, Result<'t, IGQLError list>>) =
    object
    |> Seq.map (fun kvp ->
        match kvp.Value with
        | Ok value -> KeyValuePair(kvp.Key, value)
        | Error _ -> raise <| ArgumentException())
    |> Dictionary
    |> ReadOnlyDictionary
    :> IReadOnlyDictionary<_,_>

let splitObjectErrorsList (object: IReadOnlyDictionary<string, Result<'t, IGQLError list>>) =
    let errors = object |> getObjectErrorsList

    if not errors.IsEmpty then
        Error errors
    else
        let values = object |> getObjectValuesList
        Ok values

let getSeqErrors (items: Result<'t, IGQLError> seq) =
    items
    |> Seq.vchoose (fun result ->
        match result with
        | Ok _ -> ValueNone
        | Error err -> ValueSome err)
    |> Seq.toList

let getSeqValues (items: Result<'t, IGQLError> seq) =
    items
    |> Seq.map (fun result ->
        match result with
        | Ok value -> value
        | Error _ -> raise <| ArgumentException())
    |> Seq.toArray

let splitSeqErrors (items: Result<'t, IGQLError> seq) =
    let errors = items |> getSeqErrors

    if not errors.IsEmpty then
        Error errors
    else
        let values = items |> getSeqValues
        Ok values

let getSeqErrorsList (items: Result<'t, IGQLError list> seq) =
    items
    |> Seq.vchoose (fun result ->
        match result with
        | Ok _ -> ValueNone
        | Error err -> ValueSome err)
    |> Seq.collect id
    |> Seq.toList

let getSeqValuesList (items: Result<'t, IGQLError list> seq) =
    items
    |> Seq.map (fun result ->
        match result with
        | Ok value -> value
        | Error _ -> raise <| ArgumentException())
    |> Seq.toArray

/// Gets the values of the results, or the errors of all of them if any of them is an error, as splitSeqErrorsListOnce does.
/// The values are in the list that they are collected into, for those that copy them into a collection of their own anyway.
let internal collectSeqValues (items: Result<'t, IGQLError list> seq) : Result<ResizeArray<'t>, IGQLError list> =
    // The count of a collection is the capacity of the values. A lazy sequence would have to be enumerated to be counted, so
    // its capacity is zero, which the values grow from
    let _, capacity = items.TryGetNonEnumeratedCount ()
    let values = ResizeArray<'t> capacity
    let errors = ResizeArray<IGQLError> ()
    // Not told by the number of errors: an item that fails without any would disappear from the values
    let mutable failed = false
    for item in items do
        match item with
        | Ok value -> values.Add value
        | Error itemErrors ->
            failed <- true
            errors.AddRange itemErrors

    if failed then
        Error (List.ofSeq errors)
    else
        Ok values

/// Gets the values of the results of any sequence, or the errors of all of them if any of them is an error.
/// The sequence is enumerated once, so a lazy one needs no collection of the results.
let internal splitSeqErrorsListOnce (items: Result<'t, IGQLError list> seq) : Result<'t array, IGQLError list> =
    collectSeqValues items |> Result.map _.ToArray()

/// Gets the values of the results, or the errors of all of them if any of them is an error.
/// It takes a list, as it always has, so that the code compiled against it keeps working.
let splitSeqErrorsList (items: Result<'t, IGQLError list> list) : Result<'t array, IGQLError list> = splitSeqErrorsListOnce items

let internal normalizeErrorPath(fieldPath : FieldPath) =
    fieldPath |> List.rev
