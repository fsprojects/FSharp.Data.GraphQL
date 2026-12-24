[<AutoOpen>]
module FSharp.Data.GraphQL.GQLExecutionResultExtensions

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Server.Middleware

let (|RequestError|Direct|Deferred|Stream|) (response : GQLExecutionResult) =
    match response.Content with
    | RequestError errs -> RequestError errs
    | Direct (data, errors) -> Direct (data, errors)
    | Deferred (data, errors, deferred) -> Deferred (data, errors, deferred)
    | Stream data -> Stream data

/// The filters that the object list filter middleware reports in the metadata of the result, each with the path of its field
let reportedFilters (result : GQLExecutionResult) : struct (string list * ObjectListFilter) list =
    result.Metadata.TryFind<ObjectListFilters> "filters"
    |> wantValueSome
    |> Seq.map (fun (KeyValue (path, filter)) -> struct (path |> List.map string, filter))
    |> List.ofSeq
