/// <summary>
/// Maps the failures of a subscription's source, and those of an operation that fails to start, to the problem details a
/// client is allowed to see: a GraphQL-facing error keeps its message, anything else is replaced by a generic one while
/// errors are masked, so that backend exception messages never leak over the wire.
/// </summary>
module internal FSharp.Data.GraphQL.Server.AspNetCore.ObservableErrorHandling

open System
open System.Text.Json.Serialization

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Shared
open FSharp.Data.GraphQL.Server.AspNetCore.ErrorMasking

[<Literal>]
let UnexpectedObservableErrorMessage = "Unexpected error during subscription"

let private deduplicationKey (problem : GQLProblemDetails) =
    let extensions =
        problem.Extensions
        |> Skippable.toValueOption
        |> ValueOption.map (
            Seq.sortBy _.Key
            >> Seq.map (fun kvp -> kvp.Key, kvp.Value)
            >> Seq.toList
        )

    struct (problem.Message, problem.Path, problem.Locations, extensions)

/// <summary>
/// The problem details to report for a failure of a subscription's source or of the start of an operation, flattening
/// aggregates and deduplicating repeated errors. An exception that is not GraphQL-facing keeps its message only when
/// <paramref name="maskUnexpectedErrors"/> is <see langword="false"/>; the caller logs it either way, so the problem
/// details do not carry it.
/// </summary>
let rec problemDetailsOfObservableError (maskUnexpectedErrors : bool) (ex : exn) =
    match box ex with
    // The exception the error may carry is dropped: masking would take the error for one that exception caused, and replace
    // the message declared for the client
    | :? IGQLError as error -> [ { GQLProblemDetails.OfError error with Exception = ValueNone } ]
    | :? AggregateException as aggregate ->
        let problemDetails =
            aggregate.Flatten().InnerExceptions
            |> Seq.collect (problemDetailsOfObservableError maskUnexpectedErrors)
            |> Seq.distinctBy deduplicationKey
            |> Seq.toList

        match problemDetails with
        | [] -> [ GQLProblemDetails.Create UnexpectedObservableErrorMessage ]
        | _ -> problemDetails
    | _ when maskUnexpectedErrors && not (isGraphQLFacingException ex) -> [ GQLProblemDetails.Create UnexpectedObservableErrorMessage ]
    | _ -> [ GQLProblemDetails.Create ex.Message ]
