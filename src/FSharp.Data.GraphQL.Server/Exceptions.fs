// The MIT License (MIT)
// Copyright (c) 2016 Bazinga Technologies Inc

namespace FSharp.Data.GraphQL

open System
open System.Collections.Immutable
open System.Collections.Generic
open System.Runtime.InteropServices

[<AbstractClass>]
type GraphQLException =
    inherit Exception

    new () = { inherit Exception () }
    new (msg) = { inherit Exception (msg) }

[<AbstractClass>]
type GQLMessageExceptionBase (errorKind, msg, [<Optional>] extensions : _ | null) =
    inherit GraphQLException (msg)
    interface IGQLError with
        member _.Message = msg
    interface IGQLExceptionError with
        member this.Exception = this
    interface IGQLErrorExtensions with
        member _.Extensions =
            match extensions with
            | null -> Dictionary<string, obj> 1
            | _ -> extensions
            |> GQLProblemDetails.SetErrorKind errorKind
            |> ValueSome

type GQLMessageException (msg, [<Optional>] extensions) =
    inherit GQLMessageExceptionBase (Execution, msg, extensions)

type InvalidInputTypeException (msg, unmatchedOptionalFields) =
    inherit GQLMessageExceptionBase (InputCoercion, msg)

    member _.UnmatchedOptionalFields : string ImmutableHashSet = unmatchedOptionalFields

type MalformedGQLQueryException (msg) =
    inherit GQLMessageExceptionBase (Validation, msg)

/// What the exceptions say to clients: which of them report GraphQL errors on purpose, and with which messages.
[<AutoOpen>]
module internal ClientMessages =

    /// <summary>
    /// The exceptions that an aggregate reports, with those of a nested aggregate in its place.
    /// </summary>
    /// <remarks>
    /// <see cref="AggregateException.Flatten"/> loses two kinds of nested aggregates, which stay as they are here: one without
    /// exceptions, which is an unexpected failure as any other, and one that declares a message for clients as an
    /// <see cref="IGQLError"/>.
    /// </remarks>
    let rec flattenAggregate (aggregate : AggregateException) : exn seq =
        aggregate.InnerExceptions
        |> Seq.collect (fun ex ->
            match box ex with
            | :? IGQLError -> Seq.singleton ex
            | :? AggregateException as nested when nested.InnerExceptions.Count > 0 -> flattenAggregate nested
            | _ -> Seq.singleton ex
        )

    /// <summary>
    /// The message meant for the client of an exception that reports a GraphQL error on purpose, or nothing for an unexpected
    /// exception.
    /// </summary>
    /// <remarks>
    /// An <see cref="IGQLError"/> declares its message for clients, which can differ from the message of the exception,
    /// whatever kind of exception implements it. The text of an aggregate is not declared for clients, and its message embeds
    /// the messages of its inner exceptions, so the client gets the messages the inner exceptions declare instead, provided
    /// that each of them declares one.
    /// </remarks>
    let rec clientMessageOf (ex : exn) : string voption =
        match box ex with
        | :? IGQLError as error -> ValueSome error.Message
        | :? GraphQLException -> ValueSome ex.Message
        | :? AggregateException as aggregate ->
            let innerMessages =
                flattenAggregate aggregate
                |> Seq.map clientMessageOf
                |> Seq.toArray
            if innerMessages.Length > 0 && innerMessages |> Array.forall _.IsValueSome then
                ValueSome (String.Join ("; ", innerMessages |> Seq.map _.Value |> Seq.distinct))
            else
                ValueNone
        | _ -> ValueNone
