/// <summary>
/// Masks the errors that unexpected exceptions caused before they reach a client, so that backend exception messages
/// never leak over HTTP or WebSocket, while the errors a schema reports on purpose keep their messages.
/// </summary>
/// <remarks>
/// <para>See <see cref="GraphQLOptions{Root}.MaskUnexpectedErrors"/> for which errors count as unexpected.</para>
/// <para>
/// Masking can be turned off, but the rest is done either way: the messages that exceptions declare for clients are applied,
/// and the unexpected exceptions are logged, so that turning masking off changes only what the client sees of them.
/// </para>
/// </remarks>
module internal FSharp.Data.GraphQL.Server.AspNetCore.ErrorMasking

open System
open System.Collections.Generic
open System.Text.Json.Serialization
open Microsoft.Extensions.Logging

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Shared.WebSockets

/// The message a masked error is reported with.
[<Literal>]
let UnexpectedErrorMessage = "Unexpected error"

/// The most paths of masked errors that the log entry of a response or message lists
[<Literal>]
let private MaxLoggedPaths = 10

/// Whether the exception reports a GraphQL error on purpose, so that a message is meant for the client.
let isGraphQLFacingException (ex : exn) = (clientMessageOf ex).IsSome

/// <summary>
/// Whether the error is reported by the message of its exception while the client is to get another one, which is what the
/// default <c>ParseError</c> of a schema does with an <see cref="IGQLError"/> exception and with an aggregate.
/// </summary>
let private isReportedByExceptionMessage (problem : GQLProblemDetails) (ex : exn) (clientMessage : string) =
    // The message of the exception is read last and once, since an aggregate builds it on every read
    not (String.Equals (problem.Message, clientMessage, StringComparison.Ordinal))
    && String.Equals (problem.Message, ex.Message, StringComparison.Ordinal)

/// Whether the error is to be changed, or its exception logged
let private needsMasking (problem : GQLProblemDetails) =
    match problem.Exception with
    | ValueNone -> false
    | ValueSome ex ->
        match clientMessageOf ex with
        | ValueSome clientMessage -> isReportedByExceptionMessage problem ex clientMessage
        | ValueNone -> true

/// The extensions a masked error keeps: only the kind of error the engine attributed it to, which tells nothing about
/// the exception, unlike the extensions that came with the exception itself.
let private maskExtensions (extensions : IReadOnlyDictionary<string, obj> Skippable) =
    match extensions with
    | Include original ->
        match original.TryGetValue CustomErrorFields.Kind with
        // There is nothing to leave out of the extensions that the engine gives to an error without any of its own
        | true, (:? ErrorKind) when original.Count = 1 -> extensions
        | true, (:? ErrorKind as kind) -> Include (GQLProblemDetails.SetErrorKind kind (Dictionary<string, obj>(1, StringComparer.Ordinal)))
        | _ -> Skip
    | Skip -> Skip

/// <summary>
/// The unexpected exceptions found in one response, message or event, logged together once it is processed, whether the errors
/// that they caused are masked or not.
/// </summary>
/// <remarks>
/// A client controls how many errors a response holds, through aliases or a list whose items fail, so an entry per error
/// would let it multiply the error entries of the log at will. A response is therefore logged once at the error level,
/// with the number of the errors, their first paths and the first exception; each error is logged at the debug level.
/// </remarks>
[<Sealed>]
type private UnexpectedExceptions
    /// <param name="isMasked">Whether the errors that the exceptions caused are masked, which the log entries tell.</param>
    /// <param name="logger">The logger of the response or message.</param>
    (isMasked : bool, logger : ILogger) =
    let paths = ResizeArray<string> ()
    let mutable count = 0
    let mutable first : exn voption = ValueNone

    /// Whether the errors that the exceptions caused are masked
    member _.IsMasked = isMasked

    /// Records the exception that caused the error at the path
    member _.Add (ex : exn, path : obj list Skippable) =
        count <- count + 1
        if first.IsValueNone then
            first <- ValueSome ex
        let isListed = paths.Count < MaxLoggedPaths
        let isDebugEnabled = logger.IsEnabled LogLevel.Debug
        // A client controls the number of errors, so a path becomes a text only for a log entry that shows it
        if isListed || isDebugEnabled then
            let path =
                match path with
                | Include path -> String.Join<obj> ("/", path)
                | Skip -> "(none)"
            if isListed then
                paths.Add path
            if isDebugEnabled then
                let template =
                    if isMasked then
                        "Masked an unexpected error at path '{path}' before sending it to the client"
                    else
                        "Sending an unexpected error at path '{path}' to the client unmasked"
                logger.LogDebug (ex, template, path)

    /// Logs the exceptions recorded in the response or message, if any
    member _.Log () =
        match first with
        | ValueNone -> ()
        | ValueSome first ->
            let more = if count > paths.Count then ", ..." else ""
            let template =
                if isMasked then
                    "Masked {count} unexpected error(s) before sending them to the client, at paths {paths}{more}; the first exception follows"
                else
                    "Sending {count} unexpected error(s) to the client unmasked, at paths {paths}{more}; the first exception follows"
            logger.LogError (first, template, count, String.Join (", ", paths), more)

/// <summary>
/// The error as a client may see it: unchanged, unless an unexpected exception caused it. Such an error gets
/// <see cref="UnexpectedErrorMessage"/> while the errors are masked, keeping its path, its locations and its kind, and its
/// exception is recorded for the log instead, whether the errors are masked or not. An error reported by the message of an
/// exception that declares another one for clients, such as an <see cref="IGQLError"/> exception, gets the declared message,
/// as when the exception fails the source of a subscription.
/// </summary>
let private maskProblemDetailsInto (unexpected : UnexpectedExceptions) (problem : GQLProblemDetails) =
    match problem.Exception with
    | ValueNone -> problem
    | ValueSome ex ->
        match clientMessageOf ex with
        | ValueNone ->
            unexpected.Add (ex, problem.Path)
            // The exception is dropped, so that an error passed through masking again is neither changed nor logged a second time
            if unexpected.IsMasked then
                {
                    Message = UnexpectedErrorMessage
                    Exception = ValueNone
                    Path = problem.Path
                    Locations = problem.Locations
                    Extensions = maskExtensions problem.Extensions
                }
            else
                { problem with Exception = ValueNone }
        | ValueSome clientMessage when isReportedByExceptionMessage problem ex clientMessage -> { problem with Message = clientMessage }
        | ValueSome _ -> problem

/// <summary>
/// The error as a client may see it, its unexpected exception logged; see <see cref="maskProblemDetailsInto"/>. The message
/// of an error that an unexpected exception caused is replaced only when <paramref name="maskUnexpected"/> is
/// <see langword="true"/>.
/// </summary>
let maskProblemDetails (maskUnexpected : bool) (logger : ILogger) (problem : GQLProblemDetails) =
    let unexpected = UnexpectedExceptions (maskUnexpected, logger)
    let problem = maskProblemDetailsInto unexpected problem
    unexpected.Log ()
    problem

let private maskErrorsInto (unexpected : UnexpectedExceptions) (errors : GQLProblemDetails list) =
    // Nothing to mask in the common case: the list is kept instead of copied
    if errors |> List.exists needsMasking then
        errors |> List.map (maskProblemDetailsInto unexpected)
    else
        errors

let private maskSkippableErrorsInto (unexpected : UnexpectedExceptions) (errors : GQLProblemDetails list Skippable) =
    errors |> Skippable.map (maskErrorsInto unexpected)

/// Whether an item of the list meets the condition; a skipped list has no items
let private existsIn (predicate : 'Item -> bool) (items : 'Item list Skippable) =
    match items with
    | Include items -> items |> List.exists predicate
    | Skip -> false

let private hasErrorsToMask (errors : GQLProblemDetails list Skippable) = errors |> existsIn needsMasking

/// <summary>
/// The errors as a client may see them, the unexpected exceptions in them logged together; see
/// <see cref="maskProblemDetailsInto"/>. The messages of the errors that unexpected exceptions caused are replaced only when
/// <paramref name="maskUnexpected"/> is <see langword="true"/>.
/// </summary>
let maskErrors (maskUnexpected : bool) (logger : ILogger) (errors : GQLProblemDetails list) =
    if errors |> List.exists needsMasking then
        let unexpected = UnexpectedExceptions (maskUnexpected, logger)
        let errors = errors |> List.map (maskProblemDetailsInto unexpected)
        unexpected.Log ()
        errors
    else
        errors

/// <summary>
/// The event of a deferred result as a client may see it, its errors masked; see <see cref="maskErrors"/>.
/// </summary>
/// <remarks>
/// An event is masked as soon as it occurs, and not only with the message that carries its errors, since there may be none: a
/// streamed item waits for those before it and is dropped when the operation ends first, and its exception has to be logged anyway.
/// The message logs nothing more then, as a masked error has no exception.
/// </remarks>
let maskDeferredEvent (maskUnexpected : bool) (logger : ILogger) (event : GQLDeferredResponseContent) =
    match event with
    | DeferredErrors (data, errors, path) -> DeferredErrors (data, maskErrors maskUnexpected logger errors, path)
    | DeferredFragmentResult (data, errors, path, fragmentId) ->
        DeferredFragmentResult (data, maskErrors maskUnexpected logger errors, path, fragmentId)
    | DeferredPending _
    | DeferredResult _
    | DeferredCompleted _
    | DeferredFragmentPending _
    | DeferredFragmentCompleted _ -> event

/// <summary>
/// The event of a subscription as a client may see it, its errors masked as soon as it occurs, for the reason that
/// <see cref="maskDeferredEvent"/> has: the events that wait to be sent are dropped when the subscription ends.
/// </summary>
let maskSubscriptionEvent (maskUnexpected : bool) (logger : ILogger) (event : GQLSubscriptionResponseContent) =
    match event with
    | SubscriptionErrors (data, errors) -> SubscriptionErrors (data, maskErrors maskUnexpected logger errors)
    | SubscriptionResult _ -> event

/// <summary>
/// The <c>next</c> payload as a client may see it: its own errors and those of its incremental and completed entries
/// masked, the unexpected exceptions in them logged together; see <see cref="maskErrors"/>.
/// </summary>
let maskExecutionResult (maskUnexpected : bool) (logger : ILogger) (payload : SubscriptionExecutionResult) =
    // Nothing to mask in the common case: the payload is kept instead of copied
    if
        hasErrorsToMask payload.Errors
        || payload.Incremental |> existsIn (fun entry -> hasErrorsToMask entry.Errors)
        || payload.Completed |> existsIn (fun entry -> hasErrorsToMask entry.Errors)
    then
        let unexpected = UnexpectedExceptions (maskUnexpected, logger)
        let payload = {
            payload with
                Errors = payload.Errors |> maskSkippableErrorsInto unexpected
                Incremental =
                    payload.Incremental
                    |> Skippable.map (List.map (fun entry -> { entry with Errors = entry.Errors |> maskSkippableErrorsInto unexpected }))
                Completed =
                    payload.Completed
                    |> Skippable.map (List.map (fun entry -> { entry with Errors = entry.Errors |> maskSkippableErrorsInto unexpected }))
        }
        unexpected.Log ()
        payload
    else
        payload

/// <summary>
/// The <c>graphql-transport-ws</c> message as a client may see it: the errors of a <c>next</c> or <c>error</c> message masked;
/// see <see cref="maskErrors"/>.
/// </summary>
let maskServerMessage (maskUnexpected : bool) (logger : ILogger) (message : ServerMessage) =
    // Nothing to mask in the common case: the message is kept instead of copied
    match message with
    | Next (id, payload) ->
        let masked = maskExecutionResult maskUnexpected logger payload
        if obj.ReferenceEquals (masked, payload) then message else Next (id, masked)
    | ServerError (id, errors) ->
        let masked = maskErrors maskUnexpected logger errors
        if obj.ReferenceEquals (masked, errors) then message else ServerError (id, masked)
    | ConnectionAck _
    | ServerPing
    | ServerPong _
    | Complete _ -> message
