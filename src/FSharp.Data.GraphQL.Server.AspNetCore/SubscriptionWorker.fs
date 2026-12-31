namespace FSharp.Data.GraphQL.Server.AspNetCore

open System
open System.Reactive
open System.Reactive.Disposables
open System.Threading
open System.Threading.Channels
open System.Threading.Tasks
open Microsoft.Extensions.Logging

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Shared.WebSockets
open FSharp.Data.GraphQL.Server.AspNetCore.ObservableErrorHandling

/// A running subscription of a connection, as its control loop tracks it.
type internal SubscriptionHandle = {
    /// The id the client gave the subscription.
    Id : SubscriptionId
    /// Distinguishes this subscription from an earlier or later one the client gave the same id.
    Generation : int
    /// Cancels the worker: on a client `complete`, or when the connection ends.
    Cancellation : CancellationTokenSource
    /// The worker's run.
    Worker : Task
}

/// What the worker of a subscription found in the channel of its events.
[<Struct>]
type private NextEvent<'T> =
    /// The event became a part of the initial payload, so nothing is sent for it.
    | Absorbed
    /// The event is sent, after the initial payload.
    | ToSend of event : 'T
    /// No event waits to be sent.
    | NothingWaiting

/// <summary>
/// Delivers one subscription: subscribes to its source, translates every event into the subscription's messages and queues them for the connection's
/// sender, then reports its end to the connection's control loop.
/// </summary>
/// <remarks>
/// <para>
/// The source's observer only queues events into a channel this worker is the single reader of, so the observer never blocks, and the
/// translation state is touched by one loop only. The initial payload goes out lazily: after every announcement the source produces synchronously on
/// subscription has been absorbed, right before the first event that is not one, or as soon as the queue is empty. A synchronous completion or
/// failure of the source is therefore still preceded by the initial payload.
/// </para>
/// <para>
/// Every message waits for room in the connection's sender queue, so when the events come faster than the client reads, they wait in the channel. Once as
/// many wait as may, the next one ends the subscription: the source is unsubscribed, and an error follows the events that wait. The source is
/// unsubscribed on another thread than the one that produced the event, which may deliver to other subscribers next.
/// </para>
/// <para>
/// Cancellation ends the worker silently: nothing further is sent, the source is unsubscribed, and the end is reported.
/// </para>
/// </remarks>
type internal SubscriptionWorker<'T>
    /// <param name="id">The id the client gave the subscription.</param>
    /// <param name="generation">Distinguishes this subscription from an earlier or later one the client gave the same id.</param>
    /// <param name="source">The events of the subscription, as the executor produces them.</param>
    /// <param name="payloads">Translates the events into the payloads of the subscription's <c>next</c> messages.</param>
    /// <param name="maxWaitingEvents">How many events of the source may wait to be sent; <see cref="ValueNone"/> for any number.</param>
    /// <param name="prepareMessage">
    /// Waits until there is room for a message in the connection's sender queue, and returns the function that queues it, which queues nothing
    /// once the token it was given is cancelled.
    /// </param>
    /// <param name="inbox">The connection's control loop queue, where the end of the subscription is reported.</param>
    /// <param name="maskUnexpectedErrors">Whether a failure of the source that is not GraphQL-facing is reported with a generic message.</param>
    /// <param name="logger">The logger of the connection.</param>
    (
        id : SubscriptionId,
        generation : int,
        source : IObservable<'T>,
        payloads : ISubscriptionPayloads<'T>,
        maxWaitingEvents : int voption,
        prepareMessage : CancellationToken -> ServerMessage -> Task<unit -> unit>,
        inbox : ChannelWriter<ConnectionEvent>,
        maskUnexpectedErrors : bool,
        logger : ILogger
    ) =

    /// Runs the subscription until its source completes or fails, or the token is cancelled.
    member _.RunAsync (cancellationToken : CancellationToken) : Task = backgroundTask {
        // Completed when the source completes, with its failure when it fails
        let events =
            match maxWaitingEvents with
            | ValueSome capacity ->
                Channel.CreateBounded<'T>(
                    BoundedChannelOptions (
                        capacity,
                        FullMode = BoundedChannelFullMode.Wait,
                        SingleReader = true,
                        SingleWriter = false,
                        AllowSynchronousContinuations = false
                    )
                )
            | ValueNone ->
                Channel.CreateUnbounded<'T>(
                    UnboundedChannelOptions (SingleReader = true, SingleWriter = false, AllowSynchronousContinuations = false)
                )
        use subscription = new SingleAssignmentDisposable ()
        let unsubscribe () =
            try
                subscription.Dispose ()
            with ex ->
                logger.LogError (ex, "Disposing the source of subscription with Id = '{id}' failed", id)
        // Completed when more events wait than may. The worker may be waiting for room then, and unsubscribing may block, which would
        // hold up the publisher, so neither of them unsubscribes
        let overflow = TaskCompletionSource TaskCreationOptions.RunContinuationsAsynchronously
        let unsubscribeOnOverflow : Task = task {
            do! overflow.Task
            unsubscribe ()
        }
        let observer =
            new AnonymousObserver<'T> (
                onNext =
                    (fun item ->
                        if not (events.Writer.TryWrite item) then
                            let error = GQLMessageException "The subscription ended because too many of its events were waiting to be sent"
                            // Only the first event over the limit completes the channel
                            if events.Writer.TryComplete error then
                                overflow.SetResult ()
                    ),
                onError = (fun ex -> events.Writer.TryComplete ex |> ignore),
                onCompleted = (fun () -> events.Writer.TryComplete () |> ignore)
            )
        let sendPayload (payload : SubscriptionExecutionResult voption) : Task = task {
            match payload with
            | ValueSome payload ->
                let! queueMessage = prepareMessage cancellationToken (Next (id, payload))
                queueMessage ()
            | ValueNone -> ()
        }
        let mutable initialSent = false
        let sendInitialOnce () : Task = task {
            if not initialSent then
                initialSent <- true
                do! payloads.Initial () |> sendPayload
        }
        // A function and not an active pattern, which may run more than once in a match: every call takes an event out of the channel
        let readNext () =
            match events.Reader.TryRead () with
            | true, event ->
                if not initialSent && payloads.TryAbsorbBeforeInitial event then
                    Absorbed
                else
                    ToSend event
            | false, _ -> NothingWaiting
        // Sends every message of the subscription but the last one, which it returns
        let deliver () : Task<ServerMessage> = task {
            try
                // Whatever the source produces synchronously while subscribing lands in the queue before the loop starts
                subscription.Disposable <- source.Subscribe observer
                let mutable more = true
                while more do
                    cancellationToken.ThrowIfCancellationRequested ()
                    match readNext () with
                    | Absorbed -> ()
                    | ToSend event ->
                        do! sendInitialOnce ()
                        do! payloads.Translate event |> sendPayload
                    | NothingWaiting ->
                        do! sendInitialOnce ()
                        // Throws the failure of the source, once every event before it was sent
                        let! available = events.Reader.WaitToReadAsync cancellationToken
                        more <- available
                do! payloads.Final () |> sendPayload
                return Complete id
            with ex when not cancellationToken.IsCancellationRequested ->
                // The source failed, subscribing to it threw, or a translation did: reported as the subscription's terminal error
                logger.LogError (ex, "Error on subscription with Id = '{id}'", id)
                return ServerError (id, problemDetailsOfObservableError maskUnexpectedErrors ex)
        }
        // Returns once the source has stopped, also when another thread has begun to unsubscribe it after an overflow
        let stopSource () : Task = task {
            unsubscribe ()
            if overflow.Task.IsCompleted then
                do! unsubscribeOnOverflow
        }
        let mutable queueLastMessage = ignore
        try
            try
                let! lastMessage = deliver ()
                // Nothing reads the events of the source any more, and the last message may wait long for room. The source of
                // a subscription that a translation has failed for would go on producing them all that time
                do! stopSource ()
                let! queueMessage = prepareMessage cancellationToken lastMessage
                queueLastMessage <- queueMessage
            with
            | :? OperationCanceledException when cancellationToken.IsCancellationRequested -> ()
            | ex -> logger.LogError (ex, "Ending subscription with Id = '{id}' failed", id)
            // Before the end is reported, so the id is freed only once the source has stopped. A cancelled worker has not stopped it yet
            do! stopSource ()
        finally
            // Reported before the last message is queued, so the client can use the id again as soon as it receives that message
            inbox.TryWrite (SubscriptionEnded (id, generation))
            |> ignore
            queueLastMessage ()
    }
