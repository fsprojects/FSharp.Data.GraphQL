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
    /// Completed once everything the client has to get from the subscription, even if the connection ends, is queued for it.
    Result : Task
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
/// Cancellation ends the worker silently: nothing further is sent, the source is unsubscribed, and the end is reported. Only a worker whose client has
/// to get the result all the same still sends the initial payload, unless it has gone out already, and the end of the operation.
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

    // Asynchronous continuations, so that the connection, which waits for it, does not go on in the middle of the worker
    let resultQueued = TaskCompletionSource TaskCreationOptions.RunContinuationsAsynchronously

    /// Completed once the worker queues nothing more for the client. The source of a cancelled worker may not have stopped by then.
    member _.ResultQueued : Task = resultQueued.Task

    /// <summary>Runs the subscription until its source completes or fails, or the token is cancelled.</summary>
    /// <param name="cancellationToken">Cancelled when the client completes the subscription, or when the connection ends.</param>
    /// <param name="resultToken">
    /// Cancelled when the client is not to get the initial payload and the last message any more, which are sent until then even if the other
    /// token is cancelled; that token by default.
    /// </param>
    member _.RunAsync (cancellationToken : CancellationToken, [<Struct>] ?resultToken : CancellationToken) : Task = backgroundTask {
        let resultToken = resultToken |> ValueOption.defaultValue cancellationToken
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
        let sendPayload (token : CancellationToken) (payload : SubscriptionExecutionResult voption) : Task = task {
            match payload with
            | ValueSome payload ->
                let! queueMessage = prepareMessage token (Next (id, payload))
                queueMessage ()
            | ValueNone -> ()
        }
        let mutable initialSent = false
        let sendInitialOnce () : Task = task {
            if not initialSent then
                initialSent <- true
                do! payloads.Initial () |> sendPayload resultToken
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
        // The source failed, subscribing to it threw, or a translation did: reported as the subscription's terminal error
        let terminalErrorOf (ex : exn) =
            logger.LogError (ex, "Error on subscription with Id = '{id}'", id)
            ServerError (id, problemDetailsOfObservableError maskUnexpectedErrors ex)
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
                        do! payloads.Translate event |> sendPayload cancellationToken
                    | NothingWaiting ->
                        do! sendInitialOnce ()
                        // Throws the failure of the source, once every event before it was sent
                        let! available = events.Reader.WaitToReadAsync cancellationToken
                        more <- available
                do! payloads.Final () |> sendPayload cancellationToken
                return Complete id
            with ex when not cancellationToken.IsCancellationRequested ->
                return terminalErrorOf ex
        }
        // Returns once the source has stopped, also when another thread has begun to unsubscribe it after an overflow
        let stopSource () : Task = task {
            unsubscribe ()
            if overflow.Task.IsCompleted then
                do! unsubscribeOnOverflow
        }
        // Ends the operation of a cancelled worker for a client that has to get its result all the same
        let endCancelled (lastMessage : ServerMessage) : Task = task {
            try
                if not resultToken.IsCancellationRequested then
                    let mutable lastMessage = lastMessage
                    try
                        do! sendInitialOnce ()
                    with ex when not resultToken.IsCancellationRequested ->
                        lastMessage <- terminalErrorOf ex
                    // Clients run the operations that have not ended again once they have connected again, a mutation included
                    let! queueMessage = prepareMessage resultToken lastMessage
                    queueMessage ()
            with :? OperationCanceledException when resultToken.IsCancellationRequested ->
                ()
            // Not once the source has stopped, for which the client is not kept waiting
            resultQueued.TrySetResult () |> ignore
        }
        let mutable queueLastMessage = ignore
        try
            try
                let! lastMessage = deliver ()
                // Nothing reads the events of the source any more, and the last message may wait long for room. The source of
                // a subscription that a translation has failed for would go on producing them all that time
                do! stopSource ()
                let! queueMessage = prepareMessage resultToken lastMessage
                queueLastMessage <- queueMessage
            with
            | ex when not cancellationToken.IsCancellationRequested -> logger.LogError (ex, "Ending subscription with Id = '{id}' failed", id)
            | :? OperationCanceledException -> do! endCancelled (Complete id)
            // Something failed just as the worker was cancelled
            | ex -> do! endCancelled (terminalErrorOf ex)
            // Before the end is reported, so the id is freed only once the source has stopped. A cancelled worker has not stopped it yet
            do! stopSource ()
        finally
            // Reported before the last message is queued, so the client can use the id again as soon as it receives that message
            inbox.TryWrite (SubscriptionEnded (id, generation))
            |> ignore
            queueLastMessage ()
            resultQueued.TrySetResult () |> ignore
    }
