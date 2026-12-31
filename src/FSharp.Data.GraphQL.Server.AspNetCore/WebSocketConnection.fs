namespace FSharp.Data.GraphQL.Server.AspNetCore

open System
open System.Collections.Generic
open System.Diagnostics
open System.Net.WebSockets
open System.Reactive.Disposables
open System.Text.Json
open System.Text.Json.Serialization
open System.Threading
open System.Threading.Channels
open System.Threading.Tasks
open Microsoft.AspNetCore.Authentication
open Microsoft.AspNetCore.Http
open Microsoft.Extensions.DependencyInjection
open Microsoft.Extensions.Logging

open FsToolkit.ErrorHandling

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Execution
open FSharp.Data.GraphQL.Shared
open FSharp.Data.GraphQL.Shared.WebSockets
open FSharp.Data.GraphQL.Server.AspNetCore.ErrorMasking
open FSharp.Data.GraphQL.Server.AspNetCore.ObservableErrorHandling
open FSharp.Data.GraphQL.Server.AspNetCore.ClientMessagePatterns

/// <summary>The bounds of the queues between the loops of a <c>graphql-transport-ws</c> connection, and of the time it takes to end.</summary>
module internal WebSocketConnectionLimits =

    /// <summary>
    /// How many received client messages may wait for the control loop of a connection.
    /// </summary>
    /// <remarks>
    /// The control loop handles one message at a time, executing a query or mutation to its end before the next one, so a client can send faster than
    /// its messages are handled. Once this many are waiting, the reader waits for room instead of reading from the socket, and TCP flow control slows
    /// the client down; a connection never holds more than this many messages, plus the one the reader waits to queue and the one being handled. The
    /// messages wait as their bytes and are deserialized one at a time when handled, so the value leaves room for a client starting a burst of
    /// subscriptions at once, while bounding what waits to 17 messages of at most <see cref="GraphQLTransportWSOptions.MaxReceiveMessageSize"/> bytes.
    /// </remarks>
    [<Literal>]
    let IncomingMessageQueueCapacity = 16

    /// <summary>
    /// How many bytes of messages may wait for a client to read them before the connection produces no more of them.
    /// </summary>
    /// <remarks>
    /// Once this much waits, the control loop starts no operation and the subscription workers send no event until the client reads on. A client that
    /// reads slowly thus gets everything, and one that does not read, while it keeps sending pings or requests, cannot make the connection hold every
    /// pong and every result for it. The connection of a client that never reads on stays open until the client leaves or the application stops, unless
    /// the application sets <see cref="Microsoft.AspNetCore.Builder.WebSocketOptions.KeepAliveTimeout"/>, which ends it, or nothing can show any more
    /// whether the client has left: see <see cref="StalledClientTimeout"/>.
    /// </remarks>
    [<Literal>]
    let OutgoingQueueByteLimit = 1024 * 1024

    /// <summary>
    /// How many bytes of a message are sent to the client at once: a larger message is sent in fragments of this size.
    /// </summary>
    /// <remarks>
    /// The client receives the fragments as one message. Every fragment the socket takes shows that the client reads, which is what
    /// <see cref="StalledClientTimeout"/> waits for, whereas a whole message is taken only once the client has taken all of it: a large result over a
    /// slow network could take longer than that, although the client reads all the time. The value is small enough for any network that works at all
    /// to take a fragment in that time, and large enough for the few bytes of a frame header to cost nothing.
    /// </remarks>
    [<Literal>]
    let SendFragmentSize = 64 * 1024

    /// <summary>
    /// How many events of a subscription may wait to be sent before the subscription ends with an error.
    /// </summary>
    /// <remarks>
    /// The source of a subscription cannot wait for one client, since others may share it, so the events wait in memory while they come faster than the
    /// client reads. The value leaves room for a burst of them. A deferred result has no such limit, since it ends once everything the query asked for is
    /// delivered. The updates of a <c>@live</c> field, which come with the deferred results, have none either, although they do not end.
    /// </remarks>
    [<Literal>]
    let SubscriptionEventQueueCapacity = 65536

    /// <summary>
    /// How long a client may take to read what still waits for it once its connection ends, and then to answer the close, before the socket is aborted.
    /// </summary>
    let GracefulCloseTimeout = TimeSpan.FromSeconds 5.0

    /// <summary>
    /// How long a client may take nothing of what waits for it, while the connection does not read from its socket, before the socket is aborted.
    /// </summary>
    /// <remarks>
    /// <para>
    /// Only a read shows that a client has left, and the reader does not read while <see cref="IncomingMessageQueueCapacity"/> messages wait for the
    /// control loop, nor after a message over the size limit. When the control loop then waits for the client to make room for a message, as
    /// <see cref="OutgoingQueueByteLimit"/> bytes wait for it already, the connection of a client that has left without reading them would never end.
    /// </para>
    /// <para>
    /// The time starts again with every fragment of a message that the client takes (see <see cref="SendFragmentSize"/>), and the time that an
    /// operation runs does not count, so a client that reads slowly still gets everything, however large a result is. The value leaves time for one
    /// fragment over a slow network, or for a device that is asleep for a moment.
    /// </para>
    /// </remarks>
    let StalledClientTimeout = TimeSpan.FromMinutes 2.0

    /// <summary>
    /// How long a connection waits before it looks at the clock again, until its authentication expires or it has been idle for too long.
    /// </summary>
    /// <remarks>
    /// A timer cannot wait for the 50 days that a cookie may be valid for, and does not notice when the clock is set or the computer was asleep.
    /// </remarks>
    let ClockCheckInterval = TimeSpan.FromMinutes 1.0

    /// <summary>
    /// How long an operation waits for the subscriptions that its client has completed to stop, counted from the last time the client completed one.
    /// </summary>
    /// <remarks>
    /// The control loop handles no other message meanwhile, not even a ping, and a source may take any time to stop, or never do. So the operation
    /// is refused once every one of these subscriptions has had this time. As the time does not start again with the operation, the next ones are
    /// refused at once. The value is far more than a source needs that only has to unsubscribe, and short enough for a client that waits for a pong.
    /// </remarks>
    let SubscriptionStopTimeout = TimeSpan.FromSeconds 5.0

    /// <summary>
    /// How long a timer has to wait for what is left of a time: no longer than <see cref="ClockCheckInterval"/>, and rounded up to the milliseconds
    /// that a timer counts in, as it would end at once for less than one.
    /// </summary>
    let nextClockCheck (remaining : TimeSpan) = TimeSpan.FromMilliseconds (ceil (min remaining ClockCheckInterval).TotalMilliseconds)

/// The latest of the timestamps that several threads record, in whatever order they do.
type internal LatestTimestamp
    /// <param name="initial">The timestamp to start with.</param>
    (initial : int64) =

    let mutable latest = initial

    /// The latest timestamp recorded so far.
    member _.Value = Volatile.Read &latest

    /// Keeps the timestamp, unless a later one is recorded already.
    member _.Record (timestamp : int64) =
        let mutable current = Volatile.Read &latest
        while timestamp > current do
            let found = Interlocked.CompareExchange (&latest, timestamp, current)
            current <- if found = current then timestamp else found

/// What the control loop of a connection found in one of its queues.
[<Struct>]
type private NextConnectionEvent =
    /// The event is handled next.
    | ToHandle of event : ConnectionEvent
    /// The queue holds no event.
    | NoEventWaiting

/// How the wait of the control loop of a connection for the next client message has ended.
[<Struct>]
type private WaitForClientMessage =
    /// A message waits to be handled.
    | MessageWaiting
    /// The client can send no more messages.
    | ClientLeft
    /// The client has sent nothing for as long as it may, and none of its operations has run in that time.
    | ClientIdle

/// <summary>
/// One <c>graphql-transport-ws</c> connection: the connection handshake, then three loops that each own one piece of state and talk through channels.
/// </summary>
/// <remarks>
/// <list type="bullet">
/// <item><description>The reader loop is the only reader of the socket; it queues the bytes of every client message for the control loop, waiting
/// for room while <see cref="WebSocketConnectionLimits.IncomingMessageQueueCapacity"/> messages are already queued, and stops at the first message
/// over the size limit, since the connection is closed on it.</description></item>
/// <item><description>The control loop is the only owner of the subscription registry; it deserializes and handles the client messages, executes
/// requests, starts and cancels subscription workers, and queues messages for the sender, closing the connection on a message that is not a valid
/// protocol message. The ends the workers report are handled before every client message, whose id they may free.</description></item>
/// <item><description>The sender loop is the only writer of the socket, including its close. The messages wait for it serialized, and while
/// <see cref="WebSocketConnectionLimits.OutgoingQueueByteLimit"/> bytes of them do, the control loop and the subscription workers wait for room for the
/// next one.</description></item>
/// </list>
/// A connection whose authentication expires ends as one whose application stops does, apart from its close code.
/// The loops only share channels, so no lock is needed anywhere. No wait for room outlives the connection: the queue the reader waits on is completed
/// once the control loop stops, the workers wait with a token of the connection, and once the client left, or the connection is ending, the sends are
/// cancelled when the client does not read in time what is left for it, on which the sender aborts the socket and drops whatever waits for it. So are
/// the sends to a client that takes nothing for a long time while the reader does not read either, as nothing would show that it has left.
/// </remarks>
type internal GraphQLWebSocketConnection<'Root>
    /// <param name="httpContext">The HTTP context of the request the socket was accepted from.</param>
    /// <param name="socket">The accepted socket.</param>
    /// <param name="options">The GraphQL options of the application.</param>
    /// <param name="serviceProvider">The services of the application, for the custom ping handler.</param>
    /// <param name="logger">The logger of the middleware.</param>
    /// <param name="timeProvider">The clock that tells when the authentication of the client expires, and for how long the client is idle.</param>
    /// <param name="gracefulCloseTimeout">
    /// How long the client may take to read what still waits for it once the connection ends, and then to answer the close.
    /// </param>
    /// <param name="stalledClientTimeout">
    /// How long the client may take nothing of what waits for it while the connection does not read from the socket.
    /// </param>
    /// <param name="connectionToken">Cancelled when the request is aborted or the application stops.</param>
    (
        httpContext : HttpContext,
        socket : WebSocket,
        options : GraphQLOptions<'Root>,
        serviceProvider : IServiceProvider,
        logger : ILogger,
        timeProvider : TimeProvider,
        gracefulCloseTimeout : TimeSpan,
        stalledClientTimeout : TimeSpan,
        connectionToken : CancellationToken
    ) =

    static let channelOptions () =
        UnboundedChannelOptions (SingleReader = true, SingleWriter = false, AllowSynchronousContinuations = false)

    // The client messages, from the reader loop to the control loop. Bounded, so that a client sending faster than the
    // control loop handles its messages cannot make the connection queue them without limit: the reader waits for room.
    // It is completed in two cases: by the reader, once the client can send no more, and by the connection, after its control
    // loop has stopped. The latter fails a write that the reader is waiting on, which would otherwise wait forever.
    let inbox =
        Channel.CreateBounded<ConnectionEvent>(
            BoundedChannelOptions (
                WebSocketConnectionLimits.IncomingMessageQueueCapacity,
                FullMode = BoundedChannelFullMode.Wait,
                SingleReader = true,
                SingleWriter = false,
                AllowSynchronousContinuations = false
            )
        )
    // The ends the subscription workers report. Unbounded, since a worker must never wait to report its end: the shutdown
    // awaits every worker without reading this queue. Never holds more than one end per worker in the registry.
    let workerEnds = Channel.CreateUnbounded<ConnectionEvent>(channelOptions ())

    // Cancelled when the client does not read in time what is left for it once it left, or the connection is ending, and when
    // the client is given up on: the sender loop then aborts the socket, and with it the reader, and drops the rest, so nothing
    // waits for room any longer
    let sendCancellation = new CancellationTokenSource ()
    let limitSends () = sendCancellation.CancelAfter gracefulCloseTimeout

    // Cancelled when the connection has to end: with the request, the application or the authentication of the client
    let lifetime = CancellationTokenSource.CreateLinkedTokenSource connectionToken
    let lifetimeToken = lifetime.Token
    // When the authentication of the client expires, and the wait that ends the lifetime then. Both are set when the client is accepted
    let mutable authenticationExpires : DateTimeOffset voption = ValueNone
    let mutable expiration = Task.CompletedTask
    // Whether that time has come. It stays so when the clock is set back, as the connection may be ending because of it already
    [<VolatileField>]
    let mutable hasExpired = false

    /// Whether the authentication of the client has expired. The clock may tell it before the wait for that time has ended: a wait does not notice
    /// at once that the clock was set or that the computer was asleep
    let isExpired () =
        if
            authenticationExpires
            |> ValueOption.exists (fun expires -> expires <= timeProvider.GetUtcNow ())
        then
            hasExpired <- true
        hasExpired

    /// Whether the connection has to end, so that nothing more may be started for the client
    let mayNotBeServed () = lifetimeToken.IsCancellationRequested || isExpired ()

    let outbound =
        SenderQueue (options.SerializerOptions, WebSocketConnectionLimits.OutgoingQueueByteLimit, options.MaskUnexpectedErrors, logger)
    let reader =
        WebSocketMessageReader (
            socket,
            options.SerializerOptions,
            options.RequestLimits,
            options.ReadBufferSize,
            options.WebsocketOptions.MaxReceiveMessageSize,
            logger
        )
    let sender = WebSocketMessageSender (socket, WebSocketConnectionLimits.SendFragmentSize, gracefulCloseTimeout, logger)
    // Whether the reader loop reads from the socket, which is what shows that the client has left. It does not while it waits for
    // room in the inbox, nor after a message over the size limit. Written by the reader loop alone
    [<VolatileField>]
    let mutable isReading = true

    // Owned by the control loop alone: the running workers by generation, and the id each client-visible
    // subscription currently maps to. A generation outlives its id's registration when the client completes the
    // subscription and reuses the id before the cancelled worker has ended.
    let workers = Dictionary<int, SubscriptionHandle>()
    let active = Dictionary<SubscriptionId, int>()
    let mutable nextGeneration = 0
    // When the client has last completed a subscription that ran, as a timestamp of the time provider
    let mutable lastCompletionAt = timeProvider.GetTimestamp ()
    // When the last worker has ended, as a timestamp of the time provider. Written by the workers, which may record their times in another order than
    // they took them in, and read by the control loop
    let lastWorkerEnd = LatestTimestamp (timeProvider.GetTimestamp ())

    /// Waits until the client has made the room that the control loop waits for. The control loop takes no message from the inbox
    /// meanwhile, so the reader may have to wait too, and then nothing shows whether the client has left: one that takes nothing
    /// for the whole time is given up on, as if it had. A fragment of a message counts, so that a client that takes a large one slowly is not.
    let waitForClient (room : Task) : Task = task {
        let waitStarted = Stopwatch.GetTimestamp ()
        // Once the sends are cancelled, the sender drops what waits, which makes the room
        while not room.IsCompleted && not sendCancellation.IsCancellationRequested do
            // Counted from the last fragment the client has taken, or from the start of this wait
            let idle = Stopwatch.GetElapsedTime (max waitStarted sender.LastFragmentSentAt)
            if idle >= stalledClientTimeout && not isReading then
                logger.LogWarning (
                    "Aborting the WebSocket of a client that has taken nothing of what waits for it for {timeout}",
                    stalledClientTimeout
                )
                sendCancellation.Cancel ()
            else
                // A reader that reads shows whether the client has left, so the client gets another whole time then. Rounded up
                // to the milliseconds that the wait counts in, as a shorter one would end at once
                let remaining = if idle < stalledClientTimeout then stalledClientTimeout - idle else stalledClientTimeout
                try
                    do! room.WaitAsync (TimeSpan.FromMilliseconds (ceil remaining.TotalMilliseconds))
                with :? TimeoutException ->
                    ()
        do! room
    }

    /// Queues a message of the control loop once there is room for it. The wait does not end with the connection, so that the
    /// client still gets the result of the operation in progress, but from then on it only has a limited time to make room.
    let send (message : ServerMessage) : Task = task {
        let preparation = outbound.PrepareAsync CancellationToken.None message
        // Most messages find room at once, and then there is no wait to limit
        if not preparation.IsCompleted then
            use _ = lifetimeToken.Register limitSends
            do! waitForClient preparation
        let! queueMessage = preparation
        queueMessage ()
    }

    /// <summary>Queues the close of the socket with a close code of the protocol, after everything that is queued already.</summary>
    /// <param name="code">The close code, one of <see cref="CustomWebSocketStatus"/> or of <see cref="WebSocketCloseStatus"/>.</param>
    /// <param name="description">The reason the client gets with the code.</param>
    let closeWith (code : int) (description : string) = outbound.Close (enum<WebSocketCloseStatus> code, description)

    /// <summary>
    /// Queues the close of the socket with <see cref="WebSocketCloseStatus.NormalClosure"/>, after everything that is queued already.
    /// </summary>
    let closeNormally () = outbound.Close (WebSocketCloseStatus.NormalClosure, "Normal Closure")

    let logMessageReceived (optionalPayload : 'Payload voption) (messageName : string) =
        if logger.IsEnabled LogLevel.Trace then
            match optionalPayload with
            | ValueSome payload -> logger.LogTrace ($"{messageName} with payload\n{{messageAddendum}}", payload)
            | ValueNone -> logger.LogTrace messageName

    let getInputContext () = httpContext.RequestServices.GetRequiredService<IInputExecutionContext>()

    /// Prepares a message of a worker as the sender queue does. When the clock tells before the timer does that the authentication has expired, the
    /// connection ends here, and the worker with it, so that the client gets no more events
    let prepareWorkerMessage (cancellationToken : CancellationToken) (message : ServerMessage) : Task<unit -> unit> = task {
        let endWhenExpired () =
            if isExpired () then
                lifetime.Cancel ()
        endWhenExpired ()
        let! queueMessage = outbound.PrepareAsync cancellationToken message
        return fun () ->
            // The message may have waited for room until then. A cancelled worker queues nothing
            endWhenExpired ()
            queueMessage ()
    }

    /// Starts a worker for a subscription whose id is free, registering it under a fresh generation. The worker gives the permit of the
    /// operation back once it ends. When the connection ends, an operation that has a result still gets its client that result, and its end.
    let startWorker
        (hasResult : bool)
        (permit : IDisposable)
        (id : SubscriptionId)
        (source : IObservable<'T>)
        (payloads : ISubscriptionPayloads<'T>)
        (maxWaitingEvents : int voption)
        =
        let generation = nextGeneration
        nextGeneration <- nextGeneration + 1
        // Cancelled when the client completes the subscription, or once the connection no longer waits for the results
        let cancellation = new CancellationTokenSource ()
        let worker =
            SubscriptionWorker<'T>(
                id,
                generation,
                source,
                payloads,
                maxWaitingEvents,
                prepareWorkerMessage,
                workerEnds.Writer,
                options.MaskUnexpectedErrors,
                logger
            )
        let run : Task = task {
            use stop = CancellationTokenSource.CreateLinkedTokenSource (cancellation.Token, lifetimeToken)
            let resultToken = if hasResult then cancellation.Token else stop.Token
            try
                do! worker.RunAsync (stop.Token, resultToken)
            finally
                permit.Dispose ()
                lastWorkerEnd.Record (timeProvider.GetTimestamp ())
        }
        active[id] <- generation
        // Registered in the same synchronous stretch as the start, so a worker that ends synchronously only queues
        // its end: the control loop processes it after this registration
        workers[generation] <- {
            Id = id
            Generation = generation
            Cancellation = cancellation
            Worker = run
            Result = if hasResult then worker.ResultQueued else Task.CompletedTask
        }

    /// Closes the connection of a client that starts an operation with the id of one that still runs
    let closeOnUsedId (id : SubscriptionId) =
        logger.LogWarning ("Subscriber for Id = '{id}' already exists", id)
        closeWith CustomWebSocketStatus.SubscriberAlreadyExists $"Subscriber for Id = '{id}' already exists"

    /// Answers a request over a limit with the error of its operation, so that the others go on; returns whether the connection
    /// keeps running
    let rejectSubscribe (id : SubscriptionId) (error : GQLProblemDetails) : Task<bool> = task {
        if active.ContainsKey id then
            closeOnUsedId id
            return false
        else
            logger.LogWarning ("The operation with Id = '{id}' is rejected: {reason}", id, error.Message)
            do! send (ServerError (id, [ error ]))
            return true
    }

    /// Logs the messages of the errors of an operation at the debug level, with a template that has the id, the number of the errors and
    /// their list. Their exceptions are left out: those of unexpected errors are logged where the errors are masked, and logging them here
    /// too would repeat each of them with its stack trace
    let logErrors (template : string) (id : SubscriptionId) (errors : GQLProblemDetails list) =
        if not errors.IsEmpty && logger.IsEnabled LogLevel.Debug then
            logger.LogDebug (template, id, errors.Length, ErrorFormatting.formatErrors errors)

    let logExecutionErrors = logErrors "The operation with id '{id}' produced {count} execution error(s):\n{errors}"

    /// Removes the worker that has reported its end, and frees the id of its subscription unless a newer one has it already.
    let removeWorker (id : SubscriptionId) (generation : int) : Task = task {
        match workers.TryGetValue generation with
        | true, handle ->
            workers.Remove generation |> ignore
            // The worker queues its last message right after it reports its end, and has nothing else left to wait for. The
            // id is freed only after that, so no message of a subscription that takes it can go first
            try
                do! handle.Worker
            with ex ->
                logger.LogError (ex, "The worker of the subscription with Id = '{id}' did not stop cleanly", id)
            handle.Cancellation.Dispose ()
        | false, _ -> ()
        match active.TryGetValue id with
        | true, current when current = generation -> active.Remove id |> ignore
        | _ -> () // The id was already re-used by a newer subscription
    }

    /// Waits until the next worker ends, and removes it. Returns false when none does although all the subscriptions that the client has completed
    /// have had their time to stop.
    let waitForStoppingWorker () : Task<bool> = task {
        let remaining = WebSocketConnectionLimits.SubscriptionStopTimeout - timeProvider.GetElapsedTime lastCompletionAt
        use timer = new CancellationTokenSource (max TimeSpan.Zero remaining, timeProvider)
        use cancellation = CancellationTokenSource.CreateLinkedTokenSource (lifetimeToken, timer.Token)
        try
            let! _ = workerEnds.Reader.WaitToReadAsync cancellation.Token
            ()
        with :? OperationCanceledException when not lifetimeToken.IsCancellationRequested ->
            ()
        match workerEnds.Reader.TryRead () with
        | true, SubscriptionEnded (id, generation) ->
            do! removeWorker id generation
            return true
        | _ -> return false
    }

    /// Waits while as many workers run as operations may; returns whether there is room for another one. Some of the workers belong to subscriptions
    /// that the client has completed. It is not refused another operation for them right away, but it must not start operations faster than these
    /// workers stop, or any number of them could run.
    let waitForWorkerRoom () : Task<bool> = task {
        let mutable isInTime = true
        while isInTime && workers.Count >= options.WebsocketOptions.MaxActiveOperations do
            let! hasStopped = waitForStoppingWorker ()
            isInTime <- hasStopped
        return isInTime
    }

    /// Takes a permit for an operation from the rate limiter of the application; returns what gives it back, or nothing when there is none.
    let tryTakePermit () : IDisposable voption =
        match options.WebsocketOptions.OperationRateLimiter with
        | ValueNone -> ValueSome Disposable.Empty
        | ValueSome limiter ->
            // Not waited for: the control loop could not handle the message meanwhile that completes a subscription and gives its permit back
            let lease = limiter.AttemptAcquire httpContext
            if lease.IsAcquired then
                ValueSome (lease :> IDisposable)
            else
                lease.Dispose ()
                ValueNone

    /// Takes a permit for an operation as above, waiting only for the subscriptions that the client has completed: a client that replaces one with
    /// another is not refused because the first one has not given its permit back yet. Returns the exception of a limiter that fails.
    let takePermit () : Task<Result<IDisposable voption, exn>> = task {
        try
            match tryTakePermit () with
            | ValueNone when workers.Count > active.Count ->
                // Asked only once more, when all of them have stopped or had their time, and not after each one: where limiters are chained, every
                // refusal may count in those that come before the one that refuses
                let mutable isInTime = true
                while isInTime && workers.Count > active.Count do
                    let! hasStopped = waitForStoppingWorker ()
                    isInTime <- hasStopped
                // The events of other subscriptions may have taken the room meanwhile. Waited for without a permit, which a client that does not
                // read would keep from others
                do! waitForClient (outbound.WaitForRoomAsync lifetimeToken)
                return Ok (tryTakePermit ())
            | permit -> return Ok permit
        with ex when not lifetimeToken.IsCancellationRequested ->
            return Error ex
    }

    /// Answers an operation that has failed outside of its fields with an error message.
    let reportFailure (id : SubscriptionId) (ex : exn) : Task = task {
        logger.LogError (ex, "Unexpected error during subscription with id '{id}'", id)
        do! send (ServerError (id, problemDetailsOfObservableError options.MaskUnexpectedErrors ex))
    }

    /// Executes an operation and sends its result, or starts a worker that does. The permit is given back when the operation ends.
    let execute (id : SubscriptionId) (query : GQLRequestContent) (permit : IDisposable) : Task = task {
        let mutable isTakenByWorker = false
        try
            try
                let operationName = query.OperationName |> Skippable.toValueOption
                let variables = query.Variables |> Skippable.toValueOption
                let root = options.RootFactory httpContext
                let! executionResult =
                    options.SchemaExecutor.AsyncExecute (
                        query.Query,
                        getInputContext,
                        root,
                        ?variables = variables,
                        ?operationName = operationName
                    )
                match executionResult.Content with
                | Direct (data, errors) ->
                    // An execution result, whose data is null when a non-null root field failed during execution;
                    // still a result, so it is sent as Next + Complete like any other, not as the terminal Error
                    logExecutionErrors id errors
                    do! send (Next (id, SubscriptionExecutionResult.Create (data, errors)))
                    // The graphql-transport-ws protocol requires Complete after the single Next of a query or mutation
                    do! send (Complete id)
                | RequestError problemDetails ->
                    logErrors "The operation with id '{id}' was rejected with {count} request error(s):\n{errors}" id problemDetails
                    // The request was rejected before execution, so it is not a result: the protocol requires it to be
                    // sent as the terminal Error message instead of a Next followed by Complete, or a client would
                    // read it as a successful result with null data. The sender queue masks the errors that unexpected
                    // exceptions caused, as it does those of every other message
                    do! send (ServerError (id, problemDetails))
                | Deferred (data, errors, events) ->
                    logExecutionErrors id errors
                    // The operation may end before the errors are sent, so they are masked, and their exceptions logged, right away
                    let errors = maskErrors options.MaskUnexpectedErrors logger errors
                    let events = events |> Observable.map (maskDeferredEvent options.MaskUnexpectedErrors logger)
                    let payloads = DeferredPayloads (logger, data, errors) :> ISubscriptionPayloads<_>
                    // The connection ends, so what is deferred is not delivered. The client still gets the result of what has run, as it does without
                    // a deferred part: it would not know otherwise that its mutation has had an effect
                    if mayNotBeServed () then
                        match payloads.Initial () with
                        | ValueSome initial -> do! send (Next (id, initial))
                        | ValueNone -> ()
                        // Clients run the operations that are not complete again once they have connected again, a mutation included
                        do! send (Complete id)
                    else
                        startWorker true permit id events payloads ValueNone
                        isTakenByWorker <- true
                | Stream events ->
                    if not (mayNotBeServed ()) then
                        let events = events |> Observable.map (maskSubscriptionEvent options.MaskUnexpectedErrors logger)
                        startWorker false permit id events (StreamPayloads logger) (ValueSome WebSocketConnectionLimits.SubscriptionEventQueueCapacity)
                        isTakenByWorker <- true
            with ex ->
                do! reportFailure id ex
        finally
            if not isTakenByWorker then
                permit.Dispose ()
    }

    let subscribe (id : SubscriptionId) (query : GQLRequestContent) : Task<bool> = task {
        logger.LogTrace ($"{nameof Subscribe}. Id = '{{messageId}}'", id)
        let maxActiveOperations = options.WebsocketOptions.MaxActiveOperations
        let limitReached () = $"The connection already runs %d{maxActiveOperations} operations, which is the most it may run at once"
        if active.ContainsKey id then
            closeOnUsedId id
            return false
        // Before the limit, as a client whose authentication has expired has to be told that instead
        elif mayNotBeServed () then
            return false
        elif active.Count >= maxActiveOperations then
            return! rejectSubscribe id (GQLProblemDetails.Create (limitReached ()))
        else
            let! hasWorkerRoom = waitForWorkerRoom ()
            // No operation is started for a client that does not read what waits for it. Asked for last, as the events of other subscriptions may
            // take the room while the operation waits for one to stop
            do! waitForClient (outbound.WaitForRoomAsync lifetimeToken)
            // An operation that has waited behind another one, or for room or a permit, must not run once the client may not be served any
            // more, and one that is refused then must not keep the connection open either
            if mayNotBeServed () then
                return false
            elif not hasWorkerRoom then
                return! rejectSubscribe id (GQLProblemDetails.Create $"{limitReached ()}. Completed ones count until they have stopped")
            else
                match! takePermit () with
                | Ok (ValueSome permit) when mayNotBeServed () ->
                    permit.Dispose ()
                    return false
                | Ok (ValueSome permit) ->
                    do! execute id query permit
                    return not (mayNotBeServed ())
                | Ok ValueNone when mayNotBeServed () -> return false
                | Ok ValueNone -> return! rejectSubscribe id (GQLProblemDetails.Create "Too many operations. Try again later")
                | Error ex when mayNotBeServed () ->
                    // Logged all the same, or the failure of the limiter would go unnoticed
                    logger.LogError (ex, "The rate limiter failed for the operation with id '{id}'", id)
                    return false
                | Error ex ->
                    do! reportFailure id ex
                    return not (mayNotBeServed ())
    }

    /// Handles one client message; returns whether the connection keeps running.
    let handleClientMessage (message : ClientMessage) : Task<bool> = task {
        match message with
        | ConnectionInit _ ->
            // The payload may hold the credentials of the client, which do not belong in a log
            nameof ConnectionInit |> logMessageReceived ValueNone
            closeWith CustomWebSocketStatus.TooManyInitializationRequests "Too many initialization requests"
            return false
        | ClientPing payload ->
            nameof ClientPing |> logMessageReceived payload
            match options.WebsocketOptions.CustomPingHandler with
            | ValueSome handler ->
                let! customPayload = handler serviceProvider payload
                do! send (ServerPong customPayload)
            | ValueNone -> do! send (ServerPong payload)
            return true
        | ClientPong payload ->
            nameof ClientPong |> logMessageReceived payload
            return true
        | Subscribe (id, query) -> return! subscribe id query
        | RejectedSubscribe (id, error) -> return! rejectSubscribe id error
        | ClientComplete id ->
            logger.LogTrace ($"{nameof ClientComplete}. Id = '{{messageId}}'", id)
            match active.TryGetValue id with
            | true, generation ->
                // The worker sends nothing further, unsubscribes, and reports its end; the id is free right away
                active.Remove id |> ignore
                lastCompletionAt <- timeProvider.GetTimestamp ()
                workers[generation].Cancellation.Cancel()
            | false, _ -> ()
            return true
    }

    /// Handles one connection event; returns whether the connection keeps running.
    let handleEvent (event : ConnectionEvent) : Task<bool> = task {
        match event with
        | MessageReceived json ->
            match reader.Deserialize json with
            | Ok message -> return! handleClientMessage message
            | Error (InvalidMessage (code, explanation)) ->
                nameof InvalidMessage |> logMessageReceived ValueNone
                closeWith code explanation
                return false
        | ProtocolFailure (code, explanation) ->
            nameof InvalidMessage |> logMessageReceived ValueNone
            closeWith code explanation
            return false
        | SubscriptionEnded (id, generation) ->
            do! removeWorker id generation
            return true
    }

    /// Waits for the next client message, but no longer than the client may be idle. Throws once the lifetime of the connection has ended.
    let waitForClientMessage () : Task<WaitForClientMessage> = task {
        let available = inbox.Reader.WaitToReadAsync lifetimeToken
        match options.WebsocketOptions.IdleTimeout with
        | ValueSome idleTimeout when not available.IsCompleted ->
            let available = available.AsTask ()
            let waitStarted = timeProvider.GetTimestamp ()
            let mutable isIdle = false
            while not isIdle && not available.IsCompleted do
                // Asked for before the time of the last end, which a worker writes before it is completed
                let running =
                    workers.Values
                    |> Seq.map _.Worker
                    |> Seq.where (fun worker -> not worker.IsCompleted)
                    |> Seq.toArray
                if running.Length > 0 then
                    // The client is not idle before the last of them ends, so the clock does not matter until then
                    let! _ = Task.WhenAny [| available :> Task; yield! running |]
                    ()
                else
                    let idle = timeProvider.GetElapsedTime (max waitStarted lastWorkerEnd.Value)
                    if idle >= idleTimeout then
                        isIdle <- true
                    else
                        try
                            let wait = WebSocketConnectionLimits.nextClockCheck (idleTimeout - idle)
                            let! _ = available.WaitAsync (wait, timeProvider, CancellationToken.None)
                            ()
                        with :? TimeoutException ->
                            ()
            // A message may have come while the clock was asked, and the queue knows it before the wait for it does
            if isIdle && inbox.Reader.Count = 0 then
                logger.LogInformation ("Closing the connection of a client that has been idle for {timeout}", idleTimeout)
                return ClientIdle
            else
                let! isMessage = available
                return if isMessage then MessageWaiting else ClientLeft
        | _ ->
            let! isMessage = available
            return if isMessage then MessageWaiting else ClientLeft
    }

    /// Processes connection events until the client leaves or a protocol failure closes the connection. Throws once the
    /// connection is cancelled.
    let controlLoop () : Task = task {
        let readNext (events : ChannelReader<ConnectionEvent>) =
            match events.TryRead () with
            | true, event -> ToHandle event
            | false, _ -> NoEventWaiting
        let mutable running = true
        while running do
            match! waitForClientMessage () with
            | ClientLeft -> running <- false
            | ClientIdle ->
                // A client whose authentication has expired meanwhile is told that at the end instead, as it has to authenticate again
                if not (isExpired ()) then
                    outbound.Close (WebSocketCloseStatus.NormalClosure, "Idle timeout")
                running <- false
            | MessageWaiting ->
                // A worker's end only updates the registry, which nothing but a client message or the shutdown reads,
                // so the ends are not waited for: every end reported so far is handled before the next client message,
                // whose id it may free, and the shutdown awaits every worker anyway
                let mutable reconciling = true
                while running && reconciling do
                    match readNext workerEnds.Reader with
                    | ToHandle workerEnd ->
                        let! keepRunning = handleEvent workerEnd
                        running <- keepRunning
                    | NoEventWaiting -> reconciling <- false
                if running then
                    match readNext inbox.Reader with
                    | ToHandle event ->
                        let! keepRunning = handleEvent event
                        running <- keepRunning
                    | NoEventWaiting -> ()
    }

    /// Reads client messages into the inbox until the socket can deliver no more, or the client sent a message over the
    /// size limit.
    let readLoop () : Task = backgroundTask {
        try
            try
                while isReading && socket |> WebSocketStates.isOpen do
                    let! receivedMessage = reader.ReceiveAsync ()
                    match receivedMessage with
                    | InvalidReceivedMessage (code, explanation) ->
                        // Only a message over the size limit fails here: the control loop closes the connection on it, so
                        // nothing the client sends afterwards needs buffering
                        isReading <- false
                        do! inbox.Writer.WriteAsync (ProtocolFailure (code, explanation))
                    | EmptyReceivedMessage -> logger.LogTrace ("WebSocket received empty message! State = '{socketState}'", socket.State)
                    | ReceivedClientMessage json ->
                        let message = MessageReceived json
                        if not (inbox.Writer.TryWrite message) then
                            // The inbox is full: the socket is not read while the message waits, which slows the client down
                            isReading <- false
                            do! inbox.Writer.WriteAsync message
                            isReading <- true
            with ex ->
                logger.LogDebug (ex, "Receiving from the WebSocket ended")
        finally
            inbox.Writer.TryComplete () |> ignore
            // The client left: a send it no longer takes must not keep the control loop waiting for room. After a message over
            // the size limit it is still there, and gets the answers to its earlier messages first, however long they take, as
            // long as it reads them
            if isReading then
                limitSends ()
    }

    /// Awaits the pending receive after a close was queued: it returns once the close handshake completed, or fails
    /// once the socket was aborted.
    let awaitReceiveAfterClose (receiveTask : Task<Result<ClientMessage voption, ClientMessageProtocolFailure>>) : Task = task {
        try
            let! _ = receiveTask
            ()
        with ex ->
            logger.LogDebug (ex, "Receiving ended after the connection was closed")
    }

    /// Reads when the authentication of the handshake expires, if the connection has to end then
    let readHandshakeExpiration () : DateTimeOffset voption =
        if options.WebsocketOptions.CloseOnAuthenticationExpiration then
            httpContext.Features.Get<IAuthenticateResultFeature> ()
            |> ValueOption.ofObj
            |> ValueOption.bind (fun feature -> ValueOption.ofObj feature.AuthenticateResult)
            |> ValueOption.bind (fun result -> ValueOption.ofObj result.Properties)
            |> ValueOption.bind (fun properties -> ValueOption.ofNullable properties.ExpiresUtc)
        else
            ValueNone

    /// Ends the lifetime of the connection at the given time, unless the connection has ended before
    let endLifetimeAt (expires : DateTimeOffset) : Task = task {
        try
            let mutable remaining = expires - timeProvider.GetUtcNow ()
            while remaining > TimeSpan.Zero do
                do! Task.Delay (WebSocketConnectionLimits.nextClockCheck remaining, timeProvider, lifetimeToken)
                remaining <- expires - timeProvider.GetUtcNow ()
            hasExpired <- true
            logger.LogInformation "Closing the connection, since the authentication of its client has expired"
            lifetime.Cancel ()
        with :? OperationCanceledException ->
            ()
    }

    /// Queues the close that tells the client that its authentication has expired
    let closeExpired () = closeWith CustomWebSocketStatus.Forbidden "Authentication expired"

    /// Lets the application decide about the client that has sent ConnectionInit, and tells the client the decision; returns whether the
    /// client may go on
    let acceptClient (payload : JsonDocument voption) : Task<bool> = task {
        /// Acknowledges the client, unless its authentication has expired already
        let acknowledge (expires : DateTimeOffset voption) (payload : JsonDocument voption) : Task<bool> = task {
            authenticationExpires <- expires
            if isExpired () then
                closeExpired ()
                return false
            else
                expires |> ValueOption.iter (fun expires -> expiration <- endLifetimeAt expires)
                logger.LogDebug ($"Valid {nameof ConnectionInit} received! Responding with ACK!")
                do! send (ConnectionAck payload)
                return true
        }

        // Before the handler runs: ASP.NET Core drops the result of the authentication as soon as the handler sets the user of the context
        let handshakeExpires = readHandshakeExpiration ()
        let! decision = task {
            match options.WebsocketOptions.ConnectionInitHandler with
            | ValueNone -> return ValueSome (ConnectionInitResult.Accepted ValueNone)
            | ValueSome handler ->
                // A client that has nothing to say may send null as well as leave the payload out
                let payload = payload |> ValueOption.filter (fun payload -> payload.RootElement.ValueKind <> JsonValueKind.Null)
                try
                    // Awaited to its end even when the connection ends meanwhile: the server may reuse the HTTP context for another
                    // request after this one, whose user a handler left behind would replace
                    let! decision = handler lifetimeToken httpContext payload
                    return ValueSome decision
                with ex when not lifetimeToken.IsCancellationRequested ->
                    logger.LogError (ex, $"The handler of {nameof ConnectionInit} failed")
                    return ValueNone
        }
        match decision with
        | ValueSome (ConnectionInitResult.Accepted payload) -> return! acknowledge handshakeExpires payload
        | ValueSome (ConnectionInitResult.AcceptedUntil (expires, payload)) ->
            // The client may be authenticated by the handshake as well, and stays only as long as both hold
            let expires =
                match handshakeExpires with
                | ValueSome handshakeExpires -> min expires handshakeExpires
                | ValueNone -> expires
            return! acknowledge (ValueSome expires) payload
        | ValueSome (ConnectionInitResult.Rejected reason) ->
            logger.LogInformation ("The client is rejected: {reason}", reason)
            closeWith CustomWebSocketStatus.Forbidden reason
            return false
        | ValueNone ->
            // Nobody has accepted the client, so it must not go on. It is not told what has failed
            closeWith (int WebSocketCloseStatus.InternalServerError) "Internal server error"
            return false
    }

    /// The connection handshake: the client must send ConnectionInit within the configured timeout.
    let initialize () : Task<bool> = task {
        logger.LogDebug ($"Waiting for {nameof ConnectionInit}...")
        let receiveTask = reader.ReceiveMessageAsync ()
        use delayCancellation = CancellationTokenSource.CreateLinkedTokenSource lifetimeToken
        let timeout = Task.Delay (options.WebsocketOptions.ConnectionInitTimeout, delayCancellation.Token)
        let! completed = Task.WhenAny (receiveTask, timeout)
        if obj.ReferenceEquals (completed, timeout) then
            if lifetimeToken.IsCancellationRequested then
                closeNormally ()
            else
                closeWith CustomWebSocketStatus.ConnectionTimeout "Connection initialization timeout"
            do! awaitReceiveAfterClose receiveTask
            return false
        else
            // A cancelled delay is not an unobserved fault
            delayCancellation.Cancel ()
            let! receivedMessage = receiveTask
            match receivedMessage with
            | ConnectionInitReceived payload -> return! acceptClient payload
            | SubscribeBeforeConnectionInit ->
                closeWith CustomWebSocketStatus.Unauthorized "Unauthorized"
                return false
            | InvalidConnectionInitMessage (code, explanation) ->
                closeWith code explanation
                return false
            | UnexpectedConnectionInitMessage ->
                closeNormally ()
                return false
    }

    /// Cancels every running subscription worker and waits for all of them to report their end.
    let shutdownWorkers () : Task = task {
        for handle in workers.Values do
            handle.Cancellation.Cancel ()
        try
            do! Task.WhenAll (workers.Values |> Seq.map _.Worker)
        with ex ->
            logger.LogError (ex, "A subscription worker of the connection did not stop cleanly")
        for handle in workers.Values do
            handle.Cancellation.Dispose ()
        workers.Clear ()
        active.Clear ()
    }

    /// Runs the connection until the client leaves, the connection is cancelled, or a protocol failure ends it.
    member _.RunAsync () : Task = task {
        // Started first: every close, including one during the handshake, goes through the sender
        let senderTask = sender.RunAsync (outbound.Reader, sendCancellation.Token)
        let mutable readerTask = Task.CompletedTask
        try
            let! initialized = initialize ()
            if initialized then
                readerTask <- readLoop ()
                do! controlLoop ()
                logger.LogTrace "Leaving the 'graphql-ws' connection loop..."
        with
        | :? OperationCanceledException when lifetimeToken.IsCancellationRequested ->
            logger.LogTrace "Leaving the 'graphql-ws' connection loop, since the connection was cancelled..."
        | ex ->
            // At this point, only something really weird must have happened. In order to avoid faulty state
            // scenarios and unimagined damages, the socket is closed without further ado.
            logger.LogError (ex, "Cannot handle a message; dropping a websocket connection")
        // Nothing reads the inbox any more: completing it fails a write the reader is waiting on for room, which would
        // otherwise never end, and makes the reader stop
        inbox.Writer.TryComplete () |> ignore
        // Cancels the workers, and ends the wait for the expiration, unless that is what has ended the connection
        lifetime.Cancel ()
        do! expiration
        // Not once the workers have stopped, since a source that is slow to stop would keep the client from learning that it has to authenticate
        // again. A cancelled worker queues nothing more than the result of its operation, so the client only has a limited time to read what waits
        // for it from here on
        if isExpired () then
            limitSends ()
            do! Task.WhenAll (workers.Values |> Seq.map _.Result)
            closeExpired ()
        // Workers are stopped before the sender queue is completed. One that has just reported its end may still find it
        // completed, but its last message would only follow the close, after which nothing is sent
        do! shutdownWorkers ()
        // Ignored by the sender when another close already went out
        closeNormally ()
        outbound.Complete ()
        // A client that reads still gets what waits for it, and then the close. Not cancelled at once when the connection is, since
        // that would turn every graceful close into an abort, but a client that does not read must not hold the connection either
        limitSends ()
        do! senderTask
        // Cannot hang: the sender closed or aborted the socket, which ends the pending receive, and the inbox is
        // completed, which ends a pending write
        do! readerTask
        lifetime.Dispose ()
        sendCancellation.Dispose ()
    }
