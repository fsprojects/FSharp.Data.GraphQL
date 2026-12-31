module internal FSharp.Data.GraphQL.Tests.AspNetCore.WebSocketConnectionTests.Common

open System
open System.Collections.Concurrent
open System.Collections.Generic
open System.Diagnostics
open System.IO
open System.Net.WebSockets
open System.Reactive.Disposables
open System.Security.Claims
open System.Text
open System.Text.Json
open System.Text.Json.Serialization
open System.Threading
open System.Threading.Channels
open System.Threading.Tasks
open Microsoft.AspNetCore.Http
open Microsoft.Extensions.DependencyInjection
open Microsoft.Extensions.Hosting
open Microsoft.Extensions.Logging
open Microsoft.Extensions.Logging.Abstractions
open Microsoft.Extensions.Options
open Microsoft.Extensions.Time.Testing

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Server.AspNetCore
open FSharp.Data.GraphQL.Shared.WebSockets
open FSharp.Data.GraphQL.Tests.AspNetCore

// Drives GraphQLWebSocketConnection over a fake socket: the protocol handshake, close codes, queries, request
// errors, subscriptions, client-side completion, incremental delivery, the size limits of a message and of the members
// of a request, the bounded inbox and the bounded sender queue, without a hosted server.

let timeout = TimeSpan.FromSeconds 10.0

/// <summary>
/// A socket whose client side is scripted by the test: it sends what the test queues, records what the server sends, and can stop
/// reading or read slowly.
/// </summary>
type FakeWebSocket () =
    inherit WebSocket ()

    let incoming = Channel.CreateUnbounded<byte[] voption> ()
    let sent = Channel.CreateUnbounded<string> ()
    // The fragments of the message the server is sending, until the last one arrives
    let fragments = new MemoryStream ()
    let mutable state = WebSocketState.Open
    let mutable serverCloseStatus = ValueNone
    let mutable serverCloseReason : string | null = null
    let mutable remainder = ReadOnlyMemory<byte>.Empty
    // Written by the server's reader, read by the test
    let mutable deliveredBytes = 0L
    let mutable deliveredMessages = 0
    let mutable startedReceives = 0
    // Written by the server's sender, read by the test
    let mutable sentFrames = 0
    // Set while the client does not read: the sends wait for it
    let mutable sendGate : TaskCompletionSource voption = ValueNone
    let mutable waitingSends = 0
    // How many bytes of a send the client takes each time the gate is opened
    let mutable bytesPerRelease = Int32.MaxValue

    /// Sends a text message to the server, as one frame
    member _.EnqueueText (json : string) = incoming.Writer.TryWrite (ValueSome (Encoding.UTF8.GetBytes json)) |> ignore

    /// Sends a close frame to the server
    member _.EnqueueClose () = incoming.Writer.TryWrite ValueNone |> ignore

    /// Makes every later send wait, as for a client that does not read, until the client reads again or the send is cancelled
    member _.BlockSends () = sendGate <- ValueSome (TaskCompletionSource TaskCreationOptions.RunContinuationsAsynchronously)

    /// Makes a send wait for as many releases as it has chunks of the given size, as for a client that takes only so many bytes at a time
    member _.TakeBytesPerRelease (bytes : int) = bytesPerRelease <- bytes

    /// Lets the waiting send and every later one through, as for a client that reads again
    member _.ResumeSends () =
        let gate = sendGate
        sendGate <- ValueNone
        gate |> ValueOption.iter _.SetResult()

    /// Lets the waiting send through, and makes the later ones wait, as for a client that reads slowly
    member this.ResumeOneSend () =
        let gate = sendGate
        this.BlockSends ()
        gate |> ValueOption.iter _.SetResult()

    /// Whether a send waits for the client to read
    member _.HasWaitingSend = Volatile.Read &waitingSends > 0

    /// The JSON of the messages the server has sent, each recorded as a whole once its last fragment has arrived
    member _.Sent = sent.Reader

    /// How many frames of messages the client has taken, one for every send of the server
    member _.SentFrames = Volatile.Read &sentFrames

    /// The status the server closed the socket with, or nothing while it has not
    member _.ServerCloseStatus : WebSocketCloseStatus voption = serverCloseStatus

    /// How many bytes of text frames the server has received so far
    member _.DeliveredBytes = Interlocked.Read &deliveredBytes

    /// How many whole text messages the server has received so far
    member _.DeliveredMessages = Volatile.Read &deliveredMessages

    /// How many times the server has asked for the next frame of the client so far, which it does once it has queued the message before
    member _.StartedReceives = Volatile.Read &startedReceives

    /// The status the server closed the socket with; a close frame of the client does not change it
    override _.CloseStatus = serverCloseStatus |> ValueOption.toNullable

    /// The reason the server closed the socket with
    override _.CloseStatusDescription = serverCloseReason

    /// The state of the server's end of the socket
    override _.State = state

    /// The subprotocol of the middleware, as if the handshake had agreed on it
    override _.SubProtocol = GraphQLTransportWS.SubProtocol

    /// Drops the connection: the pending receive of the server fails once it has read what the client sent before
    override _.Abort () =
        state <- WebSocketState.Aborted
        incoming.Writer.TryComplete () |> ignore

    /// Records the close of the server and answers it the way a managed socket sees its client do, by completing the pending receive with
    /// a close frame. Fails for a reason that does not fit into a close frame
    override _.CloseAsync (status, reason, _) =
        // A managed socket sends nothing at all when the reason does not fit into a close frame
        if Encoding.UTF8.GetByteCount (nonNull reason) > 123 then
            raise (ArgumentException ("The reason is too long for a close frame", nameof reason))
        serverCloseStatus <- ValueSome status
        serverCloseReason <- reason
        match state with
        | WebSocketState.CloseReceived -> state <- WebSocketState.Closed
        | _ ->
            state <- WebSocketState.Closed
            // The client answers the close handshake
            incoming.Writer.TryWrite ValueNone |> ignore
        Task.CompletedTask

    /// Records the close of the server without an answer of the client
    override _.CloseOutputAsync (status, _, _) =
        serverCloseStatus <- ValueSome status
        state <- WebSocketState.CloseSent
        Task.CompletedTask

    /// Frees the fragments of a message that was not sent in full
    override _.Dispose () = fragments.Dispose ()

    /// Gives the server the next frame of the client, or as much of it as fits into the buffer and the rest with the next calls. Waits while
    /// the client has sent nothing, without regard to the cancellation token, and fails once the socket was aborted
    override _.ReceiveAsync (buffer : ArraySegment<byte>, _ : CancellationToken) : Task<WebSocketReceiveResult> = task {
        Interlocked.Increment &startedReceives |> ignore
        let deliver (bytes : ReadOnlyMemory<byte>) =
            let count = min bytes.Length buffer.Count
            bytes.Slice(0, count).CopyTo (Memory<byte> (buffer.Array, buffer.Offset, count))
            remainder <- bytes.Slice count
            Interlocked.Add (&deliveredBytes, int64 count) |> ignore
            if remainder.IsEmpty then
                Interlocked.Increment &deliveredMessages |> ignore
            WebSocketReceiveResult (count, WebSocketMessageType.Text, remainder.IsEmpty)

        if not remainder.IsEmpty then
            return deliver remainder
        else
            // Throws once the socket was aborted, as a real receive does
            match! incoming.Reader.ReadAsync () with
            | ValueNone ->
                if state = WebSocketState.Open then
                    state <- WebSocketState.CloseReceived
                return WebSocketReceiveResult (0, WebSocketMessageType.Close, true, Nullable WebSocketCloseStatus.NormalClosure, "closed")
            | ValueSome bytes -> return deliver (ReadOnlyMemory bytes)
    }

    /// Takes a fragment of a message from the server, once the client reads. Leaves the socket open when the send is cancelled: a managed
    /// socket aborts itself only if its own callback on the token runs before the send ends, and never when the token was cancelled before
    /// the send started
    override _.SendAsync (buffer : ArraySegment<byte>, _ : WebSocketMessageType, isLast : bool, cancellationToken : CancellationToken) : Task = task {
        cancellationToken.ThrowIfCancellationRequested ()
        // Once for the send, and once more for every chunk of it that the client takes after the first
        for _ in 0 .. (buffer.Count - 1) / bytesPerRelease do
            match sendGate with
            | ValueSome gate ->
                Interlocked.Increment &waitingSends |> ignore
                try
                    do! gate.Task.WaitAsync cancellationToken
                finally
                    Interlocked.Decrement &waitingSends |> ignore
            | ValueNone -> ()
        Interlocked.Increment &sentFrames |> ignore
        // The message is recorded as a whole, as the client receives it, once its last fragment has arrived
        fragments.Write (buffer.Array, buffer.Offset, buffer.Count)
        if isLast then
            sent.Writer.TryWrite (Encoding.UTF8.GetString (fragments.GetBuffer (), 0, int fragments.Length)) |> ignore
            fragments.SetLength 0L
    }

/// A connection that runs over a fake socket, with what a test needs to drive it
type Session = {
    /// The socket of the connection, through which the test acts as its client
    Socket : FakeWebSocket
    /// The options the connection runs with
    Options : GraphQLOptions<Root>
    /// The run of the connection, which ends with it
    Run : Task
    /// The scope of the services of the connection, disposed by the test
    Scope : IDisposable
}

/// A message of the server, as its client receives it
[<Struct>]
type ReceivedMessage = {
    /// The id of the subscription the message belongs to; the messages of the connection itself have none
    Id : string voption
    /// The type of the message in the protocol, such as "next"
    Type : string
    /// The payload, whose form depends on the type
    Payload : JsonElement voption
}

/// A clock that the test sets, and that shows what the connection waits for. A test that moves it on before the connection waits would only have
/// the wait start later
type ObservedClock () =
    inherit FakeTimeProvider ()

    let timers = ConcurrentDictionary<TimeSpan, int> ()

    /// Called whenever a timestamp was taken, before its taker gets it
    member val OnTimestamp : unit -> unit = ignore with get, set

    /// How far the clock was set forward, which neither its timers nor its timestamps notice
    member val SetForwardBy = TimeSpan.Zero with get, set

    /// How many timers were set so far to end after the time
    member _.TimersFor (dueTime : TimeSpan) =
        match timers.TryGetValue dueTime with
        | true, count -> count
        | false, _ -> 0

    override _.CreateTimer (callback, state, dueTime, period) =
        let timer = base.CreateTimer (callback, state, dueTime, period)
        timers.AddOrUpdate (dueTime, 1, (fun _ count -> count + 1)) |> ignore
        timer

    override this.GetUtcNow () = base.GetUtcNow () + this.SetForwardBy

    override this.GetTimestamp () =
        let timestamp = base.GetTimestamp ()
        this.OnTimestamp ()
        timestamp

/// How long a source waits for its test to let it stop. A test that has failed never does, and the source must not hold its thread forever then
let longestStop = TimeSpan.FromMinutes 1.0

/// The source of subscriptions that have no events, and stop only once the gate is open
type SlowlyStoppingSource (stopGate : ManualResetEventSlim) =

    let counters = obj ()
    let mutable started = 0
    let mutable running = 0
    let mutable mostAtOnce = 0

    /// How many subscriptions have started so far
    member _.Started = lock counters (fun () -> started)

    /// How many subscriptions there were at once at most, with those that were stopping
    member _.MostAtOnce = lock counters (fun () -> mostAtOnce)

    interface IObservable<obj> with

        member _.Subscribe _ =
            lock counters (fun () ->
                started <- started + 1
                running <- running + 1
                mostAtOnce <- max mostAtOnce running
            )
            Disposable.Create (fun () ->
                stopGate.Wait longestStop |> ignore
                lock counters (fun () -> running <- running - 1)
            )

/// The services of an application that executes requests with the given executor
let buildServices (executor : Executor<Root>) =
    let services = ServiceCollection ()
    services.AddLogging () |> ignore
    services.AddGraphQL<Root> (executor, (fun _ -> { RequestId = "test" })) |> ignore
    services.BuildServiceProvider ()

/// What the tests call a user that has not signed in
[<Literal>]
let Anonymous = "anonymous"

/// The user with the name
let userOf (name : string) = ClaimsPrincipal (ClaimsIdentity ([| Claim (ClaimTypes.Name, name) |], "Test"))

/// The name of the user of the request
let nameOfUser (context : HttpContext) =
    match context.User.Identity with
    | null -> Anonymous
    | identity -> identity.Name |> ValueOption.ofObj |> ValueOption.defaultValue Anonymous

/// Creates the middleware as an application does when it starts
let createMiddleware (configure : GraphQLTransportWSOptions -> GraphQLTransportWSOptions) : unit =
    use provider = buildServices TestSchema.executor
    let options = provider.GetRequiredService<IOptions<GraphQLOptions<Root>>>().Value
    let lifetime =
        { new IHostApplicationLifetime with
            member _.ApplicationStarted = CancellationToken.None
            member _.ApplicationStopping = CancellationToken.None
            member _.ApplicationStopped = CancellationToken.None
            member _.StopApplication () = () }
    GraphQLWebSocketMiddleware<Root> (
        RequestDelegate (fun _ -> Task.CompletedTask),
        lifetime,
        provider,
        NullLogger<GraphQLWebSocketMiddleware<Root>>.Instance,
        Options.Create { options with WebsocketOptions = configure options.WebsocketOptions }
    )
    |> ignore

let private startConnectionWithTimeouts
    (logger : ILogger)
    (timeProvider : TimeProvider)
    (connectionToken : CancellationToken)
    (gracefulCloseTimeout : TimeSpan)
    (stalledClientTimeout : TimeSpan)
    (executor : Executor<Root>)
    (configure : GraphQLOptions<Root> -> GraphQLOptions<Root>)
    =
    let scope = (buildServices executor).CreateScope()
    let serviceProvider = scope.ServiceProvider
    let httpContext = DefaultHttpContext (RequestServices = serviceProvider)
    serviceProvider.GetRequiredService<IHttpContextAccessor>().HttpContext <- httpContext
    let options = serviceProvider.GetRequiredService<IOptions<GraphQLOptions<Root>>>().Value |> configure
    let socket = new FakeWebSocket ()
    let connection =
        GraphQLWebSocketConnection<Root> (
            httpContext,
            socket,
            options,
            serviceProvider,
            logger,
            timeProvider,
            gracefulCloseTimeout,
            stalledClientTimeout,
            connectionToken
        )
    { Socket = socket; Options = options; Run = connection.RunAsync (); Scope = scope }

let startEndingConnectionWith
    (connectionToken : CancellationToken)
    (gracefulCloseTimeout : TimeSpan)
    (executor : Executor<Root>)
    (configure : GraphQLOptions<Root> -> GraphQLOptions<Root>)
    =
    startConnectionWithTimeouts
        NullLogger.Instance
        TimeProvider.System
        connectionToken
        gracefulCloseTimeout
        WebSocketConnectionLimits.StalledClientTimeout
        executor
        configure

/// Starts a connection that gives up on a client that takes nothing for the time, once nothing shows whether the client has left
let startConnectionForStalledClient (stalledClientTimeout : TimeSpan) (configure : GraphQLOptions<Root> -> GraphQLOptions<Root>) =
    startConnectionWithTimeouts
        NullLogger.Instance
        TimeProvider.System
        CancellationToken.None
        WebSocketConnectionLimits.GracefulCloseTimeout
        stalledClientTimeout
        TestSchema.executor
        configure

/// Starts a connection that executes requests with the executor and writes its log to the logger
let startConnectionLoggingWith (logger : ILogger) (executor : Executor<Root>) (configure : GraphQLOptions<Root> -> GraphQLOptions<Root>) =
    startConnectionWithTimeouts
        logger
        TimeProvider.System
        CancellationToken.None
        WebSocketConnectionLimits.GracefulCloseTimeout
        WebSocketConnectionLimits.StalledClientTimeout
        executor
        configure

/// Starts a connection that tells the time by the clock, which the test sets, executes operations with the executor and writes its log to the logger
let startConnectionLoggingWithClock
    (logger : ILogger)
    (clock : TimeProvider)
    (executor : Executor<Root>)
    (configure : GraphQLOptions<Root> -> GraphQLOptions<Root>)
    =
    startConnectionWithTimeouts
        logger
        clock
        CancellationToken.None
        WebSocketConnectionLimits.GracefulCloseTimeout
        WebSocketConnectionLimits.StalledClientTimeout
        executor
        configure

/// Starts a connection that ends when the token is cancelled, and tells the time by the clock, which the test sets
let startEndingConnectionWithClock
    (connectionToken : CancellationToken)
    (clock : TimeProvider)
    (executor : Executor<Root>)
    (configure : GraphQLOptions<Root> -> GraphQLOptions<Root>)
    =
    startConnectionWithTimeouts
        NullLogger.Instance
        clock
        connectionToken
        WebSocketConnectionLimits.GracefulCloseTimeout
        WebSocketConnectionLimits.StalledClientTimeout
        executor
        configure

/// Starts a connection that tells the time by the clock, which the test sets
let startConnectionWithClock (clock : TimeProvider) (executor : Executor<Root>) (configure : GraphQLOptions<Root> -> GraphQLOptions<Root>) =
    startEndingConnectionWithClock CancellationToken.None clock executor configure

/// Starts a connection that writes its log to the logger
let startConnectionLogging (logger : ILogger) (configure : GraphQLOptions<Root> -> GraphQLOptions<Root>) =
    startConnectionLoggingWith logger TestSchema.executor configure

let startConnectionWith (executor : Executor<Root>) (configure : GraphQLOptions<Root> -> GraphQLOptions<Root>) =
    startEndingConnectionWith CancellationToken.None WebSocketConnectionLimits.GracefulCloseTimeout executor configure

let startConnection (configure : GraphQLOptions<Root> -> GraphQLOptions<Root>) = startConnectionWith TestSchema.executor configure

let start () = startConnection id

/// Starts a connection that tells the time by the clock, which the test sets, and gives its client no more than the time to read what is left for it
let startConnectionWithCloseTimeout
    (gracefulCloseTimeout : TimeSpan)
    (clock : TimeProvider)
    (executor : Executor<Root>)
    (configure : GraphQLOptions<Root> -> GraphQLOptions<Root>)
    =
    startConnectionWithTimeouts
        NullLogger.Instance
        clock
        CancellationToken.None
        gracefulCloseTimeout
        WebSocketConnectionLimits.StalledClientTimeout
        executor
        configure

/// The options of the client. Those of the server do not fit, since they require every field of a record, and a message has no id or no
/// payload when it does not need one
let private clientSerializerOptions =
    let options = JsonSerializerOptions (PropertyNamingPolicy = JsonNamingPolicy.CamelCase)
    JsonFSharpOptions.Default().WithSkippableOptionFields(SkippableOptionFields.Always).AddToJsonSerializerOptions options
    options

/// Reads the JSON of a message as the client does
let deserializeMessage (json : string) = JsonSerializer.Deserialize<ReceivedMessage> (json, clientSerializerOptions)

/// Receives the next message of the server, failing once the timeout has passed
let receive (session : Session) : Task<ReceivedMessage> = task {
    use cancellation = new CancellationTokenSource (timeout)
    let! json = session.Socket.Sent.ReadAsync cancellation.Token
    return deserializeMessage json
}

let hasProperty (name : string) (element : JsonElement) =
    let mutable ignored = Unchecked.defaultof<JsonElement>
    element.TryGetProperty (name, &ignored)

let subscribe (session : Session) (id : string) (query : string) =
    session.Socket.EnqueueText (JsonSerializer.Serialize {| id = id; ``type`` = MessageTypes.Subscribe; payload = {| query = query |} |})

let subscribeToOperation (session : Session) (id : string) (operationName : string) (query : string) =
    let payload = {| query = query; operationName = operationName |}
    session.Socket.EnqueueText (JsonSerializer.Serialize {| id = id; ``type`` = MessageTypes.Subscribe; payload = payload |})

/// Sends a subscribe message with the JSON of its payload
let subscribeWithPayload (session : Session) (id : string) (payload : string) =
    session.Socket.EnqueueText $"""{{"id":"%s{id}","type":"subscribe","payload":%s{payload}}}"""

let initialize (session : Session) : Task = task {
    session.Socket.EnqueueText """{"type":"connection_init"}"""
    let! ack = receive session
    ack.Type |> equals MessageTypes.ConnectionAck
}

let closeFromClient (session : Session) : Task = task {
    session.Socket.EnqueueClose ()
    do! waitForTask timeout "The connection did not end after the client closed" session.Run
    do! session.Run
}

/// Receives the messages of one subscription up to and including its complete or error message
let receiveUntilTerminal (session : Session) (id : string) : Task<ReceivedMessage list> = task {
    let received = ResizeArray<ReceivedMessage> ()
    let mutable terminal = false
    while not terminal do
        let! message = receive session
        message.Id |> equals (ValueSome id)
        received.Add message
        match message.Type with
        | MessageTypes.Complete
        | MessageTypes.Error -> terminal <- true
        | _ -> ()
    return List.ofSeq received
}

/// A message of the given type and of exactly the given size in bytes, padded by its payload
let paddedMessage (messageType : string) (size : int) =
    let envelope = $$$"""{"type":"{{{messageType}}}","payload":{"pad":""}}"""
    // Pads between the quotes of the empty "pad" string
    envelope.Insert (envelope.Length - 3, String ('x', size - envelope.Length))

/// Polls the condition until it holds, failing with the message once the timeout has passed
let waitUntil (message : unit -> string) (condition : unit -> bool) : Task = task {
    let started = Stopwatch.StartNew ()
    while not (condition ()) do
        if started.Elapsed > timeout then
            fail (message ())
        do! Task.Delay 10
}

/// Moves the clock on by ten minutes at a time until the task ends, failing with the message once the timeout has passed. One move would not
/// do: a timer that is only set after it would wait for the next one
let advanceUntilEnd (clock : FakeTimeProvider) (message : string) (task : Task) : Task =
    (fun () ->
        clock.Advance (TimeSpan.FromMinutes 10.0)
        task.IsCompleted
    )
    |> waitUntil (fun () -> message)

/// Has the handler of connection_init decide about the client
let withConnectionInitHandler (handler : ConnectionInitHandler) (options : GraphQLOptions<Root>) = {
    options with
        WebsocketOptions = { options.WebsocketOptions with ConnectionInitHandler = ValueSome handler }
}

/// The extensions of an error with a value that the serializer cannot write, as an application may put one into them by mistake
let unserializableExtensions () = Dictionary<string, obj> (dict [ "handler", box typeof<Root> ], StringComparer.Ordinal)

/// Counts the operations that a connection executes
let countingOperations () =
    let operations = ref 0
    let configure (options : GraphQLOptions<Root>) = {
        options with
            RootFactory =
                fun context ->
                    Interlocked.Increment operations |> ignore
                    options.RootFactory context
    }
    struct (operations, configure)

/// Sends a ping and waits for its pong, which shows that the server has handled every message before it
let pingPong (session : Session) : Task = task {
    session.Socket.EnqueueText """{"type":"ping"}"""
    let! pong = receive session
    pong.Type |> equals MessageTypes.Pong
}

/// A ping handler that answers no ping until the returned gate is opened, keeping the control loop busy
let gatedPingHandler () =
    // Opening the gate must not run the control loop on the test's thread
    let gate = TaskCompletionSource TaskCreationOptions.RunContinuationsAsynchronously
    let handler : PingHandler = fun _ payload -> task {
        do! gate.Task
        return payload
    }
    struct (gate, handler)

/// Options with a size limit small enough to fall inside a message read in several frames
let withSizeLimit (limit : int) (options : GraphQLOptions<Root>) = {
    options with
        ReadBufferSize = 256
        WebsocketOptions = { options.WebsocketOptions with MaxReceiveMessageSize = limit }
}

let withPingHandler (handler : PingHandler) (options : GraphQLOptions<Root>) = {
    options with
        WebsocketOptions = { options.WebsocketOptions with CustomPingHandler = ValueSome handler }
}

/// A ping whose pong, of about the given size, carries its number
let numberedPing (number : int) (size : int) =
    $$$"""{"type":"ping","payload":{"number":{{{number}}},"pad":"{{{String ('x', size)}}}"}}"""

let numberOf (pong : ReceivedMessage) = (wantValueSome pong.Payload).GetProperty("number").GetInt32 ()

/// A ping handler that counts the pings it is called for
let countingPingHandler () =
    let pings = ref 0
    let handler : PingHandler = fun _ payload ->
        Interlocked.Increment pings |> ignore
        Task.FromResult payload
    struct (pings, handler)

/// The size of a pong of which the sender queue holds three, so that the control loop waits with the fourth one
let largePongSize = WebSocketConnectionLimits.OutgoingQueueByteLimit / 4

/// How many large pings are handled while the client does not read: those whose pongs the sender queue holds, and the one the
/// control loop waits with
let handledWithoutReading = 3 + 1
