module FSharp.Data.GraphQL.Tests.AspNetCore.WebSocketConnectionTests

open System
open System.IO
open System.Net.WebSockets
open System.Text
open System.Text.Json
open System.Threading
open System.Threading.Channels
open System.Threading.Tasks
open Microsoft.AspNetCore.Http
open Microsoft.Extensions.DependencyInjection
open Microsoft.Extensions.Hosting
open Microsoft.Extensions.Logging.Abstractions
open Microsoft.Extensions.Options
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Server.AspNetCore
open FSharp.Data.GraphQL.Shared
open FSharp.Data.GraphQL.Shared.WebSockets
open FSharp.Data.GraphQL.Tests.ParserTests.SyntaxErrorTests

// Drives GraphQLWebSocketConnection over a fake socket: the protocol handshake, close codes, queries, request
// errors, subscriptions, client-side completion, incremental delivery, the message size limit, the bounded inbox
// and the bounded sender queue, without a hosted server.

let private timeout = TimeSpan.FromSeconds 10.0

/// <summary>
/// A socket whose client side is scripted by the test: text frames and a close frame are queued for the server to
/// receive, every message the server sends is recorded once all its fragments have arrived, and a server-initiated
/// close is answered by the client the way a managed socket would, by completing the pending receive with a close frame.
/// </summary>
type private FakeWebSocket () =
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
    // Set while the client does not read: the sends wait for it
    let mutable sendGate : TaskCompletionSource voption = ValueNone
    let mutable waitingSends = 0
    // How many bytes of a send the client takes each time the gate is opened
    let mutable bytesPerRelease = Int32.MaxValue

    member _.EnqueueText (json : string) = incoming.Writer.TryWrite (ValueSome (Encoding.UTF8.GetBytes json)) |> ignore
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
    member _.EnqueueClose () = incoming.Writer.TryWrite ValueNone |> ignore
    member _.Sent = sent.Reader
    member _.ServerCloseStatus : WebSocketCloseStatus voption = serverCloseStatus
    /// How many bytes of text frames the server has received so far
    member _.DeliveredBytes = Interlocked.Read &deliveredBytes
    /// How many whole text messages the server has received so far
    member _.DeliveredMessages = Volatile.Read &deliveredMessages

    override _.CloseStatus = serverCloseStatus |> ValueOption.toNullable
    override _.CloseStatusDescription = serverCloseReason
    override _.State = state
    override _.SubProtocol = GraphQLTransportWS.SubProtocol

    override _.Abort () =
        state <- WebSocketState.Aborted
        incoming.Writer.TryComplete () |> ignore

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

    override _.CloseOutputAsync (status, _, _) =
        serverCloseStatus <- ValueSome status
        state <- WebSocketState.CloseSent
        Task.CompletedTask

    override _.Dispose () = fragments.Dispose ()

    override _.ReceiveAsync (buffer : ArraySegment<byte>, _ : CancellationToken) : Task<WebSocketReceiveResult> = task {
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

    // Leaves the socket open when the send is cancelled: a managed socket aborts itself only if its own callback on the token
    // runs before the send ends, and never when the token was cancelled before the send started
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
        // The message is recorded as a whole, as the client receives it, once its last fragment has arrived
        fragments.Write (buffer.Array, buffer.Offset, buffer.Count)
        if isLast then
            sent.Writer.TryWrite (Encoding.UTF8.GetString (fragments.GetBuffer (), 0, int fragments.Length)) |> ignore
            fragments.SetLength 0L
    }

type private Session = {
    Socket : FakeWebSocket
    Options : GraphQLOptions<Root>
    Run : Task
    Scope : IDisposable
}

/// The services of an application that executes requests with the given executor
let private buildServices (executor : Executor<Root>) =
    let services = ServiceCollection ()
    services.AddLogging () |> ignore
    services.AddGraphQL<Root> (executor, (fun _ -> { RequestId = "test" })) |> ignore
    services.BuildServiceProvider ()

let private startConnectionWithTimeouts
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
            NullLogger.Instance,
            gracefulCloseTimeout,
            stalledClientTimeout,
            connectionToken
        )
    { Socket = socket; Options = options; Run = connection.RunAsync (); Scope = scope }

let private startEndingConnectionWith
    (connectionToken : CancellationToken)
    (gracefulCloseTimeout : TimeSpan)
    (executor : Executor<Root>)
    (configure : GraphQLOptions<Root> -> GraphQLOptions<Root>)
    =
    startConnectionWithTimeouts connectionToken gracefulCloseTimeout WebSocketConnectionLimits.StalledClientTimeout executor configure

/// Starts a connection that gives up on a client that takes nothing for the time, once nothing shows whether the client has left
let private startConnectionForStalledClient (stalledClientTimeout : TimeSpan) (configure : GraphQLOptions<Root> -> GraphQLOptions<Root>) =
    startConnectionWithTimeouts
        CancellationToken.None
        WebSocketConnectionLimits.GracefulCloseTimeout
        stalledClientTimeout
        TestSchema.executor
        configure

let private startConnectionWith (executor : Executor<Root>) (configure : GraphQLOptions<Root> -> GraphQLOptions<Root>) =
    startEndingConnectionWith CancellationToken.None WebSocketConnectionLimits.GracefulCloseTimeout executor configure

let private startConnection (configure : GraphQLOptions<Root> -> GraphQLOptions<Root>) = startConnectionWith TestSchema.executor configure

let private start () = startConnection id

let private receive (session : Session) : Task<JsonDocument> = task {
    use cancellation = new CancellationTokenSource (timeout)
    let! json = session.Socket.Sent.ReadAsync cancellation.Token
    return JsonDocument.Parse json
}

let private typeOf (message : JsonDocument) = message.RootElement.GetProperty(MessageMembers.Type).GetString ()
let private idOf (message : JsonDocument) = message.RootElement.GetProperty(MessageMembers.Id).GetString ()
let private payloadOf (message : JsonDocument) = message.RootElement.GetProperty MessageMembers.Payload

let private hasProperty (name : string) (element : JsonElement) =
    let mutable ignored = Unchecked.defaultof<JsonElement>
    element.TryGetProperty (name, &ignored)

let private subscribe (session : Session) (id : string) (query : string) =
    session.Socket.EnqueueText (JsonSerializer.Serialize {| id = id; ``type`` = MessageTypes.Subscribe; payload = {| query = query |} |})

let private subscribeToOperation (session : Session) (id : string) (operationName : string) (query : string) =
    let payload = {| query = query; operationName = operationName |}
    session.Socket.EnqueueText (JsonSerializer.Serialize {| id = id; ``type`` = MessageTypes.Subscribe; payload = payload |})

/// Sends a subscribe message with the JSON of its payload
let private subscribeWithPayload (session : Session) (id : string) (payload : string) =
    session.Socket.EnqueueText $"""{{"id":"%s{id}","type":"subscribe","payload":%s{payload}}}"""

let private initialize (session : Session) : Task = task {
    session.Socket.EnqueueText """{"type":"connection_init"}"""
    use! ack = receive session
    typeOf ack |> equals MessageTypes.ConnectionAck
}

let private closeFromClient (session : Session) : Task = task {
    session.Socket.EnqueueClose ()
    do! waitForTask timeout "The connection did not end after the client closed" session.Run
    do! session.Run
}

/// Receives the messages of one subscription up to and including its complete or error message
let private receiveUntilTerminal (session : Session) (id : string) : Task<JsonDocument list> = task {
    let received = ResizeArray<JsonDocument> ()
    let mutable terminal = false
    while not terminal do
        let! message = receive session
        idOf message |> equals id
        received.Add message
        match typeOf message with
        | MessageTypes.Complete
        | MessageTypes.Error -> terminal <- true
        | _ -> ()
    return List.ofSeq received
}

/// A message of the given type and of exactly the given size in bytes, padded by its payload
let private paddedMessage (messageType : string) (size : int) =
    let envelope = $$$"""{"type":"{{{messageType}}}","payload":{"pad":""}}"""
    // Pads between the quotes of the empty "pad" string
    envelope.Insert (envelope.Length - 3, String ('x', size - envelope.Length))

/// Polls the condition until it holds, failing with the message once the timeout has passed
let private waitUntil (message : unit -> string) (condition : unit -> bool) : Task = task {
    let started = Diagnostics.Stopwatch.StartNew ()
    while not (condition ()) do
        if started.Elapsed > timeout then
            fail (message ())
        do! Task.Delay 10
}

/// A ping handler that answers no ping until the returned gate is opened, keeping the control loop busy
let private gatedPingHandler () =
    // Opening the gate must not run the control loop on the test's thread
    let gate = TaskCompletionSource TaskCreationOptions.RunContinuationsAsynchronously
    let handler : PingHandler = fun _ payload -> task {
        do! gate.Task
        return payload
    }
    struct (gate, handler)

[<Fact>]
let ``Connection is closed with 4408 when connection_init does not arrive in time`` () : Task = task {
    let session =
        startConnection (fun options -> {
            options with
                WebsocketOptions = { options.WebsocketOptions with ConnectionInitTimeout = TimeSpan.FromMilliseconds 100.0 }
        })
    use _ = session.Scope
    do! waitForTask timeout "The connection did not end after the initialization timeout" session.Run
    do! session.Run
    session.Socket.ServerCloseStatus |> equals (ValueSome (enum<WebSocketCloseStatus> CustomWebSocketStatus.ConnectionTimeout))
}

[<Fact>]
let ``Subscribe before connection_init closes the connection with 4401`` () : Task = task {
    let session = start ()
    use _ = session.Scope
    subscribe session "1" """{ hero(id: "1000") { name } }"""
    do! waitForTask timeout "The connection did not end after the unauthorized subscribe" session.Run
    do! session.Run
    session.Socket.ServerCloseStatus |> equals (ValueSome (enum<WebSocketCloseStatus> CustomWebSocketStatus.Unauthorized))
}

[<Fact>]
let ``A second connection_init closes the connection with 4429`` () : Task = task {
    let session = start ()
    use _ = session.Scope
    do! initialize session
    session.Socket.EnqueueText """{"type":"connection_init"}"""
    do! waitForTask timeout "The connection did not end after the second connection_init" session.Run
    do! session.Run
    session.Socket.ServerCloseStatus |> equals (ValueSome (enum<WebSocketCloseStatus> CustomWebSocketStatus.TooManyInitializationRequests))
}

[<Fact>]
let ``Client close ends the connection with a normal closure`` () : Task = task {
    let session = start ()
    use _ = session.Scope
    do! initialize session
    do! closeFromClient session
    session.Socket.ServerCloseStatus |> equals (ValueSome WebSocketCloseStatus.NormalClosure)
}

[<Fact>]
let ``Ping is answered with pong`` () : Task = task {
    let session = start ()
    use _ = session.Scope
    do! initialize session
    session.Socket.EnqueueText """{"type":"ping"}"""
    use! pong = receive session
    typeOf pong |> equals MessageTypes.Pong
    do! closeFromClient session
}

[<Fact>]
let ``A query is answered with next and complete`` () : Task = task {
    let session = start ()
    use _ = session.Scope
    do! initialize session
    subscribe session "1" """{ hero(id: "1000") { name } }"""
    let! messages = receiveUntilTerminal session "1"
    messages |> List.map typeOf |> equals [ MessageTypes.Next; MessageTypes.Complete ]
    (payloadOf messages.Head).GetProperty("data").GetProperty("hero").GetProperty("name").GetString ()
    |> equals "Luke Skywalker"
    do! closeFromClient session
}

[<Fact>]
let ``The operation that the payload names is the one that runs`` () : Task = task {
    let session = start ()
    use _ = session.Scope
    do! initialize session

    """query A { a: hero(id: "1000") { name } } query B { b: hero(id: "1001") { name } }"""
    |> subscribeToOperation session "1" "B"
    let! messages = receiveUntilTerminal session "1"

    messages |> List.map typeOf |> equals [ MessageTypes.Next; MessageTypes.Complete ]
    (payloadOf messages.Head).GetProperty("data").GetProperty("b").GetProperty("name").GetString ()
    |> equals "Darth Vader"

    do! closeFromClient session
}

[<Fact>]
let ``A name that no operation has is answered with an error message`` () : Task = task {
    let session = start ()
    use _ = session.Scope
    do! initialize session

    """query A { hero(id: "1000") { name } }"""
    |> subscribeToOperation session "1" "B"
    let! messages = receiveUntilTerminal session "1"

    let error = List.exactlyOne messages
    typeOf error |> equals MessageTypes.Error
    let payload = payloadOf error
    payload[0].GetProperty("message").GetString ()
    |> equals "The document has no operation named 'B'."

    do! closeFromClient session
}

[<Fact>]
let ``A request error is sent as an error message`` () : Task = task {
    let session = start ()
    use _ = session.Scope
    do! initialize session
    subscribe session "1" """{ hero(id: "1000") { nope } }"""
    let! messages = receiveUntilTerminal session "1"
    let error = List.exactlyOne messages
    typeOf error |> equals MessageTypes.Error
    let payload = payloadOf error
    payload.ValueKind |> equals JsonValueKind.Array
    Assert.Contains ("nope", payload[0].GetProperty("message").GetString ())
    do! closeFromClient session
}

[<Theory>]
[<ClassData(typeof<SyntaxErrorCases>)>]
let ``A syntax error is sent as an error message with its place`` (query : string, line : int, column : int) : Task = task {
    let session = start ()
    use _ = session.Scope
    do! initialize session

    query |> subscribe session "1"
    let! messages = receiveUntilTerminal session "1"

    let error = List.exactlyOne messages
    typeOf error |> equals MessageTypes.Error
    Assert.Single ((payloadOf error).EnumerateArray ())
    |> assertSyntaxErrorJson query line column

    do! closeFromClient session

    // The error is the last message of the operation: the protocol allows no complete after it
    let hasMore, message = session.Socket.Sent.TryRead ()
    Assert.False (hasMore, $"Expected no message after the error, but got: %s{message}")
}

[<Fact>]
let ``A duplicate subscription id closes the connection with 4409`` () : Task = task {
    let session = start ()
    use _ = session.Scope
    do! initialize session
    subscribe session "1" """subscription { watchMoon(id: "1") { id isMoon } }"""
    subscribe session "1" """subscription { watchMoon(id: "2") { id isMoon } }"""
    do! waitForTask timeout "The connection did not end after the duplicate subscription id" session.Run
    do! session.Run
    session.Socket.ServerCloseStatus |> equals (ValueSome (enum<WebSocketCloseStatus> CustomWebSocketStatus.SubscriberAlreadyExists))
}

[<Fact>]
let ``Client complete cancels the subscription and frees its id`` () : Task = task {
    let session = start ()
    use _ = session.Scope
    do! initialize session
    subscribe session "1" """subscription { watchMoon(id: "1") { id isMoon } }"""
    session.Socket.EnqueueText """{"id":"1","type":"complete"}"""
    subscribe session "1" """{ hero(id: "1000") { name } }"""
    let! messages = receiveUntilTerminal session "1"
    messages |> List.map typeOf |> equals [ MessageTypes.Next; MessageTypes.Complete ]
    do! closeFromClient session
}

[<Fact>]
let ``A query with defer delivers the incremental payloads then complete`` () : Task = task {
    let session = start ()
    use _ = session.Scope
    do! initialize session
    subscribe session "1" """{ hero(id: "1000") { name homePlanet @defer } }"""
    let! messages = receiveUntilTerminal session "1"
    messages
    |> List.map typeOf
    |> equals [ MessageTypes.Next; MessageTypes.Next; MessageTypes.Next; MessageTypes.Next; MessageTypes.Complete ]
    let payloads = messages |> List.filter (fun message -> typeOf message = MessageTypes.Next) |> List.map payloadOf
    let initial = List.head payloads
    Assert.True (initial.GetProperty("hasNext").GetBoolean (), "The initial payload must have hasNext true")
    initial.GetProperty("data").GetProperty("hero").GetProperty("homePlanet").ValueKind |> equals JsonValueKind.Null
    let final = List.last payloads
    Assert.False (final.GetProperty("hasNext").GetBoolean (), "The final payload must have hasNext false")
    Assert.False (hasProperty "data" final, "The final payload must not carry data")
    let delivered = payloads |> List.find (hasProperty "incremental")
    Assert.Contains ("Tatooine", (delivered.GetProperty("incremental")[0]).GetProperty("data").GetRawText ())
    do! closeFromClient session
}

[<Fact>]
let ``Closing the connection cancels a running subscription`` () : Task = task {
    let session = start ()
    use _ = session.Scope
    do! initialize session
    subscribe session "1" """subscription { watchMoon(id: "1") { id isMoon } }"""
    do! closeFromClient session
    session.Socket.ServerCloseStatus |> equals (ValueSome WebSocketCloseStatus.NormalClosure)
}

// The limits of the members of a request that the server keeps as JSON

let private requestLimit = 100

let private startWithRequestLimits () =
    startConnection (fun options -> { options with MaxVariablesSize = requestLimit; MaxExtensionsSize = requestLimit })

/// The payload of a request with a member that is an object of exactly the given size, and has the variable of the query
let private payloadWith (memberName : string) (size : int) =
    let build (padding : string) = $"""{{"id":"1000","padding":"%s{padding}"}}"""
    let value = build (String ('x', size - (build "").Length))
    let variables = if memberName = RequestMembers.Variables then "" else ""","variables":{"id":"1000"}"""
    $"""{{"query":"query ($id: String!) {{ hero(id: $id) {{ name }} }}"%s{variables},"%s{memberName}":%s{value}}}"""

[<Theory>]
[<InlineData(RequestMembers.Variables)>]
[<InlineData(RequestMembers.Extensions)>]
let ``A request over a limit gets an error message and the connection goes on`` (memberName : string) : Task = task {
    let session = startWithRequestLimits ()
    use _ = session.Scope
    do! initialize session

    payloadWith memberName (requestLimit + 1) |> subscribeWithPayload session "1"
    let! messages = receiveUntilTerminal session "1"

    let error = List.exactlyOne messages
    typeOf error |> equals MessageTypes.Error
    error
    |> payloadOf
    |> _.EnumerateArray()
    |> Assert.Single
    |> _.GetProperty("message")
    |> _.GetString()
    |> equals $"The '%s{memberName}' of the request exceed the maximum size of %d{requestLimit} bytes."

    // The id is free again, and a request of the largest size is executed
    payloadWith memberName requestLimit |> subscribeWithPayload session "1"
    let! messages = receiveUntilTerminal session "1"
    messages |> List.map typeOf |> equals [ MessageTypes.Next; MessageTypes.Complete ]

    do! closeFromClient session
}

[<Fact>]
let ``A request over a limit is recognized when the type of the message comes after it`` () : Task = task {
    let session = startWithRequestLimits ()
    use _ = session.Scope
    do! initialize session

    session.Socket.EnqueueText $"""{{"payload":%s{payloadWith RequestMembers.Variables (requestLimit + 1)},"id":"1","type":"subscribe"}}"""
    let! messages = receiveUntilTerminal session "1"

    messages |> List.map typeOf |> equals [ MessageTypes.Error ]
    do! closeFromClient session
}

[<Fact>]
let ``A request over a limit before connection_init closes the connection with 4401`` () : Task = task {
    let session = startWithRequestLimits ()
    use _ = session.Scope

    payloadWith RequestMembers.Variables (requestLimit + 1) |> subscribeWithPayload session "1"

    do! waitForTask timeout "The connection did not end after the unauthorized subscribe" session.Run
    do! session.Run
    session.Socket.ServerCloseStatus |> equals (ValueSome (enum<WebSocketCloseStatus> CustomWebSocketStatus.Unauthorized))
}

[<Fact>]
let ``A request over a limit with the id of a running subscription closes the connection with 4409`` () : Task = task {
    let session = startWithRequestLimits ()
    use _ = session.Scope
    do! initialize session

    subscribe session "1" """subscription { watchMoon(id: "1") { id isMoon } }"""
    payloadWith RequestMembers.Variables (requestLimit + 1) |> subscribeWithPayload session "1"

    do! waitForTask timeout "The connection did not end after the duplicate subscription id" session.Run
    do! session.Run
    session.Socket.ServerCloseStatus
    |> equals (ValueSome (enum<WebSocketCloseStatus> CustomWebSocketStatus.SubscriberAlreadyExists))
}

[<Fact>]
let ``The limits of a request do not apply to the payload of a ping`` () : Task = task {
    let session = startWithRequestLimits ()
    use _ = session.Scope
    do! initialize session

    let payload = payloadWith RequestMembers.Variables (requestLimit + 1)
    session.Socket.EnqueueText $"""{{"type":"ping","payload":%s{payload}}}"""
    use! pong = receive session

    typeOf pong |> equals MessageTypes.Pong
    pong |> payloadOf |> _.GetRawText() |> equals payload
    do! closeFromClient session
}

/// Options with a size limit small enough to fall inside a message read in several frames
let private withSizeLimit (limit : int) (options : GraphQLOptions<Root>) = {
    options with
        ReadBufferSize = 256
        WebsocketOptions = { options.WebsocketOptions with MaxReceiveMessageSize = limit }
}

let private withPingHandler (handler : PingHandler) (options : GraphQLOptions<Root>) = {
    options with
        WebsocketOptions = { options.WebsocketOptions with CustomPingHandler = ValueSome handler }
}

let private smallSizeLimit = 1024

[<Theory>]
[<InlineData 1>]
[<InlineData 0>]
let ``A message up to the maximum size is processed`` (bytesBelowLimit : int) : Task = task {
    let session = startConnection (withSizeLimit smallSizeLimit)
    use _ = session.Scope
    do! initialize session
    let ping = paddedMessage "ping" (smallSizeLimit - bytesBelowLimit)
    Encoding.UTF8.GetByteCount ping |> equals (smallSizeLimit - bytesBelowLimit)
    session.Socket.EnqueueText ping
    use! pong = receive session
    typeOf pong |> equals "pong"
    use sentPing = JsonDocument.Parse ping
    (payloadOf pong).GetProperty("pad").GetString ()
    |> equals ((payloadOf sentPing).GetProperty("pad").GetString ())
    do! closeFromClient session
    session.Socket.ServerCloseStatus |> equals (ValueSome WebSocketCloseStatus.NormalClosure)
}

[<Fact>]
let ``A message over the maximum size closes the connection with 1009 without being read in full`` () : Task = task {
    let session = startConnection (withSizeLimit smallSizeLimit)
    use _ = session.Scope
    do! initialize session
    let deliveredBefore = session.Socket.DeliveredBytes
    let size = 64 * 1024
    session.Socket.EnqueueText (paddedMessage "ping" size)
    do! waitForTask timeout "The connection did not end after a message over the size limit" session.Run
    do! session.Run
    session.Socket.ServerCloseStatus |> equals (ValueSome WebSocketCloseStatus.MessageTooBig)
    let read = session.Socket.DeliveredBytes - deliveredBefore
    // The server stops reading one byte past the limit instead of reading the whole message
    Assert.InRange (read, 0L, int64 smallSizeLimit + 1L)
    match session.Socket.Sent.TryRead () with
    | true, answer -> fail $"The message over the size limit was answered with %s{answer}"
    | false, _ -> ()
}

[<Fact>]
let ``A message over the default maximum size of 4 MiB closes the connection with 1009 without being read in full`` () : Task = task {
    let limit = 4 * 1024 * 1024
    let session = start ()
    use _ = session.Scope
    session.Options.WebsocketOptions.MaxReceiveMessageSize |> equals limit
    do! initialize session
    let deliveredBefore = session.Socket.DeliveredBytes
    session.Socket.EnqueueText (paddedMessage "ping" (limit + 4096))
    do! waitForTask timeout "The connection did not end after a message over the size limit" session.Run
    do! session.Run
    session.Socket.ServerCloseStatus |> equals (ValueSome WebSocketCloseStatus.MessageTooBig)
    let read = session.Socket.DeliveredBytes - deliveredBefore
    // The server stops reading one byte past the limit instead of reading the whole message
    Assert.InRange (read, 0L, int64 limit + 1L)
}

[<Fact>]
let ``A connection_init over the maximum size closes the connection with 1009`` () : Task = task {
    let session = startConnection (withSizeLimit smallSizeLimit)
    use _ = session.Scope
    session.Socket.EnqueueText (paddedMessage "connection_init" (smallSizeLimit + 1))
    do! waitForTask timeout "The connection did not end after a connection_init over the size limit" session.Run
    do! session.Run
    session.Socket.ServerCloseStatus |> equals (ValueSome WebSocketCloseStatus.MessageTooBig)
}

[<Theory>]
[<InlineData 0>]
[<InlineData(-1)>]
let ``A maximum message size that is not positive is rejected`` (maxMessageSize : int) =
    use socket = new FakeWebSocket ()
    let requestLimits : RequestLimits = {
        MaxVariablesSize = GraphQLOptionsDefaults.MaxVariablesSize
        MaxExtensionsSize = GraphQLOptionsDefaults.MaxExtensionsSize
    }
    let ex =
        Assert.Throws<ArgumentOutOfRangeException> (fun () ->
            WebSocketMessageReader (
                socket,
                serializerOptions,
                requestLimits,
                GraphQLOptionsDefaults.ReadBufferSize,
                maxMessageSize,
                NullLogger.Instance
            )
            |> ignore
        )
    ex.ParamName |> equals "maxMessageSize"

[<Fact>]
let ``The reader stops reading from the socket while the inbox is full`` () : Task = task {
    let capacity = WebSocketConnectionLimits.IncomingMessageQueueCapacity
    let struct (gate, handler) = gatedPingHandler ()
    // The client is not given up on, however long the server takes to handle a message: no message waits for the client
    let session = startConnectionForStalledClient (TimeSpan.FromMilliseconds 50.0) (withPingHandler handler)
    use _ = session.Scope
    do! initialize session
    let sent = capacity * 4
    for _ in 1..sent do
        session.Socket.EnqueueText """{"type":"ping"}"""
    // connection_init, the ping the control loop is busy with, the pings filling the inbox, and the one the reader waits to queue
    let readerWaiting = 1 + 1 + capacity + 1
    do!
        (fun () -> session.Socket.DeliveredMessages >= readerWaiting)
        |> waitUntil (fun () -> $"The server read only %d{session.Socket.DeliveredMessages} messages, fewer than the %d{readerWaiting} it can hold")
    // Whatever more the reader would read, it reads in this time: every message the client sent is already in the socket
    do! Task.Delay 200
    let read = session.Socket.DeliveredMessages
    // The server stops reading while its control loop is busy, however many messages the client has sent
    Assert.Equal (readerWaiting, read)
    // Once the control loop catches up, every message is read and answered: none was dropped
    gate.SetResult ()
    for _ in 1..sent do
        use! pong = receive session
        typeOf pong |> equals "pong"
    do! closeFromClient session
}

[<Fact>]
let ``The connection ends when its control loop stops while the reader waits for room in the inbox`` () : Task = task {
    let capacity = WebSocketConnectionLimits.IncomingMessageQueueCapacity
    let struct (gate, handler) = gatedPingHandler ()
    let session = startConnection (withPingHandler handler)
    use _ = session.Scope
    do! initialize session
    session.Socket.EnqueueText """{"type":"ping"}"""
    // Ends the control loop with 4429 once it gets to it, while the reader waits for room behind it
    session.Socket.EnqueueText """{"type":"connection_init"}"""
    for _ in 1 .. capacity * 2 do
        session.Socket.EnqueueText """{"type":"ping"}"""
    let readerWaiting = 1 + 1 + capacity + 1
    do!
        (fun () -> session.Socket.DeliveredMessages >= readerWaiting)
        |> waitUntil (fun () -> $"The server read only %d{session.Socket.DeliveredMessages} messages, fewer than the %d{readerWaiting} it can hold")
    gate.SetResult ()
    do! waitForTask timeout "The connection did not end after its control loop stopped while the reader was waiting for room in the inbox" session.Run
    do! session.Run
    session.Socket.ServerCloseStatus |> equals (ValueSome (enum<WebSocketCloseStatus> CustomWebSocketStatus.TooManyInitializationRequests))
}

/// A schema whose slow field resolves only once the test opens its gate
module private GatedTestSchema =

    open FSharp.Data.GraphQL
    open FSharp.Data.GraphQL.Types

    let slowGate = ref (TaskCompletionSource<string> TaskCreationOptions.RunContinuationsAsynchronously)

    let private slowValue () = async {
        let! value = Async.AwaitTask slowGate.Value.Task
        return Some value
    }

    let Query =
        Define.Object<Root> (
            name = "Query",
            fields = [
                Define.Field ("fast", StringType, (fun _ (_ : Root) -> "fast"))
                Define.AsyncField ("slow", Nullable StringType, (fun _ (_ : Root) -> slowValue ()))
            ]
        )

    let executor = Executor (Schema (Query) :> ISchema<Root>, [])

[<Fact>]
let ``The ids of subscriptions that ended while the inbox was full are free again`` () : Task = task {
    // The workers report their ends through a queue of their own, which the control loop reads before every client message:
    // reported through the full inbox, the ends would wait behind the messages of the client reusing the ids
    let count = 20
    let capacity = WebSocketConnectionLimits.IncomingMessageQueueCapacity
    let slow = TaskCompletionSource<string> TaskCreationOptions.RunContinuationsAsynchronously
    GatedTestSchema.slowGate.Value <- slow
    let struct (gate, handler) = gatedPingHandler ()
    let session = startConnectionWith GatedTestSchema.executor (withPingHandler handler)
    use _ = session.Scope
    do! initialize session
    for i in 1..count do
        subscribe session $"s{i}" "{ fast ... @defer { slow } }"
    for _ in 1..count do
        use! initial = receive session
        typeOf initial |> equals "next"
    // Blocks the control loop and fills its inbox
    for _ in 1 .. capacity + 2 do
        session.Socket.EnqueueText """{"type":"ping"}"""
    let readerWaiting = 1 + count + capacity + 2
    do!
        (fun () -> session.Socket.DeliveredMessages >= readerWaiting)
        |> waitUntil (fun () -> $"The server read only %d{session.Socket.DeliveredMessages} messages, fewer than the %d{readerWaiting} it can hold")
    // Every subscription ends while the control loop is blocked and its inbox is full
    slow.SetResult "slow"
    let mutable completed = 0
    while completed < count do
        use! message = receive session
        if typeOf message = "complete" then
            completed <- completed + 1
    gate.SetResult ()
    for _ in 1 .. capacity + 2 do
        use! pong = receive session
        typeOf pong |> equals "pong"
    // Every id the server completed can be used again
    for i in 1..count do
        subscribe session $"s{i}" "{ fast }"
    for i in 1..count do
        let! messages = receiveUntilTerminal session $"s{i}"
        messages |> List.map typeOf |> equals [ "next"; "complete" ]
    do! closeFromClient session
    session.Socket.ServerCloseStatus |> equals (ValueSome WebSocketCloseStatus.NormalClosure)
}

/// A ping whose pong, of about the given size, carries its number
let private numberedPing (number : int) (size : int) = $$$"""{"type":"ping","payload":{"number":{{{number}}},"pad":"{{{String ('x', size)}}}"}}"""

let private numberOf (pong : JsonDocument) = (payloadOf pong).GetProperty("number").GetInt32 ()

/// A ping handler that counts the pings it is called for
let private countingPingHandler () =
    let pings = ref 0
    let handler : PingHandler = fun _ payload ->
        Interlocked.Increment pings |> ignore
        Task.FromResult payload
    struct (pings, handler)

/// The size of a pong of which the sender queue holds three, so that the control loop waits with the fourth one
let private largePongSize = WebSocketConnectionLimits.OutgoingQueueByteLimit / 4

/// How many large pings are handled while the client does not read: those whose pongs the sender queue holds, and the one the
/// control loop waits with
let private handledWithoutReading = 3 + 1

/// How many large pings fill both queues of a connection, with as many left in its socket
let private pingsFillingQueues = WebSocketConnectionLimits.IncomingMessageQueueCapacity * 2

/// How many messages the server has read from the socket once both queues are full: connection_init, the pings it handled, the
/// pings filling the inbox, and the one the reader waits to queue
let private readWithFullQueues = 1 + handledWithoutReading + WebSocketConnectionLimits.IncomingMessageQueueCapacity + 1

/// Sends large pings without reading the pongs until both queues are full, so that the server does not read from the socket either
let private fillQueues (session : Session) : Task = task {
    session.Socket.BlockSends ()
    for number in 1..pingsFillingQueues do
        session.Socket.EnqueueText (numberedPing number largePongSize)
    do!
        (fun () -> session.Socket.DeliveredMessages >= readWithFullQueues)
        |> waitUntil (fun () ->
            $"The server read only %d{session.Socket.DeliveredMessages} messages, fewer than the %d{readWithFullQueues} it can hold"
        )
}

/// Receives the pongs of every ping that filled the queues, in the order of the pings
let private receiveNumberedPongs (session : Session) : Task = task {
    let answered = ResizeArray<int> ()
    for _ in 1..pingsFillingQueues do
        use! pong = receive session
        answered.Add (numberOf pong)
    Assert.Equal<int> ([| 1..pingsFillingQueues |], answered)
}

[<Fact>]
let ``The server handles no more messages while its client does not read, and answers all of them once it does`` () : Task = task {
    let struct (pings, handler) = countingPingHandler ()
    let session = startConnection (withPingHandler handler)
    use _ = session.Scope
    do! initialize session

    do! fillQueues session
    // Whatever more the server would handle or read, it does in this time: every ping is already in the socket
    do! Task.Delay 200
    Assert.Equal (handledWithoutReading, pings.Value)
    Assert.Equal (readWithFullQueues, session.Socket.DeliveredMessages)
    Assert.Equal (WebSocketState.Open, session.Socket.State)

    session.Socket.ResumeSends ()
    do! receiveNumberedPongs session
    do! closeFromClient session
    Assert.Equal (ValueSome WebSocketCloseStatus.NormalClosure, session.Socket.ServerCloseStatus)
}

[<Fact>]
let ``A client that leaves without reading once both queues are full has its connection aborted`` () : Task = task {
    let session = startConnectionForStalledClient (TimeSpan.FromMilliseconds 100.0) id
    use _ = session.Scope
    do! initialize session

    do! fillQueues session
    // The server does not read the close frame
    session.Socket.EnqueueClose ()

    do! session.Run.WaitAsync timeout
    Assert.Equal (WebSocketState.Aborted, session.Socket.State)
}

[<Fact>]
let ``A client that reads slowly gets everything, however long it takes, although the server does not read meanwhile`` () : Task = task {
    let stalledClientTimeout = TimeSpan.FromSeconds 2.0
    let session = startConnectionForStalledClient stalledClientTimeout id
    use _ = session.Scope
    do! initialize session

    do! fillQueues session
    // The client takes a message four times as often as it has to, until it has read for longer than it may take nothing
    for _ in 1..6 do
        do! Task.Delay (stalledClientTimeout / 4.0)
        do! (fun () -> session.Socket.HasWaitingSend) |> waitUntil (fun () -> "The server did not send the next pong")
        session.Socket.ResumeOneSend ()
    Assert.Equal (WebSocketState.Open, session.Socket.State)

    session.Socket.ResumeSends ()
    do! receiveNumberedPongs session
    do! closeFromClient session
    Assert.Equal (ValueSome WebSocketCloseStatus.NormalClosure, session.Socket.ServerCloseStatus)
}

[<Fact>]
let ``A client that takes one large message slowly is not given up on, as long as it takes a part of it in time`` () : Task = task {
    let stalledClientTimeout = TimeSpan.FromMilliseconds 500.0
    let session = startConnectionForStalledClient stalledClientTimeout id
    use _ = session.Scope
    do! initialize session

    // The pong of the first ping is over the limit, so that it takes all the room there is: the control loop waits with the next pong until
    // that one is sent, and the reader, once the inbox is full, reads no more
    session.Socket.BlockSends ()
    session.Socket.TakeBytesPerRelease WebSocketConnectionLimits.SendFragmentSize
    session.Socket.EnqueueText (numberedPing 1 WebSocketConnectionLimits.OutgoingQueueByteLimit)
    // The pong the control loop waits with, the pongs whose pings fill the inbox, and the ping the reader waits to queue
    let waitingPings = 1 + WebSocketConnectionLimits.IncomingMessageQueueCapacity + 1
    for number in 2 .. 1 + waitingPings do
        session.Socket.EnqueueText (numberedPing number 0)
    // connection_init, the first ping, and the others
    let readWithFullQueues = 1 + 1 + waitingPings
    do!
        (fun () -> session.Socket.DeliveredMessages >= readWithFullQueues)
        |> waitUntil (fun () ->
            $"The server read only %d{session.Socket.DeliveredMessages} messages, fewer than the %d{readWithFullQueues} it can hold"
        )

    // The client takes a part of the pong, one of the 64 KiB it may send at once, in a tenth of the time it is given to take anything. It takes
    // the whole pong for much longer than that time
    let largePong = receive session
    let started = Diagnostics.Stopwatch.StartNew ()
    while not largePong.IsCompleted do
        if started.Elapsed > timeout then
            fail "The client did not get the large pong in time"
        Assert.Equal (WebSocketState.Open, session.Socket.State)
        do! Task.Delay (stalledClientTimeout / 10.0)
        session.Socket.ResumeOneSend ()
    Assert.True (
        started.Elapsed > stalledClientTimeout,
        $"Expected the client to take the pong for longer than the %O{stalledClientTimeout} it is given to take anything, but it took %O{started.Elapsed}"
    )
    use! pong = largePong
    Assert.Equal (1, numberOf pong)

    session.Socket.ResumeSends ()
    for number in 2 .. 1 + waitingPings do
        use! pong = receive session
        Assert.Equal (number, numberOf pong)
    do! closeFromClient session
    Assert.Equal (ValueSome WebSocketCloseStatus.NormalClosure, session.Socket.ServerCloseStatus)
}

/// A schema whose fields make a result over the limit of what may wait for a client: one of them alone, the other as a list
module private LargeResultSchema =

    open FSharp.Data.GraphQL
    open FSharp.Data.GraphQL.Types

    let Large = String ('x', WebSocketConnectionLimits.OutgoingQueueByteLimit + 1024)
    let Parts = [ for _ in 1..8 -> String ('x', WebSocketConnectionLimits.OutgoingQueueByteLimit / 2) ]

    let Query =
        Define.Object<Root> (
            name = "Query",
            fields = [
                Define.Field ("large", StringType, (fun _ (_ : Root) -> Large))
                Define.Field ("parts", ListOf StringType, (fun _ (_ : Root) -> Parts))
            ]
        )

    let executor = Executor (Schema (Query) :> ISchema<Root>, [])

[<Fact>]
let ``A result over the limit of what may wait reaches a client that reads, together with the messages around it`` () : Task = task {
    let session = startConnectionWith LargeResultSchema.executor id
    use _ = session.Scope
    do! initialize session

    // The client takes a while to read, so that a pong waits when the result comes
    session.Socket.BlockSends ()
    session.Socket.EnqueueText """{"type":"ping"}"""
    subscribe session "large" "{ large }"
    session.Socket.EnqueueText """{"type":"ping"}"""
    do! (fun () -> session.Socket.HasWaitingSend) |> waitUntil (fun () -> "The server did not send the pong")

    // Then it reads everything
    session.Socket.ResumeSends ()
    use! pong = receive session
    use! next = receive session
    use! complete = receive session
    use! secondPong = receive session
    Assert.Equal<string> ([| "pong"; "next"; "complete"; "pong" |], [| pong; next; complete; secondPong |] |> Seq.map typeOf)
    let data = (payloadOf next).GetProperty "data"
    Assert.Equal (LargeResultSchema.Large.Length, data.GetProperty("large").GetString().Length)

    do! closeFromClient session
    Assert.Equal (ValueSome WebSocketCloseStatus.NormalClosure, session.Socket.ServerCloseStatus)
}

[<Fact>]
let ``A streamed result over the limit of what may wait reaches a client that reads as a whole`` () : Task = task {
    let session = startConnectionWith LargeResultSchema.executor id
    use _ = session.Scope
    do! initialize session

    session.Socket.BlockSends ()
    subscribe session "parts" "{ parts @stream }"
    do! (fun () -> session.Socket.HasWaitingSend) |> waitUntil (fun () -> "The server did not send the initial payload")
    // The items are resolved in this time, and there is no room for all of them
    do! Task.Delay 200

    session.Socket.ResumeSends ()
    let! messages = receiveUntilTerminal session "parts"
    let streamed =
        messages
        |> Seq.filter (fun message -> typeOf message = "next")
        |> Seq.map payloadOf
        |> Seq.filter (hasProperty "incremental")
        |> Seq.collect (fun payload -> payload.GetProperty("incremental").EnumerateArray ())
        |> Seq.collect (fun entry -> entry.GetProperty("items").EnumerateArray ())
        |> Seq.map (fun item -> item.GetString().Length)
    Assert.Equal<int> (LargeResultSchema.Parts |> Seq.map _.Length, streamed)
    Assert.Equal ("complete", messages |> List.last |> typeOf)
    do! closeFromClient session
}

[<Fact>]
let ``A connection that ends while its client does not read is aborted once the time for a graceful close has passed`` () : Task = task {
    use lifetime = new CancellationTokenSource ()
    let session = startEndingConnectionWith lifetime.Token (TimeSpan.FromMilliseconds 100.0) TestSchema.executor id
    use _ = session.Scope
    do! initialize session

    session.Socket.BlockSends ()
    session.Socket.EnqueueText """{"type":"ping"}"""
    do! (fun () -> session.Socket.HasWaitingSend) |> waitUntil (fun () -> "The server did not send the pong")

    lifetime.Cancel ()
    do! session.Run.WaitAsync timeout
    Assert.Equal (WebSocketState.Aborted, session.Socket.State)
}

[<Fact>]
let ``A connection that ends while its client still reads sends what waits and closes gracefully`` () : Task = task {
    use lifetime = new CancellationTokenSource ()
    let session = startEndingConnectionWith lifetime.Token timeout TestSchema.executor id
    use _ = session.Scope
    do! initialize session

    session.Socket.BlockSends ()
    session.Socket.EnqueueText """{"type":"ping"}"""
    do! (fun () -> session.Socket.HasWaitingSend) |> waitUntil (fun () -> "The server did not send the pong")

    lifetime.Cancel ()
    session.Socket.ResumeSends ()
    use! pong = receive session
    Assert.Equal ("pong", typeOf pong)
    do! session.Run.WaitAsync timeout
    Assert.Equal (ValueSome WebSocketCloseStatus.NormalClosure, session.Socket.ServerCloseStatus)
    Assert.Equal (WebSocketState.Closed, session.Socket.State)
}

[<Fact>]
let ``The message handled when the connection ends is still answered before the close`` () : Task = task {
    use lifetime = new CancellationTokenSource ()
    let handling = TaskCompletionSource TaskCreationOptions.RunContinuationsAsynchronously
    let struct (gate, answerOnceOpen) = gatedPingHandler ()
    let handler : PingHandler = fun services payload ->
        handling.SetResult ()
        answerOnceOpen services payload
    let session = startEndingConnectionWith lifetime.Token timeout TestSchema.executor (withPingHandler handler)
    use _ = session.Scope
    do! initialize session
    session.Socket.EnqueueText """{"type":"ping"}"""
    do! handling.Task.WaitAsync timeout

    lifetime.Cancel ()
    gate.SetResult ()
    use! pong = receive session
    Assert.Equal ("pong", typeOf pong)
    do! session.Run.WaitAsync timeout
    Assert.Equal (ValueSome WebSocketCloseStatus.NormalClosure, session.Socket.ServerCloseStatus)
}

[<Fact>]
let ``A connection that ends while the server waits for its client to read is aborted once the time for a graceful close has passed`` () : Task = task {
    use lifetime = new CancellationTokenSource ()
    let struct (pings, handler) = countingPingHandler ()
    let session = startEndingConnectionWith lifetime.Token (TimeSpan.FromMilliseconds 100.0) TestSchema.executor (withPingHandler handler)
    use _ = session.Scope
    do! initialize session

    session.Socket.BlockSends ()
    for number in 1..8 do
        session.Socket.EnqueueText (numberedPing number largePongSize)
    do! (fun () -> pings.Value = 4) |> waitUntil (fun () -> "The server did not handle the pings whose pongs may wait")

    lifetime.Cancel ()
    do! session.Run.WaitAsync timeout
    Assert.Equal (WebSocketState.Aborted, session.Socket.State)
    Assert.Equal (4, pings.Value)
}

[<Fact>]
let ``What a client sent before it left without reading is still handled`` () : Task = task {
    let struct (pings, handler) = countingPingHandler ()
    let session =
        startEndingConnectionWith CancellationToken.None (TimeSpan.FromMilliseconds 100.0) TestSchema.executor (withPingHandler handler)
    use _ = session.Scope
    do! initialize session

    session.Socket.BlockSends ()
    for number in 1..8 do
        session.Socket.EnqueueText (numberedPing number largePongSize)
    do! (fun () -> session.Socket.HasWaitingSend) |> waitUntil (fun () -> "The server did not send the first pong")
    session.Socket.EnqueueClose ()

    // The control loop waits with the fourth pong until the socket is aborted, and goes on with the rest
    do! session.Run.WaitAsync timeout
    Assert.Equal (WebSocketState.Aborted, session.Socket.State)
    Assert.Equal (8, pings.Value)
}

[<Fact>]
let ``A client that stops reading and then sends an invalid message has its connection aborted`` () : Task = task {
    let session = startEndingConnectionWith CancellationToken.None (TimeSpan.FromMilliseconds 100.0) TestSchema.executor id
    use _ = session.Scope
    do! initialize session

    session.Socket.BlockSends ()
    session.Socket.EnqueueText """{"type":"ping"}"""
    session.Socket.EnqueueText """{"type":"unknown"}"""

    do! session.Run.WaitAsync timeout
    Assert.Equal (WebSocketState.Aborted, session.Socket.State)
}

[<Fact>]
let ``A client that stops reading and then sends a message over the size limit has its connection aborted`` () : Task = task {
    let sizeLimit = 2 * largePongSize
    let session = startConnectionForStalledClient (TimeSpan.FromMilliseconds 100.0) (withSizeLimit sizeLimit)
    use _ = session.Scope
    do! initialize session

    session.Socket.BlockSends ()
    for number in 1..handledWithoutReading do
        session.Socket.EnqueueText (numberedPing number largePongSize)
    // The server reads no more after this message, and gets to it only once the client has made room for the last pong
    session.Socket.EnqueueText (paddedMessage "ping" (sizeLimit + 1))

    do! session.Run.WaitAsync timeout
    Assert.Equal (WebSocketState.Aborted, session.Socket.State)
}

[<Fact>]
let ``A connection that ends before connection_init is closed with 1000`` () : Task = task {
    use lifetime = new CancellationTokenSource ()
    let session =
        startEndingConnectionWith lifetime.Token WebSocketConnectionLimits.GracefulCloseTimeout TestSchema.executor (fun options -> {
            options with
                WebsocketOptions = { options.WebsocketOptions with ConnectionInitTimeout = Timeout.InfiniteTimeSpan }
        })
    use _ = session.Scope

    lifetime.Cancel ()
    do! session.Run.WaitAsync timeout
    Assert.Equal (ValueSome WebSocketCloseStatus.NormalClosure, session.Socket.ServerCloseStatus)
}

[<Fact>]
let ``A close reason that does not fit into a close frame is cut between two characters`` () : Task = task {
    let session = start ()
    use _ = session.Scope
    do! initialize session
    // Of the 123 bytes a reason can have, the start of this one leaves 102 for the id, whose characters take four each
    let emoji = "\U0001F600"
    let longId = String.replicate 100 emoji
    subscribe session longId """subscription { watchMoon(id: "1") { id isMoon } }"""
    subscribe session longId """subscription { watchMoon(id: "2") { id isMoon } }"""

    do! session.Run.WaitAsync timeout
    Assert.Equal (ValueSome (enum<WebSocketCloseStatus> CustomWebSocketStatus.SubscriberAlreadyExists), session.Socket.ServerCloseStatus)
    Assert.Equal ("Subscriber for Id = '" + String.replicate 25 emoji, session.Socket.CloseStatusDescription)
}

/// A queue with room for the given number of small messages
let private senderQueueFor (messages : int) = SenderQueue (serializerOptions, messages * 1024, NullLogger.Instance)

/// Queues the message as the producers of a connection do
let private enqueue (queue : SenderQueue) (cancellationToken : CancellationToken) (message : ServerMessage) : Task = task {
    let! queueMessage = queue.PrepareAsync cancellationToken message
    queueMessage ()
}

/// Takes the next message from the queue, and frees its room as the sender loop does once it sent the message
let private takeSent (queue : SenderQueue) =
    match queue.Reader.TryRead () with
    | true, Send (_, room) -> room.Dispose ()
    | _ -> fail "Expected a message to be queued for the sender"

let private smallMessage = ServerPong ValueNone

[<Fact>]
let ``A message waits while the sender queue has no room for it`` () : Task = task {
    let queue = senderQueueFor 2
    // Each takes a whole KiB, although it has only 15 bytes
    do! enqueue queue CancellationToken.None smallMessage
    do! queue.WaitForRoomAsync CancellationToken.None
    do! enqueue queue CancellationToken.None smallMessage

    let anyRoom = queue.WaitForRoomAsync CancellationToken.None
    let waiting = enqueue queue CancellationToken.None smallMessage
    Assert.False (anyRoom.IsCompleted, "Expected no room to be left")
    Assert.False (waiting.IsCompleted, "Expected the third message to wait")

    takeSent queue
    do! anyRoom.WaitAsync timeout
    do! waiting.WaitAsync timeout
}

[<Fact>]
let ``A message over the limit of the sender queue waits until no other message does, and the ones after it wait until it is sent`` () : Task = task {
    let queue = senderQueueFor 2
    do! enqueue queue CancellationToken.None smallMessage
    let large = enqueue queue CancellationToken.None (Complete (String ('i', 10 * 1024)))
    let small = enqueue queue CancellationToken.None smallMessage
    Assert.False (large.IsCompleted, "Expected the large message to wait for the one before it")
    Assert.False (small.IsCompleted, "Expected the small message to wait behind the large one")

    takeSent queue
    do! large.WaitAsync timeout
    Assert.False (small.IsCompleted, "Expected the small message to wait until the large one is sent")

    takeSent queue
    do! small.WaitAsync timeout
}

[<Fact>]
let ``A message whose wait for room is cancelled is not queued and takes no room`` () : Task = task {
    let queue = senderQueueFor 1
    use cancellation = new CancellationTokenSource ()
    do! enqueue queue CancellationToken.None smallMessage
    let cancelled = enqueue queue cancellation.Token smallMessage
    let waiting = enqueue queue CancellationToken.None smallMessage

    cancellation.Cancel ()
    let! _ = Assert.ThrowsAnyAsync<OperationCanceledException> (fun () -> cancelled)
    takeSent queue
    do! waiting.WaitAsync timeout
    takeSent queue
    Assert.False (queue.Reader.TryRead () |> fst, "Expected the cancelled message not to be queued")
}

[<Fact>]
let ``A message whose producer is cancelled once it has room is not queued and gives its room back`` () : Task = task {
    let queue = senderQueueFor 1
    use cancellation = new CancellationTokenSource ()
    // The room is granted, and then the client completes the subscription of the producer, which frees its id: whatever the producer sends from
    // then on could be taken for a message of a subscription that the client starts again with that id
    let! queueMessage = queue.PrepareAsync cancellation.Token smallMessage
    cancellation.Cancel ()
    queueMessage ()

    Assert.False (queue.Reader.TryRead () |> fst, "Expected the message of the cancelled producer not to be queued")
    // The only room there is is free again
    do! (enqueue queue CancellationToken.None smallMessage).WaitAsync timeout
}

[<Fact>]
let ``A send that fails because it was cancelled before it started aborts the socket`` () : Task = task {
    let socket = new FakeWebSocket ()
    let queue = senderQueueFor 1
    let sender = WebSocketMessageSender (socket, WebSocketConnectionLimits.SendFragmentSize, timeout, NullLogger.Instance)
    do! enqueue queue CancellationToken.None smallMessage
    queue.Complete ()

    do! sender.RunAsync (queue.Reader, CancellationToken true)

    // A socket left open would keep the pending receive of its connection, and so the connection, alive
    Assert.Equal (WebSocketState.Aborted, socket.State)
    do! (queue.WaitForRoomAsync CancellationToken.None).WaitAsync timeout
}

[<Theory>]
[<InlineData(99, 1)>]
[<InlineData(100, 1)>]
[<InlineData(101, 2)>]
[<InlineData(200, 2)>]
[<InlineData(250, 3)>]
let ``A message is sent in fragments of at most the fragment size, each of which counts`` (messageSize : int, fragments : int) : Task = task {
    use socket = new FakeWebSocket ()
    let queue = senderQueueFor 1
    let sender = WebSocketMessageSender (socket, 100, timeout, NullLogger.Instance)
    // Padded by its id to the exact size
    let envelopeSize = (ServerMessageSerialization.serializeServerMessage serializerOptions (Complete "")).Length
    do! enqueue queue CancellationToken.None (Complete (String ('i', messageSize - envelopeSize)))
    queue.Complete ()

    do! sender.RunAsync (queue.Reader, CancellationToken.None)

    // The client receives the fragments as one message, and none of them is empty
    Assert.Equal (fragments, sender.SentFragments)
    let! received = socket.Sent.ReadAsync().AsTask().WaitAsync timeout
    Assert.Equal (messageSize, Encoding.UTF8.GetByteCount received)
}

[<Theory>]
[<InlineData 0>]
[<InlineData(-1)>]
let ``A fragment size that is not positive is rejected`` (fragmentSize : int) =
    use socket = new FakeWebSocket ()
    let ex =
        Assert.Throws<ArgumentOutOfRangeException> (fun () ->
            WebSocketMessageSender (socket, fragmentSize, timeout, NullLogger.Instance)
            |> ignore
        )
    ex.ParamName |> equals "fragmentSize"

[<Fact>]
let ``A maximum message size that is not positive fails when the middleware is created`` () =
    use provider = buildServices TestSchema.executor
    let options = provider.GetRequiredService<IOptions<GraphQLOptions<Root>>>().Value
    let invalid = Options.Create { options with WebsocketOptions = { options.WebsocketOptions with MaxReceiveMessageSize = 0 } }
    let lifetime =
        { new IHostApplicationLifetime with
            member _.ApplicationStarted = CancellationToken.None
            member _.ApplicationStopping = CancellationToken.None
            member _.ApplicationStopped = CancellationToken.None
            member _.StopApplication () = () }
    let create () =
        GraphQLWebSocketMiddleware<Root> (
            RequestDelegate (fun _ -> Task.CompletedTask),
            lifetime,
            provider,
            NullLogger<GraphQLWebSocketMiddleware<Root>>.Instance,
            invalid
        )
        |> ignore
    let error = Assert.Throws<ArgumentOutOfRangeException> (fun () -> create ())
    Assert.Contains ("MaxReceiveMessageSize", error.Message, StringComparison.Ordinal)
