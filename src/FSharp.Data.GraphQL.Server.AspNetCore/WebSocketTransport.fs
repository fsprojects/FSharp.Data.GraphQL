namespace FSharp.Data.GraphQL.Server.AspNetCore

open System
open System.Buffers
open System.Collections.Immutable
open System.Diagnostics
open System.Net.WebSockets
open System.Text.Json
open System.Text.Json.Serialization
open System.Text.Unicode
open System.Threading
open System.Threading.Channels
open System.Threading.RateLimiting
open System.Threading.Tasks
open Microsoft.Extensions.Logging

open Collections.Pooled
open FsToolkit.ErrorHandling

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Shared
open FSharp.Data.GraphQL.Shared.WebSockets
open FSharp.Data.GraphQL.Server.AspNetCore.ErrorMasking
open FSharp.Data.GraphQL.Server.AspNetCore.ServerMessageSerialization

/// The socket states relevant to a connection's loops.
module internal WebSocketStates =

    /// Whether the socket can still deliver client messages.
    let isOpen (socket : WebSocket) =
        socket.State <> WebSocketState.Aborted
        && socket.State <> WebSocketState.Closed
        && socket.State <> WebSocketState.CloseReceived

    /// Whether a close handshake can still be started or completed on the socket.
    let canClose (socket : WebSocket) =
        socket.State <> WebSocketState.Aborted
        && socket.State <> WebSocketState.Closed

/// <summary>
/// Reads whole client messages from a socket, and deserializes them into protocol messages.
/// </summary>
/// <remarks>
/// <para>
/// A receive is never cancelled: the managed socket aborts on a cancelled receive and the client would never see a close code. A pending receive ends
/// when the client sends its next message or its close frame, when the sender loop completes a close handshake, or when the socket is aborted.
/// </para>
/// <para>
/// A message is buffered only up to the maximum size: a message exceeding it is rejected with
/// <see cref="WebSocketCloseStatus.MessageTooBig"/> as soon as one byte beyond the limit is received, and no more of it is buffered; closing the
/// socket afterwards may still read and discard the rest of it.
/// </para>
/// </remarks>
type internal WebSocketMessageReader
    /// <param name="socket">The socket to read from.</param>
    /// <param name="serializerOptions">The options client messages are deserialized with.</param>
    /// <param name="requestLimits">The largest sizes of the members of a request in a client message.</param>
    /// <param name="readBufferSize">The size of the buffer rented for every receive.</param>
    /// <param name="maxMessageSize">The maximum size in bytes of a message; must be positive.</param>
    /// <param name="logger">The logger of the connection.</param>
    (
        socket : WebSocket,
        serializerOptions : JsonSerializerOptions,
        requestLimits : RequestLimits,
        readBufferSize : int,
        maxMessageSize : int,
        logger : ILogger
    ) =

    static let invalidJsonInClientMessageError =
        Error (InvalidMessage (CustomWebSocketStatus.InvalidMessage, "Invalid json in client message"))

    do ArgumentOutOfRangeException.ThrowIfNegativeOrZero (maxMessageSize, nameof maxMessageSize)

    // The converter among the options does not know the limits, which are set after it is made
    let clientMessageTypeInfo =
        serializerOptions |> JsonTypeInfo.ofConverter (ClientMessageConverter (ValueSome requestLimits))

    /// <summary>
    /// Deserializes the JSON of a client message into a protocol message, or the protocol failure the message is rejected with.
    /// </summary>
    member _.Deserialize (json : ImmutableArray<byte>) : Result<ClientMessage, ClientMessageProtocolFailure> =
        try
            Ok (JsonSerializer.Deserialize (json.AsSpan (), clientMessageTypeInfo))
        with
        | :? InvalidWebsocketMessageException as ex ->
            logger.LogError (ex, "Invalid websocket message")
            Error (InvalidMessage (CustomWebSocketStatus.InvalidMessage, ex.Message.ToString ()))
        | :? JsonException as ex ->
            // Without the text of the message, as a connection_init message may hold the credentials of the client. The exception tells the place
            logger.LogError (ex, "Cannot deserialize WebSocket message of {size} bytes", json.Length)
            invalidJsonInClientMessageError
        | ex ->
            logger.LogError (ex, $"Unexpected exception '{ex.GetType().Name}' in GraphQLWebsocketMiddleware")
            invalidJsonInClientMessageError

    /// <summary>
    /// Receives the next message and deserializes it, as the connection handshake does with the single message it reads.
    /// </summary>
    member this.ReceiveMessageAsync () : Task<Result<ClientMessage voption, ClientMessageProtocolFailure>> = taskResult {
        match! this.ReceiveAsync () with
        | ValueNone -> return ValueNone
        | ValueSome json ->
            let! message = this.Deserialize json
            return ValueSome message
    }

    /// <summary>
    /// Receives the next message as its JSON: <see cref="ValueNone"/> for an empty message (such as the client's close frame), or the
    /// protocol failure of a message over the maximum size. The message is deserialized by <see cref="Deserialize"/> when it is handled,
    /// so that a message waiting to be handled holds no more memory than its bytes.
    /// </summary>
    member _.ReceiveAsync () : Task<Result<ImmutableArray<byte> voption, ClientMessageProtocolFailure>> = task {
        let buffer = ArrayPool.Shared.Rent readBufferSize
        try
            use completeMessage = new PooledList<byte> ()
            let mutable endOfMessage = false
            let mutable tooBig = false
            while not tooBig && not endOfMessage && socket |> WebSocketStates.isOpen do
                // Never more than one byte beyond the limit is requested, so that a message over it is detected without reading,
                // let alone buffering, the rest of it. Never negative, since no more than the limit is ever buffered.
                let remaining = maxMessageSize - completeMessage.Count
                let count = if remaining < buffer.Length then remaining + 1 else buffer.Length
                // Into a Memory, which unlike an ArraySegment gets the result without an object for every frame
                let! received = socket.ReceiveAsync (Memory<byte>(buffer, 0, count), CancellationToken.None)
                endOfMessage <- received.EndOfMessage
                if received.Count > remaining then
                    tooBig <- true
                else
                    completeMessage.AddRange (ArraySegment<byte>(buffer, 0, received.Count))

            if tooBig then
                logger.LogWarning ("Rejecting a client message exceeding the maximum size of {maxMessageSize} bytes", maxMessageSize)
                let explanation = $"Message exceeds the maximum size of %d{maxMessageSize} bytes"
                return Error (InvalidMessage (int WebSocketCloseStatus.MessageTooBig, explanation))
            else
                // Only the size, as a connection_init message may hold the credentials of the client
                logger.LogTrace ("Received a message of {size} bytes", completeMessage.Count)
                if completeMessage.Span.ContainsAnyExcept 0uy then
                    return Ok (ValueSome (ImmutableArray.Create<byte> completeMessage.Span))
                else
                    return Ok ValueNone
        finally
            ArrayPool.Shared.Return buffer
    }

/// <summary>
/// The queue of the sender loop of a connection. A message waits for room before it is queued, so that what waits for a client that reads slowly, or
/// not at all, is limited and yet nothing is dropped: whoever produces the messages waits instead.
/// </summary>
/// <remarks>
/// <para>
/// A message takes its size in whole KiB, and one more, from when it is queued until it is sent or dropped, since a small message takes more memory than
/// its few bytes. Room is given in the order it was asked for.
/// </para>
/// <para>
/// A message over the limit takes all the room there is: it waits until no other message does, and the ones after it wait until it is sent. The queue
/// therefore never holds more than the limit or one such message. Besides that, every producer holds the one message it waits with.
/// </para>
/// <para>
/// Being the only way of a message to the client, it is where the errors caused by unexpected exceptions are masked and their exceptions logged, so
/// that no message can bypass that. The errors of a deferred result and of the events of an operation are masked before they get here, since the
/// operation may end before they are sent, and nothing is logged for them a second time.
/// </para>
/// </remarks>
[<Sealed>]
type internal SenderQueue
    /// <param name="serializerOptions">The options server messages are serialized with.</param>
    /// <param name="byteLimit">How many bytes of messages may wait for the client, at least 1024.</param>
    /// <param name="maskUnexpectedErrors">Whether the messages of errors caused by unexpected exceptions are masked before they are sent.</param>
    /// <param name="logger">The logger of the connection.</param>
    (serializerOptions : JsonSerializerOptions, byteLimit : int, maskUnexpectedErrors : bool, logger : ILogger) =

    static let bytesPerPermit = 1024

    let permitLimit = byteLimit / bytesPerPermit
    let room =
        new ConcurrencyLimiter (
            ConcurrencyLimiterOptions (
                PermitLimit = permitLimit,
                // No producer is ever refused, and each waits for one message at a time
                QueueLimit = Int32.MaxValue,
                QueueProcessingOrder = QueueProcessingOrder.OldestFirst
            )
        )
    let queue =
        Channel.CreateUnbounded<OutboundMessage> (
            UnboundedChannelOptions (SingleReader = true, SingleWriter = false, AllowSynchronousContinuations = false)
        )

    /// The JSON of a message. An application may put a value into the extensions of an error that the serializer cannot write. An error message is
    /// then sent without extensions, because it is the last one of its operation: without it the client would wait for the end of a subscription
    /// forever, and an operation that has failed to start would end the whole connection. Any other message fails, and its operation with it.
    let serialize (message : ServerMessage) =
        try
            serializeServerMessage serializerOptions message
        with ex ->
            match message with
            | ServerError (id, errors) when errors |> List.exists _.Extensions.isInclude ->
                logger.LogError (ex, "The error of the operation with Id = '{id}' is sent without extensions, as they cannot be serialized", id)
                ServerError (id, errors |> List.map (fun error -> { error with Extensions = Skip }))
                |> serializeServerMessage serializerOptions
            | _ -> reraise ()

    /// The messages for the sender loop.
    member _.Reader = queue.Reader

    /// Waits until there is any room in the queue.
    member _.WaitForRoomAsync (cancellationToken : CancellationToken) : Task = task {
        let! _ = room.AcquireAsync (0, cancellationToken)
        ()
    }

    /// Waits until there is room for the message, and returns the function that queues it. That function queues nothing and gives the room back when
    /// the token has been cancelled since: the room may have been granted before the cancellation, and the producer continues only later.
    member _.PrepareAsync (cancellationToken : CancellationToken) (message : ServerMessage) : Task<unit -> unit> = task {
        let message = maskServerMessage maskUnexpectedErrors logger message
        if logger.IsEnabled LogLevel.Trace then
            logger.LogTrace ("<- Response: {response}", message)
        let json = serialize message
        let! lease = room.AcquireAsync (min permitLimit (1 + json.Length / bytesPerPermit), cancellationToken)
        return fun () ->
            // A producer that was cancelled sends nothing further. Its subscription may have been completed by the client, and its id used again by
            // then: a message that came late would be taken for one of the new subscription
            if cancellationToken.IsCancellationRequested then
                lease.Dispose ()
            else
                queue.Writer.TryWrite (Send (json, lease)) |> ignore
    }

    /// Queues the close of the socket, which takes no room.
    member _.Close (status : WebSocketCloseStatus, description : string) = queue.Writer.TryWrite (Close (status, description)) |> ignore

    /// Ends the sender loop once it is through with what is queued; nothing may be queued afterwards.
    member _.Complete () = queue.Writer.TryComplete () |> ignore

/// What the sender loop of a connection does next.
[<Struct>]
type private SenderStep =
    /// Send the message, which takes the room until it is sent.
    | SendMessage of json : ImmutableArray<byte> * room : IDisposable
    /// Drop a message that was queued after the close, or after a send that failed.
    | DropAfterClose of room : IDisposable
    /// Drop a message that the socket cannot send in its state.
    | DropUnsendable of room : IDisposable
    /// Close the socket.
    | CloseSocket of status : WebSocketCloseStatus * description : string
    /// Ignore a request to close the socket, since it was closed or aborted before.
    | IgnoreClose
    /// Wait for the next message, since none is queued.
    | NothingQueued

/// <summary>
/// The sender loop of a connection: the sole caller of <see cref="WebSocket.SendAsync"/>, <see cref="WebSocket.CloseAsync"/> and
/// <see cref="WebSocket.Abort"/> on its socket, so nothing else needs to serialize access to it.
/// </summary>
/// <remarks>
/// <para>
/// Messages are sent in the order they were queued. The first <see cref="OutboundMessage.Close"/> closes the socket gracefully, aborting it when the
/// handshake does not complete within the timeout; whatever is queued after it is dropped. A failed or cancelled send aborts the socket, which ends
/// the pending receive of the connection too, and whatever is queued after it is dropped.
/// </para>
/// <para>
/// A message larger than the fragment size is sent in fragments of at most that size, which the client receives as one message. Every fragment
/// the socket takes shows that the client reads: counted only once a whole message is sent, a large message that takes the client longer than the
/// connection waits for any sign of it would make a client that reads it slowly look like one that does not.
/// </para>
/// </remarks>
type internal WebSocketMessageSender
    /// <param name="socket">The socket to write to.</param>
    /// <param name="fragmentSize">The most bytes of a message that are sent at once; must be positive.</param>
    /// <param name="gracefulCloseTimeout">How long a close handshake may take before the socket is aborted.</param>
    /// <param name="logger">The logger of the connection.</param>
    (socket : WebSocket, fragmentSize : int, gracefulCloseTimeout : TimeSpan, logger : ILogger) =

    // A close frame holds at most 125 bytes, two of which are the close code (RFC 6455, sections 5.5 and 5.5.1)
    static let maxCloseReasonBytes = 123

    /// The start of the reason that fits into a close frame: the socket refuses a longer one, and the client would not even get the close code
    static let cutCloseReason (reason : string) =
        let buffer = Array.zeroCreate<byte> maxCloseReasonBytes
        let mutable charsRead = 0
        let mutable bytesWritten = 0
        // Stops before the first character that does not fit as a whole
        Utf8.FromUtf16 (reason.AsSpan (), buffer.AsSpan (), &charsRead, &bytesWritten)
        |> ignore
        reason.Substring (0, charsRead)

    do ArgumentOutOfRangeException.ThrowIfNegativeOrZero (fragmentSize, nameof fragmentSize)

    // Written by the sender loop alone
    let mutable lastFragmentSentAt = 0L

    let closeSocket (status : WebSocketCloseStatus) (description : string) : Task = task {
        if socket |> WebSocketStates.canClose then
            // Bounded by a timeout of its own, not by the connection's token: a close requested because that token
            // was cancelled must still complete the handshake instead of aborting at once
            use timeout = new CancellationTokenSource (gracefulCloseTimeout)
            try
                do! socket.CloseAsync (status, cutCloseReason description, timeout.Token)
            with
            | :? OperationCanceledException ->
                logger.LogWarning ("Aborting WebSocket after graceful close did not complete in time. State = '{state}'", socket.State)
                socket.Abort ()
            | ex ->
                logger.LogWarning (ex, "Aborting WebSocket after graceful close failed. State = '{state}'", socket.State)
                socket.Abort ()
        else
            logger.LogTrace ("Ignoring socket close request, since its state is neither writable nor closeable, but '{state}'", socket.State)
    }

    /// The <see cref="Stopwatch"/> timestamp of the last fragment of a message that the client has taken, which tells whether it
    /// reads, or zero before the first one.
    member _.LastFragmentSentAt = Volatile.Read &lastFragmentSentAt

    /// <summary>
    /// Sends every queued message until the queue is completed, closing the socket at the first close request.
    /// </summary>
    /// <param name="outbound">The messages to send.</param>
    /// <param name="sendCancellation">
    /// Cancelled once the client had its time to read what was left for it when the connection ended: the pending or the next send then fails, and the
    /// socket is aborted.
    /// </param>
    member _.RunAsync (outbound : ChannelReader<OutboundMessage>, sendCancellation : CancellationToken) : Task = backgroundTask {
        let mutable closed = false
        let nextStep () =
            match outbound.TryRead () with
            | true, Send (json, room) ->
                if closed then DropAfterClose room
                elif socket.State <> WebSocketState.Open then DropUnsendable room
                else SendMessage (json, room)
            | true, Close (status, description) -> if closed then IgnoreClose else CloseSocket (status, description)
            | false, _ -> NothingQueued
        let mutable more = true
        while more do
            let! canRead = outbound.WaitToReadAsync ()
            if not canRead then
                more <- false
            else
                let mutable draining = true
                while draining do
                    match nextStep () with
                    | DropAfterClose room ->
                        room.Dispose ()
                        logger.LogTrace "Ignoring a message to be sent after the connection was closed"
                    | DropUnsendable room ->
                        room.Dispose ()
                        logger.LogTrace (
                            $"Ignoring message to be sent via socket, since its state is not '{nameof WebSocketState.Open}', but '{{state}}'",
                            socket.State
                        )
                    | SendMessage (json, room) ->
                        // Taken until the message is sent, so that a send the client does not take keeps the producers waiting
                        use _ = room
                        try
                            // A fragment at a time, each counted once the socket has taken it: the client takes one before the next is sent, so
                            // that however long a large message takes, every fragment of it shows that the client reads
                            let mutable sent = 0
                            let mutable sending = true
                            while sending do
                                let count = min fragmentSize (json.Length - sent)
                                let isLast = sent + count = json.Length
                                do!
                                    socket.SendAsync (
                                        json.AsMemory().Slice (sent, count),
                                        WebSocketMessageType.Text,
                                        endOfMessage = isLast,
                                        cancellationToken = sendCancellation
                                    )
                                Volatile.Write (&lastFragmentSentAt, Stopwatch.GetTimestamp ())
                                sent <- sent + count
                                sending <- not isLast
                        with ex ->
                            logger.LogWarning (ex, "Sending a message failed; the connection is aborted")
                            closed <- true
                            // A managed socket can stay open after a cancelled send, and a receive pending on it would then never end
                            socket.Abort ()
                    | IgnoreClose -> ()
                    | CloseSocket (status, description) ->
                        closed <- true
                        do! closeSocket status description
                    | NothingQueued -> draining <- false
    }
