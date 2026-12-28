module FSharp.Data.GraphQL.Tests.AspNetCore.WebSocketConnectionTests.SenderQueueTests

open System
open System.Net.WebSockets
open System.Reactive.Linq
open System.Text
open System.Text.Json.Serialization
open System.Threading
open System.Threading.Channels
open System.Threading.Tasks
open Microsoft.Extensions.Logging
open Microsoft.Extensions.Logging.Abstractions
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Execution
open FSharp.Data.GraphQL.Server.AspNetCore
open FSharp.Data.GraphQL.Shared.WebSockets
open FSharp.Data.GraphQL.Tests.AspNetCore
open FSharp.Data.GraphQL.Tests.AspNetCore.WebSocketConnectionTests.Common

/// A queue with room for the given number of small messages
let private senderQueueFor (messages : int) = SenderQueue (serializerOptions, messages * 1024, true, NullLogger.Instance)

/// Queues the message as the producers of a connection do
let private enqueue (queue : SenderQueue) (cancellationToken : CancellationToken) (message : ServerMessage) : Task = task {
    let! queueMessage = queue.PrepareAsync cancellationToken message
    queueMessage ()
}

/// Takes the next message from the queue as its client receives it, and frees its room as the sender loop does once it sent the message
let private takeReceived (queue : SenderQueue) =
    match queue.Reader.TryRead () with
    | true, Send (json, room) ->
        room.Dispose ()
        Encoding.UTF8.GetString (json.AsSpan ()) |> deserializeMessage
    | _ -> failwith "Expected a message to be queued for the sender"

/// Takes the next message from the queue as if it was sent
let private takeSent (queue : SenderQueue) = takeReceived queue |> ignore

let private smallMessage = ServerPong ValueNone

[<Fact>]
let ``A message waits while the sender queue has no room for it`` () : Task = task {
    // Fill the queue
    let queue = senderQueueFor 2
    // Each takes a whole KiB, although it has only 15 bytes
    do! enqueue queue CancellationToken.None smallMessage
    do! queue.WaitForRoomAsync CancellationToken.None
    do! enqueue queue CancellationToken.None smallMessage

    // One message more waits
    let anyRoom = queue.WaitForRoomAsync CancellationToken.None
    let waiting = enqueue queue CancellationToken.None smallMessage
    Assert.False (anyRoom.IsCompleted, "Expected no room to be left")
    Assert.False (waiting.IsCompleted, "Expected the third message to wait")

    // A message is sent, and the waiting one takes its room
    takeSent queue
    do! anyRoom.WaitAsync timeout
    do! waiting.WaitAsync timeout
}

[<Fact>]
let ``A message over the limit of the sender queue waits until no other message does, and the ones after it wait until it is sent`` () : Task = task {
    // Queue a message, and two more behind it: one over the limit of the queue, and a small one
    let queue = senderQueueFor 2
    do! enqueue queue CancellationToken.None smallMessage
    let large = enqueue queue CancellationToken.None (Complete (String ('i', 10 * 1024)))
    let small = enqueue queue CancellationToken.None smallMessage
    Assert.False (large.IsCompleted, "Expected the large message to wait for the one before it")
    Assert.False (small.IsCompleted, "Expected the small message to wait behind the large one")

    // The first message is sent, which makes room for the large one alone
    takeSent queue
    do! large.WaitAsync timeout
    Assert.False (small.IsCompleted, "Expected the small message to wait until the large one is sent")

    // The large one is sent, and the last one has room again
    takeSent queue
    do! small.WaitAsync timeout
}

[<Fact>]
let ``A message whose wait for room is cancelled is not queued and takes no room`` () : Task = task {
    // Fill the queue, and let two messages wait
    let queue = senderQueueFor 1
    use cancellation = new CancellationTokenSource ()
    do! enqueue queue CancellationToken.None smallMessage
    let cancelled = enqueue queue cancellation.Token smallMessage
    let waiting = enqueue queue CancellationToken.None smallMessage

    // The first of them is cancelled, and the second one gets the room
    cancellation.Cancel ()
    let! _ = Assert.ThrowsAnyAsync<OperationCanceledException> (fun () -> cancelled)
    takeSent queue
    do! waiting.WaitAsync timeout
    takeSent queue
    Assert.False (queue.Reader.TryRead () |> fst, "Expected the cancelled message not to be queued")
}

[<Fact>]
let ``A message whose producer is cancelled once it has room is not queued and gives its room back`` () : Task = task {
    // Cancel the producer between the moment its message has room and the one it is queued
    let queue = senderQueueFor 1
    use cancellation = new CancellationTokenSource ()
    // The room is granted, and then the client completes the subscription of the producer, which frees its id: whatever the producer sends from
    // then on could be taken for a message of a subscription that the client starts again with that id
    let! queueMessage = queue.PrepareAsync cancellation.Token smallMessage
    cancellation.Cancel ()
    queueMessage ()

    // Neither the message nor its room is left in the queue
    Assert.False (queue.Reader.TryRead () |> fst, "Expected the message of the cancelled producer not to be queued")
    // The only room there is is free again
    do! (enqueue queue CancellationToken.None smallMessage).WaitAsync timeout
}

/// The message must be an error of the operation "1" with the text and without extensions
let private ensureErrorWithoutExtensions (text : string) (message : ReceivedMessage) =
    message.Type |> equals MessageTypes.Error
    message.Id |> equals (ValueSome "1")
    let error =
        wantValueSome message.Payload
        |> _.EnumerateArray()
        |> single
    error.GetProperty("message").GetString () |> equals text
    Assert.False (hasProperty "extensions" error, $"Expected no extensions, but received: %s{error.GetRawText ()}")

[<Fact>]
let ``An error message whose extensions cannot be serialized is queued without them`` () : Task = task {
    // Queue an error with an extension that has no JSON
    let logger = RecordingLogger ()
    let queue = SenderQueue (serializerOptions, 1024, true, logger)
    let error = GQLProblemDetails.Create ("The root is closed", extensions = unserializableExtensions ())
    do! enqueue queue CancellationToken.None (ServerError ("1", [ error ]))

    // The client gets the message of the error
    takeReceived queue |> ensureErrorWithoutExtensions "The root is closed"
    // The log tells what is missing
    let struct (level, entry) = logger.Entries |> Seq.filter (fun struct (level, _) -> level >= LogLevel.Warning) |> single
    level |> equals LogLevel.Error
    Assert.Contains ("sent without extensions", entry, StringComparison.Ordinal)
}

[<Fact>]
let ``A result whose extensions cannot be serialized is refused so that its producer can answer with an error`` () : Task = task {
    // Queue a result that has an error with an extension that has no JSON
    let queue = senderQueueFor 1
    let result = SubscriptionExecutionResult.CreateErrors [ GQLProblemDetails.Create ("The field failed", extensions = unserializableExtensions ()) ]
    let! _ = Assert.ThrowsAsync<NotSupportedException> (fun () -> enqueue queue CancellationToken.None (Next ("1", result)))

    // Nothing is queued, and no room is taken
    Assert.False (queue.Reader.TryRead () |> fst, "Expected the result not to be queued")
    do! (enqueue queue CancellationToken.None smallMessage).WaitAsync timeout
}

[<Fact>]
let ``A subscription whose source fails with extensions that cannot be serialized ends with an error message`` () : Task = task {
    // Run a subscription whose source fails at once
    let queue = senderQueueFor 1
    let inbox = Channel.CreateUnbounded<ConnectionEvent> ()
    let source = Observable.Throw<GQLSubscriptionResponseContent> (GQLMessageException ("The source is closed", extensions = unserializableExtensions ()))
    let worker =
        SubscriptionWorker<GQLSubscriptionResponseContent> (
            id = "1",
            generation = 0,
            source = source,
            payloads = StreamPayloads NullLogger.Instance,
            maxWaitingEvents = ValueNone,
            prepareMessage = queue.PrepareAsync,
            inbox = inbox.Writer,
            maskUnexpectedErrors = true,
            logger = NullLogger.Instance
        )
    do! (worker.RunAsync CancellationToken.None).WaitAsync timeout

    // The client is told that the subscription has ended, and why
    takeReceived queue |> ensureErrorWithoutExtensions "The source is closed"
}

[<Fact>]
let ``A send that fails because it was cancelled before it started aborts the socket`` () : Task = task {
    // Queue one message for a sender
    let socket = new FakeWebSocket ()
    let queue = senderQueueFor 1
    let sender = WebSocketMessageSender (socket, WebSocketConnectionLimits.SendFragmentSize, timeout, NullLogger.Instance)
    do! enqueue queue CancellationToken.None smallMessage
    queue.Complete ()

    // Send it with a token that is cancelled already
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
let ``A message is sent in fragments of at most the fragment size`` (messageSize : int, fragments : int) : Task = task {
    // Queue a message of the given size
    use socket = new FakeWebSocket ()
    let queue = senderQueueFor 1
    let sender = WebSocketMessageSender (socket, 100, timeout, NullLogger.Instance)
    // Padded by its id to the exact size
    let envelopeSize = (ServerMessageSerialization.serializeServerMessage serializerOptions (Complete "")).Length
    do! enqueue queue CancellationToken.None (Complete (String ('i', messageSize - envelopeSize)))
    queue.Complete ()

    // Send it
    do! sender.RunAsync (queue.Reader, CancellationToken.None)

    // The client receives the fragments as one message, and none of them is empty
    Assert.Equal (fragments, socket.SentFrames)
    Assert.NotEqual (0L, sender.LastFragmentSentAt)
    let! received = socket.Sent.ReadAsync().AsTask().WaitAsync timeout
    Assert.Equal (messageSize, Encoding.UTF8.GetByteCount received)
}

[<Theory>]
[<InlineData 0>]
[<InlineData(-1)>]
let ``A fragment size that is not positive is rejected`` (fragmentSize : int) =
    // Any socket will do, since nothing is sent
    use socket = new FakeWebSocket ()

    // Create a sender with the invalid fragment size
    let ex =
        Assert.Throws<ArgumentOutOfRangeException> (fun () ->
            WebSocketMessageSender (socket, fragmentSize, timeout, NullLogger.Instance)
            |> ignore
        )

    // The error names the fragment size
    ex.ParamName |> equals "fragmentSize"
