module FSharp.Data.GraphQL.Tests.AspNetCore.WebSocketConnectionTests.SenderQueueTests

open System
open System.Net.WebSockets
open System.Text
open System.Threading
open System.Threading.Tasks
open Microsoft.Extensions.Logging.Abstractions
open Xunit

open FSharp.Data.GraphQL.Server.AspNetCore
open FSharp.Data.GraphQL.Shared.WebSockets
open FSharp.Data.GraphQL.Tests.AspNetCore.WebSocketConnectionTests.Common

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
let ``A message is sent in fragments of at most the fragment size`` (messageSize : int, fragments : int) : Task = task {
    use socket = new FakeWebSocket ()
    let queue = senderQueueFor 1
    let sender = WebSocketMessageSender (socket, 100, timeout, NullLogger.Instance)
    // Padded by its id to the exact size
    let envelopeSize = (ServerMessageSerialization.serializeServerMessage serializerOptions (Complete "")).Length
    do! enqueue queue CancellationToken.None (Complete (String ('i', messageSize - envelopeSize)))
    queue.Complete ()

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
    use socket = new FakeWebSocket ()
    let ex =
        Assert.Throws<ArgumentOutOfRangeException> (fun () ->
            WebSocketMessageSender (socket, fragmentSize, timeout, NullLogger.Instance)
            |> ignore
        )
    ex.ParamName |> equals "fragmentSize"
