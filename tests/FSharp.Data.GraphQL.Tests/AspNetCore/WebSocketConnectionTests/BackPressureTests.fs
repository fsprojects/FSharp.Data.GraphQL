module FSharp.Data.GraphQL.Tests.AspNetCore.WebSocketConnectionTests.BackPressureTests

open System
open System.Diagnostics
open System.Net.WebSockets
open System.Threading.Tasks
open Xunit

open FSharp.Data.GraphQL.Server.AspNetCore
open FSharp.Data.GraphQL.Shared.WebSockets
open FSharp.Data.GraphQL.Tests.AspNetCore
open FSharp.Data.GraphQL.Tests.AspNetCore.WebSocketConnectionTests.Common

[<Fact>]
let ``The reader stops reading from the socket while the inbox is full`` () : Task = task {
    // Open a connection whose control loop will be busy with the first ping
    let capacity = WebSocketConnectionLimits.IncomingMessageQueueCapacity
    let struct (gate, handler) = gatedPingHandler ()
    // The client is not given up on, however long the server takes to handle a message: no message waits for the client
    let session = startConnectionForStalledClient (TimeSpan.FromMilliseconds 50.0) (withPingHandler handler)
    use _ = session.Scope
    do! initialize session

    // Send more pings than the server can hold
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
        let! pong = receive session
        pong.Type |> equals MessageTypes.Pong

    // Close the connection
    do! closeFromClient session
}

[<Fact>]
let ``The connection ends when its control loop stops while the reader waits for room in the inbox`` () : Task = task {
    // Open a connection whose control loop will be busy with the first ping
    let capacity = WebSocketConnectionLimits.IncomingMessageQueueCapacity
    let struct (gate, handler) = gatedPingHandler ()
    let session = startConnection (withPingHandler handler)
    use _ = session.Scope
    do! initialize session

    // Send what ends the control loop, and more pings than the server can hold
    session.Socket.EnqueueText """{"type":"ping"}"""
    // Ends the control loop with 4429 once it gets to it, while the reader waits for room behind it
    session.Socket.EnqueueText """{"type":"connection_init"}"""
    for _ in 1 .. capacity * 2 do
        session.Socket.EnqueueText """{"type":"ping"}"""
    let readerWaiting = 1 + 1 + capacity + 1
    do!
        (fun () -> session.Socket.DeliveredMessages >= readerWaiting)
        |> waitUntil (fun () -> $"The server read only %d{session.Socket.DeliveredMessages} messages, fewer than the %d{readerWaiting} it can hold")

    // The control loop goes on and stops, and the reader does not wait forever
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

    // Start the subscriptions, each of which waits for its slow field
    for i in 1..count do
        subscribe session $"s{i}" "{ fast ... @defer { slow } }"
    for _ in 1..count do
        let! initial = receive session
        initial.Type |> equals MessageTypes.Next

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
        let! message = receive session
        if message.Type = MessageTypes.Complete then
            completed <- completed + 1

    // The control loop goes on and handles what filled its inbox
    gate.SetResult ()
    for _ in 1 .. capacity + 2 do
        let! pong = receive session
        pong.Type |> equals MessageTypes.Pong

    // Every id the server completed can be used again
    for i in 1..count do
        subscribe session $"s{i}" "{ fast }"
    for i in 1..count do
        let! messages = receiveUntilTerminal session $"s{i}"
        messages |> List.map _.Type |> equals [ MessageTypes.Next; MessageTypes.Complete ]

    // The connection is still in order
    do! closeFromClient session
    session.Socket.ServerCloseStatus |> equals (ValueSome WebSocketCloseStatus.NormalClosure)
}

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
        let! pong = receive session
        answered.Add (numberOf pong)
    Assert.Equal<int> ([| 1..pingsFillingQueues |], answered)
}

[<Fact>]
let ``The server handles no more messages while its client does not read, and answers all of them once it does`` () : Task = task {
    // Open a connection that counts the pings it handles
    let struct (pings, handler) = countingPingHandler ()
    let session = startConnection (withPingHandler handler)
    use _ = session.Scope
    do! initialize session

    // The client does not read, so the server stops handling and reading
    do! fillQueues session
    // Whatever more the server would handle or read, it does in this time: every ping is already in the socket
    do! Task.Delay 200
    Assert.Equal (handledWithoutReading, pings.Value)
    Assert.Equal (readWithFullQueues, session.Socket.DeliveredMessages)
    Assert.Equal (WebSocketState.Open, session.Socket.State)

    // The client reads again and gets every pong
    session.Socket.ResumeSends ()
    do! receiveNumberedPongs session

    // The connection is still in order
    do! closeFromClient session
    Assert.Equal (ValueSome WebSocketCloseStatus.NormalClosure, session.Socket.ServerCloseStatus)
}

[<Fact>]
let ``A client that leaves without reading once both queues are full has its connection aborted`` () : Task = task {
    // Open a connection that gives up on a stalled client soon
    let session = startConnectionForStalledClient (TimeSpan.FromMilliseconds 100.0) id
    use _ = session.Scope
    do! initialize session

    // The client stops reading, and then leaves
    do! fillQueues session
    // The server does not read the close frame
    session.Socket.EnqueueClose ()

    // The connection does not wait for the client forever
    do! session.Run.WaitAsync timeout
    Assert.Equal (WebSocketState.Aborted, session.Socket.State)
}

[<Fact>]
let ``A client that reads slowly gets everything, however long it takes, although the server does not read meanwhile`` () : Task = task {
    // Open a connection that gives up on a client that takes nothing for the time
    let stalledClientTimeout = TimeSpan.FromSeconds 2.0
    let session = startConnectionForStalledClient stalledClientTimeout id
    use _ = session.Scope
    do! initialize session

    // The client reads, but slowly
    do! fillQueues session
    // The client takes a message four times as often as it has to, until it has read for longer than it may take nothing
    for _ in 1..6 do
        do! Task.Delay (stalledClientTimeout / 4.0)
        do! (fun () -> session.Socket.HasWaitingSend) |> waitUntil (fun () -> "The server did not send the next pong")
        session.Socket.ResumeOneSend ()
    Assert.Equal (WebSocketState.Open, session.Socket.State)

    // The client reads the rest at once, and nothing is missing
    session.Socket.ResumeSends ()
    do! receiveNumberedPongs session

    // The connection is still in order
    do! closeFromClient session
    Assert.Equal (ValueSome WebSocketCloseStatus.NormalClosure, session.Socket.ServerCloseStatus)
}

[<Fact>]
let ``A client that takes one large message slowly is not given up on, as long as it takes a part of it in time`` () : Task = task {
    // Open a connection that gives up on a client that takes nothing for the time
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
    let started = Stopwatch.StartNew ()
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
    let! pong = largePong
    Assert.Equal (1, numberOf pong)

    // The client reads the rest at once, and nothing is missing
    session.Socket.ResumeSends ()
    for number in 2 .. 1 + waitingPings do
        let! pong = receive session
        Assert.Equal (number, numberOf pong)

    // The connection is still in order
    do! closeFromClient session
    Assert.Equal (ValueSome WebSocketCloseStatus.NormalClosure, session.Socket.ServerCloseStatus)
}

[<Fact>]
let ``A client that stops taking a message is given up on in the time after the last part it took`` () : Task = task {
    // Open a connection that gives up on a client that takes nothing for the time
    let stalledClientTimeout = TimeSpan.FromSeconds 2.0
    let session = startConnectionForStalledClient stalledClientTimeout id
    use _ = session.Scope
    do! initialize session

    // As above: the control loop waits for room with a pong while the client takes a large one in parts, and the reader reads no more
    session.Socket.BlockSends ()
    session.Socket.TakeBytesPerRelease WebSocketConnectionLimits.SendFragmentSize
    session.Socket.EnqueueText (numberedPing 1 WebSocketConnectionLimits.OutgoingQueueByteLimit)
    let waitingPings = 1 + WebSocketConnectionLimits.IncomingMessageQueueCapacity + 1
    for number in 2 .. 1 + waitingPings do
        session.Socket.EnqueueText (numberedPing number 0)
    let readWithFullQueues = 1 + 1 + waitingPings
    do!
        (fun () -> session.Socket.DeliveredMessages >= readWithFullQueues)
        |> waitUntil (fun () ->
            $"The server read only %d{session.Socket.DeliveredMessages} messages, fewer than the %d{readWithFullQueues} it can hold"
        )

    // The client takes one part of the pong some time into the wait, and nothing after it
    do! Task.Delay (stalledClientTimeout / 4.0)
    session.Socket.ResumeOneSend ()
    let sinceLastPart = Stopwatch.StartNew ()

    // The connection is aborted that long after the part
    do! session.Run.WaitAsync timeout
    Assert.Equal (WebSocketState.Aborted, session.Socket.State)
    // Checking for progress once in the time would give the client up almost two times the time after its last part
    Assert.InRange (sinceLastPart.Elapsed, stalledClientTimeout * 0.9, stalledClientTimeout * 1.5)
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
    // Open a connection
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
    let! pong = receive session
    let! next = receive session
    let! complete = receive session
    let! secondPong = receive session
    Assert.Equal<string> (
        [| MessageTypes.Pong; MessageTypes.Next; MessageTypes.Complete; MessageTypes.Pong |],
        [| pong; next; complete; secondPong |] |> Seq.map _.Type
    )
    let data = (wantValueSome next.Payload).GetProperty "data"
    Assert.Equal (LargeResultSchema.Large.Length, data.GetProperty("large").GetString().Length)

    // The connection is still in order
    do! closeFromClient session
    Assert.Equal (ValueSome WebSocketCloseStatus.NormalClosure, session.Socket.ServerCloseStatus)
}

[<Fact>]
let ``A streamed result over the limit of what may wait reaches a client that reads as a whole`` () : Task = task {
    // Open a connection
    let session = startConnectionWith LargeResultSchema.executor id
    use _ = session.Scope
    do! initialize session

    // The client does not read while the items are resolved
    session.Socket.BlockSends ()
    subscribe session "parts" "{ parts @stream }"
    do! (fun () -> session.Socket.HasWaitingSend) |> waitUntil (fun () -> "The server did not send the initial payload")
    // The items are resolved in this time, and there is no room for all of them
    do! Task.Delay 200

    // The client reads again and gets every item
    session.Socket.ResumeSends ()
    let! messages = receiveUntilTerminal session "parts"
    let streamed =
        messages
        |> Seq.filter (fun message -> message.Type = MessageTypes.Next)
        |> Seq.map (fun message -> wantValueSome message.Payload)
        |> Seq.filter (hasProperty "incremental")
        |> Seq.collect (fun payload -> payload.GetProperty("incremental").EnumerateArray ())
        |> Seq.collect (fun entry -> entry.GetProperty("items").EnumerateArray ())
        |> Seq.map (fun item -> item.GetString().Length)
    Assert.Equal<int> (LargeResultSchema.Parts |> Seq.map _.Length, streamed)
    Assert.Equal (MessageTypes.Complete, messages |> List.last |> _.Type)

    // Close the connection
    do! closeFromClient session
}
