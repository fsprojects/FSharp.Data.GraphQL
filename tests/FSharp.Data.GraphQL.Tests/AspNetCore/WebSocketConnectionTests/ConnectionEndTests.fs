module FSharp.Data.GraphQL.Tests.AspNetCore.WebSocketConnectionTests.ConnectionEndTests

open System
open System.Net.WebSockets
open System.Threading
open System.Threading.Tasks
open Xunit

open FSharp.Data.GraphQL.Server.AspNetCore
open FSharp.Data.GraphQL.Shared.WebSockets
open FSharp.Data.GraphQL.Tests.AspNetCore
open FSharp.Data.GraphQL.Tests.AspNetCore.WebSocketConnectionTests.Common

[<Fact>]
let ``A connection that ends while its client does not read is aborted once the time for a graceful close has passed`` () : Task = task {
    // Open a connection with little time for a graceful close
    use lifetime = new CancellationTokenSource ()
    let session = startEndingConnectionWith lifetime.Token (TimeSpan.FromMilliseconds 100.0) TestSchema.executor id
    use _ = session.Scope
    do! initialize session

    // A pong waits for the client, which does not read
    session.Socket.BlockSends ()
    session.Socket.EnqueueText """{"type":"ping"}"""
    do! (fun () -> session.Socket.HasWaitingSend) |> waitUntil (fun () -> "The server did not send the pong")

    // The application stops, and the client has not read in time
    lifetime.Cancel ()
    do! session.Run.WaitAsync timeout
    Assert.Equal (WebSocketState.Aborted, session.Socket.State)
}

[<Fact>]
let ``A connection that ends while its client still reads sends what waits and closes gracefully`` () : Task = task {
    // Open a connection with enough time for a graceful close
    use lifetime = new CancellationTokenSource ()
    let session = startEndingConnectionWith lifetime.Token timeout TestSchema.executor id
    use _ = session.Scope
    do! initialize session

    // A pong waits for the client, which does not read yet
    session.Socket.BlockSends ()
    session.Socket.EnqueueText """{"type":"ping"}"""
    do! (fun () -> session.Socket.HasWaitingSend) |> waitUntil (fun () -> "The server did not send the pong")

    // The application stops, and the client reads the pong and the close
    lifetime.Cancel ()
    session.Socket.ResumeSends ()
    let! pong = receive session
    Assert.Equal (MessageTypes.Pong, pong.Type)
    do! session.Run.WaitAsync timeout
    Assert.Equal (ValueSome WebSocketCloseStatus.NormalClosure, session.Socket.ServerCloseStatus)
    Assert.Equal (WebSocketState.Closed, session.Socket.State)
}

[<Fact>]
let ``The message handled when the connection ends is still answered before the close`` () : Task = task {
    // Open a connection whose ping handler waits for the test
    use lifetime = new CancellationTokenSource ()
    let handling = TaskCompletionSource TaskCreationOptions.RunContinuationsAsynchronously
    let struct (gate, answerOnceOpen) = gatedPingHandler ()
    let handler : PingHandler = fun services payload ->
        handling.SetResult ()
        answerOnceOpen services payload
    let session = startEndingConnectionWith lifetime.Token timeout TestSchema.executor (withPingHandler handler)
    use _ = session.Scope
    do! initialize session

    // The server is handling a ping
    session.Socket.EnqueueText """{"type":"ping"}"""
    do! handling.Task.WaitAsync timeout

    // The application stops before the ping is answered, and the client still gets the pong
    lifetime.Cancel ()
    gate.SetResult ()
    let! pong = receive session
    Assert.Equal (MessageTypes.Pong, pong.Type)
    do! session.Run.WaitAsync timeout
    Assert.Equal (ValueSome WebSocketCloseStatus.NormalClosure, session.Socket.ServerCloseStatus)
}

[<Fact>]
let ``A connection that ends while the server waits for its client to read is aborted once the time for a graceful close has passed`` () : Task = task {
    // Open a connection with little time for a graceful close
    use lifetime = new CancellationTokenSource ()
    let struct (pings, handler) = countingPingHandler ()
    let session = startEndingConnectionWith lifetime.Token (TimeSpan.FromMilliseconds 100.0) TestSchema.executor (withPingHandler handler)
    use _ = session.Scope
    do! initialize session

    // The client does not read, so the control loop waits for room with a pong
    session.Socket.BlockSends ()
    for number in 1..8 do
        session.Socket.EnqueueText (numberedPing number largePongSize)
    do! (fun () -> pings.Value = 4) |> waitUntil (fun () -> "The server did not handle the pings whose pongs may wait")

    // The application stops, and no more pings are handled
    lifetime.Cancel ()
    do! session.Run.WaitAsync timeout
    Assert.Equal (WebSocketState.Aborted, session.Socket.State)
    Assert.Equal (4, pings.Value)
}

[<Fact>]
let ``What a client sent before it left without reading is still handled`` () : Task = task {
    // Open a connection with little time for a graceful close
    let struct (pings, handler) = countingPingHandler ()
    let session =
        startEndingConnectionWith CancellationToken.None (TimeSpan.FromMilliseconds 100.0) TestSchema.executor (withPingHandler handler)
    use _ = session.Scope
    do! initialize session

    // The client sends pings without reading the pongs, and leaves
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
    // Open a connection with little time for a graceful close
    let session = startEndingConnectionWith CancellationToken.None (TimeSpan.FromMilliseconds 100.0) TestSchema.executor id
    use _ = session.Scope
    do! initialize session

    // The client stops reading and sends what ends the connection
    session.Socket.BlockSends ()
    session.Socket.EnqueueText """{"type":"ping"}"""
    session.Socket.EnqueueText """{"type":"unknown"}"""

    // The close cannot reach the client
    do! session.Run.WaitAsync timeout
    Assert.Equal (WebSocketState.Aborted, session.Socket.State)
}

[<Fact>]
let ``A client that stops reading and then sends a message over the size limit has its connection aborted`` () : Task = task {
    // Open a connection that gives up on a stalled client soon
    let sizeLimit = 2 * largePongSize
    let session = startConnectionForStalledClient (TimeSpan.FromMilliseconds 100.0) (withSizeLimit sizeLimit)
    use _ = session.Scope
    do! initialize session

    // The client stops reading while a pong waits for room, and sends what ends the connection
    session.Socket.BlockSends ()
    for number in 1..handledWithoutReading do
        session.Socket.EnqueueText (numberedPing number largePongSize)
    // The server reads no more after this message, and gets to it only once the client has made room for the last pong
    session.Socket.EnqueueText (paddedMessage MessageTypes.Ping (sizeLimit + 1))

    // The connection does not wait for the client forever
    do! session.Run.WaitAsync timeout
    Assert.Equal (WebSocketState.Aborted, session.Socket.State)
}

[<Fact>]
let ``A connection that ends before connection_init is closed with 1000`` () : Task = task {
    // Open a connection that waits for connection_init for as long as it takes
    use lifetime = new CancellationTokenSource ()
    let session =
        startEndingConnectionWith lifetime.Token WebSocketConnectionLimits.GracefulCloseTimeout TestSchema.executor (fun options -> {
            options with
                WebsocketOptions = { options.WebsocketOptions with ConnectionInitTimeout = Timeout.InfiniteTimeSpan }
        })
    use _ = session.Scope

    // The application stops before it comes
    lifetime.Cancel ()
    do! session.Run.WaitAsync timeout
    Assert.Equal (ValueSome WebSocketCloseStatus.NormalClosure, session.Socket.ServerCloseStatus)
}
