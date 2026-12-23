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
