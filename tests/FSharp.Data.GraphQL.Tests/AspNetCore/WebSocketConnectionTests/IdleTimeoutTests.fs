module FSharp.Data.GraphQL.Tests.AspNetCore.WebSocketConnectionTests.IdleTimeoutTests

open System
open System.Net.WebSockets
open System.Threading.Tasks
open Microsoft.Extensions.Time.Testing
open Xunit

open FSharp.Data.GraphQL.Server.AspNetCore
open FSharp.Data.GraphQL.Shared.WebSockets
open FSharp.Data.GraphQL.Tests.AspNetCore
open FSharp.Data.GraphQL.Tests.AspNetCore.WebSocketConnectionTests.Common

let private idleTimeout = TimeSpan.FromHours 1.0

/// Almost as long as a connection may be idle
let private almostIdleTimeout = idleTimeout - TimeSpan.FromMinutes 1.0

let private withIdleTimeout (options : GraphQLOptions<Root>) = {
    options with
        WebsocketOptions = { options.WebsocketOptions with IdleTimeout = ValueSome idleTimeout }
}

/// Moves the clock on, and checks that the connection stays open
let private assertOpenAfter (time : TimeSpan) (clock : FakeTimeProvider) (session : Session) : Task = task {
    clock.Advance time
    // Whatever would close the connection, it does in this time
    do! Task.Delay 50
    Assert.Equal (ValueNone, session.Socket.ServerCloseStatus)
}

/// Checks that a connection that is idle from now on is closed once the time has passed, and not before
let private assertClosedWhenIdle (clock : FakeTimeProvider) (session : Session) : Task = task {
    do! session |> assertOpenAfter almostIdleTimeout clock
    do! session.Run |> advanceUntilEnd clock "The idle connection did not end"
    do! session.Run
    Assert.Equal (ValueSome WebSocketCloseStatus.NormalClosure, session.Socket.ServerCloseStatus)
    Assert.Equal ("Idle timeout", session.Socket.CloseStatusDescription)
}

[<Fact>]
let ``A connection stays open by default, however long its client does nothing`` () : Task = task {
    // Open a connection with the default options
    let clock = FakeTimeProvider ()
    let session = startConnectionWithClock clock TestSchema.executor id
    use _ = session.Scope
    do! initialize session

    // It still works after a week
    clock.Advance (TimeSpan.FromDays 7.0)
    do! pingPong session

    // Close the connection
    do! closeFromClient session
}

[<Fact>]
let ``A connection is closed with 1000 when its client has sent nothing for the time`` () : Task = task {
    // Open a connection that may be idle for an hour
    let clock = FakeTimeProvider ()
    let session = startConnectionWithClock clock TestSchema.executor withIdleTimeout
    use _ = session.Scope
    do! initialize session

    // Every message starts the time again
    for _ in 1..3 do
        clock.Advance almostIdleTimeout
        do! pingPong session

    // Without one the connection ends
    do! session |> assertClosedWhenIdle clock
}

[<Fact>]
let ``A connection is not idle while a subscription runs`` () : Task = task {
    // Open a connection that may be idle for an hour
    let clock = FakeTimeProvider ()
    let session = startConnectionWithClock clock TestSchema.executor withIdleTimeout
    use _ = session.Scope
    do! initialize session

    // Start a subscription that does not end by itself
    subscribe session "1" """subscription { watchMoon(id: "1") { id isMoon } }"""
    do! pingPong session

    // Its client only waits for events, for longer than it may be idle
    for _ in 1..3 do
        do! session |> assertOpenAfter idleTimeout clock
    do! pingPong session

    // Once the client has completed it, the connection can be idle
    session.Socket.EnqueueText """{"type":"complete","id":"1"}"""
    do! pingPong session
    do! session |> assertClosedWhenIdle clock
}

[<Fact>]
let ``The time starts when the last operation ends, and not with the last message of the client`` () : Task = task {
    // Open a connection that may be idle for an hour
    let clock = FakeTimeProvider ()
    let struct (slow, executor) = TestSchema.createGatedExecutor ()
    let session = startConnectionWithClock clock executor withIdleTimeout
    use _ = session.Scope
    do! initialize session

    // Start an operation that ends by itself, long after the last message of the client
    subscribe session "1" "{ fast ... @defer { slow } }"
    let! initial = receive session
    Assert.Equal (MessageTypes.Next, initial.Type)
    do! session |> assertOpenAfter (3.0 * idleTimeout) clock
    slow.SetResult "slow"
    let! rest = receiveUntilTerminal session "1"
    Assert.Equal (MessageTypes.Complete, (List.last rest).Type)

    // The client has the whole time from then on
    do! session |> assertClosedWhenIdle clock
}

[<Fact>]
let ``An idle timeout that is not positive fails when the middleware is created`` () =
    // Create the middleware with an invalid timeout
    let error =
        Assert.Throws<ArgumentOutOfRangeException> (fun () ->
            createMiddleware (fun options -> { options with IdleTimeout = ValueSome TimeSpan.Zero })
        )

    // The error names the option
    Assert.Contains (nameof Unchecked.defaultof<GraphQLTransportWSOptions>.IdleTimeout, error.Message, StringComparison.Ordinal)
