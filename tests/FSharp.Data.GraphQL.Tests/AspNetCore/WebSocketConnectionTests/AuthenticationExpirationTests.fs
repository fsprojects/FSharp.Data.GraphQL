module FSharp.Data.GraphQL.Tests.AspNetCore.WebSocketConnectionTests.AuthenticationExpirationTests

open System
open System.Net.WebSockets
open System.Threading
open System.Threading.Tasks
open Microsoft.Extensions.Time.Testing
open Xunit

open FSharp.Data.GraphQL.Server.AspNetCore
open FSharp.Data.GraphQL.Shared.WebSockets
open FSharp.Data.GraphQL.Tests.AspNetCore
open FSharp.Data.GraphQL.Tests.AspNetCore.WebSocketConnectionTests.Common

// How a connection ends once the authentication of its client expires. The handler of connection_init tells when that is; the tests of
// the endpoint take the time from the authentication of the handshake.

let private acceptUntil (expires : DateTimeOffset) =
    withConnectionInitHandler (fun _ _ _ -> Task.FromResult (ConnectionInitResult.AcceptedUntil (expires, ValueNone)))

/// Checks that the connection was closed because of the authentication, and not for another reason
let private assertExpired (session : Session) : Task = task {
    do! session.Run
    Assert.Equal (ValueSome (enum<WebSocketCloseStatus> CustomWebSocketStatus.Forbidden), session.Socket.ServerCloseStatus)
    Assert.Equal ("Authentication expired", session.Socket.CloseStatusDescription)
}

[<Fact>]
let ``A connection is closed with 4403 when the authentication of its client expires, and not before`` () : Task = task {
    // Open a connection for an hour
    let clock = FakeTimeProvider ()
    let session = startConnectionWithClock clock (acceptUntil (clock.GetUtcNow().AddHours 1.0))
    use _ = session.Scope
    do! initialize session

    // A minute before the time it still works
    clock.Advance (TimeSpan.FromMinutes 59.0)
    session.Socket.EnqueueText """{"type":"ping"}"""
    let! pong = receive session
    Assert.Equal (MessageTypes.Pong, pong.Type)
    Assert.Equal (ValueNone, session.Socket.ServerCloseStatus)

    // Then it ends, although the client is still there
    do! session.Run |> advanceUntilEnd clock "The connection did not end with the authentication of its client"
    do! assertExpired session
}

[<Fact>]
let ``A running subscription does not keep the connection of a client whose authentication has expired`` () : Task = task {
    // Open a connection for an hour
    let clock = FakeTimeProvider ()
    let session = startConnectionWithClock clock (acceptUntil (clock.GetUtcNow().AddHours 1.0))
    use _ = session.Scope
    do! initialize session

    // Start a subscription that does not end by itself. The pong shows that the server has handled it
    subscribe session "1" """subscription { watchMoon(id: "1") { id isMoon } }"""
    session.Socket.EnqueueText """{"type":"ping"}"""
    let! pong = receive session
    Assert.Equal (MessageTypes.Pong, pong.Type)

    // It ends with the authentication
    do! session.Run |> advanceUntilEnd clock "The connection did not end with the authentication of its client"
    do! assertExpired session
}

[<Fact>]
let ``The message handled when the authentication expires is still answered, and the operation after it does not run`` () : Task = task {
    // Open a connection for an hour, whose ping handler waits for the test
    let clock = FakeTimeProvider ()
    let struct (gate, handler) = gatedPingHandler ()
    let operations = ref 0
    let countOperations (options : GraphQLOptions<Root>) = {
        options with
            RootFactory =
                fun context ->
                    Interlocked.Increment operations |> ignore
                    options.RootFactory context
    }
    let session =
        startConnectionWithClock clock (acceptUntil (clock.GetUtcNow().AddHours 1.0) >> withPingHandler handler >> countOperations)
    use _ = session.Scope
    do! initialize session

    // The server is handling a ping, and an operation waits behind it
    session.Socket.EnqueueText """{"type":"ping"}"""
    subscribe session "1" """{ hero(id: "1000") { name } }"""
    let bothRead = 1 + 2
    do!
        (fun () -> session.Socket.DeliveredMessages = bothRead)
        |> waitUntil (fun () -> "The server did not read the ping and the operation")

    // The authentication expires before the ping is answered
    clock.Advance (TimeSpan.FromHours 1.0)
    gate.SetResult ()
    do! session.Run |> advanceUntilEnd clock "The connection did not end with the authentication of its client"
    do! assertExpired session

    // The client gets the pong and nothing else
    let! pong = receive session
    Assert.Equal (MessageTypes.Pong, pong.Type)
    Assert.Equal (1 + 1, session.Socket.SentFrames)
    Assert.Equal (0, operations.Value)
}

[<Fact>]
let ``A client whose credentials have expired already is not acknowledged`` () : Task = task {
    // Open a connection whose handler does not look at the time itself
    let clock = FakeTimeProvider ()
    let session = startConnectionWithClock clock (acceptUntil (clock.GetUtcNow ()))
    use _ = session.Scope

    // Initialize it, which ends it
    session.Socket.EnqueueText """{"type":"connection_init"}"""
    do! waitForTask timeout "The connection did not end after a client with expired credentials initialized it" session.Run
    do! assertExpired session
    Assert.Equal (0, session.Socket.SentFrames)
}

/// A timer cannot wait that long
[<Fact>]
let ``Authentication that is valid for years does not disturb the connection`` () : Task = task {
    // Open a connection for as long as a date can tell
    let clock = FakeTimeProvider ()
    let session = startConnectionWithClock clock (acceptUntil DateTimeOffset.MaxValue)
    use _ = session.Scope
    do! initialize session

    // It still works after a year
    clock.Advance (TimeSpan.FromDays 365.0)
    session.Socket.EnqueueText """{"type":"ping"}"""
    let! pong = receive session
    Assert.Equal (MessageTypes.Pong, pong.Type)

    // It does not wait for the time when the client leaves
    do! closeFromClient session
    Assert.Equal (ValueSome WebSocketCloseStatus.NormalClosure, session.Socket.ServerCloseStatus)
}
