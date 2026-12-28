module FSharp.Data.GraphQL.Tests.AspNetCore.WebSocketConnectionTests.ConnectionInitTests

open System
open System.Net.WebSockets
open System.Text.Json
open System.Threading
open System.Threading.Tasks
open Microsoft.Extensions.Logging
open Xunit

open FSharp.Data.GraphQL.Server.AspNetCore
open FSharp.Data.GraphQL.Shared.WebSockets
open FSharp.Data.GraphQL.Tests.AspNetCore
open FSharp.Data.GraphQL.Tests.AspNetCore.WebSocketConnectionTests.Common

// The handler of connection_init, which decides whether a client may run operations. That the user it sets is the one of the
// operations is a matter of the HTTP context, so the tests of the endpoint show it.

let private withConnectionInitHandler (handler : ConnectionInitHandler) (options : GraphQLOptions<Root>) = {
    options with
        WebsocketOptions = { options.WebsocketOptions with ConnectionInitHandler = ValueSome handler }
}

[<Fact>]
let ``Without a handler every client is accepted and the acknowledgement has no payload`` () : Task = task {
    // Open a connection
    let session = start ()
    use _ = session.Scope

    // Send credentials that nobody checks
    session.Socket.EnqueueText """{"type":"connection_init","payload":{"token":"invalid"}}"""

    // The client is accepted
    let! acknowledgement = receive session
    Assert.Equal (MessageTypes.ConnectionAck, acknowledgement.Type)
    Assert.Equal (ValueNone, acknowledgement.Payload)

    // Close the connection
    do! closeFromClient session
}

[<Fact>]
let ``The handler accepts a client by its payload and answers with a payload of its own`` () : Task = task {
    // Open a connection whose handler greets the user that the payload names
    let handler : ConnectionInitHandler = fun _ payload ->
        let user = (wantValueSome payload).RootElement.GetProperty("user").GetString ()
        ConnectionInitResult.Accepted (ValueSome (JsonSerializer.SerializeToDocument {| greeting = $"Hello %s{user}" |}))
        |> Task.FromResult
    let session = startConnection (withConnectionInitHandler handler)
    use _ = session.Scope

    // Initialize it
    session.Socket.EnqueueText """{"type":"connection_init","payload":{"user":"luke"}}"""

    // The acknowledgement carries the greeting
    let! acknowledgement = receive session
    Assert.Equal (MessageTypes.ConnectionAck, acknowledgement.Type)
    Assert.Equal ("Hello luke", (wantValueSome acknowledgement.Payload).GetProperty("greeting").GetString ())

    // The client can run operations
    subscribe session "1" """{ hero(id: "1000") { name } }"""
    let! messages = receiveUntilTerminal session "1"
    Assert.Equal<string list> ([ MessageTypes.Next; MessageTypes.Complete ], messages |> List.map _.Type)

    // Close the connection
    do! closeFromClient session
}

[<Theory>]
[<InlineData("""{"type":"connection_init"}""")>]
[<InlineData("""{"type":"connection_init","payload":null}""")>]
let ``The handler gets no payload when the client sends none`` (connectionInit : string) : Task = task {
    // Open a connection whose handler keeps the payload
    let received = ref ValueNone
    let handler : ConnectionInitHandler = fun _ payload ->
        received.Value <- ValueSome payload
        Task.FromResult (ConnectionInitResult.Accepted ValueNone)
    let session = startConnection (withConnectionInitHandler handler)
    use _ = session.Scope

    // Initialize it
    session.Socket.EnqueueText connectionInit
    let! acknowledgement = receive session
    Assert.Equal (MessageTypes.ConnectionAck, acknowledgement.Type)
    Assert.Equal (ValueSome ValueNone, received.Value)

    // Close the connection
    do! closeFromClient session
}

[<Fact>]
let ``A rejected client gets 4403 with the reason, and the operation it has sent already does not run`` () : Task = task {
    // Open a connection whose handler waits before it rejects the client
    let gate = TaskCompletionSource TaskCreationOptions.RunContinuationsAsynchronously
    let handler : ConnectionInitHandler = fun _ _ -> task {
        do! gate.Task
        return ConnectionInitResult.Rejected "The token has expired"
    }
    let operations = ref 0
    let countOperations (options : GraphQLOptions<Root>) = {
        options with
            RootFactory =
                fun context ->
                    Interlocked.Increment operations |> ignore
                    options.RootFactory context
    }
    let session = startConnection (withConnectionInitHandler handler >> countOperations)
    use _ = session.Scope

    // Send an operation without waiting for the decision
    session.Socket.EnqueueText """{"type":"connection_init"}"""
    subscribe session "1" """{ hero(id: "1000") { name } }"""
    gate.SetResult ()

    // The connection ends without running it
    do! waitForTask timeout "The connection did not end after the client was rejected" session.Run
    do! session.Run
    Assert.Equal (ValueSome (enum<WebSocketCloseStatus> CustomWebSocketStatus.Forbidden), session.Socket.ServerCloseStatus)
    Assert.Equal ("The token has expired", session.Socket.CloseStatusDescription)
    Assert.Equal (0, session.Socket.SentFrames)
    Assert.Equal (0, operations.Value)
}

[<Fact>]
let ``A handler that fails lets nobody in, and only the log tells why`` () : Task = task {
    // Open a connection whose handler cannot reach the service that knows the tokens
    let handler : ConnectionInitHandler = fun _ _ -> raise (InvalidOperationException "The token service at 10.0.0.1 is down")
    let logger = RecordingLogger ()
    let session = startConnectionLogging logger (withConnectionInitHandler handler)
    use _ = session.Scope

    // Initialize it, which ends it without an acknowledgement
    session.Socket.EnqueueText """{"type":"connection_init"}"""
    do! waitForTask timeout "The connection did not end after the handler failed" session.Run
    do! session.Run
    Assert.Equal (ValueSome WebSocketCloseStatus.InternalServerError, session.Socket.ServerCloseStatus)
    Assert.Equal ("Internal server error", session.Socket.CloseStatusDescription)
    Assert.Equal (0, session.Socket.SentFrames)

    // The log names what has failed
    let struct (_, message) =
        logger.Entries
        |> Seq.filter (fun struct (level, _) -> level = LogLevel.Error)
        |> Assert.Single
    Assert.Equal ("The handler of ConnectionInit failed", message)
}

[<Fact>]
let ``A handler that stops with the connection is no failure`` () : Task = task {
    // Open a connection whose handler waits until the application stops
    use stopping = new CancellationTokenSource ()
    let started = TaskCompletionSource TaskCreationOptions.RunContinuationsAsynchronously
    let handler : ConnectionInitHandler = fun _ _ -> task {
        started.SetResult ()
        do! Task.Delay (Timeout.InfiniteTimeSpan, stopping.Token)
        return ConnectionInitResult.Accepted ValueNone
    }
    let session =
        startEndingConnectionWith
            stopping.Token
            WebSocketConnectionLimits.GracefulCloseTimeout
            TestSchema.executor
            (withConnectionInitHandler handler)
    use _ = session.Scope
    session.Socket.EnqueueText """{"type":"connection_init"}"""
    do! waitForTask timeout "The handler was not called" started.Task

    // Stop the application
    stopping.Cancel ()
    do! waitForTask timeout "The connection did not end after the application stopped" session.Run
    do! session.Run
    Assert.Equal (ValueSome WebSocketCloseStatus.NormalClosure, session.Socket.ServerCloseStatus)
    Assert.Equal (0, session.Socket.SentFrames)
}
