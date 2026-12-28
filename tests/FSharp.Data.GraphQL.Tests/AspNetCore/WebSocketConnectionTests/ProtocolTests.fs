module FSharp.Data.GraphQL.Tests.AspNetCore.WebSocketConnectionTests.ProtocolTests

open System
open System.Net.WebSockets
open System.Text.Json
open System.Threading.Tasks
open Xunit

open FSharp.Data.GraphQL.Server.AspNetCore
open FSharp.Data.GraphQL.Shared.WebSockets
open FSharp.Data.GraphQL.Tests.AspNetCore.WebSocketConnectionTests.Common
open FSharp.Data.GraphQL.Tests.ParserTests.SyntaxErrorTests

[<Fact>]
let ``Connection is closed with 4408 when connection_init does not arrive in time`` () : Task = task {
    // Open a connection that waits for connection_init only for a moment
    let session =
        startConnection (fun options -> {
            options with
                WebsocketOptions = { options.WebsocketOptions with ConnectionInitTimeout = TimeSpan.FromMilliseconds 100.0 }
        })
    use _ = session.Scope

    // The client never initializes it
    do! waitForTask timeout "The connection did not end after the initialization timeout" session.Run
    do! session.Run
    session.Socket.ServerCloseStatus |> equals (ValueSome (enum<WebSocketCloseStatus> CustomWebSocketStatus.ConnectionTimeout))
}

[<Fact>]
let ``Subscribe before connection_init closes the connection with 4401`` () : Task = task {
    // Open a connection without initializing it
    let session = start ()
    use _ = session.Scope

    // Run a query first
    subscribe session "1" """{ hero(id: "1000") { name } }"""
    do! waitForTask timeout "The connection did not end after the unauthorized subscribe" session.Run
    do! session.Run
    session.Socket.ServerCloseStatus |> equals (ValueSome (enum<WebSocketCloseStatus> CustomWebSocketStatus.Unauthorized))
}

[<Fact>]
let ``A second connection_init closes the connection with 4429`` () : Task = task {
    // Open a connection
    let session = start ()
    use _ = session.Scope
    do! initialize session

    // Initialize it again, which ends it
    session.Socket.EnqueueText """{"type":"connection_init"}"""
    do! waitForTask timeout "The connection did not end after the second connection_init" session.Run
    do! session.Run
    session.Socket.ServerCloseStatus |> equals (ValueSome (enum<WebSocketCloseStatus> CustomWebSocketStatus.TooManyInitializationRequests))
}

[<Fact>]
let ``Client close ends the connection with a normal closure`` () : Task = task {
    // Open a connection
    let session = start ()
    use _ = session.Scope
    do! initialize session

    // The server answers the close of the client
    do! closeFromClient session
    session.Socket.ServerCloseStatus |> equals (ValueSome WebSocketCloseStatus.NormalClosure)
}

[<Fact>]
let ``Ping is answered with pong`` () : Task = task {
    // Open a connection
    let session = start ()
    use _ = session.Scope
    do! initialize session

    // Send a ping
    session.Socket.EnqueueText """{"type":"ping"}"""

    // The answer is a pong
    let! pong = receive session
    pong.Type |> equals MessageTypes.Pong

    // Close the connection
    do! closeFromClient session
}

[<Fact>]
let ``A query is answered with next and complete`` () : Task = task {
    // Open a connection
    let session = start ()
    use _ = session.Scope
    do! initialize session

    // Run a query
    subscribe session "1" """{ hero(id: "1000") { name } }"""
    let! messages = receiveUntilTerminal session "1"

    // Its result comes in one message, and then the operation is complete
    messages |> List.map _.Type |> equals [ MessageTypes.Next; MessageTypes.Complete ]
    (wantValueSome messages.Head.Payload).GetProperty("data").GetProperty("hero").GetProperty("name").GetString ()
    |> equals "Luke Skywalker"

    // Close the connection
    do! closeFromClient session
}

[<Fact>]
let ``The operation that the payload names is the one that runs`` () : Task = task {
    // Open a connection
    let session = start ()
    use _ = session.Scope
    do! initialize session

    // Run the second operation of a document
    """query A { a: hero(id: "1000") { name } } query B { b: hero(id: "1001") { name } }"""
    |> subscribeToOperation session "1" "B"
    let! messages = receiveUntilTerminal session "1"

    // The result is that of the second one
    messages |> List.map _.Type |> equals [ MessageTypes.Next; MessageTypes.Complete ]
    (wantValueSome messages.Head.Payload).GetProperty("data").GetProperty("b").GetProperty("name").GetString ()
    |> equals "Darth Vader"

    // Close the connection
    do! closeFromClient session
}

[<Fact>]
let ``A name that no operation has is answered with an error message`` () : Task = task {
    // Open a connection
    let session = start ()
    use _ = session.Scope
    do! initialize session

    // Name an operation that the document does not have
    """query A { hero(id: "1000") { name } }"""
    |> subscribeToOperation session "1" "B"
    let! messages = receiveUntilTerminal session "1"

    // The error names it
    let error = List.exactlyOne messages
    error.Type |> equals MessageTypes.Error
    let payload = wantValueSome error.Payload
    payload[0].GetProperty("message").GetString ()
    |> equals "The document has no operation named 'B'."

    // Close the connection
    do! closeFromClient session
}

[<Fact>]
let ``A request error is sent as an error message`` () : Task = task {
    // Open a connection
    let session = start ()
    use _ = session.Scope
    do! initialize session

    // Select a field that does not exist
    subscribe session "1" """{ hero(id: "1000") { nope } }"""
    let! messages = receiveUntilTerminal session "1"

    // The error names the field, and its payload is a list of errors
    let error = List.exactlyOne messages
    error.Type |> equals MessageTypes.Error
    let payload = wantValueSome error.Payload
    payload.ValueKind |> equals JsonValueKind.Array
    Assert.Contains ("nope", payload[0].GetProperty("message").GetString ())

    // Close the connection
    do! closeFromClient session
}

[<Theory>]
[<ClassData(typeof<SyntaxErrorCases>)>]
let ``A syntax error is sent as an error message with its place`` (query : string, line : int, column : int) : Task = task {
    // Open a connection
    let session = start ()
    use _ = session.Scope
    do! initialize session

    // Send a document that does not parse
    query |> subscribe session "1"
    let! messages = receiveUntilTerminal session "1"

    // The error has the place of the mistake
    let error = List.exactlyOne messages
    error.Type |> equals MessageTypes.Error
    Assert.Single ((wantValueSome error.Payload).EnumerateArray ())
    |> assertSyntaxErrorJson query line column

    // Close the connection
    do! closeFromClient session

    // The error is the last message of the operation: the protocol allows no complete after it
    let hasMore, message = session.Socket.Sent.TryRead ()
    Assert.False (hasMore, $"Expected no message after the error, but got: %s{message}")
}

[<Fact>]
let ``A duplicate subscription id closes the connection with 4409`` () : Task = task {
    // Open a connection
    let session = start ()
    use _ = session.Scope
    do! initialize session

    // Start two subscriptions with one id, which ends the connection
    subscribe session "1" """subscription { watchMoon(id: "1") { id isMoon } }"""
    subscribe session "1" """subscription { watchMoon(id: "2") { id isMoon } }"""
    do! waitForTask timeout "The connection did not end after the duplicate subscription id" session.Run
    do! session.Run
    session.Socket.ServerCloseStatus |> equals (ValueSome (enum<WebSocketCloseStatus> CustomWebSocketStatus.SubscriberAlreadyExists))
}

[<Fact>]
let ``Client complete cancels the subscription and frees its id`` () : Task = task {
    // Open a connection
    let session = start ()
    use _ = session.Scope
    do! initialize session

    // Complete a subscription and use its id again
    subscribe session "1" """subscription { watchMoon(id: "1") { id isMoon } }"""
    session.Socket.EnqueueText """{"id":"1","type":"complete"}"""
    subscribe session "1" """{ hero(id: "1000") { name } }"""
    let! messages = receiveUntilTerminal session "1"

    // Only the second operation is answered
    messages |> List.map _.Type |> equals [ MessageTypes.Next; MessageTypes.Complete ]

    // Close the connection
    do! closeFromClient session
}

[<Fact>]
let ``A query with defer delivers the incremental payloads then complete`` () : Task = task {
    // Open a connection
    let session = start ()
    use _ = session.Scope
    do! initialize session

    // Run a query with a deferred field
    subscribe session "1" """{ hero(id: "1000") { name homePlanet @defer } }"""
    let! messages = receiveUntilTerminal session "1"

    // The payloads come before the complete
    messages |> List.map _.Type |> equals [ MessageTypes.Next; MessageTypes.Next; MessageTypes.Next; MessageTypes.Next; MessageTypes.Complete ]
    let payloads =
        messages
        |> List.filter (fun message -> message.Type = MessageTypes.Next)
        |> List.map (fun message -> wantValueSome message.Payload)

    // The initial one has null in place of the deferred field
    let initial = List.head payloads
    Assert.True (initial.GetProperty("hasNext").GetBoolean (), "The initial payload must have hasNext true")
    initial.GetProperty("data").GetProperty("hero").GetProperty("homePlanet").ValueKind |> equals JsonValueKind.Null

    // The final one only says that nothing follows
    let final = List.last payloads
    Assert.False (final.GetProperty("hasNext").GetBoolean (), "The final payload must have hasNext false")
    Assert.False (hasProperty "data" final, "The final payload must not carry data")

    // The deferred field comes in one between them
    let delivered = payloads |> List.find (hasProperty "incremental")
    Assert.Contains ("Tatooine", (delivered.GetProperty("incremental")[0]).GetProperty("data").GetRawText ())

    // Close the connection
    do! closeFromClient session
}

[<Fact>]
let ``Closing the connection cancels a running subscription`` () : Task = task {
    // Open a connection
    let session = start ()
    use _ = session.Scope
    do! initialize session

    // Start a subscription that does not end by itself
    subscribe session "1" """subscription { watchMoon(id: "1") { id isMoon } }"""

    // Its connection still closes normally
    do! closeFromClient session
    session.Socket.ServerCloseStatus |> equals (ValueSome WebSocketCloseStatus.NormalClosure)
}

[<Fact>]
let ``A close reason that does not fit into a close frame is cut between two characters`` () : Task = task {
    // Open a connection
    let session = start ()
    use _ = session.Scope
    do! initialize session

    // Use one id twice. Of the 123 bytes a reason can have, the start of this one leaves 102 for the id, whose characters take four each
    let emoji = "\U0001F600"
    let longId = String.replicate 100 emoji
    subscribe session longId """subscription { watchMoon(id: "1") { id isMoon } }"""
    subscribe session longId """subscription { watchMoon(id: "2") { id isMoon } }"""

    // The reason is cut after the last character that fits as a whole
    do! session.Run.WaitAsync timeout
    Assert.Equal (ValueSome (enum<WebSocketCloseStatus> CustomWebSocketStatus.SubscriberAlreadyExists), session.Socket.ServerCloseStatus)
    Assert.Equal ("Subscriber for Id = '" + String.replicate 25 emoji, session.Socket.CloseStatusDescription)
}
