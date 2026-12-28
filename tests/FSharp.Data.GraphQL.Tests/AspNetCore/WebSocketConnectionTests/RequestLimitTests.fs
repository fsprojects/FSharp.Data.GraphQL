module FSharp.Data.GraphQL.Tests.AspNetCore.WebSocketConnectionTests.RequestLimitTests

open System
open System.Net.WebSockets
open System.Threading.Tasks
open Xunit

open FSharp.Data.GraphQL.Server.AspNetCore
open FSharp.Data.GraphQL.Shared
open FSharp.Data.GraphQL.Shared.WebSockets
open FSharp.Data.GraphQL.Tests.AspNetCore.WebSocketConnectionTests.Common

// The limits of the members of a request that the server keeps as JSON

let private requestLimit = 100

let private startWithRequestLimits () =
    startConnection (fun options -> { options with MaxVariablesSize = requestLimit; MaxExtensionsSize = requestLimit })

/// The payload of a request with a member that is an object of exactly the given size, and has the variable of the query
let private payloadWith (memberName : string) (size : int) =
    let build (padding : string) = $"""{{"id":"1000","padding":"%s{padding}"}}"""
    let value = build (String ('x', size - (build "").Length))
    let variables = if memberName = RequestMembers.Variables then "" else ""","variables":{"id":"1000"}"""
    $"""{{"query":"query ($id: String!) {{ hero(id: $id) {{ name }} }}"%s{variables},"%s{memberName}":%s{value}}}"""

[<Theory>]
[<InlineData(RequestMembers.Variables)>]
[<InlineData(RequestMembers.Extensions)>]
let ``A request over a limit gets an error message and the connection goes on`` (memberName : string) : Task = task {
    // Open a connection with small limits
    let session = startWithRequestLimits ()
    use _ = session.Scope
    do! initialize session

    // Send a request one byte over one of them
    payloadWith memberName (requestLimit + 1) |> subscribeWithPayload session "1"
    let! messages = receiveUntilTerminal session "1"

    // The error names the member and the limit
    let error = List.exactlyOne messages
    error.Type |> equals MessageTypes.Error
    (wantValueSome error.Payload).EnumerateArray ()
    |> Assert.Single
    |> _.GetProperty("message")
    |> _.GetString()
    |> equals $"The '%s{memberName}' of the request exceed the maximum size of %d{requestLimit} bytes."

    // The id is free again, and a request of the largest size is executed
    payloadWith memberName requestLimit |> subscribeWithPayload session "1"
    let! messages = receiveUntilTerminal session "1"
    messages |> List.map _.Type |> equals [ MessageTypes.Next; MessageTypes.Complete ]

    // Close the connection
    do! closeFromClient session
}

[<Fact>]
let ``A request over a limit is recognized when the type of the message comes after it`` () : Task = task {
    // Open a connection with small limits
    let session = startWithRequestLimits ()
    use _ = session.Scope
    do! initialize session

    // Send a request over the limit, whose message only says at its end that it is one
    session.Socket.EnqueueText $"""{{"payload":%s{payloadWith RequestMembers.Variables (requestLimit + 1)},"id":"1","type":"subscribe"}}"""
    let! messages = receiveUntilTerminal session "1"

    // It is rejected all the same
    messages |> List.map _.Type |> equals [ MessageTypes.Error ]

    // Close the connection
    do! closeFromClient session
}

[<Fact>]
let ``A request over a limit before connection_init closes the connection with 4401`` () : Task = task {
    // Open a connection with small limits, without initializing it
    let session = startWithRequestLimits ()
    use _ = session.Scope

    // Send a request over the limit first
    payloadWith RequestMembers.Variables (requestLimit + 1) |> subscribeWithPayload session "1"

    // The server closes the connection, as for any other request
    do! waitForTask timeout "The connection did not end after the unauthorized subscribe" session.Run
    do! session.Run
    session.Socket.ServerCloseStatus |> equals (ValueSome (enum<WebSocketCloseStatus> CustomWebSocketStatus.Unauthorized))
}

[<Fact>]
let ``A request over a limit with the id of a running subscription closes the connection with 4409`` () : Task = task {
    // Open a connection with small limits
    let session = startWithRequestLimits ()
    use _ = session.Scope
    do! initialize session

    // Use the id of a running subscription for a request over the limit
    subscribe session "1" """subscription { watchMoon(id: "1") { id isMoon } }"""
    payloadWith RequestMembers.Variables (requestLimit + 1) |> subscribeWithPayload session "1"

    // The server closes the connection, as for any other request
    do! waitForTask timeout "The connection did not end after the duplicate subscription id" session.Run
    do! session.Run
    session.Socket.ServerCloseStatus
    |> equals (ValueSome (enum<WebSocketCloseStatus> CustomWebSocketStatus.SubscriberAlreadyExists))
}

[<Fact>]
let ``The limits of a request do not apply to the payload of a ping`` () : Task = task {
    // Open a connection with small limits
    let session = startWithRequestLimits ()
    use _ = session.Scope
    do! initialize session

    // Send a ping with a payload over the limits
    let payload = payloadWith RequestMembers.Variables (requestLimit + 1)
    session.Socket.EnqueueText $"""{{"type":"ping","payload":%s{payload}}}"""

    // The pong returns it in full
    let! pong = receive session
    pong.Type |> equals MessageTypes.Pong
    (wantValueSome pong.Payload).GetRawText () |> equals payload

    // Close the connection
    do! closeFromClient session
}
