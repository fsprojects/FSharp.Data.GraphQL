module FSharp.Data.GraphQL.Tests.AspNetCore.WebSocketEndpointTests.AuthenticationExpirationTests

open System
open System.Collections.Concurrent
open System.Net.WebSockets
open System.Threading.Tasks
open Microsoft.AspNetCore.Builder
open Microsoft.Extensions.DependencyInjection
open Microsoft.Extensions.Time.Testing
open Microsoft.Net.Http.Headers
open Xunit

open FSharp.Data.GraphQL.Server.AspNetCore
open FSharp.Data.GraphQL.Shared.WebSockets
open FSharp.Data.GraphQL.Tests.AspNetCore
open FSharp.Data.GraphQL.Tests.AspNetCore.WebSocketConnectionTests.Common
open FSharp.Data.GraphQL.Tests.AspNetCore.WebSocketEndpointTests.Common

/// Starts an application that tells the time by the clock
let private startApplicationWithClock (clock : TimeProvider) (configureWebSockets : GraphQLTransportWSOptions -> GraphQLTransportWSOptions) =
    ConcurrentQueue<string> ()
    |> startApplication
        rootOfUser
        (fun options -> { options with WebsocketOptions = configureWebSockets options.WebsocketOptions })
        (fun services -> services.AddSingleton<TimeProvider> clock |> ignore)
        (fun application -> application.MapGraphQLWebSockets<Root> () |> ignore)

let private closeOnExpiration (options : GraphQLTransportWSOptions) = { options with CloseOnAuthenticationExpiration = true }

let private connectAs (user : string) (application : WebApplication) =
    connect application GraphQLOptionsDefaults.WebSocketEndpoint [| struct (HeaderNames.Authorization, user) |]

/// Waits for the application to close the connection while the clock goes on; returns the status of the close
let private receiveCloseLater (clock : FakeTimeProvider) (socket : WebSocket) : Task<WebSocketCloseStatus voption> = task {
    let closing = receiveClose socket
    do! closing |> advanceUntilEnd clock "The application did not close the connection"
    return! closing
}

/// The option is off by default, as it is in SignalR
[<Fact>]
let ``A connection outlives the authentication of its handshake unless the application asks for the opposite`` () : Task = task {
    // Start an application with the default options
    let clock = FakeTimeProvider ()
    use! application = startApplicationWithClock clock id
    use! socket = application |> connectAs "luke"
    do! initializeWith """{"type":"connection_init"}""" socket

    // The user can still run operations a day later
    clock.Advance (TimeSpan.FromDays 1.0)
    let! user = runInitialized socket UserQuery
    Assert.Equal ("luke", user)
}

[<Fact>]
let ``A connection is closed with 4403 when the authentication of its handshake expires`` () : Task = task {
    // Start an application that closes such connections
    let clock = FakeTimeProvider ()
    use! application = startApplicationWithClock clock closeOnExpiration
    use! socket = application |> connectAs "luke"
    let! user = runOperation socket UserQuery
    Assert.Equal ("luke", user)

    // A minute before the authentication expires the connection still works
    let connected = clock.GetUtcNow ()
    clock.Advance (AuthenticationLifetime - TimeSpan.FromMinutes 1.0)
    let! user = runInitialized socket UserQuery
    Assert.Equal ("luke", user)

    // It ends with the authentication
    let! status = receiveCloseLater clock socket
    Assert.Equal (ValueSome (enum<WebSocketCloseStatus> CustomWebSocketStatus.Forbidden), status)
    // The clock goes on by ten minutes at a time while the close is on its way, so it may show some hours more
    Assert.InRange (clock.GetUtcNow (), connected + AuthenticationLifetime, connected + 23.0 * AuthenticationLifetime)
}

/// ASP.NET Core drops the result of the authentication, which tells when it expires, as soon as another user is set
[<Fact>]
let ``A handler of connection_init that sets the user does not prolong the authentication of the handshake`` () : Task = task {
    // Start an application whose handler sets another user than the handshake
    let clock = FakeTimeProvider ()
    let setUser : ConnectionInitHandler = fun _ context _ ->
        context.User <- userOf "leia"
        Task.FromResult (ConnectionInitResult.Accepted ValueNone)
    use! application =
        startApplicationWithClock clock (fun options -> { closeOnExpiration options with ConnectionInitHandler = ValueSome setUser })
    use! socket = application |> connectAs "luke"
    let! user = runOperation socket UserQuery
    Assert.Equal ("leia", user)

    // The connection ends with the authentication of the handshake
    let! status = receiveCloseLater clock socket
    Assert.Equal (ValueSome (enum<WebSocketCloseStatus> CustomWebSocketStatus.Forbidden), status)
}

[<Fact>]
let ``The connection of an anonymous client has no authentication that expires`` () : Task = task {
    // Start an application that closes the connections whose authentication expires, and lets anonymous clients in
    let clock = FakeTimeProvider ()
    use! application = startApplicationWithClock clock closeOnExpiration
    use! socket = connect application GraphQLOptionsDefaults.WebSocketEndpoint [||]
    do! initializeWith """{"type":"connection_init"}""" socket

    // An anonymous client can still run operations a day later
    clock.Advance (TimeSpan.FromDays 1.0)
    let! user = runInitialized socket UserQuery
    Assert.Equal (Anonymous, user)
}

[<Fact>]
let ``A client that both the handshake and connection_init authenticate stays only as long as both hold`` () : Task = task {
    // Start an application whose handler accepts clients for longer than the authentication of the handshake lasts
    let clock = FakeTimeProvider ()
    let acceptForLonger : ConnectionInitHandler = fun _ _ _ ->
        ConnectionInitResult.AcceptedUntil (clock.GetUtcNow () + 24.0 * AuthenticationLifetime, ValueNone)
        |> Task.FromResult
    use! application =
        startApplicationWithClock clock (fun options -> {
            closeOnExpiration options with
                ConnectionInitHandler = ValueSome acceptForLonger
        })
    use! socket = application |> connectAs "luke"
    do! initializeWith """{"type":"connection_init"}""" socket

    // The connection ends with the authentication of the handshake
    let connected = clock.GetUtcNow ()
    let closing = receiveClose socket
    clock.Advance AuthenticationLifetime
    do! closing |> advanceUntilEnd clock "The application did not close the connection"
    let! status = closing
    Assert.Equal (ValueSome (enum<WebSocketCloseStatus> CustomWebSocketStatus.Forbidden), status)
    Assert.InRange (clock.GetUtcNow (), connected + AuthenticationLifetime, connected + 23.0 * AuthenticationLifetime)
}
