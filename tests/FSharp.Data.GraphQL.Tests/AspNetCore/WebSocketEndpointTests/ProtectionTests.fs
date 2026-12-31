module FSharp.Data.GraphQL.Tests.AspNetCore.WebSocketEndpointTests.ProtectionTests

open System
open System.Collections.Concurrent
open System.Net
open System.Net.WebSockets
open System.Threading.RateLimiting
open System.Threading.Tasks
open Microsoft.AspNetCore.Authentication.Cookies
open Microsoft.AspNetCore.Authorization
open Microsoft.AspNetCore.Builder
open Microsoft.AspNetCore.Http
open Microsoft.AspNetCore.RateLimiting
open Microsoft.Extensions.DependencyInjection
open Microsoft.Net.Http.Headers
open Xunit

open FSharp.Data.GraphQL.Server.AspNetCore
open FSharp.Data.GraphQL.Shared.WebSockets
open FSharp.Data.GraphQL.Tests.AspNetCore
open FSharp.Data.GraphQL.Tests.AspNetCore.WebSocketConnectionTests.Common
open FSharp.Data.GraphQL.Tests.AspNetCore.WebSocketEndpointTests.Common

[<Fact>]
let ``An endpoint that requires authorization rejects the handshake of an anonymous client`` () : Task = task {
    // Start an application that requires authorization for GraphQL over WebSocket
    let signatures = ConcurrentQueue<string> ()
    use! application =
        signatures
        |> startApplicationOfUsers ignore (fun application -> application.MapGraphQLWebSockets<Root>().RequireAuthorization () |> ignore)

    // An anonymous client does not get as far as sending an operation
    let! status = connectRejected application GraphQLOptionsDefaults.WebSocketEndpoint [||]
    Assert.Equal (HttpStatusCode.Unauthorized, status)
    Assert.Empty signatures
}

[<Fact>]
let ``An endpoint that requires authorization runs the operations as the user of the handshake`` () : Task = task {
    // Start an application that requires authorization for GraphQL over WebSocket
    let signatures = ConcurrentQueue<string> ()
    use! application =
        signatures
        |> startApplicationOfUsers ignore (fun application -> application.MapGraphQLWebSockets<Root>().RequireAuthorization () |> ignore)

    // A client that has signed in runs a mutation
    use! socket = connect application GraphQLOptionsDefaults.WebSocketEndpoint [| struct (HeaderNames.Authorization, "luke") |]
    let! user = runOperation socket SignMutation
    Assert.Equal ("luke", user)
    Assert.Equal ("luke", Assert.Single signatures)
}

/// Signs the client in as the user that its connection_init message names, and rejects it when it names none
let private signIn : ConnectionInitHandler = fun _ context payload ->
    match payload with
    | ValueNone -> ConnectionInitResult.Rejected "Forbidden"
    | ValueSome payload ->
        context.User <- userOf (nonNull (payload.RootElement.GetProperty("user").GetString ()))
        ConnectionInitResult.Accepted ValueNone
    |> Task.FromResult

/// Starts an application whose clients sign in with their connection_init message, as browsers cannot send an Authorization header
let private startApplicationWithSignIn (signatures : ConcurrentQueue<string>) =
    let requireSignIn (options : GraphQLOptions<Root>) = {
        options with
            WebsocketOptions = { options.WebsocketOptions with ConnectionInitHandler = ValueSome signIn }
    }
    signatures
    |> startApplication rootOfUser requireSignIn ignore (fun application -> application.MapGraphQLWebSockets<Root> () |> ignore)

[<Fact>]
let ``The handler of connection_init signs in a client that was anonymous in the handshake`` () : Task = task {
    // Start an application whose clients sign in with their connection_init message
    let signatures = ConcurrentQueue<string> ()
    use! application = startApplicationWithSignIn signatures

    // A client that names its user there runs a mutation as that user
    use! socket = connect application GraphQLOptionsDefaults.WebSocketEndpoint [||]
    let! user = runOperationAfter """{"type":"connection_init","payload":{"user":"luke"}}""" socket SignMutation
    Assert.Equal ("luke", user)
    Assert.Equal ("luke", Assert.Single signatures)
}

[<Fact>]
let ``The handler of connection_init rejects a client that stays anonymous`` () : Task = task {
    // Start an application whose clients sign in with their connection_init message
    let signatures = ConcurrentQueue<string> ()
    use! application = startApplicationWithSignIn signatures

    // A client that names no user is told so with the close code of the protocol
    use! socket = connect application GraphQLOptionsDefaults.WebSocketEndpoint [||]
    let! status = initializeRejected """{"type":"connection_init"}""" socket
    Assert.Equal (ValueSome (enum<WebSocketCloseStatus> CustomWebSocketStatus.Forbidden), status)
    Assert.Empty signatures
}

[<Fact>]
let ``Cookie authentication rejects an anonymous handshake instead of redirecting it to the login page`` () : Task = task {
    // Start an application that signs its users in with cookies
    let addCookies (services : IServiceCollection) =
        services.AddAuthentication(CookieAuthenticationDefaults.AuthenticationScheme).AddCookie () |> ignore
    use! application =
        ConcurrentQueue<string> ()
        |> startApplicationOfUsers addCookies (fun application -> application.MapGraphQLWebSockets<Root>().RequireAuthorization () |> ignore)

    // The client gets a status that tells what is wrong
    let! status = connectRejected application GraphQLOptionsDefaults.WebSocketEndpoint [||]
    Assert.Equal (HttpStatusCode.Unauthorized, status)
}

[<Fact>]
let ``An anonymous fallback of the application does not take the place of the endpoint`` () : Task = task {
    // Start an application that requires authorization by default, except for the page that answers any other path
    let requireAuthorizationByDefault (services : IServiceCollection) =
        services.Configure<AuthorizationOptions> (fun (options : AuthorizationOptions) ->
            options.FallbackPolicy <- AuthorizationPolicyBuilder().RequireAuthenticatedUser().Build ()
        )
        |> ignore
    use! application =
        ConcurrentQueue<string> ()
        |> startApplicationOfUsers requireAuthorizationByDefault (fun application ->
            application.MapGraphQLWebSockets<Root> () |> ignore
            application.MapFallback(Func<string> (fun () -> "The page")).AllowAnonymous () |> ignore
        )

    // The endpoint keeps the default of the application
    let! status = connectRejected application GraphQLOptionsDefaults.WebSocketEndpoint [||]
    Assert.Equal (HttpStatusCode.Unauthorized, status)
}

[<Fact>]
let ``The rate limiting of the endpoint counts its handshakes`` () : Task = task {
    // Start an application that lets a client connect once
    let policyName = "handshakes"
    let addRateLimiter (services : IServiceCollection) =
        services.AddRateLimiter (fun options ->
            options.RejectionStatusCode <- StatusCodes.Status429TooManyRequests
            options.AddPolicy (
                policyName,
                fun _ ->
                    RateLimitPartition.GetFixedWindowLimiter (
                        policyName,
                        fun _ -> FixedWindowRateLimiterOptions (PermitLimit = 1, Window = TimeSpan.FromHours 1.0)
                    )
            )
            |> ignore
        )
        |> ignore
    use! application =
        ConcurrentQueue<string> ()
        |> startApplicationOfUsers addRateLimiter (fun application ->
            application.UseRateLimiter () |> ignore
            application.MapGraphQLWebSockets<Root>().RequireRateLimiting policyName |> ignore
        )

    // The second handshake is over the limit
    use! _ = connect application GraphQLOptionsDefaults.WebSocketEndpoint [||]
    let! status = connectRejected application GraphQLOptionsDefaults.WebSocketEndpoint [||]
    Assert.Equal (HttpStatusCode.TooManyRequests, status)
}

[<Fact>]
let ``The endpoint takes the allowed origins from the services of the application`` () : Task = task {
    // Start an application that allows the pages of one site, and does not call UseWebSockets itself
    let allowOrigin (services : IServiceCollection) =
        services.Configure<WebSocketOptions> (fun (options : WebSocketOptions) -> options.AllowedOrigins.Add "https://app.example.com")
        |> ignore
    use! application =
        ConcurrentQueue<string> ()
        |> startApplicationOfUsers allowOrigin (fun application -> application.MapGraphQLWebSockets<Root> () |> ignore)

    // A page of that site connects, and one of another site does not
    use! _ = connect application GraphQLOptionsDefaults.WebSocketEndpoint [| struct (HeaderNames.Origin, "https://app.example.com") |]
    let! status = connectRejected application GraphQLOptionsDefaults.WebSocketEndpoint [| struct (HeaderNames.Origin, "https://evil.example.com") |]
    Assert.Equal (HttpStatusCode.Forbidden, status)

    // A client that is not a browser sends no origin, so the allowed ones do not concern it
    use! _ = connect application GraphQLOptionsDefaults.WebSocketEndpoint [||]
    ()
}