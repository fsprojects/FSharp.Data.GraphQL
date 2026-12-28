## Usage

### Server

In a `Startup` class...
```fsharp
namespace MyApp

open Giraffe
open FSharp.Data.GraphQL.Server.AspNetCore.Giraffe
open FSharp.Data.GraphQL.Server.AspNetCore
open Microsoft.AspNetCore.Server.Kestrel.Core
open Microsoft.AspNetCore.Builder
open Microsoft.AspNetCore.Http
open Microsoft.Extensions.Configuration
open Microsoft.Extensions.DependencyInjection
open Microsoft.Extensions.Hosting
open Microsoft.Extensions.Logging
open System
open System.Text.Json

type Startup private () =
    // Factory for object holding request-wide info. You define Root somewhere else.
    let rootFactory (_ : HttpContext) : Root =
        { RequestId = Guid.NewGuid().ToString() }

    new (configuration: IConfiguration) as this =
        Startup() then
        this.Configuration <- configuration

    member _.ConfigureServices(services: IServiceCollection) =
        services.AddGiraffe()
                .AddGraphQL<Root>( // STEP 1: Setting the options
                    Schema.executor, // --> Schema.executor is defined by yourself somewhere else (in another file)
                    rootFactory,
                    "/ws" // --> endpoint for websocket connections (optional. Default value: "/ws")
                )
        |> ignore

    member _.Configure(app: IApplicationBuilder, applicationLifetime : IHostApplicationLifetime, loggerFactory : ILoggerFactory) =
        let errorHandler (ex : Exception) (log : ILogger) =
            log.LogError(EventId(), ex, "An unhandled exception has occurred while executing the request.")
            clearResponse >=> setStatusCode 500
        app
            .UseGiraffeErrorHandler(errorHandler)
            .UseRouting()
            .UseEndpoints(fun endpoints -> endpoints.MapGraphQLWebSockets<Root>() |> ignore) // STEP 2: mapping the GraphQL websocket endpoint
            .UseGiraffe (HttpHandlers.graphQL<Root>)

    member val Configuration : IConfiguration = null with get, set

```

In your schema, you'll want to define a subscription, like in (example taken from the star-wars-api sample in the "samples/" folder):

```fsharp
    let Subscription =
        Define.SubscriptionObject<Root>(
            name = "Subscription",
            fields = [
                Define.SubscriptionField(
                    "watchMoon",
                    RootType,
                    PlanetType,
                    "Watches to see if a planet is a moon.",
                    [ Define.Input("id", StringType) ],
                    (fun ctx _ p -> if ctx.Arg("id") = p.Id then Some p else None)) ])
```

Don't forget to notify subscribers about new values:

```fsharp
    let Mutation =
        Define.Object<Root>(
            name = "Mutation",
            fields = [
                Define.Field(
                    "setMoon",
                    Nullable PlanetType,
                    "Defines if a planet is actually a moon or not.",
                    [ Define.Input("id", StringType); Define.Input("isMoon", BooleanType) ],
                    fun ctx _ ->
                        getPlanet (ctx.Arg("id"))
                        |> Option.map (fun x ->
                            x.SetMoon(Some(ctx.Arg("isMoon"))) |> ignore
                            schemaConfig.SubscriptionProvider.Publish<Planet> "watchMoon" x // here you notify the subscribers upon a mutation
                            x))])
```

Finally run the server (e.g. make it listen at `localhost:8086`).

### Cross-site request forgery (CSRF) prevention

A browser sends some requests to another site without asking that site first through a [CORS preflight](https://developer.mozilla.org/en-US/docs/Glossary/Preflight_request), and with the cookies of that site: a `GET`, `HEAD` or `POST` request without custom headers whose `Content-Type` is missing or one of `application/x-www-form-urlencoded`, `multipart/form-data` and `text/plain`. A page of any other site could use such a request to run an operation on behalf of a user signed in to your API.

Like Apollo Server's `csrfPrevention`, the GraphQL HTTP handler therefore rejects every request with such a `Content-Type`, without one, with several, or with one that is not a valid media type, with `400 Bad Request` and a GraphQL error whose `extensions.code` is `BAD_REQUEST`, unless it carries a non-empty value in one of these headers:

* `GraphQL-Preflight`, which the GraphQL client provider of this library sends with its `GET` requests and file uploads, unless `GraphQLClientConnection.SendPreflightHeader` is `false`
* `Apollo-Require-Preflight` and `X-Apollo-Operation-Name`, the headers Apollo Server accepts, so that clients written for it work unchanged

A browser never sends a custom header to another site without a preflight, which your CORS policy then allows or refuses. The method of a request is not checked, since a middleware overriding the method from a form field, such as `UseHttpMethodOverride`, would turn a form posted from another site into a request with any method; only a CORS preflight itself, an `OPTIONS` request with the `Origin` and `Access-Control-Request-Method` headers, always passes, and the handler answers it with `204 No Content` without executing anything. A request with `Content-Type: application/json`, which is what most GraphQL clients send, is not affected. A client that sends file uploads (`multipart/form-data`) or introspects the schema through `GET` must send one of the headers, for example `GraphQL-Preflight: 1`. If browsers of other origins call your API, also allow that header in the CORS `Access-Control-Allow-Headers` response header.

WebSocket connections are handled by the WebSocket middleware and are not checked. A browser opens a WebSocket connection to another site with the cookies of that site too, so a server that authenticates its WebSocket connections through cookies must check their `Origin` header itself.

The protection is on by default. Configure it through `GraphQLOptions.CsrfPrevention`, either to accept other headers or to turn it off. Turn it off only when a page of another site gains nothing by sending requests through the browser of a user: your server must neither authenticate requests by anything that a browser attaches by itself, such as cookies, HTTP authentication or a TLS client certificate, nor rely on where it can be reached from, such as the local machine, an internal network or a list of allowed IP addresses.

A header you accept must be one that makes a browser preflight the request, and only your clients may set it. Names a browser can send without a preflight, such as `Content-Type`, `Origin`, `X-Requested-With` or any `Sec-` header, stop the server from starting with an `OptionsValidationException`. A header that a proxy in front of your server adds to the requests it forwards, such as `X-Forwarded-For` or `X-Request-ID`, would let forged requests through, and the server cannot tell that it comes from the proxy:

```fsharp
open System.Collections.Immutable
open FSharp.Data.GraphQL

services.AddGraphQL<Root> (
    Schema.executor,
    rootFactory,
    // Accept only GraphQL-Preflight and a header of your application: CsrfPreventionHeaders comes from FSharp.Data.GraphQL
    configure = fun options -> { options with CsrfPrevention = ValueSome { RequestHeaders = ImmutableHashSet.Create (CsrfPreventionHeaders.GraphQLPreflight, "X-My-App-Preflight") } }
    // Or turn the protection off
    // configure = fun options -> { options with CsrfPrevention = ValueNone }
)
```

A custom `GraphQLRequestHandler<'Root>` that overrides `HandleAsync` without calling the base implementation should call `CheckCsrfPrevention ()` first and answer with its error: a `400 Bad Request` for a blocked request, or a `204 No Content` for a CORS preflight.

The Giraffe `HttpHandlers.graphQL` and Oxpecker `HttpEndpoints.graphQL` helpers route only `GET` and `POST` requests, so a preflight never reaches the handler through them. Answer preflights with the ASP.NET Core CORS middleware (`UseCors`), registered before these endpoints, or cross-origin requests with custom headers will fail.

There's a demo chat application backend in the `samples/chat-app` folder that showcases the use of `FSharp.Data.GraphQL.Server.AspNetCore` in a real-time application scenario, that is: with usage of GraphQL subscriptions (but not only).
The tried and trusted `star-wars-api` also shows how to use subscriptions, but is a more basic example in that regard. As a side note, the implementation in `star-wars-api` was used as a starting point for the development of `FSharp.Data.GraphQL.Server.AspNetCore`.

#### Limits of a request

The server keeps the `variables` and the `extensions` of a request in memory while it executes the operation, and they take up to about 30 times the size of their JSON. Two settings limit the size of that JSON, in bytes:

* `GraphQLOptions.MaxVariablesSize`, 1 MiB by default.
* `GraphQLOptions.MaxExtensionsSize`, 64 KiB by default.

A request over a limit is neither parsed nor executed. Over HTTP it is answered with `413 Content Too Large` and problem details that name the member and the limit. Over WebSocket its operation gets an `error` message, and the other operations of the connection go on. Set the limits where the options are configured:

```fsharp
services.AddGraphQL<Root> (
    Schema.executor,
    rootFactory,
    configure = (fun options -> { options with MaxVariablesSize = 256 * 1024 })
)
```

The size of the whole request is limited by the server: by `MaxRequestBodySize` of Kestrel and, for the files and fields of a form, by `FormOptions`. Over WebSocket, `GraphQLTransportWSOptions.MaxReceiveMessageSize` limits it.

#### Checks of the options

The options are built and checked when the host starts, so a server with invalid ones, such as a limit that is not positive, does not start. Add checks of your own as for any other options:

```fsharp
services
    .AddOptions<GraphQLOptions<Root>>()
    .Validate ((fun options -> options.MaxVariablesSize <= 1024 * 1024), "The variables of a request may take 1 MiB at most")
```

#### Limits of a WebSocket connection

* A client message over `GraphQLTransportWSOptions.MaxReceiveMessageSize`, 4 MiB by default, closes the connection with `1009`.
* At most `GraphQLTransportWSOptions.MaxActiveOperations` operations of a connection run at once, 100 by default. A further one is not executed: it gets an `error` message, while the others go on. A subscription that the client has completed counts until its source has stopped: the next operation waits for that, but gets the message too when it takes longer than 5 seconds. Only subscriptions and operations with `@defer`, `@stream` or `@live` run beside each other. The server executes any other query or mutation to its end before it handles the next message of the connection.
* While about 1 MiB of messages waits for a client to read them, the server starts no operation and sends no event for it, so a client that reads slowly still gets everything. A subscription ends with an `error` message once more than 65 536 of its events wait to be sent.
* A client that never reads on keeps its connection until it leaves or the application stops. While 16 messages of the client wait to be handled, or after one over the size limit, the server does not read from the socket and cannot see the client leave: a client that then takes nothing of what waits for it for 2 minutes is disconnected. To end such connections earlier, set a keep-alive timeout, which must leave a slow client enough time to read what waits for it and to answer the ping that follows:

```fsharp
services.Configure<WebSocketOptions> (fun (options : WebSocketOptions) -> options.KeepAliveTimeout <- TimeSpan.FromSeconds 30.0)
```

* A connection may stay open without doing anything, unless `GraphQLTransportWSOptions.IdleTimeout` is set. Then it is closed with `1000` once its client has sent no message for that long while none of its operations ran. Clients connect again when they need to: `graphql-ws` does with the next operation. A client that sends `ping` messages, such as `graphql-ws` with its `keepAlive` option, is not idle:

```fsharp
services.AddGraphQL<Root> (
    Schema.executor,
    rootFactory,
    configure = (fun options -> {
        options with
            WebsocketOptions = {
                options.WebsocketOptions with
                    MaxActiveOperations = 20
                    IdleTimeout = ValueSome (TimeSpan.FromMinutes 10.0)
            }
    })
)
```

### Securing the WebSocket endpoint

The WebSocket endpoint runs queries and mutations as well as subscriptions, so it needs the protection of the HTTP endpoint. `MapGraphQLWebSockets` returns the builder of the endpoint, which takes the same requirements as any other one. They apply to the handshake, before the client can send an operation:

```fsharp
services.Configure<WebSocketOptions> (fun (options : WebSocketOptions) ->
    options.AllowedOrigins.Add "https://app.example.com"
    options.KeepAliveTimeout <- TimeSpan.FromSeconds 30.0
)
```

```fsharp
app
    .UseRouting()
    .UseAuthentication()
    .UseAuthorization()
    .UseEndpoints(fun endpoints -> endpoints.MapGraphQLWebSockets<Root>().RequireAuthorization () |> ignore)
```

* **Authorization.** `UseAuthentication` and `UseAuthorization` stand between `UseRouting` and `UseEndpoints`. Without `UseAuthorization`, an endpoint that requires authorization fails every request.
* **Credentials of browsers.** Scripts in a browser cannot add an `Authorization` header to the handshake, so GraphQL clients send their token in the payload of `connection_init`. Leave `RequireAuthorization` out then, since the handshake is anonymous, and check the token in a `ConnectionInitHandler`, as shown below. If the application has an `AuthorizationOptions.FallbackPolicy`, which applies to every endpoint without requirements of its own, call `AllowAnonymous ()` on this one, or the handshake is refused before the handler runs. Without a handler every client that gets through the handshake may run operations.
* **Expired authentication.** A connection lives as long as the client keeps it, even when its cookie or token has expired. Set `CloseOnAuthenticationExpiration` in `GraphQLOptions.WebsocketOptions` to close it with `4403` at the `ExpiresUtc` of the authentication of the handshake, which cookie and JWT bearer authentication set. Its subscriptions end then, while an operation in progress still gets its result. The client connects again with new credentials: with `graphql-ws`, return a fresh token from `connectionParams`.
* **Origins.** Browsers do not apply CORS to WebSockets, so `RequireCors` does not keep the pages of other sites out. With cookie or Windows authentication, any page that is open in the browser of a signed-in user can connect in the name of the user, unless `AllowedOrigins` lists the sites that may, with their scheme and port. The list includes the site of the application itself, and while it is empty every site may connect. Clients other than browsers send no origin and are not affected.
* **An earlier `UseWebSockets`.** The endpoint does not need `UseWebSockets`. An application still calls it before `UseAuthentication` when a middleware or an authorization handler of its own reads `HttpContext.WebSockets`, which knows of no WebSocket request before that. Call it without arguments then: options that are passed to it take the place of the ones in the services, so the `AllowedOrigins` configured above would have no effect.
* **Number of connections.** Kestrel does not limit the number of WebSockets unless `KestrelServerLimits.MaxConcurrentUpgradedConnections` is set, and that limit does not count WebSockets over HTTP/2. `RequireRateLimiting` covers both: a policy with a concurrency limiter limits how many connections are open at once, and the other limiters limit how often clients connect. None of these limits how many operations a client sends once it has connected.
* **Number of operations.** `MaxActiveOperations` limits what one connection runs at once, but not how often it starts something, nor how many connections a user opens. Set `OperationRateLimiter` in `GraphQLOptions.WebsocketOptions` for that, as shown below.
* **Clients that are gone.** `KeepAliveTimeout` ends the connection of a client that does not answer a ping in time. It is infinite by default.
* **Authorization of single fields.** `RootFactory` is called for every operation with the `HttpContext` of the handshake. Give the root what the resolvers need to know about the user, and check it in the resolvers of the fields and in the filters of the subscriptions, which run for every event.

The handler gets a `CancellationToken`, the `HttpContext` of the handshake and the payload of `connection_init`. It either accepts the client, with an optional payload for `connection_ack`, or rejects it, which closes the connection with `4403` and the reason. The user that it sets is the one that `RootFactory` sees for every operation:

```fsharp
let authenticate : ConnectionInitHandler = fun cancellationToken context payload -> task {
    // validateToken is yours, for example around JsonWebTokenHandler.ValidateTokenAsync
    match! validateToken cancellationToken (tokenOf payload) with
    | ValueSome (user : ClaimsPrincipal) ->
        context.User <- user
        return ConnectionInitResult.Accepted ValueNone
    | ValueNone -> return ConnectionInitResult.Rejected "Forbidden"
}

services.AddGraphQL<Root> (
    Schema.executor,
    rootFactory,
    configure = (fun options -> {
        options with
            WebsocketOptions = { options.WebsocketOptions with ConnectionInitHandler = ValueSome authenticate }
    })
)
```

Validate the token in the handler itself: `HttpContext.AuthenticateAsync` returns the result of the handshake again when its scheme has run there, as the default scheme does with `UseAuthentication`. A handler that throws lets nobody in: the connection is closed with `1011` and the exception is logged.

The `CancellationToken` is cancelled when the client leaves or the application stops, while `HttpContext.RequestAborted` does not tell that the application stops. `ConnectionInitTimeout` only limits how long the client may take to send `connection_init`, so set a limit of your own for a service that the handler calls.

`CloseOnAuthenticationExpiration` does not know how long a token lasts that only the handler has seen. Return `ConnectionInitResult.AcceptedUntil (expires, ValueNone)` instead of `Accepted` to have the connection closed at that time, whether the option is set or not.

`OperationRateLimiter` is asked for a permit before every query, mutation and subscription of any connection. An operation that gets none is not executed: it gets an `error` message, and the connection goes on. The limiter sees the user that the handler has set:

```fsharp
let operationLimiter =
    PartitionedRateLimiter.Create<HttpContext, string> (fun context ->
        RateLimitPartition.GetTokenBucketLimiter (
            nameOfUser context, // yours: the user, or the address of an anonymous client
            fun _ ->
                TokenBucketRateLimiterOptions (
                    TokenLimit = 100,
                    TokensPerPeriod = 10,
                    ReplenishmentPeriod = TimeSpan.FromSeconds 1.0
                )
        )
    )

services.AddGraphQL<Root> (
    Schema.executor,
    rootFactory,
    configure = (fun options -> {
        options with
            WebsocketOptions = { options.WebsocketOptions with OperationRateLimiter = ValueSome operationLimiter }
    })
)
```

An operation gives its permit back when it ends, so a `ConcurrencyLimiter` limits how many operations a user runs at once over all connections. Operations never wait in the queue of the limiter: `QueueLimit` has no effect on them.

### Error masking

An error caused by an unexpected exception, such as an `InvalidOperationException` thrown by a resolver, reaches the client with the message `Unexpected error`, keeping its `path` and `locations`, while the exception itself is logged. An unexpected failure of the source of a subscription is reported as `Unexpected error during subscription`. Errors reported on purpose, such as a `GQLMessageException`, keep their messages. To see the original messages during development, turn the masking off:

```fsharp
services.AddGraphQL<Root>(Schema.executor, rootFactory, configure = (fun options -> { options with MaskUnexpectedErrors = false }))
```

### Client
Using your favorite (or not :)) client library (e.g.: [Apollo Client](https://www.apollographql.com/docs/react/get-started), [Relay](https://relay.dev), [Strawberry Shake](https://chillicream.com/docs/strawberryshake/v13), [elm-graphql](https://github.com/dillonkearns/elm-graphql) ❤️), just point to `localhost:8086/graphql` (as per the example above) and, as long as the client implements the `graphql-transport-ws` subprotocol, subscriptions should work.
