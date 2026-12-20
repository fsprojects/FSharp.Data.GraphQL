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
open Microsoft.Extensions.Configuration
open Microsoft.Extensions.DependencyInjection
open Microsoft.Extensions.Hosting
open Microsoft.Extensions.Logging
open System
open System.Text.Json

type Startup private () =
    // Factory for object holding request-wide info. You define Root somewhere else.
    let rootFactory () : Root =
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
            .UseWebSockets()
            .UseWebSocketsForGraphQL<Root>() // STEP 2: using the GraphQL websocket middleware
            .UseGiraffe (HttpHandlers.handleGraphQL<Root>)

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

#### Limits of a WebSocket connection

* A client message over `GraphQLTransportWSOptions.MaxReceiveMessageSize`, 4 MiB by default, closes the connection with `1009`.
* While about 1 MiB of messages waits for a client to read them, the server starts no operation and sends no event for it, so a client that reads slowly still gets everything. A subscription ends with an `error` message once more than 65 536 of its events wait to be sent.
* A client that never reads on keeps its connection until it leaves or the application stops. While 16 messages of the client wait to be handled, or after one over the size limit, the server does not read from the socket and cannot see the client leave: a client that then takes nothing of what waits for it for 2 minutes is disconnected. To end such connections earlier, set a keep-alive timeout, which must leave a slow client enough time to read what waits for it and to answer the ping that follows:

```fsharp
app.UseWebSockets (WebSocketOptions (KeepAliveTimeout = TimeSpan.FromSeconds 30.0))
```

### Client
Using your favorite (or not :)) client library (e.g.: [Apollo Client](https://www.apollographql.com/docs/react/get-started), [Relay](https://relay.dev), [Strawberry Shake](https://chillicream.com/docs/strawberryshake/v13), [elm-graphql](https://github.com/dillonkearns/elm-graphql) ❤️), just point to `localhost:8086/graphql` (as per the example above) and, as long as the client implements the `graphql-transport-ws` subprotocol, subscriptions should work.
