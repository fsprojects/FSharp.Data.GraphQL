module FSharp.Data.GraphQL.Tests.AspNetCore.WebSocketEndpointTests.MappingTests

open System
open System.Collections.Concurrent
open System.Net
open System.Net.Http
open System.Net.WebSockets
open System.Text.Json
open System.Threading
open System.Threading.Tasks
open Microsoft.AspNetCore.Builder
open Microsoft.AspNetCore.Http
open Microsoft.AspNetCore.Mvc
open Microsoft.AspNetCore.Routing
open Microsoft.AspNetCore.Server.Kestrel.Core
open Microsoft.Extensions.DependencyInjection
open Xunit

open FSharp.Data.GraphQL.Server.AspNetCore
open FSharp.Data.GraphQL.Shared.WebSockets
open FSharp.Data.GraphQL.Tests.AspNetCore
open FSharp.Data.GraphQL.Tests.AspNetCore.WebSocketConnectionTests.Common
open FSharp.Data.GraphQL.Tests.AspNetCore.WebSocketEndpointTests.Common

let private withWebSocketOptions
    (configure : GraphQLTransportWSOptions -> GraphQLTransportWSOptions)
    (options : GraphQLOptions<Root>)
    : GraphQLOptions<Root> = { options with WebsocketOptions = configure options.WebsocketOptions }

let private startWithOptions (configureOptions : GraphQLOptions<Root> -> GraphQLOptions<Root>) (configure : WebApplication -> unit) =
    startApplication (fun context -> { RequestId = nameOfUser context }) configureOptions ignore configure (ConcurrentQueue<string> ())

[<Fact>]
let ``An endpoint without a pattern is at the path of the options`` () : Task = task {
    // Start an application with a path of its own for WebSocket
    use! application =
        startWithOptions
            (withWebSocketOptions (fun options -> { options with EndpointUrl = "/graphql/ws" }))
            (fun application -> application.MapGraphQLWebSockets<Root> () |> ignore)

    // A client connects there, and not at the default path
    use! socket = connect application "/graphql/ws" [||]
    let! user = runOperation socket UserQuery
    Assert.Equal (Anonymous, user)
    let! status = connectRejected application GraphQLOptionsDefaults.WebSocketEndpoint [||]
    Assert.Equal (HttpStatusCode.NotFound, status)
}

[<Fact>]
let ``The root of the operations can come from the route values of the endpoint`` () : Task = task {
    // Start an application whose endpoint has the tenant in its path
    let tenantOf (context : HttpContext) = { RequestId = string (context.GetRouteValue "tenant") }
    use! application =
        startApplication
            tenantOf
            id
            ignore
            (fun application -> application.MapGraphQLWebSockets<Root> "/tenants/{tenant}/ws" |> ignore)
            (ConcurrentQueue<string> ())

    // The operation runs for the tenant of the connection
    use! socket = connect application "/tenants/tatooine/ws" [||]
    let! tenant = runOperation socket UserQuery
    Assert.Equal ("tatooine", tenant)
}

[<Fact>]
let ``A client connects over HTTP/2`` () : Task = task {
    // Start an application that speaks nothing but HTTP/2
    let requireHttp2 (services : IServiceCollection) =
        services.Configure<KestrelServerOptions> (fun (options : KestrelServerOptions) ->
            options.ConfigureEndpointDefaults (fun listener -> listener.Protocols <- HttpProtocols.Http2)
        )
        |> ignore
    use! application =
        ConcurrentQueue<string> ()
        |> startApplicationOfUsers requireHttp2 (fun application -> application.MapGraphQLWebSockets<Root> () |> ignore)

    // The handshake is a CONNECT request there
    use socket = new ClientWebSocket ()
    socket.Options.AddSubProtocol GraphQLTransportWS.SubProtocol
    socket.Options.HttpVersion <- HttpVersion.Version20
    socket.Options.HttpVersionPolicy <- HttpVersionPolicy.RequestVersionExact
    use invoker = new HttpMessageInvoker (new SocketsHttpHandler ())
    use cancellation = new CancellationTokenSource (timeout)
    do! socket.ConnectAsync (addressOf application Uri.UriSchemeWs GraphQLOptionsDefaults.WebSocketEndpoint, invoker, cancellation.Token)
    let! user = runOperation socket UserQuery
    Assert.Equal (Anonymous, user)
}

[<Fact>]
let ``A request that is not a WebSocket one is answered with 400 that names its path`` () : Task = task {
    // Start an application whose endpoint is not at the path of the options
    use! application = startWithOptions id (fun application -> application.MapGraphQLWebSockets<Root> "/subscriptions" |> ignore)

    // Send a request without the upgrade to WebSocket
    use client = new HttpClient ()
    use! response = client.GetAsync (addressOf application Uri.UriSchemeHttp "/subscriptions")
    Assert.Equal (HttpStatusCode.BadRequest, response.StatusCode)

    // The problem is about the path of the request
    let! json = response.Content.ReadAsStringAsync ()
    let problem = JsonSerializer.Deserialize<ProblemDetails> (json, JsonSerializerOptions.Web) |> nonNull
    Assert.Equal ("'/subscriptions' endpoint only accepts WebSocket connections.", problem.Detail)
}

[<Fact>]
let ``An endpoint with options that no message could meet fails when it is mapped`` () : Task = task {
    // Start an application that allows messages of no size
    let start () : Task = task {
        use! _ =
            startWithOptions
                (withWebSocketOptions (fun options -> { options with MaxReceiveMessageSize = 0 }))
                (fun application -> application.MapGraphQLWebSockets<Root> () |> ignore)
        ()
    }

    // It fails before any client connects
    let! error = Assert.ThrowsAsync<ArgumentOutOfRangeException> start
    Assert.Equal (nameof Unchecked.defaultof<GraphQLTransportWSOptions>.MaxReceiveMessageSize, error.ParamName)
}