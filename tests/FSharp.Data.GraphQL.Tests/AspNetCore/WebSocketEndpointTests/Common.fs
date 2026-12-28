module internal FSharp.Data.GraphQL.Tests.AspNetCore.WebSocketEndpointTests.Common

open System
open System.Collections.Concurrent
open System.Net
open System.Net.WebSockets
open System.Security.Claims
open System.Text
open System.Text.Encodings.Web
open System.Text.Json
open System.Threading
open System.Threading.Tasks
open Microsoft.AspNetCore.Authentication
open Microsoft.AspNetCore.Builder
open Microsoft.AspNetCore.Hosting
open Microsoft.AspNetCore.Http
open Microsoft.Extensions.DependencyInjection
open Microsoft.Extensions.Logging
open Microsoft.Extensions.Options

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Server.AspNetCore
open FSharp.Data.GraphQL.Shared.WebSockets
open FSharp.Data.GraphQL.Types
open FSharp.Data.GraphQL.Tests.AspNetCore
open FSharp.Data.GraphQL.Tests.AspNetCore.WebSocketConnectionTests.Common

// Runs applications with the WebSocket endpoint on Kestrel, at a free port of the loopback interface. The test server of ASP.NET Core
// would not do, since it accepts WebSockets itself, before the middleware that checks their origin.

/// The name of the authentication scheme of the applications
[<Literal>]
let SchemeName = "Header"

/// What the applications call a user that has not signed in
[<Literal>]
let Anonymous = "anonymous"

/// The user with the name
let userOf (name : string) = ClaimsPrincipal (ClaimsIdentity ([| Claim (ClaimTypes.Name, name) |], SchemeName))

/// How long the authentication of a user is valid
let AuthenticationLifetime = TimeSpan.FromHours 1.0

/// Signs a request in as the user that its Authorization header names
type HeaderAuthenticationHandler (options : IOptionsMonitor<AuthenticationSchemeOptions>, logger : ILoggerFactory, encoder : UrlEncoder) =
    inherit AuthenticationHandler<AuthenticationSchemeOptions> (options, logger, encoder)

    override this.HandleAuthenticateAsync () =
        match this.Request.Headers.Authorization.ToString () with
        | "" -> AuthenticateResult.NoResult ()
        | user ->
            let properties = AuthenticationProperties (ExpiresUtc = this.TimeProvider.GetUtcNow () + AuthenticationLifetime)
            AuthenticateResult.Success (AuthenticationTicket (userOf user, properties, SchemeName))
        |> Task.FromResult

/// The name of the user of the request
let nameOfUser (context : HttpContext) =
    match context.User.Identity with
    | null -> Anonymous
    | identity -> identity.Name |> ValueOption.ofObj |> ValueOption.defaultValue Anonymous

/// The root of an operation, which carries the name of the user of the request
let rootOfUser (context : HttpContext) = { RequestId = nameOfUser context }

/// The query that asks who runs it
[<Literal>]
let UserQuery = "{ user }"

/// The mutation that records who runs it
[<Literal>]
let SignMutation = "mutation { sign }"

/// An executor whose query tells the root of the operation, and whose mutation also adds it to the signatures
let createExecutor (signatures : ConcurrentQueue<string>) =
    Executor<Root> (
        Schema<Root> (
            query = Define.Object<Root> ("Query", [ Define.Field ("user", StringType, fun _ root -> root.RequestId) ]),
            mutation =
                Define.Object<Root> (
                    "Mutation",
                    [
                        Define.Field (
                            "sign",
                            StringType,
                            fun _ root ->
                                signatures.Enqueue root.RequestId
                                root.RequestId
                        )
                    ]
                )
        )
    )

/// Starts an application with authentication, authorization and GraphQL. Its pipeline is the one of a web application: routing, authentication
/// and authorization come first, and the endpoints last
let startApplication
    (rootFactory : HttpContext -> Root)
    (configureOptions : GraphQLOptions<Root> -> GraphQLOptions<Root>)
    (configureServices : IServiceCollection -> unit)
    (configure : WebApplication -> unit)
    (signatures : ConcurrentQueue<string>)
    : Task<WebApplication> =
    task {
        let builder = WebApplication.CreateSlimBuilder ()
        builder.Logging.ClearProviders () |> ignore
        builder.WebHost.UseUrls "http://127.0.0.1:0" |> ignore
        builder.Services
            .AddAuthorization()
            .AddGraphQL<Root>(createExecutor signatures, rootFactory, configure = configureOptions)
            .AddAuthentication(SchemeName)
            .AddScheme<AuthenticationSchemeOptions, HeaderAuthenticationHandler> (SchemeName, ignore)
        |> ignore
        configureServices builder.Services
        let application = builder.Build ()
        configure application
        do! application.StartAsync ()
        return application
    }

/// Starts an application whose operations get the name of the user as their root
let startApplicationOfUsers
    (configureServices : IServiceCollection -> unit)
    (configure : WebApplication -> unit)
    (signatures : ConcurrentQueue<string>)
    =
    startApplication rootOfUser id configureServices configure signatures

/// The address of the path on the application
let addressOf (application : WebApplication) (scheme : string) (path : string) =
    UriBuilder(Seq.head application.Urls, Scheme = scheme, Path = path).Uri

/// Connects a client that sends the headers. Returns its socket, or the status that the application rejects the handshake with
let private tryConnect
    (application : WebApplication)
    (path : string)
    (headers : struct (string * string) array)
    : Task<Result<ClientWebSocket, HttpStatusCode>> =
    task {
        let socket = new ClientWebSocket ()
        socket.Options.AddSubProtocol GraphQLTransportWS.SubProtocol
        socket.Options.CollectHttpResponseDetails <- true
        for struct (name, value) in headers do
            socket.Options.SetRequestHeader (name, value)
        use cancellation = new CancellationTokenSource (timeout)
        try
            do! socket.ConnectAsync (addressOf application Uri.UriSchemeWs path, cancellation.Token)
            return Ok socket
        with :? WebSocketException ->
            let status = socket.HttpStatusCode
            socket.Dispose ()
            return Error status
    }

/// Connects a client that sends the headers, failing when the application rejects the handshake
let connect (application : WebApplication) (path : string) (headers : struct (string * string) array) : Task<ClientWebSocket> = task {
    match! tryConnect application path headers with
    | Ok socket -> return socket
    | Error status ->
        fail $"The handshake was rejected with %O{status}"
        return Unchecked.defaultof<_>
}

/// Connects a client that sends the headers, failing when the application accepts the handshake. Returns the status it is rejected with
let connectRejected (application : WebApplication) (path : string) (headers : struct (string * string) array) : Task<HttpStatusCode> = task {
    match! tryConnect application path headers with
    | Error status -> return status
    | Ok socket ->
        socket.Dispose ()
        fail "The handshake was accepted"
        return HttpStatusCode.SwitchingProtocols
}

let private sendText (socket : WebSocket) (json : string) : Task =
    socket.SendAsync (ArraySegment (Encoding.UTF8.GetBytes json), WebSocketMessageType.Text, true, CancellationToken.None)

/// Receives the next message, which has to fit into the buffer
let private receiveMessage (socket : WebSocket) : Task<ReceivedMessage> = task {
    use cancellation = new CancellationTokenSource (timeout)
    let buffer = Array.zeroCreate<byte> 4096
    let! received = socket.ReceiveAsync (buffer.AsMemory (), cancellation.Token)
    equals WebSocketMessageType.Text received.MessageType
    return deserializeMessage (Encoding.UTF8.GetString (buffer, 0, received.Count))
}

/// Waits until the application closes the connection, failing when it sends a message instead; returns the status of the close
let receiveClose (socket : WebSocket) : Task<WebSocketCloseStatus voption> = task {
    use cancellation = new CancellationTokenSource (timeout)
    let! received = socket.ReceiveAsync (Memory<byte> (Array.zeroCreate 4096), cancellation.Token)
    equals WebSocketMessageType.Close received.MessageType
    return socket.CloseStatus |> ValueOption.ofNullable
}

/// Sends the connection_init message of a client that the application rejects; returns the status that it closes the connection with
let initializeRejected (connectionInit : string) (socket : WebSocket) : Task<WebSocketCloseStatus voption> = task {
    do! sendText socket connectionInit
    return! receiveClose socket
}

/// Sends the connection_init message of a client that the application accepts
let initializeWith (connectionInit : string) (socket : WebSocket) : Task = task {
    do! sendText socket connectionInit
    let! acknowledgement = receiveMessage socket
    acknowledgement.Type |> equals MessageTypes.ConnectionAck
}

/// Runs the operation, which has one field, on an initialized connection; returns the value of the field
let runInitialized (socket : WebSocket) (operation : string) : Task<string | null> = task {
    do! sendText socket (JsonSerializer.Serialize {| id = "1"; ``type`` = MessageTypes.Subscribe; payload = {| query = operation |} |})
    let! next = receiveMessage socket
    next.Type |> equals MessageTypes.Next
    let! complete = receiveMessage socket
    complete.Type |> equals MessageTypes.Complete
    let field = Seq.exactlyOne ((wantValueSome next.Payload).GetProperty("data").EnumerateObject ())
    return field.Value.GetString ()
}

/// Initializes the connection with the connection_init message and runs the operation, which has one field; returns the value of the field
let runOperationAfter (connectionInit : string) (socket : WebSocket) (operation : string) : Task<string | null> = task {
    do! initializeWith connectionInit socket
    return! runInitialized socket operation
}

/// Initializes the connection and runs the operation, which has one field; returns the value of the field
let runOperation (socket : WebSocket) (operation : string) : Task<string | null> =
    runOperationAfter """{"type":"connection_init"}""" socket operation