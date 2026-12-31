namespace FSharp.Data.GraphQL.Server.AspNetCore

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Shared
open System
open System.Collections.Immutable
open System.Text.Json
open System.Threading
open System.Threading.RateLimiting
open System.Threading.Tasks
open Microsoft.AspNetCore.Http

type PingHandler = IServiceProvider -> JsonDocument voption -> Task<JsonDocument voption>

/// <summary>What a <see cref="ConnectionInitHandler"/> decides about a client.</summary>
[<RequireQualifiedAccess>]
type ConnectionInitResult =
    /// <summary>
    /// The client may run operations. It gets the payload, if there is one, with the <c>connection_ack</c> message.
    /// </summary>
    | Accepted of payload : JsonDocument voption
    /// <summary>
    /// The client may run operations until its credentials expire, such as at the end of the lifetime of its token. The connection is then closed as
    /// <see cref="GraphQLTransportWSOptions.CloseOnAuthenticationExpiration"/> describes, whether that option is set or not.
    /// </summary>
    | AcceptedUntil of expires : DateTimeOffset * payload : JsonDocument voption
    /// <summary>
    /// The connection is closed with <see cref="FSharp.Data.GraphQL.Shared.WebSockets.CustomWebSocketStatus.Forbidden"/> (4403) and the
    /// reason, such as <c>Forbidden</c>, which the client can read.
    /// </summary>
    | Rejected of reason : string

/// <summary>
/// Decides whether a client may run operations, from the payload of its <c>connection_init</c> message.
/// </summary>
/// <remarks>
/// <para>
/// Browsers cannot add headers to the handshake of a WebSocket, so their clients send credentials in this payload. The handler checks them, and sets
/// <see cref="HttpContext.User"/> to the user that they belong to: <see cref="GraphQLOptions{Root}.RootFactory"/> gets the same
/// <see cref="HttpContext"/> for every operation of the connection.
/// </para>
/// <para>
/// The handler runs once, before any operation. When it fails, the connection is closed with
/// <see cref="System.Net.WebSockets.WebSocketCloseStatus.InternalServerError"/> (1011), and the exception is logged.
/// </para>
/// <para>
/// The <see cref="CancellationToken"/> is cancelled when the client leaves or the application stops. The connection does not end before the handler
/// does, so pass the token on to everything that the handler waits for. <see cref="HttpContext.RequestAborted"/> does not tell that the application
/// stops. <see cref="GraphQLTransportWSOptions.ConnectionInitTimeout"/> does not limit the time of the handler either: one that calls another service
/// should set a limit of its own.
/// </para>
/// <para>
/// The payload comes from a client that nobody has checked yet: there is none when the client sends <c>null</c> or leaves it out, and it may be any
/// other JSON value instead of an object.
/// </para>
/// <para>
/// The payload for <c>connection_ack</c> is written after the handler has returned, so its <see cref="JsonDocument"/> must not be disposed by then,
/// for example by <see langword="use"/>. The server does not dispose it: the handler can return the same document for every client, or give a new one
/// to <see cref="HttpResponse.RegisterForDispose"/>, which disposes it once the connection has ended.
/// </para>
/// </remarks>
type ConnectionInitHandler = CancellationToken -> HttpContext -> JsonDocument voption -> Task<ConnectionInitResult>

[<RequireQualifiedAccess>]
module GraphQLOptionsDefaults =

    let [<Literal>] ReadBufferSize = 4096
    let [<Literal>] WebSocketEndpoint = "/ws"
    let [<Literal>] WebSocketConnectionInitTimeoutInMs = 3000.0
    /// <summary>The default of <see cref="GraphQLTransportWSOptions.MaxReceiveMessageSize"/>: 4 MiB.</summary>
    let [<Literal>] WebSocketMaxReceiveMessageSize = 4 * 1024 * 1024
    /// <summary>
    /// The default of <see cref="GraphQLTransportWSOptions.MaxActiveOperations"/>: 100, as many as Kestrel allows requests at once on an HTTP/2
    /// connection.
    /// </summary>
    let [<Literal>] WebSocketMaxActiveOperations = 100
    /// <summary>The default of <see cref="GraphQLOptions{Root}.MaxVariablesSize"/>: 1 MiB.</summary>
    let [<Literal>] MaxVariablesSize = 1024 * 1024
    /// <summary>The default of <see cref="GraphQLOptions{Root}.MaxExtensionsSize"/>: 64 KiB.</summary>
    let [<Literal>] MaxExtensionsSize = 64 * 1024

    /// <summary>Whether errors caused by unexpected exceptions are masked by default; see <see cref="GraphQLOptions{Root}.MaskUnexpectedErrors"/>.</summary>
    let [<Literal>] MaskUnexpectedErrors = true

module GraphQLOptions =

    /// The name of the options that the trace log uses: the default ones with serializer options that indent
    let [<Literal>] IndentedOptionsName = "Indented"

type GraphQLTransportWSOptions = {
    /// The path at which the server accepts WebSocket connections, "/ws" by default. A pattern given to MapGraphQLWebSockets is used instead.
    EndpointUrl : string
    /// How long a client may take to send its connection_init message. The time that the ConnectionInitHandler takes does not count.
    ConnectionInitTimeout : TimeSpan
    /// <summary>
    /// Decides whether a client may run operations, from the payload of its <c>connection_init</c> message. Without a handler, which is the default,
    /// every client that the handshake has let through may run them, and the payload is ignored.
    /// </summary>
    ConnectionInitHandler : ConnectionInitHandler voption
    /// <summary>
    /// Whether a connection is closed once the authentication of its handshake has expired; <see langword="false"/> by default, as in SignalR.
    /// </summary>
    /// <remarks>
    /// <para>
    /// The time is <see cref="Microsoft.AspNetCore.Authentication.AuthenticationProperties.ExpiresUtc"/> of the authentication result, which cookie
    /// and JWT bearer authentication set. A handshake without it, such as an anonymous one, does not expire. The time is read once, so the renewal of
    /// a cookie by a later request does not move it.
    /// </para>
    /// <para>
    /// The connection is closed with <see cref="FSharp.Data.GraphQL.Shared.WebSockets.CustomWebSocketStatus.Forbidden"/> (4403). Its subscriptions
    /// end at once and no further operation starts, but an operation in progress still gets its result, without the deferred parts that are not
    /// ready yet.
    /// </para>
    /// <para>
    /// A <see cref="ConnectionInitHandler"/> that sets <see cref="HttpContext.User"/> replaces the authentication of the handshake, so it has to give
    /// the time itself, with <see cref="ConnectionInitResult.AcceptedUntil"/>.
    /// </para>
    /// </remarks>
    CloseOnAuthenticationExpiration : bool
    CustomPingHandler : PingHandler voption
    /// <summary>
    /// The maximum size in bytes of a message a client may send, <see cref="GraphQLOptionsDefaults.WebSocketMaxReceiveMessageSize"/> by default.
    /// <para>
    /// A message is only buffered up to this size: as soon as a message exceeds it, no more of it is buffered and the connection is closed with
    /// <see cref="System.Net.WebSockets.WebSocketCloseStatus.MessageTooBig"/> (1009); closing the socket may still read and discard the rest of it.
    /// Must be positive, which the middleware checks when the application starts.
    /// </para>
    /// </summary>
    MaxReceiveMessageSize : int
    /// <summary>
    /// How many operations of a connection may run at once, <see cref="GraphQLOptionsDefaults.WebSocketMaxActiveOperations"/> by default.
    /// </summary>
    /// <remarks>
    /// <para>
    /// An operation that a client starts while as many run gets an <c>error</c> message instead of being executed, and the connection goes on. It may
    /// be started again once another one has ended or the client has completed it. A completed one that has not stopped yet keeps the next operation
    /// waiting for up to 5 seconds, after which that one gets the message too.
    /// </para>
    /// <para>
    /// Subscriptions run until they end, and so do operations with <c>@defer</c>, <c>@stream</c> or <c>@live</c>. Any other query or mutation runs
    /// while no further message of its connection is handled, so there is never more than one of them. Must be positive, which the middleware checks
    /// when the application starts.
    /// </para>
    /// </remarks>
    MaxActiveOperations : int
    /// <summary>
    /// How long a connection may stay open while none of its operations runs and its client sends no message; no limit by default.
    /// </summary>
    /// <remarks>
    /// <para>
    /// The connection is then closed with <see cref="System.Net.WebSockets.WebSocketCloseStatus.NormalClosure"/> (1000), on which a client connects
    /// again when it needs to. A <c>ping</c> message counts as a message, so a client that sends them keeps its connection, but the ping and pong
    /// frames of the WebSocket protocol do not.
    /// </para>
    /// <para>
    /// The time starts once the server has handled the last message and the last operation has ended. So a message that takes long to handle, such as
    /// one for <see cref="GraphQLTransportWSOptions.CustomPingHandler"/>, does not use up the time of its client.
    /// </para>
    /// <para>
    /// This is about clients that need no connection. <see cref="Microsoft.AspNetCore.Builder.WebSocketOptions.KeepAliveTimeout"/> is about those
    /// that are gone. Must be positive, which the middleware checks when the application starts.
    /// </para>
    /// </remarks>
    IdleTimeout : TimeSpan voption
    /// <summary>
    /// Limits how many operations clients may start, whichever connection they use; no limit by default. The rate limiting of the endpoint counts
    /// only the handshakes.
    /// </summary>
    /// <remarks>
    /// <para>
    /// Every operation takes a permit before it is executed. The limiter chooses the partition by the <see cref="HttpContext"/> of the handshake,
    /// whose <see cref="HttpContext.User"/> is the one that the <see cref="ConnectionInitHandler"/> has set. An operation that gets no permit is not
    /// executed but gets an <c>error</c> message, and the connection goes on. The permit is given back when the operation ends, which matters to a
    /// <see cref="ConcurrencyLimiter"/>.
    /// </para>
    /// <para>
    /// An operation never waits in the queue of the limiter: the connection could not handle the message meanwhile that completes a subscription and
    /// gives its permit back. The application owns the limiter and disposes it.
    /// </para>
    /// </remarks>
    OperationRateLimiter : PartitionedRateLimiter<HttpContext> voption
}

/// <summary>
/// The protection of the GraphQL HTTP endpoint against cross-site request forgery (CSRF), modeled on Apollo Server's
/// <c>csrfPrevention</c>.
/// <para>
/// A browser sends a <c>GET</c>, <c>HEAD</c> or <c>POST</c> request to another site without asking it first through a CORS
/// preflight when the request has no custom headers and its <c>Content-Type</c> is either missing or one of
/// <c>application/x-www-form-urlencoded</c>, <c>multipart/form-data</c> and <c>text/plain</c>. Such a request carries the
/// cookies of the site it goes to, so a page of any other site could run an operation on behalf of the user signed in there,
/// even though it cannot read the response.
/// </para>
/// <para>
/// The request handler therefore rejects every request with such a <c>Content-Type</c>, or with one that is not a valid
/// media type and shows nothing about a preflight, with <c>400 Bad Request</c>, unless it carries one of the
/// <see cref="RequestHeaders"/> with a non-empty value. A browser never sends a custom header to
/// another site without a preflight, which the CORS policy of the server then allows or refuses. The method of a request is
/// not checked, since a middleware overriding the method from a form field would turn a form posted from another site into
/// a request with any method; only a CORS preflight itself always passes.
/// </para>
/// </summary>
type CsrfPreventionOptions = {
    /// <summary>
    /// The names of the request headers that let a request a browser would not preflight through, when any of them has a
    /// non-empty value. Header names are matched case-insensitively, whatever the comparer of the set. An empty set rejects
    /// every such request, so that only requests with another <c>Content-Type</c>, such as <c>application/json</c>, are
    /// executed.
    /// <para>
    /// Every name must make a browser preflight the request that carries it: a name that a browser sends without one, such
    /// as <c>Content-Type</c>, <c>Origin</c> or any <c>Sec-</c> header, stops the server from starting with an
    /// <see cref="Microsoft.Extensions.Options.OptionsValidationException"/>.
    /// </para>
    /// <para>
    /// Only the clients of the server may set it. A header that a proxy in front of the server adds to the requests it
    /// forwards, such as <c>X-Forwarded-For</c> or <c>X-Request-ID</c>, would let forged requests through, and the server
    /// cannot tell that it comes from the proxy.
    /// </para>
    /// </summary>
    RequestHeaders : ImmutableHashSet<string>
} with

    // Created once, as the options of every endpoint start from it
    static let defaultOptions = {
        RequestHeaders =
            ImmutableHashSet.Create (
                StringComparer.OrdinalIgnoreCase,
                // Values:
                CsrfPreventionHeaders.GraphQLPreflight,
                CsrfPreventionHeaders.ApolloRequirePreflight,
                CsrfPreventionHeaders.ApolloOperationName
            )
    }

    /// <summary>
    /// The default protection: a request a browser would not preflight passes with a non-empty
    /// <see cref="CsrfPreventionHeaders.GraphQLPreflight"/>, <see cref="CsrfPreventionHeaders.ApolloRequirePreflight"/> or
    /// <see cref="CsrfPreventionHeaders.ApolloOperationName"/> header.
    /// </summary>
    /// <remarks>
    /// Apollo's header names are accepted too, so that a client written for Apollo Server's CSRF prevention works unchanged:
    /// a custom header of any name makes a browser preflight the request, so each of them protects equally well.
    /// </remarks>
    static member Default = defaultOptions

type IGraphQLOptions =
    abstract member SerializerOptions : JsonSerializerOptions
    abstract member WebsocketOptions : GraphQLTransportWSOptions

type GraphQLOptions<'Root> = {
    mutable SchemaExecutor : Executor<'Root>
    mutable RootFactory : HttpContext -> 'Root
    /// The minimum rented array size to read a message from WebSocket
    ReadBufferSize : int
    SerializerOptions : JsonSerializerOptions
    WebsocketOptions : GraphQLTransportWSOptions
    /// <summary>
    /// The largest size in bytes of the JSON of the <c>variables</c> of a request, <see cref="GraphQLOptionsDefaults.MaxVariablesSize"/>
    /// by default.
    /// <para>
    /// A request over it is not executed. It is answered with <c>413 Content Too Large</c> over HTTP, and with an <c>error</c>
    /// message for the operation over WebSocket. Files are not a part of the variables, as they are sent beside them.
    /// </para>
    /// <para>
    /// The parsed variables take more memory than their JSON: twice as much for long strings, 7 times for a list of small numbers,
    /// and up to about 30 times for many variables with short names and values.
    /// </para>
    /// <para>
    /// Must be positive, which is checked when the options are created: when an application with the WebSocket endpoint starts,
    /// or else at the first request.
    /// </para>
    /// </summary>
    MaxVariablesSize : int
    /// <summary>
    /// The largest size in bytes of the JSON of the <c>extensions</c> of a request,
    /// <see cref="GraphQLOptionsDefaults.MaxExtensionsSize"/> by default. A request over it is answered like one over
    /// <see cref="MaxVariablesSize"/>, and this limit must be positive too.
    /// </summary>
    MaxExtensionsSize : int
    /// <summary>
    /// The protection of the HTTP endpoint against cross-site request forgery, <see cref="CsrfPreventionOptions.Default"/>
    /// unless configured otherwise.
    /// <para>
    /// <see cref="ValueNone"/> turns it off, which is safe only when a page of another site gains nothing by sending requests
    /// through the browser of a user: the server must neither authenticate requests by anything that a browser attaches by
    /// itself, such as cookies, HTTP authentication or a TLS client certificate, nor rely on where it can be reached from,
    /// such as the local machine, an internal network or a list of allowed IP addresses.
    /// </para>
    /// </summary>
    CsrfPrevention : CsrfPreventionOptions voption
    /// <summary>
    /// Whether an error caused by an unexpected exception reaches the client with a generic message instead of the
    /// exception's own message; <see langword="true"/> by default.
    /// </summary>
    /// <remarks>
    /// <para>
    /// An error is unexpected when its <see cref="GQLProblemDetails.Exception"/> is neither a
    /// <see cref="GraphQLException"/> nor an <see cref="IGQLError"/>, such as a <see cref="GQLMessageException"/>,
    /// nor an <see cref="AggregateException"/> of only such exceptions. An error without an exception, such as a
    /// validation error or one added through
    /// <see cref="FSharp.Data.GraphQL.Types.ResolveFieldContext.AddError(System.String)"/>, is never masked; neither is
    /// an error that a custom <see cref="SchemaConfig.ParseError"/> returns without an exception.
    /// </para>
    /// <para>
    /// A masked error gets the message <c>Unexpected error</c> and keeps its <c>path</c>, its <c>locations</c> and its
    /// <c>kind</c> extension, but no other extension. Its exception is logged instead: the exceptions of the errors in one
    /// response or message, or in one event of a deferred result or a subscription, are logged once at the error level, with
    /// their number, their first paths and the first exception, so that a client cannot multiply the entries of the log, and
    /// each one at the debug level.
    /// </para>
    /// <para>
    /// Masking applies to HTTP responses and to the <c>next</c> and <c>error</c> messages of <c>graphql-transport-ws</c>,
    /// the incremental payloads of <c>@defer</c> and <c>@stream</c> included. An unexpected failure of a subscription's
    /// source is reported as <c>Unexpected error during subscription</c> while masking is on.
    /// </para>
    /// <para>
    /// Whatever the value is, the exceptions are logged in that way, and an error of an <see cref="IGQLError"/> exception
    /// that reports the message of the exception gets the message the exception declares for clients instead, while an
    /// error of an <see cref="AggregateException"/> of only such exceptions gets the messages of the exceptions in it without
    /// the text of the aggregate itself. With <see langword="false"/>, only the message of an error that an unexpected
    /// exception caused stays that of the exception, and the log entries say that the errors were sent unmasked.
    /// </para>
    /// <para>Set it to <see langword="false"/> only for development: exception messages can disclose implementation details.</para>
    /// </remarks>
    MaskUnexpectedErrors : bool
} with

    member internal this.RequestLimits : RequestLimits = {
        MaxVariablesSize = this.MaxVariablesSize
        MaxExtensionsSize = this.MaxExtensionsSize
    }

    interface IGraphQLOptions with
        member this.SerializerOptions = this.SerializerOptions
        member this.WebsocketOptions = this.WebsocketOptions

