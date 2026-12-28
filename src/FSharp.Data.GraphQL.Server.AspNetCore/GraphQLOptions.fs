namespace FSharp.Data.GraphQL.Server.AspNetCore

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Shared
open System
open System.Text.Json
open System.Threading.Tasks
open Microsoft.AspNetCore.Http

type PingHandler = IServiceProvider -> JsonDocument voption -> Task<JsonDocument voption>

[<RequireQualifiedAccess>]
module GraphQLOptionsDefaults =

    let [<Literal>] ReadBufferSize = 4096
    let [<Literal>] WebSocketEndpoint = "/ws"
    let [<Literal>] WebSocketConnectionInitTimeoutInMs = 3000.0
    /// <summary>The default of <see cref="GraphQLTransportWSOptions.MaxReceiveMessageSize"/>: 4 MiB.</summary>
    let [<Literal>] WebSocketMaxReceiveMessageSize = 4 * 1024 * 1024
    /// <summary>The default of <see cref="GraphQLOptions{Root}.MaxVariablesSize"/>: 1 MiB.</summary>
    let [<Literal>] MaxVariablesSize = 1024 * 1024
    /// <summary>The default of <see cref="GraphQLOptions{Root}.MaxExtensionsSize"/>: 64 KiB.</summary>
    let [<Literal>] MaxExtensionsSize = 64 * 1024

module GraphQLOptions =

    let [<Literal>] IndentedOptionsName = "Indented"

type GraphQLTransportWSOptions = {
    EndpointUrl : string
    ConnectionInitTimeout : TimeSpan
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
}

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
    /// Must be positive, which is checked when the options are created: when an application with the WebSocket middleware starts,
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
} with

    member internal this.RequestLimits : RequestLimits = {
        MaxVariablesSize = this.MaxVariablesSize
        MaxExtensionsSize = this.MaxExtensionsSize
    }

    interface IGraphQLOptions with
        member this.SerializerOptions = this.SerializerOptions
        member this.WebsocketOptions = this.WebsocketOptions

