/// Helpers of the tests that hand HTTP requests to the request handlers
module internal FSharp.Data.GraphQL.Tests.AspNetCore.RequestHandlerHelpers

open System
open System.IO
open System.Net.Http
open System.Net.Mime
open System.Text
open System.Text.Json
open System.Text.Json.Serialization
open System.Threading
open System.Threading.Tasks
open Microsoft.AspNetCore.Http
open Microsoft.AspNetCore.Http.Features
open Microsoft.Extensions.DependencyInjection
open Microsoft.Extensions.Primitives
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Server.AspNetCore

// Requests

/// The JSON body of a request for the query
let requestBody (query : string) = JsonSerializer.Serialize (struct {| query = query |})

/// The JSON body of a request for the operation of the query that has the name
let requestBodyWithOperationName (operationName : string) (query : string) =
    JsonSerializer.Serialize (struct {| query = query; operationName = operationName |})

/// Sets the request up as one with the JSON body
let setJsonBody (json : string) (request : HttpRequest) =
    request.ContentType <- MediaTypeNames.Application.Json
    let bytes = Encoding.UTF8.GetBytes json
    request.Body <- new MemoryStream (bytes)
    request.ContentLength <- int64 bytes.Length

/// Sets the request up as a multipart request, the way file uploads are sent, carrying the given operations
let setMultipartOperations (operations : string) (request : HttpRequest) =
    use content = new MultipartFormDataContent ()
    content.Add (new StringContent (operations), "operations")
    content.Add (new StringContent ("{}"), "map")
    let body = new MemoryStream ()
    content.CopyTo (body, null, CancellationToken.None)
    body.Position <- 0L
    request.ContentType <- string content.Headers.ContentType
    request.Body <- body
    request.ContentLength <- body.Length

/// Gives the request a query string of the parameters
let setQueryString (parameters : struct (string * string) array) (request : HttpRequest) =
    request.QueryString <-
        parameters
        |> Array.fold (fun (queryString : QueryString) struct (name, value) -> queryString.Add (name, value)) QueryString.Empty

/// A request body that counts the bytes read from it
type CountingStream (content : byte array) =
    inherit MemoryStream (content)

    let mutable bytesRead = 0L

    member _.BytesRead = bytesRead

    // Every other way of reading a derived MemoryStream comes down to this one
    override _.Read (buffer : byte array, offset : int, count : int) : int =
        let read = base.Read (buffer, offset, count)
        bytesRead <- bytesRead + int64 read
        read

/// A request body that reads from the given stream, or from the given content, but can only be read forward, as the body stream
/// of Kestrel, so that the form reader buffers it
type ForwardOnlyRequestBody (inner : Stream) =
    inherit Stream ()

    new (content : byte array) = new ForwardOnlyRequestBody (new MemoryStream (content))

    override _.CanRead = true
    override _.CanSeek = false
    override _.CanWrite = false
    override _.Length = raise (NotSupportedException ())

    override _.Position
        with get () = raise (NotSupportedException ())
        and set _ = raise (NotSupportedException ())

    override _.Flush () = ()
    override _.Read (buffer : byte[], offset : int, count : int) : int = inner.Read (buffer, offset, count)
    override _.Seek (_ : int64, _ : SeekOrigin) : int64 = raise (NotSupportedException ())
    override _.SetLength (_ : int64) = raise (NotSupportedException ())
    override _.Write (_ : byte[], _ : int, _ : int) = raise (NotSupportedException ())

/// <summary>
/// A stream over the given content that fails with the given error once it was read up to the given offset, as the body of a
/// request does when the server breaks halfway through reading it
/// </summary>
type FailingMemoryStream (content : byte array, failAfter : int, error : exn) =
    inherit MemoryStream (content)

    override stream.Read (buffer : byte[], offset : int, count : int) : int =
        let position = int stream.Position

        if position >= failAfter then
            raise error

        base.Read (buffer, offset, min count (failAfter - position))

/// <summary>
/// A request body that the server refuses to read, as Kestrel's body stream does once a read breaks a server limit such as
/// <see cref="Microsoft.AspNetCore.Server.Kestrel.Core.KestrelServerLimits.MaxRequestBodySize"/> or the connection ends too early
/// </summary>
let rejectedBody (error : exn) : Stream = new ForwardOnlyRequestBody (new FailingMemoryStream ([||], 0, error))

/// A request body of the text that can be read again
let bodyStream (body : string) : Stream = new MemoryStream (Encoding.UTF8.GetBytes body)

/// A request body of the text that can only be read forward
let forwardOnlyBodyStream (body : string) : Stream = new ForwardOnlyRequestBody (Encoding.UTF8.GetBytes body)

// Handlers

/// <summary>
/// Builds a handler of the given type wired through the real registration of the services, the same path a hosted app uses.
/// </summary>
/// <param name="configureOptions">Changes the options that the registration starts from.</param>
/// <param name="configureRequest">Fills in the <see cref="HttpContext"/> that the handler serves.</param>
/// <returns>
/// The handler as the base type, to prove that <see cref="GraphQLRequestHandler{T}.HandleAsync"/> dispatches virtually, and as
/// its own type, to assert on what it recorded; the <see cref="HttpContext"/>, to write the result into its response; and the
/// scope of the services to dispose once the test is done with the handler.
/// </returns>
let createConfiguredHandlerFor<'Handler when 'Handler :> GraphQLRequestHandler<Root> and 'Handler : not struct>
    (configureOptions : GraphQLOptions<Root> -> GraphQLOptions<Root>)
    (configureRequest : HttpContext -> unit)
    : struct (GraphQLRequestHandler<Root> * 'Handler * HttpContext * IDisposable) =
    let services = ServiceCollection ()
    services.AddLogging () |> ignore
    services.AddGraphQL<Root, 'Handler>(TestSchema.executor, (fun _ -> { RequestId = "test" }), Func<_, _> configureOptions)
    |> ignore
    let scope = services.BuildServiceProvider().CreateScope()
    let serviceProvider = scope.ServiceProvider

    let ctx = DefaultHttpContext (RequestServices = serviceProvider)
    ctx.Request.Path <- PathString "/graphql"
    configureRequest ctx

    // The handler captures `httpContextAccessor.HttpContext` in its own constructor, so the accessor
    // must carry the request's HttpContext before the handler is resolved from the container.
    serviceProvider.GetRequiredService<IHttpContextAccessor>().HttpContext <- ctx

    let handler = serviceProvider.GetRequiredService<GraphQLRequestHandler<Root>>()
    struct (handler, (handler :?> 'Handler), (ctx :> HttpContext), (scope :> IDisposable))

/// <summary>
/// Builds a handler as <see cref="createConfiguredHandlerFor"/> does, with the default options, for a request that the CSRF
/// prevention lets through, as the tests that use it are not about the protection.
/// </summary>
let createHandlerFor<'Handler when 'Handler :> GraphQLRequestHandler<Root> and 'Handler : not struct>
    (configureRequest : HttpContext -> unit)
    : struct (GraphQLRequestHandler<Root> * 'Handler * HttpContext * IDisposable) =
    createConfiguredHandlerFor<'Handler> id (fun ctx ->
        ctx.Request.Headers[CsrfPreventionHeaders.GraphQLPreflight] <- StringValues "1"
        configureRequest ctx
    )

/// <summary>Builds a handler as <see cref="createHandlerFor"/> does, for a request with the given method and JSON body.</summary>
let createHandler<'Handler when 'Handler :> GraphQLRequestHandler<Root> and 'Handler : not struct>
    (method : string)
    (body : string voption)
    : struct (GraphQLRequestHandler<Root> * 'Handler * IDisposable) =
    let struct (handler, concreteHandler, _, scope) =
        createHandlerFor<'Handler> (fun ctx ->
            ctx.Request.Method <- method
            body |> ValueOption.iter (fun json -> setJsonBody json ctx.Request)
        )
    struct (handler, concreteHandler, scope)

// Responses

/// <summary>
/// The response of a request without a server. The server runs the callbacks of a completed response, with which ASP.NET Core
/// deletes the temporary files of the body, and here <see cref="IDisposable.Dispose"/> does.
/// </summary>
type CompletingResponseFeature () =
    inherit HttpResponseFeature ()

    let callbacks = ResizeArray<struct (Func<obj, Task> * obj)> ()

    override _.OnCompleted (callback, state) = callbacks.Add (struct (callback, state))

    interface IDisposable with
        member _.Dispose () =
            for struct (callback, state) in Seq.rev callbacks do
                callback.Invoke(state).GetAwaiter().GetResult()

/// <summary>
/// Executes the handler's result against its <see cref="HttpContext"/>, as the Giraffe and Oxpecker endpoints do, and returns
/// what a client gets. The content type is empty when the response has none.
/// </summary>
let executeOutcome
    (ctx : HttpContext)
    (outcome : Result<IResult, IResult>)
    : Task<struct {| StatusCode : int; ContentType : string; Body : string |}> = task {
    let result =
        match outcome with
        | Ok result
        | Error result -> result
    use body = new MemoryStream ()
    ctx.Response.Body <- body
    do! result.ExecuteAsync ctx
    return struct {|
        StatusCode = ctx.Response.StatusCode
        ContentType = string ctx.Response.ContentType
        Body = Encoding.UTF8.GetString (body.GetBuffer (), 0, int body.Length)
    |}
}

/// The GraphQL response of a request that the handler executed
let wantResponse (outcome : Result<IResult, IResult>) =
    match outcome with
    | Ok iresult ->
        let ok = Assert.IsType<HttpResults.Ok<GQLResponse>> iresult
        nonNull ok.Value
    | Error iresult ->
        fail $"Expected HandleAsync to succeed, but it returned an error result: %A{iresult}"
        Unchecked.defaultof<_>

/// Asserts that the handler executed the request, whatever the GraphQL response says
let assertOkResponse (outcome : Result<IResult, IResult>) = wantResponse outcome |> ignore

/// Asserts that the request was rejected before execution with one error of the given message
let assertRequestError (expectedMessage : string) (outcome : Result<IResult, IResult>) =
    let response = wantResponse outcome
    Assert.Equal (Skip, response.Data)
    match response.Errors with
    | Include errors -> Assert.Equal<string list> ([ expectedMessage ], errors |> List.map _.Message)
    | Skip -> fail "Expected the request to be rejected, but the response has no errors"

/// The member of a part of the response body, which the failure message shows when the part has no such member
let wantMember (name : string) (responseBody : string) (element : JsonElement) =
    match element.TryGetProperty name with
    | true, value -> value
    | false, _ ->
        fail $"Expected a '%s{name}' member in %A{element.ValueKind} %s{element.GetRawText ()} of the response:\n%s{responseBody}"
        Unchecked.defaultof<_>

/// The errors of a GraphQL response, which the failure message shows when it has none
let errorsOf (response : JsonElement) : JsonElement seq =
    match response.TryGetProperty "errors" with
    | true, errors -> errors.EnumerateArray ()
    | false, _ ->
        fail $"Expected the response to carry errors, but it has none:\n%s{response.GetRawText ()}"
        Seq.empty

/// The message of an error of a GraphQL response
let messageOf (error : JsonElement) = error.GetProperty("message").GetString ()

/// The path of an error of a GraphQL response to a field that no list contains
let pathOf (error : JsonElement) =
    error.GetProperty("path").EnumerateArray ()
    |> Seq.map _.GetString()
    |> Seq.toList
