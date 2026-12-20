module FSharp.Data.GraphQL.Tests.AspNetCore.RequestHandlerExtensibilityTests

open System
open System.IO
open System.Net.Mime
open System.Text
open System.Text.Json
open System.Threading.Tasks
open Microsoft.AspNetCore.Http
open Microsoft.Extensions.DependencyInjection
open Microsoft.Extensions.Logging
open Microsoft.Extensions.Options
open Microsoft.Extensions.Primitives
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Server.AspNetCore
open FSharp.Data.GraphQL.Shared

/// <summary>
/// A handler that records every call to the overridable execution steps, then defers to the base implementation. Asserting on
/// the recorded calls proves that <see cref="GraphQLRequestHandler{T}.HandleAsync"/> reaches these members through virtual
/// dispatch rather than through closed-over functions, which no override could intercept.
/// </summary>
type private RecordingHandler
    (httpContextAccessor : IHttpContextAccessor, options : IOptionsMonitor<GraphQLOptions<Root>>, logger : ILogger<RecordingHandler>) =
    inherit GraphQLRequestHandler<Root> (httpContextAccessor, options, logger)

    let introspectionCalls = ResizeArray<Ast.Document voption>()
    let operationCalls = ResizeArray<ParsedGQLQueryRequestContent>()

    member _.IntrospectionCalls = introspectionCalls
    member _.OperationCalls = operationCalls

    override _.ExecuteIntrospectionQuery (ast : Ast.Document voption) : Task<IResult> =
        introspectionCalls.Add ast
        base.ExecuteIntrospectionQuery ast

    override _.ExecuteOperation (content : ParsedGQLQueryRequestContent) : Task<IResult> =
        operationCalls.Add content
        base.ExecuteOperation content

/// <summary>
/// A handler that overrides only <see cref="GraphQLRequestHandler{T}.HandleAsync"/>, to check that the override is reached
/// through a reference to the base class rather than the base class always running its own implementation.
/// </summary>
type private SentinelHandler
    (httpContextAccessor : IHttpContextAccessor, options : IOptionsMonitor<GraphQLOptions<Root>>, logger : ILogger<SentinelHandler>) =
    inherit GraphQLRequestHandler<Root> (httpContextAccessor, options, logger)

    override _.HandleAsync () : Task<Result<IResult, IResult>> = Task.FromResult (Ok (TypedResults.Ok "sentinel" :> IResult))

let private requestBody (query : string) = JsonSerializer.Serialize {| query = query |}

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
let internal createConfiguredHandlerFor<'Handler when 'Handler :> GraphQLRequestHandler<Root> and 'Handler : not struct>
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
let internal createHandlerFor<'Handler when 'Handler :> GraphQLRequestHandler<Root> and 'Handler : not struct>
    (configureRequest : HttpContext -> unit)
    : struct (GraphQLRequestHandler<Root> * 'Handler * HttpContext * IDisposable) =
    createConfiguredHandlerFor<'Handler> id (fun ctx ->
        ctx.Request.Headers[CsrfPreventionHeaders.GraphQLPreflight] <- StringValues "1"
        configureRequest ctx
    )

let private setJsonBody (json : string) (request : HttpRequest) =
    request.ContentType <- MediaTypeNames.Application.Json
    let bytes = Encoding.UTF8.GetBytes json
    request.Body <- new MemoryStream (bytes)
    request.ContentLength <- int64 bytes.Length

/// <summary>Builds a handler as <see cref="createHandlerFor"/> does, for a request with the given method and JSON body.</summary>
let private createHandler<'Handler when 'Handler :> GraphQLRequestHandler<Root> and 'Handler : not struct>
    (method : string)
    (body : string voption)
    : struct (GraphQLRequestHandler<Root> * 'Handler * IDisposable) =
    let struct (handler, concreteHandler, _, scope) =
        createHandlerFor<'Handler> (fun ctx ->
            ctx.Request.Method <- method
            body |> ValueOption.iter (fun json -> setJsonBody json ctx.Request)
        )
    struct (handler, concreteHandler, scope)

let private assertOkResponse (outcome : Result<IResult, IResult>) =
    match outcome with
    | Ok iresult ->
        Assert.IsType<Microsoft.AspNetCore.Http.HttpResults.Ok<GQLResponse>> iresult
        |> ignore
    | Error iresult -> fail $"Expected HandleAsync to succeed, but it returned an error result: %A{iresult}"

[<Fact>]
let ``GET request is dispatched to overridden ExecuteIntrospectionQuery`` () : Task = task {
    let struct (handler, recorder, scope) = createHandler<RecordingHandler> HttpMethods.Get ValueNone
    use _ = scope

    let! outcome = handler.HandleAsync ()

    Assert.Equal (1, recorder.IntrospectionCalls.Count)
    Assert.Equal (ValueNone, recorder.IntrospectionCalls[0])
    Assert.Equal (0, recorder.OperationCalls.Count)
    assertOkResponse outcome
}

[<Fact>]
let ``POST introspection query is dispatched to overridden ExecuteIntrospectionQuery with the parsed document`` () : Task = task {
    let body = requestBody "{ __schema { queryType { name } } }"
    let struct (handler, recorder, scope) = createHandler<RecordingHandler> HttpMethods.Post (ValueSome body)
    use _ = scope

    let! outcome = handler.HandleAsync ()

    Assert.Equal (1, recorder.IntrospectionCalls.Count)
    let ast = wantValueSome recorder.IntrospectionCalls[0]
    Assert.False (ast.IsEmpty, "Expected the parsed introspection document to have at least one definition")
    Assert.Equal (0, recorder.OperationCalls.Count)
    assertOkResponse outcome
}

[<Fact>]
let ``POST operation query is dispatched to overridden ExecuteOperation`` () : Task = task {
    let query = "query { hero(id: \"1000\") { id name } }"
    let struct (handler, recorder, scope) =
        createHandler<RecordingHandler> HttpMethods.Post (ValueSome (requestBody query))
    use _ = scope

    let! outcome = handler.HandleAsync ()

    Assert.Equal (0, recorder.IntrospectionCalls.Count)
    Assert.Equal (1, recorder.OperationCalls.Count)
    Assert.Equal (query, recorder.OperationCalls[0].Query)
    assertOkResponse outcome
}

[<Fact>]
let ``Overridden HandleAsync is used when the handler is resolved as GraphQLRequestHandler`` () : Task = task {
    let struct (handler, _, scope) = createHandler<SentinelHandler> HttpMethods.Get ValueNone
    use _ = scope

    let! outcome = handler.HandleAsync ()

    match outcome with
    | Ok iresult ->
        let ok = Assert.IsType<Microsoft.AspNetCore.Http.HttpResults.Ok<string>> iresult
        Assert.Equal ("sentinel", ok.Value)
    | Error iresult -> fail $"Expected HandleAsync to succeed, but it returned an error result: %A{iresult}"
}
