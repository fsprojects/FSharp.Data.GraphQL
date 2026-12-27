module FSharp.Data.GraphQL.Tests.AspNetCore.RequestHandlerExtensibilityTests

open System
open System.Collections.Generic
open System.IO
open System.Net.Mime
open System.Text
open System.Text.Json
open System.Text.Json.Serialization
open System.Threading.Tasks
open Microsoft.AspNetCore.Http
open Microsoft.Extensions.DependencyInjection
open Microsoft.Extensions.Logging
open Microsoft.Extensions.Options
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Server.AspNetCore
open FSharp.Data.GraphQL.Shared
open FSharp.Data.GraphQL.Tests.ParserTests.SyntaxErrorTests

/// A handler that records every call to the overridable execution steps, then defers to the base
/// implementation. Asserting on the recorded calls proves `HandleAsync` reaches these members through
/// virtual dispatch rather than through closed-over `let` functions, which no override could intercept.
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

/// A handler that overrides only `HandleAsync`, to check that `HandleAsync` itself is reached through a
/// `GraphQLRequestHandler` reference rather than always running the base class's own implementation.
type private SentinelHandler
    (httpContextAccessor : IHttpContextAccessor, options : IOptionsMonitor<GraphQLOptions<Root>>, logger : ILogger<SentinelHandler>) =
    inherit GraphQLRequestHandler<Root> (httpContextAccessor, options, logger)

    override _.HandleAsync () : Task<Result<IResult, IResult>> = Task.FromResult (Ok (TypedResults.Ok "sentinel" :> IResult))

let private requestBody (query : string) = JsonSerializer.Serialize {| query = query |}

let private requestBodyWithOperationName (operationName : string) (query : string) =
    JsonSerializer.Serialize {| query = query; operationName = operationName |}

/// Builds a handler of the given type wired through the real `AddGraphQL` DI registration (the same path
/// a hosted app uses), backed by an `HttpContext` with the given method and JSON body. Returns it both as
/// the base type (to prove `HandleAsync` dispatches virtually) and downcast to the concrete type (to
/// assert on what it recorded), plus the DI scope to dispose once the test is done with it.
let private createHandler<'Handler when 'Handler :> GraphQLRequestHandler<Root> and 'Handler : not struct>
    (method : string)
    (body : string voption)
    : GraphQLRequestHandler<Root> * 'Handler * IDisposable =
    let services = ServiceCollection ()
    services.AddLogging () |> ignore
    services.AddGraphQL<Root, 'Handler>(TestSchema.executor, (fun _ -> { RequestId = "test" }))
    |> ignore
    let scope = services.BuildServiceProvider().CreateScope()
    let serviceProvider = scope.ServiceProvider

    let ctx = DefaultHttpContext (RequestServices = serviceProvider)
    ctx.Request.Method <- method
    ctx.Request.Path <- PathString "/graphql"

    body
    |> ValueOption.iter (fun json ->
        ctx.Request.ContentType <- "application/json"
        let bytes = Encoding.UTF8.GetBytes (json : string)
        ctx.Request.Body <- new MemoryStream (bytes)
        ctx.Request.ContentLength <- int64 bytes.Length)

    // The handler captures `httpContextAccessor.HttpContext` in its own constructor, so the accessor
    // must carry the request's HttpContext before the handler is resolved from the container.
    serviceProvider.GetRequiredService<IHttpContextAccessor>().HttpContext <- ctx

    let handler = serviceProvider.GetRequiredService<GraphQLRequestHandler<Root>>()
    handler, (handler :?> 'Handler), (scope :> IDisposable)

let private wantResponse (outcome : Result<IResult, IResult>) =
    match outcome with
    | Ok iresult ->
        let ok = Assert.IsType<Microsoft.AspNetCore.Http.HttpResults.Ok<GQLResponse>> iresult
        nonNull ok.Value
    | Error iresult ->
        fail $"Expected HandleAsync to succeed, but it returned an error result: %A{iresult}"
        Unchecked.defaultof<_>

let private assertOkResponse (outcome : Result<IResult, IResult>) = wantResponse outcome |> ignore

/// Checks that the request was rejected before execution with one error of the given message
let private assertRequestError (expectedMessage : string) (outcome : Result<IResult, IResult>) =
    let response = wantResponse outcome
    Assert.Equal (Skip, response.Data)
    match response.Errors with
    | Include errors -> Assert.Equal<string list> ([ expectedMessage ], errors |> List.map _.Message)
    | Skip -> fail "Expected the request to be rejected, but the response has no errors"

[<Fact>]
let ``GET request is dispatched to overridden ExecuteIntrospectionQuery`` () : Task = task {
    let handler, recorder, scope = createHandler<RecordingHandler> HttpMethods.Get ValueNone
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
    let handler, recorder, scope = createHandler<RecordingHandler> HttpMethods.Post (ValueSome body)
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
    let handler, recorder, scope =
        createHandler<RecordingHandler> HttpMethods.Post (ValueSome (requestBody query))
    use _ = scope

    let! outcome = handler.HandleAsync ()

    Assert.Equal (0, recorder.IntrospectionCalls.Count)
    Assert.Equal (1, recorder.OperationCalls.Count)
    Assert.Equal (query, recorder.OperationCalls[0].Query)
    assertOkResponse outcome
}

[<Theory>]
[<InlineData("query A { __typename }", "B", "The document has no operation named 'B'.")>]
[<InlineData("query A { __typename } query B { __typename }", "C", "The document has no operation named 'C'.")>]
[<InlineData("query A { __typename } query B { __typename }", "",
             "The document has several operations, so the request must have the name of the one to execute.")>]
[<InlineData("fragment F on Query { __typename }", "A", "The document has no operation named 'A'.")>]
[<InlineData("", "A", "The document has no operation named 'A'.")>]
let ``POST request for an operation that the document does not have is rejected``
    (query : string, operationName : string, expectedMessage : string)
    : Task =
    task {
        let body = query |> requestBodyWithOperationName operationName
        let handler, recorder, scope = createHandler<RecordingHandler> HttpMethods.Post (ValueSome body)
        use _ = scope

        let! outcome = handler.HandleAsync ()

        assertRequestError expectedMessage outcome
        Assert.Empty recorder.IntrospectionCalls
    }

[<Fact>]
let ``POST request without the name of one of several operations is rejected`` () : Task = task {
    let body = requestBody "query A { __typename } query B { __typename }"
    let handler, recorder, scope = createHandler<RecordingHandler> HttpMethods.Post (ValueSome body)
    use _ = scope

    let! outcome = handler.HandleAsync ()

    assertRequestError "The document has several operations, so the request must have the name of the one to execute." outcome
    Assert.Empty recorder.IntrospectionCalls
}

[<Theory>]
[<InlineData "A">]
[<InlineData "B">]
let ``POST request runs the operation that it names, also when it is an introspection query`` (operationName : string) : Task = task {
    let body =
        """query A { A: __typename } query B { B: hero(id: "1000") { name } }"""
        |> requestBodyWithOperationName operationName
    let handler, _, scope = createHandler<RecordingHandler> HttpMethods.Post (ValueSome body)
    use _ = scope

    let! outcome = handler.HandleAsync ()

    let response = wantResponse outcome
    Assert.Equal (Skip, response.Errors)
    let data = response.Data |> Skippable.toValueOption |> ValueOption.flatten |> wantValueSome
    Assert.Equal<string> ([| operationName |], data.Keys)
}

[<Fact>]
let ``POST introspection query with an empty operation name is dispatched to ExecuteIntrospectionQuery`` () : Task = task {
    let body = "query A { __typename }" |> requestBodyWithOperationName ""
    let handler, recorder, scope = createHandler<RecordingHandler> HttpMethods.Post (ValueSome body)
    use _ = scope

    let! outcome = handler.HandleAsync ()

    Assert.Single recorder.IntrospectionCalls |> ignore
    Assert.Empty recorder.OperationCalls
    Assert.Equal (Skip, (wantResponse outcome).Errors)
}

[<Fact>]
let ``POST request with an empty document and no operation name gets the schema`` () : Task = task {
    let handler, recorder, scope = createHandler<RecordingHandler> HttpMethods.Post (ValueSome (requestBody ""))
    use _ = scope

    let! outcome = handler.HandleAsync ()

    Assert.Equal (ValueNone, Assert.Single recorder.IntrospectionCalls)
    Assert.Empty recorder.OperationCalls
    Assert.Equal (Skip, (wantResponse outcome).Errors)
}

[<Theory>]
[<InlineData "Query">]
[<InlineData "Human">]
let ``POST introspection query is executed with its variables`` (typeName : string) : Task = task {
    let body =
        JsonSerializer.Serialize {|
            query = "query ($name: String!) { __type(name: $name) { name } }"
            variables = {| name = typeName |}
        |}
    let handler, _, scope = createHandler<RecordingHandler> HttpMethods.Post (ValueSome body)
    use _ = scope

    let! outcome = handler.HandleAsync ()

    let response = wantResponse outcome
    Assert.Equal (Skip, response.Errors)
    let data = response.Data |> Skippable.toValueOption |> ValueOption.flatten |> wantValueSome
    let introspectedType = Assert.IsAssignableFrom<IDictionary<string, obj>> data["__type"]
    Assert.Equal (typeName, Assert.IsType<string> introspectedType["name"])
}

[<Theory>]
[<ClassData(typeof<SyntaxErrorCases>)>]
let ``POST request with a syntax error is answered with status 400 and a request error`` (query : string, line : int, column : int) : Task = task {
    let handler, recorder, scope = createHandler<RecordingHandler> HttpMethods.Post (ValueSome (requestBody query))
    use _ = scope

    let! outcome = handler.HandleAsync ()

    Assert.Empty recorder.IntrospectionCalls
    Assert.Empty recorder.OperationCalls

    // The result is written as the server does it, to check what the client gets
    let services = (scope :?> IServiceScope).ServiceProvider
    use body = new MemoryStream ()
    let ctx = DefaultHttpContext (RequestServices = services)
    ctx.Response.Body <- body
    match outcome with
    | Ok result -> fail $"Expected HandleAsync to reject the request, but it succeeded: %A{result}"
    | Error result -> do! result.ExecuteAsync ctx

    Assert.Equal (StatusCodes.Status400BadRequest, ctx.Response.StatusCode)
    Assert.StartsWith (MediaTypeNames.Application.Json, ctx.Response.ContentType, StringComparison.Ordinal)
    use response = JsonDocument.Parse (body.ToArray ())
    let hasData, _ = response.RootElement.TryGetProperty "data"
    Assert.False (hasData, "A request error must have no data")
    Assert.Equal (DocumentIds.NoDocument, response.RootElement.GetProperty("documentId").GetInt32 ())
    Assert.Single (response.RootElement.GetProperty("errors").EnumerateArray ())
    |> assertSyntaxErrorJson query line column
}

[<Fact>]
let ``Overridden HandleAsync is used when the handler is resolved as GraphQLRequestHandler`` () : Task = task {
    let handler, _, scope = createHandler<SentinelHandler> HttpMethods.Get ValueNone
    use _ = scope

    let! outcome = handler.HandleAsync ()

    match outcome with
    | Ok iresult ->
        let ok = Assert.IsType<Microsoft.AspNetCore.Http.HttpResults.Ok<string>> iresult
        Assert.Equal ("sentinel", ok.Value)
    | Error iresult -> fail $"Expected HandleAsync to succeed, but it returned an error result: %A{iresult}"
}
