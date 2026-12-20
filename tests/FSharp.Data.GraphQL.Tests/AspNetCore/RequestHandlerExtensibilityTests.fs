module FSharp.Data.GraphQL.Tests.AspNetCore.RequestHandlerExtensibilityTests

open System
open System.Collections.Generic
open System.IO
open System.Net.Http
open System.Net.Mime
open System.Text
open System.Text.Json
open System.Text.Json.Serialization
open System.Threading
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

let private requestBodyWithOperationName (operationName : string) (query : string) =
    JsonSerializer.Serialize {| query = query; operationName = operationName |}

/// <summary>
/// Builds a handler of the given type wired through the real registration of the services, the same path a hosted app uses.
/// </summary>
/// <param name="configureRequest">Fills in the <see cref="HttpContext"/> that the handler serves.</param>
/// <returns>
/// The handler as the base type, to prove that <see cref="GraphQLRequestHandler{T}.HandleAsync"/> dispatches virtually, and as
/// its own type, to assert on what it recorded; the <see cref="HttpContext"/>, to write the result into its response; and the
/// scope of the services to dispose once the test is done with the handler.
/// </returns>
let internal createHandlerFor<'Handler when 'Handler :> GraphQLRequestHandler<Root> and 'Handler : not struct>
    (configureRequest : HttpContext -> unit)
    : struct (GraphQLRequestHandler<Root> * 'Handler * HttpContext * IDisposable) =
    let services = ServiceCollection ()
    services.AddLogging () |> ignore
    services.AddGraphQL<Root, 'Handler>(TestSchema.executor, (fun _ -> { RequestId = "test" }))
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
    let struct (handler, _, scope) = createHandler<SentinelHandler> HttpMethods.Get ValueNone
    use _ = scope

    let! outcome = handler.HandleAsync ()

    match outcome with
    | Ok iresult ->
        let ok = Assert.IsType<Microsoft.AspNetCore.Http.HttpResults.Ok<string>> iresult
        Assert.Equal ("sentinel", ok.Value)
    | Error iresult -> fail $"Expected HandleAsync to succeed, but it returned an error result: %A{iresult}"
}

// Automatic persisted queries (APQ): Apollo Client's persisted query link first sends only a hash of the query in
// `extensions.persistedQuery` and falls back to the full query once the server answers `PersistedQueryNotSupported`.

let private persistedQueryName = "HeroName"
let private persistedQueryText = "query HeroName { hero(id: \"1000\") { name } }"

/// <summary>The extension Apollo Client's persisted query link sends: the SHA-256 of <see cref="persistedQueryText"/></summary>
let private persistedQueryExtensions =
    """{"persistedQuery":{"version":1,"sha256Hash":"1cbc2ac2578b38723ede16940d5c898aac7cad1fd978cba363154afb07d130fc"}}"""

/// Sets the request up as a multipart request, the way file uploads are sent, carrying the given operations
let private setMultipartOperations (operations : string) (request : HttpRequest) =
    use content = new MultipartFormDataContent ()
    content.Add (new StringContent (operations), "operations")
    content.Add (new StringContent ("{}"), "map")
    let body = new MemoryStream ()
    content.CopyTo (body, null, CancellationToken.None)
    body.Position <- 0L
    request.ContentType <- string content.Headers.ContentType
    request.Body <- body
    request.ContentLength <- body.Length

let private setQueryString (parameters : struct (string * string) array) (request : HttpRequest) =
    request.QueryString <-
        parameters
        |> Array.fold (fun (queryString : QueryString) struct (name, value) -> queryString.Add (name, value)) QueryString.Empty

/// <summary>
/// Executes the handler's result against its <see cref="HttpContext"/>, as the Giraffe and Oxpecker endpoints do, and returns
/// the status code and the body written to the response.
/// </summary>
let private executeOutcome
    (ctx : HttpContext)
    (outcome : Result<IResult, IResult>)
    : Task<struct {| StatusCode : int; Body : string |}> = task {
    let result =
        match outcome with
        | Ok result
        | Error result -> result
    use body = new MemoryStream ()
    ctx.Response.Body <- body
    do! result.ExecuteAsync ctx
    return struct {| StatusCode = ctx.Response.StatusCode; Body = Encoding.UTF8.GetString (body.ToArray ()) |}
}

let private wantMember (name : string) (responseBody : string) (element : JsonElement) =
    match element.TryGetProperty name with
    | true, value -> value
    | false, _ ->
        fail $"Expected a '%s{name}' member in %A{element.ValueKind} %s{element.GetRawText ()} of the response:\n%s{responseBody}"
        Unchecked.defaultof<_>

/// <summary>
/// Asserts that the request was answered the way Apollo Server answers a persisted query when they are disabled: an HTTP 200
/// response, uncacheable, with a single <c>PersistedQueryNotSupported</c> error and no data, and that nothing was executed.
/// </summary>
let private assertPersistedQueryNotSupported (recorder : RecordingHandler) (ctx : HttpContext) (outcome : Result<IResult, IResult>) = task {
    // A persisted query request is neither answered with the introspection result nor executed
    Assert.Empty recorder.IntrospectionCalls
    Assert.Empty recorder.OperationCalls

    let! response = executeOutcome ctx outcome

    // HTTP 200, as Apollo Server answers an unsupported persisted query
    Assert.Equal (StatusCodes.Status200OK, response.StatusCode)
    use document = JsonDocument.Parse response.Body
    let root = document.RootElement

    // Apollo Client 4 falls back to the full query only for a result without other top-level members than data, errors and
    // extensions, so the answer has the errors alone, as Apollo Server's
    let members = root.EnumerateObject () |> Seq.map _.Name
    Assert.Equal<string> ([| "errors" |], members)

    let errors = root |> wantMember "errors" response.Body
    let error = Assert.Single (errors.EnumerateArray ())
    Assert.Equal (PersistedQueries.NotSupportedMessage, (error |> wantMember "message" response.Body).GetString ())
    let code = error |> wantMember "extensions" response.Body |> wantMember "code" response.Body
    Assert.Equal (PersistedQueries.NotSupportedCode, code.GetString ())
    Assert.Equal (PersistedQueries.notSupportedCacheControl.ToString (), ctx.Response.Headers.CacheControl.ToString ())
}

[<Fact>]
let ``POST with only a persisted query hash is answered with PersistedQueryNotSupported`` () : Task = task {
    let body = $"""{{"operationName":"%s{persistedQueryName}","variables":{{}},"extensions":%s{persistedQueryExtensions}}}"""
    let struct (handler, recorder, ctx, scope) =
        createHandlerFor<RecordingHandler> (fun ctx ->
            ctx.Request.Method <- HttpMethods.Post
            setJsonBody body ctx.Request
        )
    use _ = scope

    let! outcome = handler.HandleAsync ()

    do! assertPersistedQueryNotSupported recorder ctx outcome
}

[<Fact>]
let ``GET with only a persisted query hash is answered with PersistedQueryNotSupported instead of the introspection result`` () : Task = task {
    let struct (handler, recorder, ctx, scope) =
        createHandlerFor<RecordingHandler> (fun ctx ->
            ctx.Request.Method <- HttpMethods.Get
            ctx.Request
            |> setQueryString [|
                struct ("operationName", persistedQueryName)
                struct ("variables", "{}")
                struct (PersistedQueries.ExtensionsParameterName, persistedQueryExtensions)
            |]
        )
    use _ = scope

    let! outcome = handler.HandleAsync ()

    do! assertPersistedQueryNotSupported recorder ctx outcome
}

[<Fact>]
let ``POST with both a query and a persisted query hash is answered with PersistedQueryNotSupported as Apollo Server does`` () : Task = task {
    let body =
        $"""{{"query":%s{JsonSerializer.Serialize persistedQueryText},"operationName":"%s{persistedQueryName}","extensions":%s{persistedQueryExtensions}}}"""
    let struct (handler, recorder, ctx, scope) =
        createHandlerFor<RecordingHandler> (fun ctx ->
            ctx.Request.Method <- HttpMethods.Post
            setJsonBody body ctx.Request
        )
    use _ = scope

    let! outcome = handler.HandleAsync ()

    do! assertPersistedQueryNotSupported recorder ctx outcome
}

[<Fact>]
let ``Multipart POST with a persisted query hash in its operations is answered with PersistedQueryNotSupported`` () : Task = task {
    let operations = $"""{{"operationName":"%s{persistedQueryName}","extensions":%s{persistedQueryExtensions}}}"""
    let struct (handler, recorder, ctx, scope) =
        createHandlerFor<RecordingHandler> (fun ctx ->
            ctx.Request.Method <- HttpMethods.Post
            setMultipartOperations operations ctx.Request
        )
    use _ = scope

    let! outcome = handler.HandleAsync ()

    do! assertPersistedQueryNotSupported recorder ctx outcome
}

[<Fact>]
let ``Multipart POST operation is executed as before`` () : Task = task {
    let query = "query { hero(id: \"1000\") { id name } }"
    let struct (handler, recorder, _, scope) =
        createHandlerFor<RecordingHandler> (fun ctx ->
            ctx.Request.Method <- HttpMethods.Post
            setMultipartOperations (requestBody query) ctx.Request
        )
    use _ = scope

    let! outcome = handler.HandleAsync ()

    let call = Assert.Single recorder.OperationCalls
    Assert.Equal (query, call.Query)
    Assert.Equal (0, recorder.IntrospectionCalls.Count)
    assertOkResponse outcome
}

[<Fact>]
let ``GET with both a query and a persisted query hash is answered with PersistedQueryNotSupported as Apollo Server does`` () : Task = task {
    let struct (handler, recorder, ctx, scope) =
        createHandlerFor<RecordingHandler> (fun ctx ->
            ctx.Request.Method <- HttpMethods.Get
            ctx.Request
            |> setQueryString [|
                struct ("query", persistedQueryText)
                struct ("operationName", persistedQueryName)
                struct (PersistedQueries.ExtensionsParameterName, persistedQueryExtensions)
            |]
        )
    use _ = scope

    let! outcome = handler.HandleAsync ()

    do! assertPersistedQueryNotSupported recorder ctx outcome
}

// Apollo Server tests `extensions.persistedQuery` for JavaScript truthiness, so null, false, "" and 0 do not ask for one
[<Theory>]
[<InlineData("null")>]
[<InlineData("""{"tracing":true}""")>]
[<InlineData("""{"persistedQuery":null}""")>]
[<InlineData("""{"persistedQuery":false}""")>]
[<InlineData("""{"persistedQuery":""}""")>]
[<InlineData("""{"persistedQuery":0}""")>]
[<InlineData("""{"persistedQuery":-0}""")>]
[<InlineData("""{"persistedQuery":1e-400}""")>]
[<InlineData("""{"persistedQuery":{},"persistedQuery":null}""")>]
[<InlineData("""{"tracing":{"persistedQuery":true}}""")>]
[<InlineData("""[]""")>]
let ``POST operation whose extensions do not ask for a persisted query is executed as before`` (extensions : string) : Task = task {
    let query = "query { hero(id: \"1000\") { id name } }"
    let body = $"""{{"query":%s{JsonSerializer.Serialize query},"extensions":%s{extensions}}}"""
    let struct (handler, recorder, scope) = createHandler<RecordingHandler> HttpMethods.Post (ValueSome body)
    use _ = scope

    let! outcome = handler.HandleAsync ()

    let call = Assert.Single recorder.OperationCalls
    Assert.Equal (query, call.Query)
    Assert.Equal (0, recorder.IntrospectionCalls.Count)
    assertOkResponse outcome
}

// The last of duplicate members counts, as in JSON.parse
[<Theory>]
[<InlineData("""{"persistedQuery":true}""")>]
[<InlineData("""{"persistedQuery":1}""")>]
[<InlineData("""{"persistedQuery":-1}""")>]
[<InlineData("""{"persistedQuery":1e400}""")>]
[<InlineData("""{"persistedQuery":"x"}""")>]
[<InlineData("""{"persistedQuery":"\u0000"}""")>]
[<InlineData("""{"persistedQuery":[]}""")>]
[<InlineData("""{"tracing":{"nested":[1,{"persistedQuery":null}]},"persistedQuery":{}}""")>]
[<InlineData("""{"persistedQuery":null,"persistedQuery":{}}""")>]
let ``POST whose extensions ask for a persisted query in any JavaScript truthy way is answered with PersistedQueryNotSupported``
    (extensions : string)
    : Task =
    task {
        let body = $"""{{"query":%s{JsonSerializer.Serialize persistedQueryText},"extensions":%s{extensions}}}"""
        let struct (handler, recorder, ctx, scope) =
            createHandlerFor<RecordingHandler> (fun ctx ->
                ctx.Request.Method <- HttpMethods.Post
                setJsonBody body ctx.Request
            )
        use _ = scope

        let! outcome = handler.HandleAsync ()

        do! assertPersistedQueryNotSupported recorder ctx outcome
    }

// A value that is not JSON is ignored, as the GET request handling ignores every other parameter
[<Theory>]
[<InlineData("""{"tracing":true}""")>]
[<InlineData("""{"persistedQuery":false}""")>]
[<InlineData("""{"persistedQuery":0}""")>]
[<InlineData("""{"persistedQuery":""}""")>]
[<InlineData("null")>]
[<InlineData("not JSON")>]
let ``GET whose extensions do not ask for a persisted query is still answered with the introspection result`` (extensions : string) : Task = task {
    let struct (handler, recorder, _, scope) =
        createHandlerFor<RecordingHandler> (fun ctx ->
            ctx.Request.Method <- HttpMethods.Get
            ctx.Request
            |> setQueryString [| struct (PersistedQueries.ExtensionsParameterName, extensions) |]
        )
    use _ = scope

    let! outcome = handler.HandleAsync ()

    let call = Assert.Single recorder.IntrospectionCalls
    Assert.Equal (ValueNone, call)
    Assert.Equal (0, recorder.OperationCalls.Count)
    assertOkResponse outcome
}

/// A request body that counts the bytes read from it
type private CountingStream (content : byte array) =
    inherit MemoryStream (content)

    let mutable bytesRead = 0L

    member _.BytesRead = bytesRead

    // Every other way of reading a derived MemoryStream comes down to this one
    override _.Read (buffer : byte array, offset : int, count : int) : int =
        let read = base.Read (buffer, offset, count)
        bytesRead <- bytesRead + int64 read
        read

[<Fact>]
let ``POST operation is deserialized from a single read of its body`` () : Task = task {
    // A body larger than the buffer of the deserializer, with the extensions after the query
    let padding = String ('x', 100_000)
    let json =
        $"""{{"query":%s{JsonSerializer.Serialize persistedQueryText},"extensions":{{"tracing":"%s{padding}"}}}}"""
    use body = new CountingStream (Encoding.UTF8.GetBytes json)
    let struct (handler, recorder, _, scope) =
        createHandlerFor<RecordingHandler> (fun ctx ->
            ctx.Request.Method <- HttpMethods.Post
            ctx.Request.ContentType <- MediaTypeNames.Application.Json
            ctx.Request.Body <- body
            ctx.Request.ContentLength <- body.Length
        )
    use _ = scope

    let! outcome = handler.HandleAsync ()

    let call = Assert.Single recorder.OperationCalls
    Assert.Equal (persistedQueryText, call.Query)
    Assert.Equal (body.Length, body.BytesRead)
    assertOkResponse outcome
}

/// A request of exactly the given size that asks for a persisted query if the extension is not null
let private requestOfSize (size : int) (persistedQuery : string) =
    let request (padding : string) =
        $"""{{"query":%s{JsonSerializer.Serialize persistedQueryText},"extensions":{{"tracing":"%s{padding}","persistedQuery":%s{persistedQuery}}}}}"""
    request (String ('x', size - (request "").Length))

// The serializer reads a body into a buffer of 16 KiB, which it doubles until the request fits. A body that fills the buffer
// exactly hides from the serializer that the body ends there
[<Theory>]
[<InlineData(0x4000)>]
[<InlineData(0x8000)>]
[<InlineData(0x10000)>]
[<InlineData(0x20000)>]
let ``POST operation whose body fills the buffer of the deserializer is executed`` (size : int) : Task = task {
    let struct (handler, recorder, scope) =
        createHandler<RecordingHandler> HttpMethods.Post (ValueSome (requestOfSize size "null"))
    use _ = scope

    let! outcome = handler.HandleAsync ()

    assertOkResponse outcome
    let call = Assert.Single recorder.OperationCalls
    Assert.Equal (persistedQueryText, call.Query)
}

[<Theory>]
[<InlineData(0x4000)>]
[<InlineData(0x8000)>]
[<InlineData(0x10000)>]
[<InlineData(0x20000)>]
let ``POST with a persisted query hash whose body fills the buffer of the deserializer is answered with PersistedQueryNotSupported`` (size : int) : Task =
    task {
        let struct (handler, recorder, ctx, scope) =
            createHandlerFor<RecordingHandler> (fun ctx ->
                ctx.Request.Method <- HttpMethods.Post
                setJsonBody (requestOfSize size """{"version":1}""") ctx.Request
            )
        use _ = scope

        let! outcome = handler.HandleAsync ()

        do! assertPersistedQueryNotSupported recorder ctx outcome
    }
