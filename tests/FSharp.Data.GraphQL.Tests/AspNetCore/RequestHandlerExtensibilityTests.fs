module FSharp.Data.GraphQL.Tests.AspNetCore.RequestHandlerExtensibilityTests

open System
open System.Collections.Generic
open System.Net.Mime
open System.Text
open System.Text.Json
open System.Text.Json.Serialization
open System.Threading.Tasks
open Microsoft.AspNetCore.Http
open Microsoft.Extensions.DependencyInjection
open Microsoft.Extensions.Logging
open Microsoft.Extensions.Logging.Abstractions
open Microsoft.Extensions.Options
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Server.AspNetCore
open FSharp.Data.GraphQL.Shared
open FSharp.Data.GraphQL.Tests.AspNetCore.RequestHandlerHelpers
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
        let struct (handler, recorder, scope) = createHandler<RecordingHandler> HttpMethods.Post (ValueSome body)
        use _ = scope

        let! outcome = handler.HandleAsync ()

        assertRequestError expectedMessage outcome
        Assert.Empty recorder.IntrospectionCalls
    }

[<Fact>]
let ``POST request without the name of one of several operations is rejected`` () : Task = task {
    let body = requestBody "query A { __typename } query B { __typename }"
    let struct (handler, recorder, scope) = createHandler<RecordingHandler> HttpMethods.Post (ValueSome body)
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
    let struct (handler, _, scope) = createHandler<RecordingHandler> HttpMethods.Post (ValueSome body)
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
    let struct (handler, recorder, scope) = createHandler<RecordingHandler> HttpMethods.Post (ValueSome body)
    use _ = scope

    let! outcome = handler.HandleAsync ()

    Assert.Single recorder.IntrospectionCalls |> ignore
    Assert.Empty recorder.OperationCalls
    Assert.Equal (Skip, (wantResponse outcome).Errors)
}

[<Fact>]
let ``POST request with an empty document and no operation name gets the schema`` () : Task = task {
    let struct (handler, recorder, scope) = createHandler<RecordingHandler> HttpMethods.Post (ValueSome (requestBody ""))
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
    let struct (handler, _, scope) = createHandler<RecordingHandler> HttpMethods.Post (ValueSome body)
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
    let struct (handler, recorder, ctx, scope) =
        createHandlerFor<RecordingHandler> (fun ctx ->
            ctx.Request.Method <- HttpMethods.Post
            setJsonBody (requestBody query) ctx.Request
        )
    use _ = scope

    let! outcome = handler.HandleAsync ()

    Assert.Empty recorder.IntrospectionCalls
    Assert.Empty recorder.OperationCalls

    let! response = executeOutcome ctx outcome
    Assert.Equal (StatusCodes.Status400BadRequest, response.StatusCode)
    Assert.StartsWith (MediaTypeNames.Application.Json, ctx.Response.ContentType, StringComparison.Ordinal)
    use document = JsonDocument.Parse response.Body
    // A request error has no data, and the specification allows no members of our own
    Assert.Equal ([| "errors" |], document.RootElement.EnumerateObject () |> Seq.map _.Name)
    Assert.Single (document.RootElement.GetProperty("errors").EnumerateArray ())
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

[<Fact>]
let ``POST operation is deserialized from a single read of its body`` () : Task = task {
    // A body larger than the buffer of the deserializer, with the extensions at its end
    let padding = String ('x', 100_000)
    let json =
        $"""{{"query":%s{JsonSerializer.Serialize persistedQueryText},"variables":{{"padding":"%s{padding}"}},"extensions":{{"tracing":true}}}}"""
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
    // Whether there is a body at all is told by its first byte, which is read before
    Assert.Equal (body.Length + 1L, body.BytesRead)
    assertOkResponse outcome
}

/// A request of exactly the given size that asks for a persisted query if the extension is not null
let private requestOfSize (size : int) (persistedQuery : string) =
    let request (padding : string) =
        let query = JsonSerializer.Serialize persistedQueryText
        $"""{{"query":%s{query},"variables":{{"padding":"%s{padding}"}},"extensions":{{"persistedQuery":%s{persistedQuery}}}}}"""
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

/// Executes the request body through the default handler with the options adjusted by configure, writes what the server logs to
/// the logger, and returns the JSON that an HTTP client receives
let private executeBodyLogging
    (logger : ILogger)
    (configure : GraphQLOptions<Root> -> GraphQLOptions<Root>)
    (body : string)
    : Task<string> = task {
    let struct (handler, _, ctx, scope) =
        createConfiguredHandlerFor<DefaultGraphQLRequestHandler<Root>> configure (fun ctx ->
            ctx.RequestServices.GetRequiredService<ILoggerFactory>().AddProvider
                { new ILoggerProvider with
                    member _.CreateLogger _ = logger
                    member _.Dispose () = ()
                }
            ctx.Request.Method <- HttpMethods.Post
            setJsonBody body ctx.Request
        )
    use _ = scope

    let! outcome = handler.HandleAsync ()
    assertOkResponse outcome
    let! response = executeOutcome ctx outcome
    return response.Body
}

/// As executeBodyLogging, for a test that does not look at the log
let private executeBodyOverHttp configure (body : string) = executeBodyLogging NullLogger.Instance configure body

/// As executeBodyOverHttp, with the body of an operation without variables
let private executeOverHttp configure (query : string) = executeBodyOverHttp configure (requestBody query)

/// The only error of the GraphQL response
let private wantSingleError (json : string) : JsonElement =
    use response = JsonDocument.Parse json
    (errorsOf response.RootElement |> single).Clone ()

[<Fact>]
let ``An unexpected exception of a resolver reaches an HTTP client as a generic error at its path`` () : Task = task {
    let! json = executeOverHttp id """{ hero(id: "1000") { name unexpectedFailure } }"""

    Assert.DoesNotContain (TestSchema.SecretDetail, json)
    let error = wantSingleError json
    Assert.Equal (ErrorMasking.UnexpectedErrorMessage, messageOf error)
    pathOf error |> equals [ "hero"; "unexpectedFailure" ]
}

[<Fact>]
let ``An unexpected exception of a resolver keeps its message over HTTP when masking is disabled`` () : Task = task {
    let! json =
        executeOverHttp (fun options -> { options with MaskUnexpectedErrors = false }) """{ hero(id: "1000") { name unexpectedFailure } }"""

    let error = wantSingleError json
    Assert.Equal (TestSchema.SecretDetail, messageOf error)
    pathOf error |> equals [ "hero"; "unexpectedFailure" ]
}

[<Fact>]
let ``A GraphQL error of an exception declaring another message for clients reaches an HTTP client with that message when masking is disabled`` () : Task = task {
    let! json =
        executeOverHttp (fun options -> { options with MaskUnexpectedErrors = false }) """{ hero(id: "1000") { name divergentFailure } }"""

    Assert.DoesNotContain (TestSchema.SecretDetail, json)
    Assert.Equal (TestSchema.DivergentClientMessage, messageOf (wantSingleError json))
}

[<Fact>]
let ``A GraphQL error a resolver raises on purpose keeps its message over HTTP`` () : Task = task {
    let! json = executeOverHttp id """{ hero(id: "1000") { name deliberateFailure } }"""

    let error = wantSingleError json
    Assert.Equal (TestSchema.DeliberateFailureMessage, messageOf error)
    pathOf error |> equals [ "hero"; "deliberateFailure" ]
}

[<Fact>]
let ``A request error caused by an unexpected exception reaches an HTTP client as a generic error, as over WebSocket`` () : Task = task {
    let! json =
        executeOverHttp (fun options -> { options with SchemaExecutor = TestSchema.requestFailureExecutor }) """{ hero(id: "1000") { name } }"""

    Assert.DoesNotContain (TestSchema.SecretDetail, json)
    // A response to a request error carries no data
    Assert.DoesNotContain ("\"data\"", json, StringComparison.Ordinal)
    Assert.Equal (ErrorMasking.UnexpectedErrorMessage, messageOf (wantSingleError json))
}

[<Fact>]
let ``An unexpected exception of a scalar that reads a variable reaches an HTTP client as a generic error`` () : Task = task {
    let body = """{ "query": "query q($value: Failing!) { echo(value: $value) }", "variables": { "value": "x" } }"""
    let! json = executeBodyOverHttp (fun options -> { options with SchemaExecutor = TestSchema.scalarFailureExecutor }) body

    Assert.DoesNotContain (TestSchema.SecretDetail, json)
    Assert.Equal (ErrorMasking.UnexpectedErrorMessage, messageOf (wantSingleError json))
}

[<Theory>]
[<InlineData("""{ "query": "{ count(values: [\"x\"]) }" }""")>]
[<InlineData("""{ "query": "query q($values: [String!]!) { count(values: $values) }", "variables": { "values": ["x"] } }""")>]
let ``An unexpected exception of a collection that takes the items of a list reaches an HTTP client as a generic error and is logged``
    (body : string)
    : Task =
    task {
        // Send a list whose collection fails
        let logger = RecordingLogger ()
        let! json = executeBodyLogging logger (fun options -> { options with SchemaExecutor = TestSchema.collectionFailureExecutor }) body

        // The client does not learn why
        Assert.DoesNotContain (TestSchema.SecretDetail, json)
        Assert.Equal (ErrorMasking.UnexpectedErrorMessage, messageOf (wantSingleError json))

        // The server does
        let struct (_, errorEntry) =
            logger.Entries
            |> Seq.filter (fun struct (level, _) -> level = LogLevel.Error)
            |> Assert.Single
        Assert.Contains ("Masked 1 unexpected error(s)", errorEntry, StringComparison.Ordinal)
        let struct (_, loggedException) =
            logger.Exceptions
            |> Seq.filter (fun struct (level, _) -> level = LogLevel.Error)
            |> Assert.Single
        let collectionFailure = Assert.IsType<InvalidOperationException> loggedException
        Assert.Equal (TestSchema.SecretDetail, collectionFailure.Message)
    }

[<Theory>]
[<InlineData("""{ "query": "{ count(values: [\"refused\"]) }" }""")>]
[<InlineData("""{ "query": "query q($values: [String!]!) { count(values: $values) }", "variables": { "values": ["refused"] } }""")>]
let ``An aggregate of GraphQL errors of a collection reaches an HTTP client with their messages and without its own`` (body : string) : Task = task {
    // Send a list that its collection refuses
    let logger = RecordingLogger ()
    let! json = executeBodyLogging logger (fun options -> { options with SchemaExecutor = TestSchema.collectionFailureExecutor }) body

    // The client learns why, but does not get the text that the aggregate has for the server
    Assert.DoesNotContain (TestSchema.SecretDetail, json)
    Assert.EndsWith (
        $"The items of the list cannot be collected: %s{TestSchema.DeliberateFailureMessage}",
        messageOf (wantSingleError json),
        StringComparison.Ordinal
    )

    // Nothing has failed on the server
    Assert.Empty logger.Exceptions
}

[<Fact>]
let ``A variable with text that is not valid Unicode is reported to an HTTP client as its error, not as an unexpected one`` () : Task = task {
    let body = """{ "query": "query q($id: String!) { hero(id: $id) { name } }", "variables": { "id": "\uD800" } }"""
    let! json = executeBodyOverHttp id body

    Assert.Equal ("A variable '$id' contains text that is not valid Unicode.", messageOf (wantSingleError json))
}

[<Fact>]
let ``A GraphQL error of an exception declaring another message for clients reaches an HTTP client with that message`` () : Task = task {
    // The default ParseError of a schema reports an exception by its own message, which an IGQLError keeps for the server
    let! json = executeOverHttp id """{ hero(id: "1000") { name divergentFailure } }"""

    Assert.DoesNotContain (TestSchema.SecretDetail, json)
    let error = wantSingleError json
    Assert.Equal (TestSchema.DivergentClientMessage, messageOf error)
    pathOf error |> equals [ "hero"; "divergentFailure" ]
}
