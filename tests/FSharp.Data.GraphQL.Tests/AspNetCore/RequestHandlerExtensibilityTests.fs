module FSharp.Data.GraphQL.Tests.AspNetCore.RequestHandlerExtensibilityTests

open System
open System.Text.Json
open System.Threading.Tasks
open Microsoft.AspNetCore.Http
open Microsoft.Extensions.Logging
open Microsoft.Extensions.Options
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Server.AspNetCore
open FSharp.Data.GraphQL.Shared
open FSharp.Data.GraphQL.Tests.AspNetCore.RequestHandlerHelpers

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

/// Executes the request body through the default handler with the options adjusted by configure, and returns the JSON that
/// an HTTP client receives
let private executeBodyOverHttp (configure : GraphQLOptions<Root> -> GraphQLOptions<Root>) (body : string) : Task<string> = task {
    let struct (handler, _, ctx, scope) =
        createConfiguredHandlerFor<DefaultGraphQLRequestHandler<Root>> configure (fun ctx ->
            ctx.Request.Method <- HttpMethods.Post
            setJsonBody body ctx.Request
        )
    use _ = scope

    let! outcome = handler.HandleAsync ()
    assertOkResponse outcome
    let! response = executeOutcome ctx outcome
    return response.Body
}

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
