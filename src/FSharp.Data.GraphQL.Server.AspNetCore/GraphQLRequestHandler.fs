namespace FSharp.Data.GraphQL.Server.AspNetCore

open System
open System.IO
open System.Text.Json
open System.Text.Json.Serialization
open System.Threading.Tasks
open Microsoft.AspNetCore.Http
open Microsoft.Extensions.DependencyInjection
open Microsoft.Extensions.Logging
open Microsoft.Extensions.Options

open FSharp.Data.GraphQL
open FsToolkit.ErrorHandling

open FSharp.Data.GraphQL.Server
open FSharp.Data.GraphQL.Shared

[<AutoOpen>]
module private DeferredEventLogging =

    /// The path of a deferred event as one string for the log, its segments joined as GraphQL error paths print them
    let formatPath (path : obj list) = String.Join<obj> ("/", path)

/// Handles GraphQL requests using a provided root schema.
type DefaultGraphQLRequestHandler<'Root>
    /// <summary>
    /// Initializes a new instance of the <see cref="DefaultGraphQLRequestHandler{T}"/> class.
    /// </summary>
    /// <param name="httpContextAccessor">The accessor to the current HTTP context.</param>
    /// <param name="options">The options monitor for GraphQL options.</param>
    /// <param name="logger">The logger to log messages.</param>
    (
        httpContextAccessor : IHttpContextAccessor,
        options : IOptionsMonitor<GraphQLOptions<'Root>>,
        logger : ILogger<DefaultGraphQLRequestHandler<'Root>>
    ) =
    inherit GraphQLRequestHandler<'Root> (httpContextAccessor, options, logger)

/// Provides logic to parse and execute GraphQL requests.
and [<AbstractClass>] GraphQLRequestHandler<'Root>
    /// <summary>
    /// Initializes a new instance of the <see cref="GraphQLRequestHandler{T}"/> class.
    /// </summary>
    /// <param name="httpContextAccessor">The accessor to the current HTTP context.</param>
    /// <param name="options">The options monitor for GraphQL options.</param>
    /// <param name="logger">The logger to log messages.</param>
    (httpContextAccessor : IHttpContextAccessor, options : IOptionsMonitor<GraphQLOptions<'Root>>, logger : ILogger) =

    let ctx = httpContextAccessor.HttpContext
    let getInputContext () = ctx.RequestServices.GetRequiredService<IInputExecutionContext>()

    let toResponse { DocumentId = documentId; Content = content; Metadata = metadata } =

        let serializeIndented value =
            let jsonSerializerOptions = options.Get(GraphQLOptions.IndentedOptionsName).SerializerOptions
            JsonSerializer.Serialize (value, jsonSerializerOptions)

        match content with
        | Direct (data, errs) ->
            logger.LogDebug ("Produced direct GraphQL response with documentId = '{documentId}' and metadata:\n{metadata}", documentId, metadata)

            if logger.IsEnabled LogLevel.Trace then
                logger.LogTrace ("GraphQL response data:\n{data}", serializeIndented (data |> ValueOption.toObj))

            GQLResponse.Direct (documentId, data |> ValueOption.toObj, errs)
        | Deferred (data, errs, deferred) ->
            logger.LogDebug ("Produced deferred GraphQL response with documentId = '{documentId}' and metadata:\n{metadata}", documentId, metadata)

            if logger.IsEnabled LogLevel.Debug then
                deferred
                |> Observable.add (function
                    | DeferredPending (path, label, isStream, _) ->
                        let fieldKind = if isStream then "streamed" else "deferred"
                        logger.LogDebug ("Announced GraphQL deferred field at path: {path}", formatPath path)
                        match label with
                        | ValueSome label -> logger.LogDebug ("Deferred field label: {label}; kind: {kind}", label, fieldKind)
                        | ValueNone -> logger.LogDebug ("Deferred field kind: {kind}", fieldKind)
                    | DeferredResult (data, path) ->
                        logger.LogDebug ("Produced GraphQL deferred result for path: {path}", formatPath path)

                        if logger.IsEnabled LogLevel.Trace then
                            logger.LogTrace ("GraphQL deferred data:\n{data}", serializeIndented data)
                    | DeferredErrors (data, errors, path) ->
                        logger.LogDebug ("Produced GraphQL deferred errors for path: {path}", formatPath path)

                        if logger.IsEnabled LogLevel.Trace then
                            logger.LogTrace ("GraphQL deferred errors:\n{errors}\nGraphQL deferred data:\n{data}", errors, serializeIndented data)
                    | DeferredCompleted path ->
                        logger.LogDebug ("Completed GraphQL deferred field at path: {path}", formatPath path)
                    | DeferredFragmentPending (path, label, fragmentId) ->
                        logger.LogDebug (
                            "Announced GraphQL deferred fragment #{fragmentId} (label: {label}) at path: {path}",
                            fragmentId,
                            label |> ValueOption.toObj,
                            formatPath path
                        )
                    | DeferredFragmentResult (data, errors, path, fragmentId) ->
                        logger.LogDebug ("Produced GraphQL deferred fragment #{fragmentId} result for path: {path}", fragmentId, formatPath path)

                        if logger.IsEnabled LogLevel.Trace then
                            logger.LogTrace ("GraphQL deferred fragment errors:\n{errors}\nGraphQL deferred fragment data:\n{data}", errors, serializeIndented (data |> ValueOption.toObj))
                    | DeferredFragmentCompleted (path, fragmentId) ->
                        logger.LogDebug ("Completed GraphQL deferred fragment #{fragmentId} at path: {path}", fragmentId, formatPath path))

            GQLResponse.Direct (documentId, data, errs)

        | Stream stream ->
            logger.LogDebug ("Produced stream GraphQL response with documentId = '{documentId}' and metadata:\n{metadata}", documentId, metadata)

            if logger.IsEnabled LogLevel.Debug then
                stream
                |> Observable.add (function
                    | SubscriptionResult data ->
                        logger.LogDebug ("Produced GraphQL subscription result")

                        if logger.IsEnabled LogLevel.Trace then
                            logger.LogTrace ("GraphQL subscription data:\n{data}", serializeIndented data)
                    | SubscriptionErrors (ValueNone, errors) ->
                        logger.LogDebug ("Produced GraphQL subscription errors")

                        if logger.IsEnabled LogLevel.Trace then
                            logger.LogTrace ("GraphQL subscription errors:\n{errors}", errors)
                    | SubscriptionErrors (ValueSome data, errors) ->
                        logger.LogDebug ("Produced GraphQL subscription result with errors")

                        if logger.IsEnabled LogLevel.Trace then
                            logger.LogTrace (
                                "GraphQL subscription errors:\n{errors}\nGraphQL subscription data:\n{data}",
                                errors,
                                serializeIndented data
                            ))

            GQLResponse.Stream documentId

        | RequestError errs ->
            logger.LogWarning (
                "Produced request error GraphQL response with documentId = '{documentId}' and metadata:\n{metadata}",
                documentId,
                metadata
            )

            GQLResponse.RequestError (documentId, errs)

    /// Checks if the request contains a body. Reading the first byte is where the server first rejects a body
    /// over its size limit, so that rejection is answered here with the status code the server gives.
    let checkIfHasBody (request : HttpRequest) : Task<Result<bool, IResult>> = task {
        if RequestBody.hasReadForm request then
            return Ok true
        else
            try
                // Other middleware may have enabled buffering already, which leaves nothing to do here. It may have read the body
                // as well and left it at its end, so the body is read from its start. The length of a buffered body does not tell
                // whether it is empty, as it is what was read of the body so far
                request.EnableBuffering ()
                let body = request.Body
                body.Seek (0, SeekOrigin.Begin) |> ignore
                let buffer = Array.zeroCreate 1
                let! bytesRead = body.ReadAsync (buffer, 0, 1, ctx.RequestAborted)
                body.Seek (0, SeekOrigin.Begin) |> ignore
                return Ok (bytesRead > 0)
            with RequestBody.UnreadableBody request problem ->
                return Error problem
    }

    /// Execute default or custom introspection query
    abstract ExecuteIntrospectionQuery : ast : Ast.Document voption -> Task<IResult>

    default _.ExecuteIntrospectionQuery (ast : Ast.Document voption) : Task<IResult> = task {
        let executor = options.CurrentValue.SchemaExecutor
        let! result =
            match ast with
            | ValueNone -> executor.AsyncExecute (IntrospectionQuery.Definition, getInputContext)
            | ValueSome ast -> executor.AsyncExecute (ast, getInputContext)

        let response = result |> toResponse
        return (TypedResults.Ok response) :> IResult
    }

    /// <summary>
    /// Check if the request is an introspection query
    /// by first checking on such properties as <c>GET</c> method or <c>empty request body</c>
    /// and lastly by parsing document AST for introspection operation definition.
    /// </summary>
    /// <remarks>
    /// The body is buffered and read from its start every time, so this may be called more than once, such as by a derived
    /// handler before <see cref="HandleAsync"/> calls it again. The position of the body is at its end afterwards.
    /// </remarks>
    /// <returns>
    /// Result of check of <see cref="OperationType"/>, or a problem details result when the request body cannot be
    /// read as a GraphQL request: usually 400 for a malformed body or 413 for a body over a server or form limit.
    /// Other status codes supplied by the host are preserved (see <see cref="HttpContextExtensions.TryBindJsonAsync"/>).
    /// </returns>
    member _.CheckOperationType () = taskResult {

        let checkAnonymousFieldsOnly (ctx : HttpContext) = taskResult {
            let! gqlRequest = ctx.TryBindJsonAsync<GQLRequestContent>(GQLRequestContent.expectedJSON)
            let! ast = Parser.parseOrIResult ctx.Request.Path.Value gqlRequest.Query
            let operationName = gqlRequest.OperationName |> Skippable.toValueOption

            let createParsedContent () = {
                Query = gqlRequest.Query
                Ast = ast
                OperationName = gqlRequest.OperationName
                Variables = gqlRequest.Variables
            }
            if ast.IsEmpty then
                logger.LogTrace ("Request is not GET, but 'query' field is an empty string. Must be an introspection query")
                return IntrospectionQuery <| ValueNone
            else
                match Ast.tryFindOperationByName operationName ast with
                | None ->
                    logger.LogTrace "Document has no operation"
                    return IntrospectionQuery <| ValueNone
                | Some op ->
                    if not (op.OperationType = Ast.Query) then
                        logger.LogTrace "Document operation is not of type Query"
                        return createParsedContent () |> OperationQuery
                    else
                        let hasNonMetaFields =
                            Ast.containsFieldsBeyond
                                Ast.metaTypeFields
                                (fun field -> logger.LogTrace ("Operation Selection in Field with name: {fieldName}", field.Name))
                                (fun _ -> logger.LogTrace "Operation Selection is non-Field type")
                                op

                        if hasNonMetaFields then
                            return createParsedContent () |> OperationQuery
                        else
                            return IntrospectionQuery <| ValueSome ast
        }

        let request = ctx.Request

        if HttpMethods.Get = request.Method then
            logger.LogTrace ("Request is GET. Must be an introspection query")
            return IntrospectionQuery <| ValueNone
        else
            let! hasBody = checkIfHasBody request

            if not hasBody then
                logger.LogTrace ("Request is not GET, but has no body. Must be an introspection query")
                return IntrospectionQuery <| ValueNone
            else
                return! checkAnonymousFieldsOnly ctx
    }

    /// Execute the operation for given request
    abstract ExecuteOperation : content : ParsedGQLQueryRequestContent -> Task<IResult>

    default _.ExecuteOperation (content) = task {

        let operationName =
            content.OperationName
            |> Skippable.filter (not << isNull)
            |> Skippable.toValueOption
        let variables =
            content.Variables
            |> Skippable.filter (not << isNull)
            |> Skippable.toValueOption

        operationName
        |> ValueOption.iter (fun on -> logger.LogTrace ("GraphQL operation name: '{operationName}'", on))

        logger.LogTrace ("Executing GraphQL query:\n{query}", content.Query)

        variables
        |> ValueOption.iter (fun v -> logger.LogTrace ("GraphQL variables:\n{variables}", v))

        let root = options.CurrentValue.RootFactory ctx

        let! result =
            let executor = options.CurrentValue.SchemaExecutor
            Async.StartImmediateAsTask (
                executor.AsyncExecute (content.Ast, getInputContext, root, ?variables = variables, ?operationName = operationName),
                cancellationToken = ctx.RequestAborted
            )

        let response = result |> toResponse
        return (TypedResults.Ok response) :> IResult
    }

    /// Handle the request and return the result: the GraphQL response, or a problem details result
    /// (usually 400 or 413) when the request body cannot be read as a GraphQL request. Other status codes supplied
    /// by the host or an overridden handler are preserved.
    abstract HandleAsync : unit -> Task<Result<IResult, IResult>>

    default handler.HandleAsync () : Task<Result<IResult, IResult>> = taskResult {
        if ctx.RequestAborted.IsCancellationRequested then
            return TypedResults.Empty
        else
            match! handler.CheckOperationType () with
            | IntrospectionQuery optionalAstDocument -> return! handler.ExecuteIntrospectionQuery optionalAstDocument
            | OperationQuery content -> return! handler.ExecuteOperation (content)
    }
