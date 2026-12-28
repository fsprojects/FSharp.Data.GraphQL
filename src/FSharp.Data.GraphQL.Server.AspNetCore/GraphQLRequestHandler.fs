namespace FSharp.Data.GraphQL.Server.AspNetCore

open System
open System.Collections.Generic
open System.Collections.Immutable
open System.IO
open System.Text.Json
open System.Text.Json.Serialization
open System.Threading.Tasks
open Microsoft.AspNetCore.Http
open Microsoft.Extensions.DependencyInjection
open Microsoft.Extensions.Logging
open Microsoft.Extensions.Options
open Microsoft.Extensions.Primitives

open FSharp.Data.GraphQL
open FsToolkit.ErrorHandling

open FSharp.Data.GraphQL.Server
open FSharp.Data.GraphQL.Shared

[<AutoOpen>]
module private DeferredEventLogging =

    /// The path of a deferred event as one string for the log, its segments joined as GraphQL error paths print them
    let formatPath (path : obj list) = String.Join<obj> ("/", path)

/// <summary>
/// Recognizes requests for Apollo automatic persisted queries, which this server does not support.
/// </summary>
/// <remarks>
/// <para>
/// Apollo Client's persisted query link first sends only a hash of the query in <c>extensions.persistedQuery</c>, and sends
/// the full query instead once the server answers with the <c>PersistedQueryNotSupported</c> error.
/// </para>
/// <para>
/// The answer follows Apollo Server 5.5.1 with persisted queries disabled: <c>processGraphQLRequest</c> in
/// <c>packages/server/src/requestPipeline.ts</c> rejects every request whose <c>extensions.persistedQuery</c> is truthy,
/// whether it carries the query too or not, before looking at anything else, with the <c>PersistedQueryNotSupportedError</c>
/// of <c>packages/server/src/internalErrorClasses.ts</c>: HTTP 200 and <c>cache-control: private, no-cache, must-revalidate</c>.
/// </para>
/// <para>
/// The <c>subscribe</c> message of <c>graphql-transport-ws</c> is deliberately not checked: the protocol requires its payload
/// to carry the query, a payload without one is already rejected, and its query is always executed, never answered with the
/// introspection result. Apollo Client's <c>GraphQLWsLink</c> sends the full query together with the operation's extensions,
/// a persisted query hash included, and the <c>graphql-ws</c> reference server Apollo Server's subscription setup relies on
/// does not process persisted queries either, so rejecting such a payload would only break subscriptions that work.
/// </para>
/// </remarks>
module internal PersistedQueries =

    [<Literal>]
    let NotSupportedMessage = "PersistedQueryNotSupported"

    [<Literal>]
    let NotSupportedCode = "PERSISTED_QUERY_NOT_SUPPORTED"

    /// The member of the request extensions carrying the persisted query hash
    [<Literal>]
    let ExtensionName = "persistedQuery"

    /// The query string parameter of a GET request carrying the request extensions as JSON
    [<Literal>]
    let ExtensionsParameterName = "extensions"

    /// Forbids caching the answer, so that the full query the client sends next is not answered from a cache
    let notSupportedCacheControl = StringValues "private, no-cache, must-revalidate"

    /// The error Apollo Server answers with. Shared by every request, which is safe because both the record and its
    /// immutable extensions dictionary cannot be changed.
    let notSupportedError =
        let extensions = ImmutableDictionary.CreateRange (StringComparer.Ordinal, [ kvpObj "code" NotSupportedCode ])
        GQLProblemDetails.Create (NotSupportedMessage, extensions = extensions)

/// <summary>
/// Whether the <c>extensions</c> of a request ask for an Apollo automatic persisted query: whether their
/// <c>persistedQuery</c> member is truthy in JavaScript, which is how Apollo Server tests it.
/// </summary>
/// <remarks>
/// <para>
/// <see cref="PersistedQueryRequestConverter"/> reads it straight from the JSON of the request and skips every other value,
/// so that a persisted query is answered without copying the extensions, whatever their size is.
/// </para>
/// <para>
/// It is a struct rather than a record: the converters of the serializer options take precedence over the converter of a
/// type, and the F# converter among them would read a record as one.
/// </para>
/// </remarks>
[<Struct; JsonConverter(typeof<PersistedQueryRequestConverter>)>]
type internal PersistedQueryRequest
    /// <param name="isRequested">Whether the extensions ask for a persisted query.</param>
    (isRequested : bool) =

    /// Whether the extensions ask for a persisted query
    member _.IsRequested = isRequested

    /// <summary>
    /// Whether the <c>extensions</c> query string parameter of a GET request asks for a persisted query. A value that is not
    /// valid JSON is ignored, as the GET request handling ignores every other parameter.
    /// </summary>
    static member IsRequestedByQueryString (extensions : StringValues) =
        // Few requests have the parameter, and Seq.exists boxes both the values and their enumerator
        extensions.Count > 0
        && extensions
           |> Seq.exists (fun value ->
               match value with
               | null -> false
               | value ->
                   try
                       (JsonSerializer.Deserialize<PersistedQueryRequest> value).IsRequested
                   with :? JsonException ->
                       false
           )

/// <summary>Reads a <see cref="PersistedQueryRequest"/> from the <c>extensions</c> of a request.</summary>
and [<Sealed>] internal PersistedQueryRequestConverter () =
    inherit JsonConverter<PersistedQueryRequest> ()

    let persistedQueryHashPath = [ PersistedQueries.ExtensionName ]

    /// <summary>
    /// Whether the JSON value the reader is at is truthy in JavaScript, leaving the reader at the end of the value
    /// </summary>
    static member private IsTruthy (reader : byref<Utf8JsonReader>) =
        match reader.TokenType with
        | JsonTokenType.StartObject
        | JsonTokenType.StartArray ->
            JsonReader.skipValue &reader
            true
        | JsonTokenType.True -> true
        // The empty string is the only one that is not truthy
        | JsonTokenType.String -> not (reader.ValueTextEquals "")
        | JsonTokenType.Number ->
            match reader.TryGetDouble () with
            | true, number -> number <> 0.0
            // Out of the range of a double, so not zero
            | false, _ -> true
        | _ -> false

    /// <summary>
    /// Whether the member <paramref name="path"/> leads to from the JSON value the reader is at is truthy in JavaScript,
    /// leaving the reader at the end of that value. With duplicate members the last one counts, as in JSON.parse.
    /// </summary>
    static member IsTruthyAt (reader : byref<Utf8JsonReader>, path : string list) : bool =
        match path with
        | [] -> PersistedQueryRequestConverter.IsTruthy (&reader)
        | name :: rest ->
            let mutable isTruthy = false
            if reader.TokenType = JsonTokenType.StartObject then
                // Each property name is followed by its value
                while reader.Read () && reader.TokenType <> JsonTokenType.EndObject do
                    let isNext = reader.ValueTextEquals name
                    reader.Read () |> ignore
                    if isNext then
                        isTruthy <- PersistedQueryRequestConverter.IsTruthyAt (&reader, rest)
                    else
                        JsonReader.skipValue &reader
            else
                // A value that is not an object holds no member
                JsonReader.skipValue &reader
            isTruthy

    override _.Read (reader, _, _) =
        PersistedQueryRequest (PersistedQueryRequestConverter.IsTruthyAt (&reader, persistedQueryHashPath))

    override _.Write (_, _, _) = raise (NotSupportedException "Persisted query requests are only read.")

/// <summary>A GraphQL over HTTP request body as the request handler reads it. It lets the handler deserialize a request once.</summary>
[<Struct>]
type internal GQLRequestEnvelope =
    /// A request to execute
    | Request of request : GQLRequestContent
    /// <summary>
    /// A request whose <c>extensions</c> ask for a persisted query, which leaves out the query that
    /// <see cref="GQLRequestContent"/> requires
    /// </summary>
    | PersistedQuery
    /// A request that is over a limit, which is not deserialized
    | Oversized of oversized : OversizedMember

/// <summary>Reads a <see cref="GQLRequestEnvelope"/> from the body of a request.</summary>
[<Sealed>]
type internal GQLRequestEnvelopeConverter
    /// <param name="limits">The largest sizes of the members of a request.</param>
    (limits : RequestLimits) =
    inherit JsonConverter<GQLRequestEnvelope> ()

    let persistedQueryHashPath = [ RequestMembers.Extensions; PersistedQueries.ExtensionName ]

    // A null body goes to the deserializer of GQLRequestContent too, which reports it as any other value but an object
    override _.HandleNull = true

    override _.Read (reader, _, options) =
        // A copy of the reader looks ahead for the persisted query hash, so that the request is deserialized only once
        let mutable lookahead = reader
        if PersistedQueryRequestConverter.IsTruthyAt (&lookahead, persistedQueryHashPath) then
            reader <- lookahead
            PersistedQuery
        else
            match limits.TryFindOversized (reader, lookahead.BytesConsumed - reader.TokenStartIndex, options) with
            | ValueSome oversized ->
                reader <- lookahead
                Oversized oversized
            | ValueNone -> Request (JsonSerializer.Deserialize<GQLRequestContent> (&reader, options))

    override _.Write (_, _, _) = raise (NotSupportedException "GraphQL request envelopes are only read.")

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

        // The logs get the number itself, or null when there is no document, and not the text of the union case
        let loggedId = documentId |> Skippable.toValueOption |> ValueOption.toNullable
        // Every response with a result of the executor is built here, so no error caused by an unexpected exception, whether it is a field
        // error or a request error, can reach the client unmasked, or its exception go unlogged
        let toClientErrors (errors : GQLProblemDetails list) =
            ErrorMasking.maskErrors options.CurrentValue.MaskUnexpectedErrors logger errors

        match content with
        | Direct (data, errs) ->
            logger.LogDebug ("Produced direct GraphQL response with documentId = '{documentId}' and metadata:\n{metadata}", loggedId, metadata)

            if logger.IsEnabled LogLevel.Trace then
                logger.LogTrace ("GraphQL response data:\n{data}", serializeIndented (data |> ValueOption.toObj))

            GQLResponse.Direct (data |> ValueOption.toObj, toClientErrors errs)
        | Deferred (data, errs, deferred) ->
            logger.LogDebug ("Produced deferred GraphQL response with documentId = '{documentId}' and metadata:\n{metadata}", loggedId, metadata)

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

            GQLResponse.Direct (data, toClientErrors errs)

        | Stream stream ->
            logger.LogDebug ("Produced stream GraphQL response with documentId = '{documentId}' and metadata:\n{metadata}", loggedId, metadata)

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

            GQLResponse.Stream

        | RequestError errs ->
            logger.LogWarning (
                "Produced request error GraphQL response with documentId = '{documentId}' and metadata:\n{metadata}",
                loggedId,
                metadata
            )

            GQLResponse.RequestError (toClientErrors errs)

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

    /// Rejects a request for an Apollo automatic persisted query with the answer Apollo Server gives when they are disabled,
    /// so that Apollo Client's persisted query link sends the full query instead (see the PersistedQueries module)
    let rejectPersistedQuery () : Result<'Accepted, IResult> =
        logger.LogDebug "Request asks for an automatic persisted query, which is not supported"
        ctx.Response.Headers.CacheControl <- PersistedQueries.notSupportedCacheControl
        // Only the errors, as Apollo Server answers: Apollo Client 4 takes a result with any other top-level member than
        // data, errors and extensions for no GraphQL result at all, and then never falls back to the full query
        let response = struct {| errors = [ PersistedQueries.notSupportedError ] |}
        // HTTP 200 as Apollo Server answers, so that the client's handling of other statuses cannot mask the error;
        // the error result stops the request from going any further
        Error (TypedResults.Ok response :> IResult)

    /// Rejects a request with a member that is larger than the server accepts
    let rejectOversized (oversized : OversizedMember) : Result<'Accepted, IResult> =
        logger.LogWarning ("The request is rejected: {reason}", oversized.Message)
        Error (RequestBody.problem ctx.Request StatusCodes.Status413PayloadTooLarge RequestBody.BodyTooLargeTitle oversized.Message)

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
    /// <para>
    /// The body is buffered and read from its start every time, so this may be called more than once, such as by a derived
    /// handler before <see cref="HandleAsync"/> calls it again. The position of the body is at its end afterwards.
    /// </para>
    /// <para>
    /// Apollo automatic persisted queries are not supported. A request whose <c>extensions.persistedQuery</c> is set to anything
    /// but <c>null</c>, <c>false</c>, <c>0</c> or <c>""</c> (the values JavaScript treats as false, as Apollo Server tests it),
    /// in the JSON body or in the <c>extensions</c> query string parameter of a <c>GET</c> request, whether it carries the query
    /// too or not, is answered as Apollo Server answers it with persisted queries disabled: the error result is an HTTP 200
    /// response with a single <c>PersistedQueryNotSupported</c> error whose <c>extensions.code</c> is
    /// <c>PERSISTED_QUERY_NOT_SUPPORTED</c>, and the <c>Cache-Control</c> header of the response is set to
    /// <c>private, no-cache, must-revalidate</c>.
    /// </para>
    /// </remarks>
    /// <returns>
    /// Result of check of <see cref="OperationType"/>, or a problem details result when the request body cannot be
    /// read as a GraphQL request: usually 400 for a malformed body or 413 for a body over a size limit, or with
    /// <c>variables</c> or <c>extensions</c> over <see cref="GraphQLOptions{Root}.MaxVariablesSize"/> or
    /// <see cref="GraphQLOptions{Root}.MaxExtensionsSize"/>.
    /// Other status codes supplied by the host are preserved (see <see cref="HttpContextExtensions.TryBindJsonAsync"/>).
    /// </returns>
    member _.CheckOperationType () = taskResult {

        let checkAnonymousFieldsOnly (ctx : HttpContext) = taskResult {
            // The options cannot have this converter, as they are made before the limits are set
            let converter = GQLRequestEnvelopeConverter options.CurrentValue.RequestLimits
            let! envelope = ctx.TryBindJsonAsync (GQLRequestContent.expectedJSON, JsonTypeInfo.ofConverter converter)
            // One binding for all outcomes, since each binding of a Result allocates a task
            let! struct (gqlRequest, ast) =
                match envelope with
                | Request gqlRequest ->
                    Parser.parseOrIResult gqlRequest.Query
                    |> Result.map (fun ast -> struct (gqlRequest, ast))
                | PersistedQuery -> rejectPersistedQuery ()
                | Oversized oversized -> rejectOversized oversized
            // No operation can have an empty name, and clients send one for no name
            let operationName =
                gqlRequest.OperationName
                |> Skippable.toValueOption
                |> ValueOption.filter (not << String.IsNullOrEmpty)

            let createParsedContent () = {
                Query = gqlRequest.Query
                Ast = ast
                OperationName = gqlRequest.OperationName
                Variables = gqlRequest.Variables
                // The specification makes null the same as no extensions at all
                Extensions = gqlRequest.Extensions |> Skippable.filter (not << isNull)
            }
            if ast.IsEmpty && operationName.IsNone then
                logger.LogTrace ("Request is not GET, but 'query' field is an empty string. Must be an introspection query")
                return IntrospectionQuery <| ValueNone
            else
                match Ast.tryFindOperationByName operationName ast with
                | ValueNone when operationName.IsSome || ast.Definitions |> List.exists _.IsOperationDefinition ->
                    logger.LogTrace "Document does not have the operation that the request asks for"
                    // The executor finds none either and answers with the error
                    return createParsedContent () |> OperationQuery
                | ValueNone ->
                    logger.LogTrace "Document has no operation"
                    return IntrospectionQuery <| ValueNone
                | ValueSome op ->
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
                        // `ExecuteIntrospectionQuery` takes neither the name of the operation nor the variables,
                        // so it can execute only an operation that needs none of them
                        let isOnlyOperation = (Ast.tryFindOperationByName ValueNone ast).IsSome
                        let hasVariables = not op.VariableDefinitions.IsEmpty

                        if hasNonMetaFields || hasVariables || not isOnlyOperation then
                            return createParsedContent () |> OperationQuery
                        else
                            return IntrospectionQuery <| ValueSome ast
        }

        let request = ctx.Request

        if HttpMethods.Get = request.Method then
            if PersistedQueryRequest.IsRequestedByQueryString request.Query[PersistedQueries.ExtensionsParameterName] then
                return! rejectPersistedQuery ()
            else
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

    /// <summary>
    /// Rejects a request a browser could have sent from a page of another site without a CORS preflight: a request with no
    /// <c>Content-Type</c>, with one that is not a valid media type, or with <c>application/x-www-form-urlencoded</c>,
    /// <c>multipart/form-data</c> or <c>text/plain</c>, whatever its method, that carries none of the
    /// <see cref="CsrfPreventionOptions.RequestHeaders"/> with a non-empty value. Nothing is rejected when
    /// <see cref="GraphQLOptions{Root}.CsrfPrevention"/> is <see cref="ValueNone"/>.
    /// <para>
    /// A CORS preflight carries no operation, so it is not to be executed either, whatever the options.
    /// </para>
    /// </summary>
    /// <remarks>
    /// <see cref="HandleAsync"/> calls this before it reads the request, so an override of <see cref="HandleAsync"/> that
    /// does not call the base implementation should call this first too.
    /// </remarks>
    /// <returns>
    /// <see cref="Ok"/> when the request may be executed, or <see cref="Error"/> with the response to answer it with instead:
    /// <c>204 No Content</c> for a CORS preflight, or a <c>400 Bad Request</c> GraphQL response whose error explains how
    /// to get through for a blocked request.
    /// </returns>
    member _.CheckCsrfPrevention () : Result<unit, IResult> =
        let request = ctx.Request
        let csrfPrevention = options.CurrentValue.CsrfPrevention
        match request with
        // An override of HandleAsync that dispatched a preflight would answer it with the introspection of the schema
        | CsrfPrevention.CorsPreflight -> Error (TypedResults.NoContent () :> IResult)
        | CsrfPrevention.PotentialForgery csrfPrevention headerNames ->
            // At the debug level: a page of another site decides how many such requests the browsers visiting it send
            logger.LogDebug (
                "Blocked a {method} request with Content-Type '{contentType}' and no CSRF prevention header as a potential cross-site request forgery",
                request.Method,
                request.ContentType
            )
            let error =
                GQLProblemDetails.Create (
                    CsrfPrevention.blockedRequestMessage headerNames,
                    extensions = CsrfPrevention.blockedRequestExtensions
                )
            Error (TypedResults.BadRequest (GQLResponse.RequestError [ error ]) :> IResult)
        | _ -> Ok ()

    /// Handle the request and return the result: the GraphQL response, or a problem details result
    /// (usually 400 or 413) when the request body cannot be read as a GraphQL request. Other status codes supplied
    /// by the host or an overridden handler are preserved.
    abstract HandleAsync : unit -> Task<Result<IResult, IResult>>

    default handler.HandleAsync () : Task<Result<IResult, IResult>> = taskResult {
        if ctx.RequestAborted.IsCancellationRequested then
            return TypedResults.Empty
        else
            do! handler.CheckCsrfPrevention ()
            match! handler.CheckOperationType () with
            | IntrospectionQuery optionalAstDocument -> return! handler.ExecuteIntrospectionQuery optionalAstDocument
            | OperationQuery content -> return! handler.ExecuteOperation (content)
    }
