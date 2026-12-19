namespace FSharp.Data.GraphQL.Server.AspNetCore

open System
open System.Collections.Generic
open System.Collections.Immutable
open System.IO
open System.Net.Mime
open System.Text.Json
open System.Text.Json.Serialization
open System.Threading.Tasks
open Microsoft.AspNetCore.Http
open Microsoft.Extensions.DependencyInjection
open Microsoft.Extensions.Logging
open Microsoft.Extensions.Options
open Microsoft.Extensions.Primitives
open Microsoft.Net.Http.Headers

open FSharp.Data.GraphQL
open FsToolkit.ErrorHandling

open FSharp.Data.GraphQL.Server
open FSharp.Data.GraphQL.Shared

[<AutoOpen>]
module private DeferredEventLogging =

    /// The path of a deferred event as one string for the log, its segments joined as GraphQL error paths print them
    let formatPath (path : obj list) = String.Join<obj>("/", path)

/// <summary>
/// Recognizes the requests a browser sends to another site without a CORS preflight, following the
/// <see href="https://fetch.spec.whatwg.org/#cors-safelisted-request-header">CORS-safelisted request headers</see>
/// of the Fetch standard.
/// </summary>
/// <remarks>
/// The method of a request is not checked, as Apollo Server does not check it either: a middleware overriding the method
/// from a form field, such as the one <c>UseHttpMethodOverride</c> adds, turns a form a browser posts to another site
/// without a preflight into a request with any method.
/// </remarks>
module internal CsrfPrevention =

    /// The media types of a request body that a browser sends to another site without a CORS preflight
    let private preflightFreeMediaTypes =
        ImmutableHashSet.CreateRange (
            StringComparer.OrdinalIgnoreCase,
            seq {
                MediaTypeNames.Application.FormUrlEncoded
                MediaTypeNames.Multipart.FormData
                MediaTypeNames.Text.Plain
            }
        )

    /// The extension code of the error of a blocked request, the one Apollo Server reports it with
    [<Literal>]
    let BlockedRequestCode = "BAD_REQUEST"

    /// Whether the request carries the header with a non-empty value
    let private hasHeader (headers : IHeaderDictionary) (headerName : string) =
        match headers.TryGetValue headerName with
        // A header sent several times has a value for each time, all of which can be empty
        | true, values -> values |> Seq.exists (fun value -> not (String.IsNullOrEmpty value))
        | false, _ -> false

    /// <summary>
    /// Whether the request is the CORS preflight a browser sends before a request it does not send without one: an
    /// <c>OPTIONS</c> request with the <c>Origin</c> and <c>Access-Control-Request-Method</c> headers, the latter of which
    /// a form cannot set. It carries neither an operation nor the headers that let a request through, so it is never blocked.
    /// </summary>
    let isCorsPreflight (request : HttpRequest) =
        HttpMethods.IsOptions request.Method
        && hasHeader request.Headers HeaderNames.Origin
        && hasHeader request.Headers HeaderNames.AccessControlRequestMethod

    /// <summary>
    /// Whether a browser sends a request with this <c>Content-Type</c> to another site without a CORS preflight: when there
    /// is none, or when its media type without the parameters is one of the simple ones, compared case-insensitively.
    /// </summary>
    let isPreflightFreeContentType (contentType : string | null) =
        match contentType with
        | null -> true
        | contentType ->
            // The Fetch standard reads the media type as everything before the parameters with the HTTP whitespace around it
            // trimmed. A value it cannot parse is not safelisted, so the browser preflights it, and this reading, which never
            // fails, at worst rejects a malformed value a browser would not have sent without a preflight anyway.
            let span = contentType.AsSpan ()
            let mediaType =
                match MemoryExtensions.IndexOf (span, ';') with
                | -1 -> span
                | parametersStart -> span.Slice (0, parametersStart)
            let mediaType = MemoryExtensions.Trim (mediaType, " \t\r\n".AsSpan())
            let mutable isSimple = false
            for simpleMediaType in preflightFreeMediaTypes do
                if MemoryExtensions.Equals (mediaType, simpleMediaType.AsSpan (), StringComparison.OrdinalIgnoreCase) then
                    isSimple <- true
            isSimple

    /// Whether the request carries any of the headers with a non-empty value
    let hasAnyHeader (headers : IHeaderDictionary) (headerNames : ImmutableHashSet<string>) =
        headerNames |> Seq.exists (hasHeader headers)

    /// The names joined for a message in ordinal order: a hash set enumerates in no particular order, one that differs
    /// between processes for a case-insensitive comparer, and the message must not change with it
    let private joinSorted (names : string seq) =
        String.Join (", ", names |> Seq.sortWith (fun first second -> String.CompareOrdinal (first, second)))

    /// The headers that a browser adds to a request itself or lets a page of another site set without a CORS preflight
    let private headersWithoutPreflight =
        ImmutableHashSet.CreateRange (
            StringComparer.OrdinalIgnoreCase,
            seq {
                HeaderNames.Accept
                HeaderNames.AcceptCharset
                HeaderNames.AcceptEncoding
                HeaderNames.AcceptLanguage
                HeaderNames.AccessControlRequestHeaders
                HeaderNames.AccessControlRequestMethod
                HeaderNames.Authorization
                HeaderNames.CacheControl
                HeaderNames.Connection
                HeaderNames.ContentLanguage
                HeaderNames.ContentLength
                HeaderNames.ContentType
                HeaderNames.Cookie
                "Cookie2"
                HeaderNames.Date
                HeaderNames.DNT
                HeaderNames.Expect
                HeaderNames.Host
                HeaderNames.IfModifiedSince
                HeaderNames.IfNoneMatch
                HeaderNames.KeepAlive
                "Last-Event-ID"
                HeaderNames.Origin
                HeaderNames.Pragma
                "Priority"
                // Android WebView adds it to requests on its own
                HeaderNames.XRequestedWith
                "Purpose"
                HeaderNames.Range
                HeaderNames.Referer
                HeaderNames.SetCookie
                HeaderNames.TE
                HeaderNames.Trailer
                HeaderNames.TransferEncoding
                HeaderNames.Upgrade
                HeaderNames.UpgradeInsecureRequests
                HeaderNames.UserAgent
                HeaderNames.Via
                // Client hints, which the Fetch standard has safelisted
                "Device-Memory"
                "DPR"
                "Downlink"
                "ECT"
                "RTT"
                "Save-Data"
                "Viewport-Width"
                "Width"
            }
        )

    /// The characters that a token of an HTTP field name consists of besides ASCII letters and digits
    [<Literal>]
    let private TokenPunctuation = "!#$%&'*+-.^_`|~"

    let private isHeaderName (headerName : string) =
        headerName.Length > 0
        && headerName
           |> Seq.forall (fun character ->
               Char.IsAsciiLetterOrDigit character
               || TokenPunctuation.Contains (character, StringComparison.Ordinal))

    /// Whether a request to another site can carry the header without a CORS preflight, so that the header does not tell a
    /// request a browser preflighted from a forged one
    let private canBeSentWithoutPreflight (headerName : string) =
        headersWithoutPreflight.Contains headerName
        || headerName.StartsWith ("Proxy-", StringComparison.OrdinalIgnoreCase)
        || headerName.StartsWith ("Sec-", StringComparison.OrdinalIgnoreCase)

    /// <summary>
    /// Throws <see cref="OptionsValidationException"/> when a configured request header is not an HTTP header name, which
    /// no client could send, or does not make a browser preflight the request that carries it, as such a header would let
    /// a forged request through.
    /// </summary>
    let validateRequestHeaders (optionsType : Type) (options : CsrfPreventionOptions voption) =
        match options with
        | ValueNone -> ()
        | ValueSome csrfPrevention ->
            let invalid =
                csrfPrevention.RequestHeaders
                |> Seq.filter (isHeaderName >> not)
                |> Seq.map (fun headerName -> $"'{headerName}'")
                |> Seq.toArray
            if invalid.Length > 0 then
                let message = $"The CSRF prevention request headers must be HTTP header names, but these are not: {joinSorted invalid}."
                raise (OptionsValidationException (Options.DefaultName, optionsType, [ message ]))
            let unsuitable =
                csrfPrevention.RequestHeaders
                |> Seq.filter canBeSentWithoutPreflight
                |> Seq.toArray
            if unsuitable.Length > 0 then
                let message =
                    $"The CSRF prevention request headers must make a browser preflight the requests that carry them, but a browser sends these without a preflight: {joinSorted unsuitable}."
                raise (OptionsValidationException (Options.DefaultName, optionsType, [ message ]))

    /// The part of the error message of a blocked request that does not depend on the options
    let private contentTypeAdvice =
        $"specify a '{HeaderNames.ContentType}' header with a media type that is not one of {joinSorted preflightFreeMediaTypes}"

    /// The error message of a blocked request, modeled on Apollo Server's, telling the client how to get through
    let blockedRequestMessage (headerNames : ImmutableHashSet<string>) =
        let advice =
            if headerNames.IsEmpty then
                $"Please {contentTypeAdvice}."
            else
                $"Please either {contentTypeAdvice}, or provide a non-empty value for one of the following headers: {joinSorted headerNames}."
        $"This operation has been blocked as a potential Cross-Site Request Forgery (CSRF). {advice}"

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
                    | DeferredCompleted path -> logger.LogDebug ("Completed GraphQL deferred field at path: {path}", formatPath path)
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
                            logger.LogTrace (
                                "GraphQL deferred fragment errors:\n{errors}\nGraphQL deferred fragment data:\n{data}",
                                errors,
                                serializeIndented (data |> ValueOption.toObj)
                            )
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

    /// Checks if the request contains a body
    let checkIfHasBody (request : HttpRequest) = task {
        if request.Body.CanSeek then
            return (request.Body.Length > 0L)
        else
            request.EnableBuffering ()
            let body = request.Body
            let buffer = Array.zeroCreate 1
            let! bytesRead = body.ReadAsync (buffer, 0, 1)
            body.Seek (0, SeekOrigin.Begin) |> ignore
            return bytesRead > 0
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
    /// This consumes the request body: after JSON binding, the body stream position stays at its end,
    /// so calling this more than once (e.g. once from a derived handler and again from
    /// <see cref="HandleAsync"/>) will fail to bind the request on the second call.
    /// </remarks>
    /// <returns>Result of check of <see cref="OperationType"/></returns>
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

    /// <summary>
    /// Rejects a request a browser could have sent from a page of another site without a CORS preflight: a request with no
    /// <c>Content-Type</c>, or with <c>application/x-www-form-urlencoded</c>, <c>multipart/form-data</c> or
    /// <c>text/plain</c>, whatever its method, that carries none of the <see cref="CsrfPreventionOptions.RequestHeaders"/>
    /// with a non-empty value. Every other request passes when <see cref="GraphQLOptions{Root}.CsrfPrevention"/> is
    /// <c>ValueNone</c>.
    /// <para>
    /// A CORS preflight carries no operation, so it is not to be executed either, whatever the options.
    /// </para>
    /// </summary>
    /// <remarks>
    /// <see cref="HandleAsync"/> calls this before it reads the request, so an override of <see cref="HandleAsync"/> that
    /// does not call the base implementation should call this first too.
    /// </remarks>
    /// <returns>
    /// <c>Ok</c> when the request may be executed, or <c>Error</c> with the response to answer it with instead:
    /// <c>204 No Content</c> for a CORS preflight, or a <c>400 Bad Request</c> GraphQL response whose error explains how
    /// to get through for a blocked request.
    /// </returns>
    member _.CheckCsrfPrevention () : Result<unit, IResult> =
        match options.CurrentValue.CsrfPrevention with
        // An override of HandleAsync that dispatched a preflight would answer it with the introspection of the schema
        | _ when CsrfPrevention.isCorsPreflight ctx.Request -> Error (TypedResults.NoContent () :> IResult)
        | ValueNone -> Ok ()
        | ValueSome csrfPrevention ->
            let request = ctx.Request
            if
                CsrfPrevention.isPreflightFreeContentType request.ContentType
                && not (CsrfPrevention.hasAnyHeader request.Headers csrfPrevention.RequestHeaders)
            then
                // At the debug level: a page of another site decides how many such requests the browsers visiting it send
                logger.LogDebug (
                    "Blocked a {method} request with Content-Type '{contentType}' and no CSRF prevention header as a potential cross-site request forgery",
                    request.Method,
                    request.ContentType
                )
                let extensions =
                    ImmutableDictionary.CreateRange (StringComparer.Ordinal, [ kvpObj "code" CsrfPrevention.BlockedRequestCode ])
                let error =
                    GQLProblemDetails.Create (CsrfPrevention.blockedRequestMessage csrfPrevention.RequestHeaders, extensions)
                // No document has been read, so there is no document id to report
                Error (TypedResults.BadRequest (GQLResponse.RequestError (0, [ error ])) :> IResult)
            else
                Ok ()

    /// Handle the request and return the result
    abstract HandleAsync : unit -> Task<Result<IResult, IResult>>

    default handler.HandleAsync () : Task<Result<IResult, IResult>> = taskResult {
        if ctx.RequestAborted.IsCancellationRequested then
            return TypedResults.Empty
        // A CORS preflight only asks whether a request may be sent: it carries no operation, so nothing is executed
        elif CsrfPrevention.isCorsPreflight ctx.Request then
            return TypedResults.NoContent ()
        else
            do! handler.CheckCsrfPrevention ()
            match! handler.CheckOperationType () with
            | IntrospectionQuery optionalAstDocument -> return! handler.ExecuteIntrospectionQuery optionalAstDocument
            | OperationQuery content -> return! handler.ExecuteOperation (content)
    }
