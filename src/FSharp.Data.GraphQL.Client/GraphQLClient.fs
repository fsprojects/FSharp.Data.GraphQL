// The MIT License (MIT)
// Copyright (c) 2016 Bazinga Technologies Inc

namespace FSharp.Data.GraphQL

open System
open System.Collections.Generic
open System.Collections.Immutable
open System.Net
open System.Net.Http
open System.Text
open System.Threading
open System.Threading.Tasks

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Client
open ReflectionPatterns

/// A requrest object for making GraphQL calls using the GraphQL client module.
type GraphQLRequest = {
    /// Gets the URL of the GraphQL server which will be called.
    ServerUrl : string
    /// Gets custom HTTP Headers to pass with each call using this request.
    HttpHeaders : seq<string * string>
    /// Gets the name of the operation that should run on the server.
    OperationName : string option
    /// Gets the query string which should be executed on the GraphQL server.
    Query : string
    /// Gets variables to be sent with the query.
    Variables : (string * obj)[]
}

/// Executes calls to GraphQL servers and return their responses.
module GraphQLClient =

    let private ensureSuccessCode (response : Task<HttpResponseMessage>) = task {
        let! response = response
        return response.EnsureSuccessStatusCode ()
    }

    let private addHeaders (httpHeaders : seq<string * string>) (requestMessage : HttpRequestMessage) =
        if not (isNull httpHeaders) then
            httpHeaders
            |> Seq.iter (fun (name, value) -> requestMessage.Headers.Add (name, value))

    /// Tells whether the headers of a request accept a header of this name, which they do not for a header of a content,
    /// such as Content-Type
    let private isRequestHeader (name : string, _ : string) =
        use requestMessage = new HttpRequestMessage ()
        requestMessage.Headers.TryAddWithoutValidation (name, String.Empty)

    /// <summary>
    /// Adds <see cref="CsrfPreventionHeaders.GraphQLPreflight"/>, which tells the CSRF prevention of a GraphQL server a
    /// browser would have preflighted the request, unless the caller already set one, through its own headers or as a
    /// default header of the <see cref="HttpClient"/> that sends the request, or turned the header off with
    /// <see cref="GraphQLClientConnection.SendPreflightHeader"/>.
    /// </summary>
    /// <remarks>
    /// Only the requests a browser would send to another site without a CORS preflight need it: a <c>GET</c> request and a
    /// multipart upload, which such a server rejects without it. A JSON request, which a browser preflights anyway, is sent
    /// without it, so that a client hosted in a browser does not need the CORS policy of every server it calls to allow the
    /// header.
    /// </remarks>
    let private addPreflightHeader (connection : GraphQLClientConnection) (requestMessage : HttpRequestMessage) =
        let isDefaultHeader =
            match connection.Invoker with
            // An HttpClient adds a default header only to a request without a header of its name, so a header added here
            // would replace the value of the caller
            | :? HttpClient as client -> client.DefaultRequestHeaders.Contains CsrfPreventionHeaders.GraphQLPreflight
            | _ -> false
        if
            connection.SendPreflightHeader
            && not isDefaultHeader
            && not (requestMessage.Headers.Contains CsrfPreventionHeaders.GraphQLPreflight)
        then
            requestMessage.Headers.Add (CsrfPreventionHeaders.GraphQLPreflight, "1")

    /// <summary>
    /// The number of redirects followed for one request: the default of <see cref="HttpClientHandler.MaxAutomaticRedirections"/>.
    /// </summary>
    [<Literal>]
    let private MaxRedirections = 50

    /// <summary>
    /// 308 Permanent Redirect, which <see cref="HttpStatusCode"/> has no member for in netstandard2.0.
    /// </summary>
    let private PermanentRedirect = enum<HttpStatusCode> 308

    let private isRedirect (statusCode : HttpStatusCode) =
        match statusCode with
        | HttpStatusCode.MultipleChoices
        | HttpStatusCode.Moved
        | HttpStatusCode.Found
        | HttpStatusCode.SeeOther
        | HttpStatusCode.TemporaryRedirect -> true
        | _ -> statusCode = PermanentRedirect

    /// <summary>
    /// The method of the request that follows a redirect: the one of the redirected request, except that a <c>POST</c> becomes
    /// a <c>GET</c> after <c>300</c>, <c>301</c>, <c>302</c> and <c>303</c>, as it does in an <see cref="HttpClient"/> that
    /// follows redirects itself.
    /// </summary>
    let private getRedirectedMethod (statusCode : HttpStatusCode) (httpMethod : HttpMethod) =
        match statusCode with
        | HttpStatusCode.MultipleChoices
        | HttpStatusCode.Moved
        | HttpStatusCode.Found when httpMethod = HttpMethod.Post -> HttpMethod.Get
        | HttpStatusCode.SeeOther when httpMethod <> HttpMethod.Get && httpMethod <> HttpMethod.Head -> HttpMethod.Get
        | _ -> httpMethod

    /// <summary>
    /// The address a response redirects to, unless the client must not follow it: a response that is not a redirect, a
    /// redirect without an address, an address of another protocol than HTTP, and a downgrade from HTTPS to HTTP, which an
    /// <see cref="HttpClient"/> that follows redirects itself does not follow either.
    /// </summary>
    let private tryGetRedirectUri (request : HttpRequestMessage) (response : HttpResponseMessage) : Uri voption =
        match response.Headers.Location, request.RequestUri with
        | null, _
        | _, null -> ValueNone
        | location, requestUri when isRedirect response.StatusCode && requestUri.IsAbsoluteUri ->
            // The address may be relative to the one of the request
            let target = if location.IsAbsoluteUri then location else new Uri (requestUri, location)
            let isHttps = target.Scheme = Uri.UriSchemeHttps
            let isHttp = target.Scheme = Uri.UriSchemeHttp
            let isDowngrade = requestUri.Scheme = Uri.UriSchemeHttps && isHttp
            if isHttps || (isHttp && not isDowngrade) then ValueSome target else ValueNone
        | _ -> ValueNone

    /// Whether two addresses have the same scheme, host and port, so that a header meant for the first one is meant for the second.
    let private isSameOrigin (first : Uri) (second : Uri) =
        Uri.Compare (first, second, UriComponents.SchemeAndServer, UriFormat.UriEscaped, StringComparison.OrdinalIgnoreCase) = 0

    /// <summary>
    /// Creates the request that follows a redirect of <paramref name="previous"/> to <paramref name="target"/>.
    /// </summary>
    /// <remarks>
    /// The request goes to another origin with none of the headers of <paramref name="previous"/> but
    /// <see cref="CsrfPreventionHeaders.GraphQLPreflight"/>, which carries no secret and which the server of that origin may
    /// require as well. Every other header is the caller's, such as an API key, and was meant for the first origin only.
    /// </remarks>
    let private createRedirectedRequest (previous : HttpRequestMessage) (statusCode : HttpStatusCode) (target : Uri) =
        let httpMethod = getRedirectedMethod statusCode previous.Method
        let redirected = new HttpRequestMessage (httpMethod, target)
        // The body goes along with a request of the same method only. It is sent again, so a stream that cannot be rewound
        // fails the way it does when an HttpClient follows the redirect itself. The previous request gives the body up,
        // because disposing of it would dispose of the body as well
        if httpMethod = previous.Method then
            redirected.Content <- previous.Content
            previous.Content <- null
        let keepsHeaders = isSameOrigin previous.RequestUri target
        for header in previous.Headers do
            if keepsHeaders || String.Equals (header.Key, CsrfPreventionHeaders.GraphQLPreflight, StringComparison.OrdinalIgnoreCase) then
                redirected.Headers.TryAddWithoutValidation (header.Key, header.Value) |> ignore
        redirected

    /// <summary>
    /// Sends a request and follows its redirects, returning the response that is not a redirect, or the last one when the
    /// client must not follow it.
    /// </summary>
    /// <remarks>
    /// The invoker of a connection that follows redirects itself forwards every header of the request to the server it is
    /// redirected to, such as an API key of the caller, which is why <see cref="GraphQLClientConnection"/> creates one that does
    /// not. A redirect then comes back here, where the headers of the caller go to the same origin only.
    /// </remarks>
    let private sendFollowingRedirectsAsync ct (connection : GraphQLClientConnection) (request : HttpRequestMessage) =
        let rec send (request : HttpRequestMessage) (redirectsLeft : int) : Task<HttpResponseMessage> = task {
            let! response = connection.Invoker.SendAsync (request, ct)
            match tryGetRedirectUri request response with
            | ValueSome target when redirectsLeft > 0 ->
                use redirected = createRedirectedRequest request response.StatusCode target
                response.Dispose ()
                return! send redirected (redirectsLeft - 1)
            | _ -> return response
        }
        send request MaxRedirections

    let private postAsync ct (connection : GraphQLClientConnection) (serverUrl : string) (httpHeaders : seq<string * string>) (content : HttpContent) = task {
        use requestMessage = new HttpRequestMessage (HttpMethod.Post, serverUrl)
        requestMessage.Content <- content
        addHeaders httpHeaders requestMessage
        // A multipart upload, built as MultipartContent of the form-data subtype, rather than MultipartFormDataContent
        match content with
        | :? MultipartContent -> addPreflightHeader connection requestMessage
        | _ -> ()
        return! sendFollowingRedirectsAsync ct connection requestMessage |> ensureSuccessCode
    }

    let private getAsync ct (connection : GraphQLClientConnection) (serverUrl : string) (httpHeaders : seq<string * string>) = task {
        use requestMessage = new HttpRequestMessage (HttpMethod.Get, serverUrl)
        // The caller's headers go first, so that a preflight header among them is kept
        addHeaders httpHeaders requestMessage
        addPreflightHeader connection requestMessage
        return! sendFollowingRedirectsAsync ct connection requestMessage |> ensureSuccessCode
    }

    /// Sends a request to a GraphQL server asynchronously.
    let sendRequestAsync ct (connection : GraphQLClientConnection) (request : GraphQLRequest) = task {
        let variables =
            match request.Variables with
            | null | [||] -> JsonValue.Null
            | _ -> Map.ofArray request.Variables |> Serialization.toJsonValue
        let operationName =
            match request.OperationName with
            | Some x -> JsonValue.String x
            | None -> JsonValue.Null
        let requestJson =
            [|
                "operationName", operationName
                "query", JsonValue.String request.Query
                "variables", variables
            |]
            |> JsonValue.Record
        let content = new StringContent (requestJson.ToString (), Encoding.UTF8, "application/json")
        return! postAsync ct connection request.ServerUrl request.HttpHeaders content
    }

    /// Sends a request to a GraphQL server.
    let sendRequest client request =
        (sendRequestAsync CancellationToken.None client request).GetAwaiter().GetResult ()

    /// Executes an introspection schema request to a GraphQL server asynchronously.
    let sendIntrospectionRequestAsync ct (connection : GraphQLClientConnection) (serverUrl : string) (httpHeaders : seq<string * string>) =
        // The GET request and the POST request that repeats it when the GET fails send the same headers, so the sequence of
        // the caller is read once: it may be a one-shot or a stateful one that gives other headers, or none, the second time.
        // A header that a request cannot carry is left out of both, rather than failing them before they are sent
        let httpHeaders =
            match httpHeaders with
            | null -> httpHeaders
            | headers -> headers |> Seq.where isRequestHeader |> Seq.cache
        let sendGet () = getAsync ct connection serverUrl httpHeaders
        let rethrow (exns : exn list) =
            let rec mapper (acc : string) (exns : exn list) =
                let aggregateMapper (ex : AggregateException) = mapper "" (List.ofSeq ex.InnerExceptions)
                match exns with
                | [] -> acc.TrimEnd ()
                | ex :: tail ->
                    match ex with
                    | :? AggregateException as ex -> mapper (acc + aggregateMapper ex + " ") tail
                    | ex -> mapper (acc + ex.Message + " ") tail
            failwith $"""Failure trying to recover introspection schema from server at "%s{serverUrl}". Errors: %s{mapper "" exns}"""
        task {
            try
                return! sendGet ()
            with getex ->
                let request = {
                    ServerUrl = serverUrl
                    HttpHeaders = httpHeaders
                    OperationName = None
                    Query = IntrospectionQuery.Definition
                    Variables = [||]
                }
                try
                    return! sendRequestAsync ct connection request
                with postex ->
                    return rethrow [ getex; postex ]
        }

    /// Executes an introspection schema request to a GraphQL server.
    let sendIntrospectionRequest client serverUrl httpHeaders =
        (sendIntrospectionRequestAsync CancellationToken.None client serverUrl httpHeaders).GetAwaiter().GetResult ()

    /// Executes a multipart request to a GraphQL server asynchronously.
    let sendMultipartRequestAsync ct (connection : GraphQLClientConnection) (request : GraphQLRequest) = task {
        let boundary =
            "----GraphQLProviderBoundary"
            + (Guid.NewGuid().ToString ("N"))
        let content = new MultipartContent ("form-data", boundary)
        let files =
            let rec tryMapFileVariable (name : string, value : obj) =
                match value with
                | null
                | :? string -> [||]
                | :? Upload as x -> [| struct (name, x) |]
                | OptionValue x -> x |> ValueOption.map (fun x -> tryMapFileVariable (name, x)) |> ValueOption.defaultValue [||]
                | :? IDictionary<string, obj> as x ->
                    x
                    |> Seq.collect (fun kvp -> tryMapFileVariable (name + "." + (kvp.Key.FirstCharLower ()), kvp.Value))
                    |> Seq.toArray
                | EnumerableValue x ->
                    x
                    |> Seq.mapi (fun ix x -> tryMapFileVariable ($"%s{name}.%i{ix}", x))
                    |> Seq.collect id
                    |> Seq.toArray
                | _ -> [||]
            request.Variables
            |> Array.collect tryMapFileVariable

        let operationContent =
            let variables =
                match request.Variables with
                | null
                | [||] -> JsonValue.Null
                | _ ->
                    request.Variables
                    |> Map.ofArray
                    |> Serialization.toJsonValue
            let operationName =
                match request.OperationName with
                | Some x -> JsonValue.String x
                | None -> JsonValue.Null
            let json =
                [|
                    "operationName", operationName
                    "query", JsonValue.String request.Query
                    "variables", variables
                |]
                |> JsonValue.Record
            let content = new StringContent (json.ToString (JsonSaveOptions.DisableFormatting))
            content.Headers.Add ("Content-Disposition", "form-data; name=\"operations\"")
            content
        content.Add (operationContent)
        let mapContent =
            let files =
                files
                |> Array.mapi (fun ix struct (name, _) -> ix.ToString (), JsonValue.Array [| JsonValue.String ("variables." + name) |])
                |> JsonValue.Record
            let content = new StringContent (files.ToString (JsonSaveOptions.DisableFormatting))
            content.Headers.Add ("Content-Disposition", "form-data; name=\"map\"")
            content
        content.Add (mapContent)
        let fileContents =
            files
            |> Seq.mapi (fun _ struct (_, value) ->
                let content = new StreamContent (value.Stream)
                content.Headers.Add ("Content-Disposition", $"form-data; name=\"%s{value.Name}\"; filename=\"%s{value.FileName}\"")
                content.Headers.Add ("Content-Type", value.ContentType)
                content)
        fileContents |> Seq.iter content.Add
        let! result = postAsync ct connection request.ServerUrl request.HttpHeaders content
        return result
    }

    /// Executes a multipart request to a GraphQL server.
    let sendMultipartRequest connection request =
        (sendMultipartRequestAsync CancellationToken.None connection request).GetAwaiter().GetResult ()
