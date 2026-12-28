// The MIT License (MIT)
// Copyright (c) 2016 Bazinga Technologies Inc

namespace FSharp.Data.GraphQL

open System
open System.Net
open System.Net.Http
open System.Runtime.InteropServices
open System.Threading
open System.Threading.Tasks

/// The rules of the redirects that the handler below follows
module private RedirectRules =

    /// The number of redirects followed for one request, the default of an HttpClientHandler
    [<Literal>]
    let MaxRedirections = 50

    /// 308 Permanent Redirect, which HttpStatusCode has no member for in netstandard2.0
    let private permanentRedirect = enum<HttpStatusCode> 308

    /// What a response asks the client to do
    [<Struct; RequireQualifiedAccess>]
    type private Redirect =
        /// Nothing: the response is no redirect, or does not say where to
        | NotRedirected
        /// <summary>To send the request again as it is, with <c>307</c> or <c>308</c></summary>
        | SameRequest of Location : Uri
        /// <summary>
        /// To send a <c>GET</c> request, with <c>300</c> to <c>303</c>: a <c>POST</c> request would lose its query
        /// </summary>
        | GetRequest of Location : Uri

    let private readRedirect (response : HttpResponseMessage) =
        match response.StatusCode, response.Headers.Location with
        | _, null -> Redirect.NotRedirected
        | HttpStatusCode.TemporaryRedirect, location -> Redirect.SameRequest location
        | statusCode, location when statusCode = permanentRedirect -> Redirect.SameRequest location
        | (HttpStatusCode.MultipleChoices | HttpStatusCode.Moved | HttpStatusCode.Found | HttpStatusCode.SeeOther), location ->
            Redirect.GetRequest location
        | _ -> Redirect.NotRedirected

    /// <summary>
    /// The absolute address of a redirect from the source, unless it cannot be followed: an address of another protocol than
    /// HTTP and a downgrade from HTTPS to HTTP cannot, as an <see cref="HttpClient"/> follows neither.
    /// </summary>
    let private tryResolve (source : Uri) (location : Uri) : Uri voption =
        // The address may be relative to the one of the request, which HttpClient has made absolute
        let target = if location.IsAbsoluteUri then location else new Uri (source, location)
        let isHttps = target.Scheme = Uri.UriSchemeHttps
        let isDowngrade = source.Scheme = Uri.UriSchemeHttps && not isHttps
        if (isHttps || target.Scheme = Uri.UriSchemeHttp) && not isDowngrade then ValueSome target else ValueNone

    /// The address a response redirects the request to, unless the redirect is not followed
    let tryGetTarget (request : HttpRequestMessage) (response : HttpResponseMessage) : Uri voption =
        match readRedirect response with
        | Redirect.NotRedirected -> ValueNone
        | Redirect.GetRequest _ when request.Method <> HttpMethod.Get -> ValueNone
        | Redirect.SameRequest location
        | Redirect.GetRequest location -> location |> tryResolve request.RequestUri

    /// Whether two addresses have the same scheme, host and port, the host compared with the scope of an IPv6 address
    let isSameOrigin (first : Uri) (second : Uri) =
        String.Equals (first.Scheme, second.Scheme, StringComparison.Ordinal)
        && String.Equals (first.IdnHost, second.IdnHost, StringComparison.OrdinalIgnoreCase)
        && first.Port = second.Port

    /// The headers of a body that tell how to read it, so that a server the body is sent to again needs them
    let private bodyDescriptionHeaders = [|
        "Content-Disposition"
        "Content-Encoding"
        "Content-Language"
        "Content-Length"
        "Content-Location"
        "Content-MD5"
        "Content-Range"
        "Content-Type"
    |]

    let private describesBody (headerName : string) =
        bodyDescriptionHeaders
        |> Array.exists (fun name -> String.Equals (name, headerName, StringComparison.OrdinalIgnoreCase))

    /// <summary>
    /// Removes the headers of the request, which are meant for the origin it was sent to, and the ones of its body that do not
    /// describe it. The CSRF prevention headers the request carries stay, with a value of their own: the server of the other
    /// origin may require them as well, while a value of the caller may be a secret.
    /// </summary>
    let removeCallerHeaders (request : HttpRequestMessage) =
        let preflightHeaders =
            [|
                CsrfPreventionHeaders.GraphQLPreflight
                CsrfPreventionHeaders.ApolloRequirePreflight
                CsrfPreventionHeaders.ApolloOperationName
            |]
            |> Array.filter request.Headers.Contains
        request.Headers.Clear ()
        for name in preflightHeaders do
            request.Headers.Add (name, "1")
        match request.Content with
        | null -> ()
        | content ->
            // An array, because the headers cannot be removed while they are enumerated
            let callerHeaders =
                content.Headers
                |> Seq.map _.Key
                |> Seq.filter (describesBody >> not)
                |> Seq.toArray
            for name in callerHeaders do
                content.Headers.Remove name |> ignore

/// <summary>
/// Follows the redirects of a GraphQL server for the <see cref="HttpClient"/> that a <see cref="GraphQLClientConnection"/>
/// creates for itself, and keeps the headers of a request, such as an API key, from a server of another origin than the one
/// the request is sent to.
/// </summary>
/// <remarks>
/// It is a handler of the <see cref="HttpClient"/>, not a loop around its sends, so that a chain of redirects stays one send
/// of the client: its timeout covers the whole chain, .NET Framework disposes of the body of the request only after the last
/// redirect, and only the body of the last response is buffered.
/// </remarks>
type internal RedirectHandler
    /// <param name="innerHandler">The handler that sends the requests. It must not follow redirects itself.</param>
    (innerHandler : HttpMessageHandler) =
    inherit DelegatingHandler (innerHandler)

    // A task expression cannot use base, so it sends through this member
    member private _.SendInnerAsync (request, cancellationToken) = base.SendAsync (request, cancellationToken)

    /// <summary>
    /// The <see cref="HttpClient"/> of a connection that creates one for itself. A browser shows a client neither a redirect
    /// nor its address, so in a browser the redirects are left to it, under its CORS rules.
    /// </summary>
    static member CreateHttpClient () =
        // What OperatingSystem.IsBrowser checks, which netstandard2.0 does not have: whether the client runs as WebAssembly in
        // a browser. Its HttpClientHandler sends with fetch, which, told not to follow redirects, gives a response without the
        // status and the Location of the redirect, so this handler would have nothing to follow
        if RuntimeInformation.IsOSPlatform (OSPlatform.Create "BROWSER") then
            new HttpClient ()
        else
            new HttpClient (new RedirectHandler (new HttpClientHandler (AllowAutoRedirect = false)))

    /// <inheritdoc />
    override this.SendAsync (request : HttpRequestMessage, cancellationToken : CancellationToken) : Task<HttpResponseMessage> =
        let rec follow (redirectsLeft : int) (response : HttpResponseMessage) : Task<HttpResponseMessage> = task {
            match RedirectRules.tryGetTarget request response with
            | ValueSome target when redirectsLeft > 0 ->
                if not (RedirectRules.isSameOrigin request.RequestUri target) then
                    RedirectRules.removeCallerHeaders request
                request.RequestUri <- target
                response.Dispose ()
                let! next = this.SendInnerAsync (request, cancellationToken)
                return! follow (redirectsLeft - 1) next
            | _ -> return response
        }
        task {
            let! response = this.SendInnerAsync (request, cancellationToken)
            return! follow RedirectRules.MaxRedirections response
        }
