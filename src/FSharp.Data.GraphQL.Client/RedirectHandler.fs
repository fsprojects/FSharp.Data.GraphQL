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

    /// <summary>
    /// Whether a redirect of the status is followed. <c>307</c> and <c>308</c> send the request again as it is. The other ones
    /// turn a <c>POST</c> request into a <c>GET</c> one without its query, so they are followed for a <c>GET</c> request only.
    /// </summary>
    let private isFollowed (statusCode : HttpStatusCode) (httpMethod : HttpMethod) =
        match statusCode with
        | HttpStatusCode.TemporaryRedirect -> true
        | HttpStatusCode.MultipleChoices
        | HttpStatusCode.Moved
        | HttpStatusCode.Found
        | HttpStatusCode.SeeOther -> httpMethod = HttpMethod.Get
        | _ -> statusCode = permanentRedirect

    /// <summary>
    /// The address a response redirects to, unless the redirect is not followed. An address of another protocol than HTTP and
    /// a downgrade from HTTPS to HTTP are not followed either, as an <see cref="HttpClient"/> follows neither.
    /// </summary>
    let tryGetTarget (request : HttpRequestMessage) (response : HttpResponseMessage) : Uri voption =
        match response.Headers.Location with
        | null -> ValueNone
        | _ when not (isFollowed response.StatusCode request.Method) -> ValueNone
        | location ->
            // The address may be relative to the one of the request, which HttpClient has made absolute
            let target = if location.IsAbsoluteUri then location else new Uri (request.RequestUri, location)
            let isHttps = target.Scheme = Uri.UriSchemeHttps
            let isDowngrade = request.RequestUri.Scheme = Uri.UriSchemeHttps && not isHttps
            if (isHttps || target.Scheme = Uri.UriSchemeHttp) && not isDowngrade then ValueSome target else ValueNone

    /// Whether two addresses have the same scheme, host and port, the host compared with the scope of an IPv6 address
    let isSameOrigin (first : Uri) (second : Uri) =
        String.Equals (first.Scheme, second.Scheme, StringComparison.Ordinal)
        && String.Equals (first.IdnHost, second.IdnHost, StringComparison.OrdinalIgnoreCase)
        && first.Port = second.Port

    /// <summary>
    /// Removes the headers of the request, which are meant for the origin it was sent to. The CSRF prevention headers it
    /// carries stay, with a value of their own: the server of the other origin may require them as well, while a value of the
    /// caller may be a secret.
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
