// The MIT License (MIT)
// Copyright (c) 2016 Bazinga Technologies Inc

namespace FSharp.Data.GraphQL

open System
open System.Net.Http

/// <summary>
/// The connection component for GraphQL client operations.
/// </summary>
/// <remarks>
/// <para>
/// A connection created without an invoker keeps the custom HTTP headers of a request, such as an API key, from a server of
/// another origin (scheme, host and port) than the one the request is sent to: its <see cref="HttpClient"/> follows a redirect
/// there without them. It follows <c>307</c> and <c>308</c> redirects, and <c>300</c> to <c>303</c> ones of a <c>GET</c>
/// request only, because they turn a <c>POST</c> request into a <c>GET</c> one without its query. In a browser the redirects
/// are left to the browser.
/// </para>
/// <para>
/// A connection built on an <see cref="HttpClient"/>, an <see cref="HttpMessageInvoker"/> or an <see cref="IHttpClientFactory"/>
/// of the caller keeps the redirect policy of that invoker. By default an <see cref="HttpClient"/> forwards every header of a
/// request but <c>Authorization</c> to the server it is redirected to, so create it with <c>AllowAutoRedirect = false</c>, which
/// makes a redirected request fail, when the headers must not reach another server.
/// </para>
/// </remarks>
[<AllowNullLiteral>]
type GraphQLClientConnection(invoker : HttpMessageInvoker, ownsInvoker : bool) =
    do if isNull invoker then raise <| ArgumentNullException("invoker")

    /// Creates a new instance of GraphQLClientConnection, using a provided System.Net.Http.HttpMessageInvoker to be wrapped inside.
    /// The provided System.Net.Http.HttpMessageInvoker is not owned by the connection, so it must be disposed when it is not necessary anymore.
    new(invoker) = new GraphQLClientConnection(invoker, false)

    /// Creates a new instance of GraphQLClientConnection, using a provided System.Net.Http.IHttpClientFactory to generate a System.Net.Http.HttpClient instance.
    /// The provided System.Net.Http.HttpMessageInvoker is owned by the connection, being disposed when the connection is disposed.
    new(factory : IHttpClientFactory) = new GraphQLClientConnection(factory.CreateClient(), true)

    /// Creates a new instance of GraphQLClientConnection, using a provided System.Net.Http.HttpClient as a System.Net.Http.HttpMessageInvoker to be wrapped inside.
    /// The provided System.Net.Http.HttpMessageInvoker is not owned by the connection, so it must be disposed when it is not necessary anymore.
    new(client : HttpClient) = new GraphQLClientConnection(client, false)

    /// <summary>
    /// Creates a new instance of <see cref="GraphQLClientConnection"/>, using a fresh new instance of <see cref="HttpClient"/> as an <see cref="HttpMessageInvoker"/>.
    /// This instance is owned by the <see cref="GraphQLClientConnection"/>, being disposed when the connection is disposed.
    /// </summary>
    /// <remarks>
    /// The <see cref="HttpClient"/> follows redirects without sending the headers of a request to another origin.
    /// </remarks>
    new() = new GraphQLClientConnection(RedirectHandler.CreateHttpClient(), true)

    /// The System.Net.Http.HttpMessageInvoker used by this connection.
    member _.Invoker = invoker

    /// <summary>
    /// Gets or sets whether <see cref="CsrfPreventionHeaders.GraphQLPreflight"/> is added to the requests that the CSRF
    /// prevention of a GraphQL server may reject without it: <c>GET</c> requests and multipart uploads. They have it by default.
    /// </summary>
    /// <remarks>
    /// Set it to <see langword="false"/> in a client hosted in a browser when the CORS policy of the server does not allow the
    /// header, and send one that the policy allows, such as <see cref="CsrfPreventionHeaders.ApolloRequirePreflight"/>, with the
    /// headers of the requests or as a default header of the <see cref="HttpClient"/>.
    /// </remarks>
    member val SendPreflightHeader = true with get, set

    interface IDisposable with
        member _.Dispose() = if ownsInvoker then invoker.Dispose()
