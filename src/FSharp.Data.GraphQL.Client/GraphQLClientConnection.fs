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
/// <see cref="GraphQLClient"/> follows a redirect of a server itself and sends the custom HTTP headers of a request, such as an
/// API key, only to the origin (scheme, host and port) they were meant for, never to another one. That works only when the
/// <see cref="HttpMessageInvoker"/> of the connection returns a redirect instead of following it.
/// </para>
/// <para>
/// The invoker that the connection creates for itself returns it. Create the <see cref="HttpClient"/> of the caller with
/// <c>AllowAutoRedirect = false</c> as well, for example through <c>new HttpClientHandler (AllowAutoRedirect = false)</c> or
/// <c>new SocketsHttpHandler (AllowAutoRedirect = false)</c>: an invoker that follows redirects forwards every header of the
/// request but <c>Authorization</c> to the server it redirects to.
/// </para>
/// <para>
/// A default header of an <see cref="HttpClient"/> goes with every request it sends, redirected or not, so it reaches the
/// server of a redirect whichever origin that is. Keep an API key out of it, and pass it with the headers of the request.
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
    /// The <see cref="HttpClient"/> does not follow redirects by itself, because it would send every header of a request to the
    /// server it is redirected to, whichever one that is: <see cref="GraphQLClient"/> follows them instead.
    /// </remarks>
    new() = new GraphQLClientConnection(new HttpClient(new HttpClientHandler(AllowAutoRedirect = false)), true)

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
