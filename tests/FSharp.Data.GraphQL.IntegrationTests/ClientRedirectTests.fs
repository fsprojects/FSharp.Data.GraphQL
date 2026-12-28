module FSharp.Data.GraphQL.IntegrationTests.ClientRedirectTests

open System
open System.IO
open System.Net
open System.Net.Http
open System.Net.Mime
open System.Text
open System.Threading
open System.Threading.Tasks
open Microsoft.AspNetCore.Builder
open Microsoft.AspNetCore.Hosting
open Microsoft.AspNetCore.Http
open Microsoft.Net.Http.Headers
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.IntegrationTests.ClientRequests

[<Literal>]
let private FirstUrl = "http://first.example/graphql"

[<Literal>]
let private SecondUrl = "http://second.example/graphql"

[<Literal>]
let private HeroQuery = "query { hero { name } }"

/// The requests a client sends for a redirect that leads back to the request itself: the request and the 50 redirects that
/// the client follows
let private RequestsOfEndlessRedirect = 51

/// A connection that follows redirects as the one the client creates for itself does, over a handler instead of a server
let private createConnection (handler : HttpMessageHandler) =
    new GraphQLClientConnection (new HttpClient (new RedirectHandler (handler)), true)

/// A connection to a server that answers the first request with a redirect to the location
let private createRedirectingConnection (statusCode : HttpStatusCode) (location : string) =
    let handler = new RecordingMessageHandler (EmptyResponse)
    handler.Redirect <-
        fun _ ->
            if handler.Requests.Count = 1 then
                ValueSome struct (statusCode, Uri (location, UriKind.RelativeOrAbsolute))
            else
                ValueNone
    struct (handler, createConnection handler)

/// A request to <see cref="FirstUrl"/> that carries the API key of the caller
let private createRequestWithApiKey (query : string) = {
    createRequest query [||] with
        ServerUrl = FirstUrl
        HttpHeaders = [| ApiKeyHeader, ApiKey |]
}

let private send (connection : GraphQLClientConnection) (request : GraphQLRequest) : Task = task {
    use! _ = GraphQLClient.sendRequestAsync CancellationToken.None connection request
    ()
}

/// Sends a GET request, as the introspection of the type provider does, with the API key of the caller
let private introspect (connection : GraphQLClientConnection) (serverUrl : string) : Task = task {
    use! _ =
        GraphQLClient.sendIntrospectionRequestAsync CancellationToken.None connection serverUrl [| ApiKeyHeader, ApiKey |]
    ()
}

[<Theory>]
[<InlineData(HttpStatusCode.MultipleChoices)>]
[<InlineData(HttpStatusCode.Moved)>]
[<InlineData(HttpStatusCode.Found)>]
[<InlineData(HttpStatusCode.SeeOther)>]
[<InlineData(HttpStatusCode.TemporaryRedirect)>]
[<InlineData(HttpStatusCode.PermanentRedirect)>]
let ``The client does not send the headers of the caller to the server of another host a redirect of a GET leads to``
    (statusCode : HttpStatusCode)
    : Task =
    task {
        let struct (handler, connection) = createRedirectingConnection statusCode SecondUrl
        use _ = connection

        do! introspect connection FirstUrl

        Assert.Collection (
            handler.Requests,
            (fun first ->
                Assert.Equal (Uri FirstUrl, first.RequestUri)
                Assert.Equal<string> ([| ApiKey |], headerValuesOf ApiKeyHeader first)
            ),
            (fun second ->
                Assert.Equal (HttpMethod.Get, second.Method)
                Assert.Equal (Uri SecondUrl, second.RequestUri)
                Assert.Empty (headerValuesOf ApiKeyHeader second)
                // The server of the other host may require it as well
                Assert.Equal<string> ([| "1" |], preflightValuesOf second)
            )
        )
    }

[<Theory>]
[<InlineData(HttpStatusCode.TemporaryRedirect)>]
[<InlineData(HttpStatusCode.PermanentRedirect)>]
let ``A 307 and a 308 redirect make the client send the same POST request again without the headers of the caller``
    (statusCode : HttpStatusCode)
    : Task =
    task {
        let struct (handler, connection) = createRedirectingConnection statusCode SecondUrl
        use _ = connection

        do! send connection (createRequestWithApiKey HeroQuery)

        Assert.Collection (
            handler.Requests,
            (fun first ->
                Assert.Equal (HttpMethod.Post, first.Method)
                Assert.Equal<string> ([| ApiKey |], headerValuesOf ApiKeyHeader first)
            ),
            (fun second ->
                Assert.Equal (HttpMethod.Post, second.Method)
                Assert.Equal (Uri SecondUrl, second.RequestUri)
                Assert.Contains (HeroQuery, second.Parts[MultipartRequestParts.Operations], StringComparison.Ordinal)
                Assert.Empty (headerValuesOf ApiKeyHeader second)
                // A JSON request carries no preflight header, so it gets none on the way
                Assert.Empty (preflightValuesOf second)
            )
        )
    }

[<Theory>]
[<InlineData(HttpStatusCode.MultipleChoices)>]
[<InlineData(HttpStatusCode.Moved)>]
[<InlineData(HttpStatusCode.Found)>]
[<InlineData(HttpStatusCode.SeeOther)>]
let ``The client does not follow a redirect that would turn its POST request into a GET request``
    (statusCode : HttpStatusCode)
    : Task =
    task {
        let struct (handler, connection) = createRedirectingConnection statusCode SecondUrl
        use _ = connection

        let! error = Assert.ThrowsAsync<HttpRequestException> (fun () -> send connection (createRequestWithApiKey HeroQuery))

        Assert.Equal (Nullable statusCode, error.StatusCode)
        Assert.Single handler.Requests |> ignore
    }

[<Fact>]
let ``The client sends the headers of the caller to the same origin a relative redirect leads to`` () : Task = task {
    let struct (handler, connection) = createRedirectingConnection HttpStatusCode.TemporaryRedirect "/v2/graphql"
    use _ = connection

    do! send connection (createRequestWithApiKey HeroQuery)

    Assert.Collection (
        handler.Requests,
        (fun first -> Assert.Equal (Uri FirstUrl, first.RequestUri)),
        (fun second ->
            Assert.Equal (Uri "http://first.example/v2/graphql", second.RequestUri)
            Assert.Equal<string> ([| ApiKey |], headerValuesOf ApiKeyHeader second)
        )
    )
}

[<Theory>]
// Another port of the same host is another server
[<InlineData(FirstUrl, "http://first.example:8080/graphql")>]
// A subdomain is another host
[<InlineData(FirstUrl, "http://api.first.example/graphql")>]
// Another scheme is another origin, and so is an upgrade to HTTPS: the first request has sent the key in the clear anyway
[<InlineData(FirstUrl, "https://first.example/graphql")>]
// The same link-local address on another interface is another host
[<InlineData("http://[fe80::1%251]/graphql", "http://[fe80::1%252]/graphql")>]
let ``The client does not send the headers of the caller to another origin that looks alike``
    (serverUrl : string, location : string)
    : Task =
    task {
        let struct (handler, connection) = createRedirectingConnection HttpStatusCode.TemporaryRedirect location
        use _ = connection
        let request = { createRequestWithApiKey HeroQuery with ServerUrl = serverUrl }

        do! send connection request

        Assert.Collection (
            handler.Requests,
            (fun first -> Assert.Equal<string> ([| ApiKey |], headerValuesOf ApiKeyHeader first)),
            (fun second -> Assert.Empty (headerValuesOf ApiKeyHeader second))
        )
    }

[<Theory>]
[<InlineData("GraphQL-Preflight")>]
[<InlineData("Apollo-Require-Preflight")>]
[<InlineData("X-Apollo-Operation-Name")>]
let ``A CSRF prevention header of the caller reaches another origin without its value`` (name : string) : Task = task {
    let struct (handler, connection) = createRedirectingConnection HttpStatusCode.TemporaryRedirect SecondUrl
    use _ = connection
    let request = { createRequestWithApiKey HeroQuery with HttpHeaders = [| name, ApiKey |] }

    do! send connection request

    Assert.Collection (
        handler.Requests,
        (fun first -> Assert.Equal<string> ([| ApiKey |], headerValuesOf name first)),
        (fun second -> Assert.Equal<string> ([| "1" |], headerValuesOf name second))
    )
}

[<Fact>]
let ``The client sends the preflight header and the file of an upload to the server of another host a redirect leads to`` () : Task = task {
    let struct (handler, connection) = createRedirectingConnection HttpStatusCode.TemporaryRedirect SecondUrl
    use _ = connection
    use upload = createUpload ()
    let request = { createRequestWithApiKey UploadMutation with Variables = [| "file", box upload |] }

    use! _ = GraphQLClient.sendMultipartRequestAsync CancellationToken.None connection request

    Assert.Collection (
        handler.Requests,
        (fun first ->
            Assert.Equal<string> ([| ApiKey |], headerValuesOf ApiKeyHeader first)
            Assert.Equal<string> ([| "1" |], preflightValuesOf first)
        ),
        (fun second ->
            Assert.Equal (Uri SecondUrl, second.RequestUri)
            Assert.Empty (headerValuesOf ApiKeyHeader second)
            Assert.Equal<string> ([| "1" |], preflightValuesOf second)
            Assert.Contains (FileContent, second.Parts.Values)
        )
    )
}

[<Fact>]
let ``The client does not follow a redirect from HTTPS to HTTP`` () : Task = task {
    let struct (handler, connection) = createRedirectingConnection HttpStatusCode.TemporaryRedirect FirstUrl
    use _ = connection
    let request = { createRequestWithApiKey HeroQuery with ServerUrl = "https://first.example/graphql" }

    let! error = Assert.ThrowsAsync<HttpRequestException> (fun () -> send connection request)

    Assert.Equal (Nullable HttpStatusCode.TemporaryRedirect, error.StatusCode)
    Assert.Single handler.Requests |> ignore
}

[<Fact>]
let ``The client does not follow a redirect to an address that is not an HTTP one`` () : Task = task {
    let struct (handler, connection) =
        createRedirectingConnection HttpStatusCode.TemporaryRedirect "ftp://first.example/graphql"
    use _ = connection

    let! error = Assert.ThrowsAsync<HttpRequestException> (fun () -> send connection (createRequestWithApiKey HeroQuery))

    Assert.Equal (Nullable HttpStatusCode.TemporaryRedirect, error.StatusCode)
    Assert.Single handler.Requests |> ignore
}

[<Fact>]
let ``The client gives up on a request after the fifty redirects of an HttpClient`` () : Task = task {
    let handler = new RecordingMessageHandler (EmptyResponse)
    // The redirect leads back to the request itself
    handler.Redirect <- fun _ -> ValueSome struct (HttpStatusCode.TemporaryRedirect, Uri FirstUrl)
    use connection = createConnection handler

    let! error = Assert.ThrowsAsync<HttpRequestException> (fun () -> send connection (createRequestWithApiKey HeroQuery))

    Assert.Equal (Nullable HttpStatusCode.TemporaryRedirect, error.StatusCode)
    Assert.Equal (RequestsOfEndlessRedirect, handler.Requests.Count)
}

[<Fact>]
let ``The client leaves the redirects of an HttpClient of the caller to it`` () : Task = task {
    let handler = new RecordingMessageHandler (EmptyResponse)
    handler.Redirect <- fun _ -> ValueSome struct (HttpStatusCode.TemporaryRedirect, Uri SecondUrl)
    // This handler returns a redirect, as one with AllowAutoRedirect = false does
    use connection = new GraphQLClientConnection (new HttpClient (handler), true)

    let! error = Assert.ThrowsAsync<HttpRequestException> (fun () -> send connection (createRequestWithApiKey HeroQuery))

    Assert.Equal (Nullable HttpStatusCode.TemporaryRedirect, error.StatusCode)
    Assert.Single handler.Requests |> ignore
}

/// <summary>
/// Starts a server that answers every request with the delegate, on a free port of the loopback address. Every server of a
/// test has a port of its own, so a redirect from one of them to another leads to another origin.
/// </summary>
let private startServer (respond : HttpContext -> Task) = task {
    let builder = WebApplication.CreateSlimBuilder ()
    builder.WebHost.UseUrls "http://127.0.0.1:0" |> ignore
    let app = builder.Build ()
    app.Run (RequestDelegate respond)
    do! app.StartAsync ()
    return struct (app, Uri (Seq.exactlyOne app.Urls))
}

[<Fact>]
let ``The connection of a client keeps the headers of the caller from the server a real redirect leads to`` () : Task = task {
    // The values of the API key header that each of the servers has received, request by request
    let firstKeys = ResizeArray<string> ()
    let secondKeys = ResizeArray<string> ()
    let secondBody = ref ""
    let! struct (second, secondUrl) =
        startServer (fun context -> task {
            secondKeys.Add (string context.Request.Headers[ApiKeyHeader])
            use reader = new StreamReader (context.Request.Body)
            let! body = reader.ReadToEndAsync ()
            secondBody.Value <- body
            do! context.Response.WriteAsync (EmptyResponse, Encoding.UTF8)
        })
    use _ = second
    let! struct (first, firstUrl) =
        startServer (fun context ->
            firstKeys.Add (string context.Request.Headers[ApiKeyHeader])
            // A relative redirect to another path of this server, and from there to the other one
            let location = if context.Request.Path = PathString "/graphql" then "/moved" else secondUrl.ToString ()
            context.Response.Redirect (location, permanent = false, preserveMethod = true)
            Task.CompletedTask
        )
    use _ = first
    // The connection that the client creates for itself, as the type provider does
    use connection = new GraphQLClientConnection ()
    let request = { createRequestWithApiKey HeroQuery with ServerUrl = Uri(firstUrl, "graphql").ToString () }

    use! response = GraphQLClient.sendRequestAsync CancellationToken.None connection request

    Assert.Equal (HttpStatusCode.OK, response.StatusCode)
    Assert.Equal<string> ([| ApiKey; ApiKey |], firstKeys)
    Assert.Equal<string> ([| "" |], secondKeys)
    Assert.Contains (HeroQuery, secondBody.Value, StringComparison.Ordinal)
}

/// Starts a server that reads every request with the delegate and redirects it to another server, which reads it too. What the
/// two of them have read is in the order of the requests.
let private startRedirectingServer (read : HttpContext -> Task<'Value>) = task {
    let received = ResizeArray<'Value> ()
    let! struct (destination, destinationUrl) =
        startServer (fun context -> task {
            let! value = read context
            received.Add value
            do! context.Response.WriteAsync (EmptyResponse, Encoding.UTF8)
        })
    let! struct (server, serverUrl) =
        startServer (fun context -> task {
            let! value = read context
            received.Add value
            context.Response.Redirect (destinationUrl.ToString (), permanent = false, preserveMethod = true)
        })
    return struct {| Server = server; ServerUrl = serverUrl; Destination = destination; Received = received |}
}

[<Fact>]
let ``The connection of a client sends the file of an upload again to the server a real redirect leads to`` () : Task = task {
    let! servers =
        startRedirectingServer (fun context -> task {
            let! form = context.Request.ReadFormAsync ()
            use reader = new StreamReader (form.Files |> Seq.exactlyOne |> _.OpenReadStream())
            return! reader.ReadToEndAsync ()
        })
    use _ = servers.Server
    use _ = servers.Destination
    use connection = new GraphQLClientConnection ()
    use upload = createUpload ()
    let request = {
        createRequestWithApiKey UploadMutation with
            ServerUrl = servers.ServerUrl.ToString ()
            Variables = [| "file", box upload |]
    }

    use! response = GraphQLClient.sendMultipartRequestAsync CancellationToken.None connection request

    Assert.Equal (HttpStatusCode.OK, response.StatusCode)
    Assert.Equal<string> ([| FileContent; FileContent |], servers.Received)
}

[<Fact>]
let ``The connection of a client keeps a header that the caller adds to the body from the server a real redirect leads to`` () : Task = task {
    let! servers =
        startRedirectingServer (fun context -> task {
            use reader = new StreamReader (context.Request.Body)
            let! body = reader.ReadToEndAsync ()
            return struct (string context.Request.Headers[ApiKeyHeader], context.Request.ContentType, body)
        })
    use _ = servers.Server
    use _ = servers.Destination
    use connection = new GraphQLClientConnection ()
    use content = new StringContent (HeroQuery, Encoding.UTF8, MediaTypeNames.Text.Plain)
    let contentType = content.Headers.ContentType.ToString ()
    content.Headers.Add (ApiKeyHeader, ApiKey)
    use request = new HttpRequestMessage (HttpMethod.Post, servers.ServerUrl, Content = content)

    use! response = connection.Invoker.SendAsync (request, CancellationToken.None)

    Assert.Equal (HttpStatusCode.OK, response.StatusCode)
    Assert.Equal<struct (string * string * string)> (
        [| struct (ApiKey, contentType, HeroQuery); struct ("", contentType, HeroQuery) |],
        servers.Received
    )
}

[<Fact>]
let ``The client does not take the credentials of an HttpClient of the caller to the server a redirect leads to`` () : Task = task {
    // The Authorization header of each request that has reached the server the redirect leads to
    let authorizations = ResizeArray<string> ()
    let! struct (destination, destinationUrl) =
        startServer (fun context ->
            authorizations.Add (string context.Request.Headers.Authorization)
            context.Response.StatusCode <- StatusCodes.Status401Unauthorized
            context.Response.Headers.Append (HeaderNames.WWWAuthenticate, "Basic realm=\"destination\"")
            Task.CompletedTask
        )
    use _ = destination
    let! struct (server, serverUrl) =
        startServer (fun context ->
            context.Response.Redirect (destinationUrl.ToString (), permanent = false, preserveMethod = true)
            Task.CompletedTask
        )
    use _ = server
    // Credentials set without a scope answer the challenge of any server that the handler sends a request to
    let handler =
        new HttpClientHandler (AllowAutoRedirect = false, Credentials = NetworkCredential ("user", "password"))
    use connection = new GraphQLClientConnection (new HttpClient (handler), true)
    let request = { createRequestWithApiKey HeroQuery with ServerUrl = serverUrl.ToString () }

    let! error = Assert.ThrowsAsync<HttpRequestException> (fun () -> send connection request)

    Assert.Empty authorizations
    Assert.Equal (Nullable HttpStatusCode.TemporaryRedirect, error.StatusCode)
}
