module FSharp.Data.GraphQL.IntegrationTests.ClientRedirectTests

open System
open System.Net
open System.Net.Http
open System.Text
open System.Threading
open System.Threading.Tasks
open Microsoft.AspNetCore.Builder
open Microsoft.AspNetCore.Hosting
open Microsoft.AspNetCore.Http
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.IntegrationTests.CsrfPreventionTests

[<Literal>]
let private FirstUrl = "http://first.example/graphql"

[<Literal>]
let private SecondUrl = "http://second.example/graphql"

[<Literal>]
let private HeroQuery = "query { hero { name } }"

/// The requests a client sends for a redirect that leads back to the request itself: the request and the 50 redirects that
/// the client follows
let private RequestsOfEndlessRedirect = 51

/// A connection to a server that answers the request for <see cref="FirstUrl"/> with a redirect to the location
let private createRedirectingConnection (statusCode : HttpStatusCode) (location : string) =
    let handler = new RecordingMessageHandler (EmptyResponse)
    handler.Redirect <-
        fun request ->
            if request.RequestUri = Uri FirstUrl then
                ValueSome struct (statusCode, Uri (location, UriKind.RelativeOrAbsolute))
            else
                ValueNone
    struct (handler, new GraphQLClientConnection (new HttpClient (handler), true))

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

[<Theory>]
[<InlineData(HttpStatusCode.MultipleChoices)>]
[<InlineData(HttpStatusCode.Moved)>]
[<InlineData(HttpStatusCode.Found)>]
[<InlineData(HttpStatusCode.SeeOther)>]
[<InlineData(HttpStatusCode.TemporaryRedirect)>]
[<InlineData(HttpStatusCode.PermanentRedirect)>]
let ``The client does not send the headers of the caller to the server of another host a redirect leads to`` (statusCode : HttpStatusCode) : Task = task {
    let struct (handler, connection) = createRedirectingConnection statusCode SecondUrl
    use _ = connection

    do! send connection (createRequestWithApiKey HeroQuery)

    Assert.Collection (
        handler.Requests,
        (fun first ->
            Assert.Equal (Uri FirstUrl, first.RequestUri)
            Assert.Equal<string> ([| ApiKey |], headerValuesOf ApiKeyHeader first)
        ),
        (fun second ->
            Assert.Equal (Uri SecondUrl, second.RequestUri)
            Assert.Empty (headerValuesOf ApiKeyHeader second)
        )
    )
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
[<InlineData("http://first.example:8080/graphql")>]
// A subdomain is another host
[<InlineData("http://api.first.example/graphql")>]
// Another scheme is another origin, and so is an upgrade to HTTPS: the first request has sent the key in the clear anyway
[<InlineData("https://first.example/graphql")>]
let ``The client does not send the headers of the caller to another origin of the same host`` (location : string) : Task = task {
    let struct (handler, connection) = createRedirectingConnection HttpStatusCode.TemporaryRedirect location
    use _ = connection

    do! send connection (createRequestWithApiKey HeroQuery)

    Assert.Collection (
        handler.Requests,
        (fun first -> Assert.Equal<string> ([| ApiKey |], headerValuesOf ApiKeyHeader first)),
        (fun second ->
            Assert.Equal (Uri location, second.RequestUri)
            Assert.Empty (headerValuesOf ApiKeyHeader second)
        )
    )
}

[<Theory>]
[<InlineData(HttpStatusCode.TemporaryRedirect)>]
[<InlineData(HttpStatusCode.PermanentRedirect)>]
let ``A 307 and a 308 redirect make the client send the same POST request again`` (statusCode : HttpStatusCode) : Task = task {
    let struct (handler, connection) = createRedirectingConnection statusCode SecondUrl
    use _ = connection

    do! send connection (createRequestWithApiKey HeroQuery)

    Assert.Collection (
        handler.Requests,
        (fun first -> Assert.Equal (HttpMethod.Post, first.Method)),
        (fun second ->
            Assert.Equal (HttpMethod.Post, second.Method)
            Assert.Contains (HeroQuery, second.Parts[MultipartRequestParts.Operations], StringComparison.Ordinal)
        )
    )
}

[<Theory>]
[<InlineData(HttpStatusCode.MultipleChoices)>]
[<InlineData(HttpStatusCode.Moved)>]
[<InlineData(HttpStatusCode.Found)>]
[<InlineData(HttpStatusCode.SeeOther)>]
let ``A 300, a 301, a 302 and a 303 redirect make the client send a GET request without a body`` (statusCode : HttpStatusCode) : Task = task {
    let struct (handler, connection) = createRedirectingConnection statusCode SecondUrl
    use _ = connection

    do! send connection (createRequestWithApiKey HeroQuery)

    Assert.Collection (
        handler.Requests,
        (fun first -> Assert.Equal (HttpMethod.Post, first.Method)),
        (fun second ->
            Assert.Equal (HttpMethod.Get, second.Method)
            Assert.Empty second.Parts
        )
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
            // The server of the other host may require it as well, and it carries no secret
            Assert.Equal<string> ([| "1" |], preflightValuesOf second)
            Assert.Contains (FileContent, second.Parts.Values)
        )
    )
}

[<Fact>]
let ``The client does not follow a redirect from HTTPS to HTTP`` () : Task = task {
    let handler = new RecordingMessageHandler (EmptyResponse)
    handler.Redirect <- fun _ -> ValueSome struct (HttpStatusCode.Found, Uri FirstUrl)
    use connection = new GraphQLClientConnection (new HttpClient (handler), true)
    let request = { createRequestWithApiKey HeroQuery with ServerUrl = "https://first.example/graphql" }

    let! error = Assert.ThrowsAsync<HttpRequestException> (fun () -> send connection request)

    Assert.Contains ("302", error.Message, StringComparison.Ordinal)
    Assert.Single handler.Requests |> ignore
}

[<Fact>]
let ``The client does not follow a redirect to an address that is not an HTTP one`` () : Task = task {
    let struct (handler, connection) = createRedirectingConnection HttpStatusCode.Found "ftp://first.example/graphql"
    use _ = connection

    let! error = Assert.ThrowsAsync<HttpRequestException> (fun () -> send connection (createRequestWithApiKey HeroQuery))

    Assert.Contains ("302", error.Message, StringComparison.Ordinal)
    Assert.Single handler.Requests |> ignore
}

[<Fact>]
let ``The client gives up on a request after the fifty redirects of an HttpClient`` () : Task = task {
    // The redirect leads back to the request itself
    let struct (handler, connection) = createRedirectingConnection HttpStatusCode.TemporaryRedirect FirstUrl
    use _ = connection

    let! error = Assert.ThrowsAsync<HttpRequestException> (fun () -> send connection (createRequestWithApiKey HeroQuery))

    Assert.Contains ("307", error.Message, StringComparison.Ordinal)
    Assert.Equal (RequestsOfEndlessRedirect, handler.Requests.Count)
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
let ``The connection of a client does not send the headers of the caller to the server a real redirect leads to`` () : Task = task {
    // The values of the API key header that each of the servers has received
    let firstKeys = ref Array.empty<string>
    let secondKeys = ref Array.empty<string>
    let! struct (second, secondUrl) =
        startServer (fun context ->
            secondKeys.Value <- context.Request.Headers[ApiKeyHeader].ToArray ()
            context.Response.WriteAsync (EmptyResponse, Encoding.UTF8)
        )
    use _ = second
    let! struct (first, firstUrl) =
        startServer (fun context ->
            firstKeys.Value <- context.Request.Headers[ApiKeyHeader].ToArray ()
            context.Response.Redirect (secondUrl.ToString ())
            Task.CompletedTask
        )
    use _ = first
    // The connection that the client creates by itself, as the type provider does
    use connection = new GraphQLClientConnection ()
    let request = { createRequestWithApiKey HeroQuery with ServerUrl = firstUrl.ToString () }

    use! response = GraphQLClient.sendRequestAsync CancellationToken.None connection request

    Assert.Equal (HttpStatusCode.OK, response.StatusCode)
    Assert.Equal<string> ([| ApiKey |], firstKeys.Value)
    Assert.Empty secondKeys.Value
}
