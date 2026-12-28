module FSharp.Data.GraphQL.IntegrationTests.CsrfPreventionTests

open System
open System.Net
open System.Net.Http
open System.Net.Http.Headers
open System.Net.Mime
open System.Text
open System.Threading
open System.Threading.Tasks
open Microsoft.Net.Http.Headers
open Xunit

open FSharp.Data.GraphQL

[<Literal>]
let private ServerUrl = "http://localhost/graphql"

[<Literal>]
let private UploadMutation = "mutation ($file: File!) { singleUpload(file: $file) { contentAsText } }"

[<Literal>]
let private FileContent = "Hello, CSRF prevention!"

/// The client of these tests does not read the response
[<Literal>]
let private EmptyResponse = """{"data":{}}"""

/// A header with which a caller authenticates itself to a server, and its value
[<Literal>]
let private ApiKeyHeader = "X-Api-Key"

[<Literal>]
let private ApiKey = "secret"

let private createRecordingConnection () =
    let handler = new RecordingMessageHandler (EmptyResponse)
    struct (handler, new GraphQLClientConnection (new HttpClient (handler), true))

/// The values of the header that the request carried
let private headerValuesOf (name : string) (request : RecordedRequest) : string seq =
    match request.Headers.TryGetValues name with
    | true, values -> values
    | false, _ -> Seq.empty

/// The values of the preflight header that the request carried
let private preflightValuesOf (request : RecordedRequest) : string seq =
    headerValuesOf CsrfPreventionHeaders.GraphQLPreflight request

let private createRequest (query : string) (variables : (string * obj)[]) = {
    ServerUrl = ServerUrl
    HttpHeaders = Seq.empty
    OperationName = None
    Query = query
    Variables = variables
}

let private createUpload () =
    new Upload (Encoding.UTF8.GetBytes FileContent, "hello.txt", "hello", MediaTypeNames.Text.Plain)

/// Asserts that the client sent at least one request and that each one carried exactly the expected preflight header value
let private assertPreflightSent (expectedValue : string) (handler : RecordingMessageHandler) =
    Assert.NotEmpty handler.Requests
    for request in handler.Requests do
        Assert.Equal<string> ([| expectedValue |], preflightValuesOf request)

[<Fact>]
let ``The client sends no preflight header with a JSON request`` () : Task = task {
    // A browser preflights a JSON request anyway, and a browser-hosted client would need every server to allow the header
    let struct (handler, connection) = createRecordingConnection ()
    use _ = connection

    use! _ =
        GraphQLClient.sendRequestAsync CancellationToken.None connection (createRequest "query { hero { name } }" [||])

    let request = Assert.Single handler.Requests
    Assert.Empty (preflightValuesOf request)
}

[<Fact>]
let ``The client sends the preflight header with a multipart file upload`` () : Task = task {
    let struct (handler, connection) = createRecordingConnection ()
    use _ = connection
    use upload = createUpload ()

    use! _ =
        GraphQLClient.sendMultipartRequestAsync CancellationToken.None connection (createRequest UploadMutation [| "file", box upload |])

    handler |> assertPreflightSent "1"
}

[<Fact>]
let ``The client sends the preflight header with an introspection request`` () : Task = task {
    let struct (handler, connection) = createRecordingConnection ()
    use _ = connection

    use! _ =
        GraphQLClient.sendIntrospectionRequestAsync CancellationToken.None connection ServerUrl Seq.empty

    handler |> assertPreflightSent "1"
}

[<Fact>]
let ``The client keeps a preflight header the caller sets itself`` () : Task = task {
    let struct (handler, connection) = createRecordingConnection ()
    use _ = connection
    let request = {
        createRequest "query { hero { name } }" [||] with
            HttpHeaders = [| CsrfPreventionHeaders.GraphQLPreflight, "custom" |]
    }

    use! _ = GraphQLClient.sendRequestAsync CancellationToken.None connection request

    handler |> assertPreflightSent "custom"
}

[<Fact>]
let ``The client keeps a preflight header the caller sets itself with an introspection request`` () : Task = task {
    let struct (handler, connection) = createRecordingConnection ()
    use _ = connection
    let headers = [| CsrfPreventionHeaders.GraphQLPreflight, "custom" |]

    use! _ = GraphQLClient.sendIntrospectionRequestAsync CancellationToken.None connection ServerUrl headers

    // The GET succeeds, so the client does not fall back to a POST
    let request = Assert.Single handler.Requests
    Assert.Equal (HttpMethod.Get, request.Method)
    Assert.Equal<string> ([| "custom" |], preflightValuesOf request)
}

[<Fact>]
let ``The client reads the headers of an introspection request once for the GET and the POST that repeats it`` () : Task = task {
    // The server answers no GET request, so the client repeats the introspection as a POST
    let handler = new RecordingMessageHandler (EmptyResponse, GetStatusCode = HttpStatusCode.MethodNotAllowed)
    use connection = new GraphQLClientConnection (new HttpClient (handler), true)
    let enumerations = ref 0
    // A sequence that cannot be read twice: it gives its header the first time only
    let headers = seq {
        enumerations.Value <- enumerations.Value + 1
        if enumerations.Value = 1 then
            yield ApiKeyHeader, ApiKey
    }

    use! _ = GraphQLClient.sendIntrospectionRequestAsync CancellationToken.None connection ServerUrl headers

    Assert.Equal (1, enumerations.Value)
    Assert.Equal<HttpMethod> ([| HttpMethod.Get; HttpMethod.Post |], handler.Requests |> Seq.map _.Method)
    for request in handler.Requests do
        Assert.Equal<string> ([| ApiKey |], headerValuesOf ApiKeyHeader request)
}

[<Fact>]
let ``The client leaves a header of a content out of an introspection request`` () : Task = task {
    // The server answers no GET request, so the client repeats the introspection as a POST
    let handler = new RecordingMessageHandler (EmptyResponse, GetStatusCode = HttpStatusCode.MethodNotAllowed)
    use connection = new GraphQLClientConnection (new HttpClient (handler), true)
    let headers = [| HeaderNames.ContentType, MediaTypeNames.Text.Plain; ApiKeyHeader, ApiKey |]

    use! _ = GraphQLClient.sendIntrospectionRequestAsync CancellationToken.None connection ServerUrl headers

    Assert.Equal<HttpMethod> ([| HttpMethod.Get; HttpMethod.Post |], handler.Requests |> Seq.map _.Method)
    for request in handler.Requests do
        Assert.Equal<string> ([| ApiKey |], headerValuesOf ApiKeyHeader request)
}

[<Fact>]
let ``The client keeps a preflight header the caller sets as a default of its HTTP client`` () : Task = task {
    let handler = new RecordingMessageHandler (EmptyResponse)
    let httpClient = new HttpClient (handler)
    httpClient.DefaultRequestHeaders.Add (CsrfPreventionHeaders.GraphQLPreflight, "custom")
    use connection = new GraphQLClientConnection (httpClient, true)
    use upload = createUpload ()

    use! _ = GraphQLClient.sendIntrospectionRequestAsync CancellationToken.None connection ServerUrl Seq.empty
    use! _ =
        GraphQLClient.sendMultipartRequestAsync CancellationToken.None connection (createRequest UploadMutation [| "file", box upload |])

    handler |> assertPreflightSent "custom"
}

[<Fact>]
let ``The client sends no preflight header when its connection turns it off`` () : Task = task {
    let handler = new RecordingMessageHandler (EmptyResponse)
    use connection = new GraphQLClientConnection (new HttpClient (handler), true, SendPreflightHeader = false)
    use upload = createUpload ()
    // The CORS policy of the server may allow this header only
    let headers = [| CsrfPreventionHeaders.ApolloRequirePreflight, "true" |]
    let request = { createRequest UploadMutation [| "file", box upload |] with HttpHeaders = headers }

    use! _ = GraphQLClient.sendIntrospectionRequestAsync CancellationToken.None connection ServerUrl headers
    use! _ = GraphQLClient.sendMultipartRequestAsync CancellationToken.None connection request

    Assert.Equal (2, handler.Requests.Count)
    for request in handler.Requests do
        Assert.Empty (preflightValuesOf request)
}

/// A multipart file upload of the GraphQL multipart request specification, built without the GraphQL client
let private createUploadContent () =
    let content = new MultipartFormDataContent ()
    content.Add (new StringContent ($"""{{"query":"{UploadMutation}","variables":{{"file":"hello"}}}}"""), MultipartRequestParts.Operations)
    content.Add (new StringContent ("""{"0":["variables.file"]}"""), MultipartRequestParts.Map)
    let file = new ByteArrayContent (Encoding.UTF8.GetBytes FileContent)
    file.Headers.ContentType <- System.Net.Http.Headers.MediaTypeHeaderValue MediaTypeNames.Text.Plain
    content.Add (file, "hello", "hello.txt")
    content

[<Fact>]
let ``Server blocks a multipart file upload without a preflight header`` () : Task = task {
    use httpClient = TestHosts.createIntegrationHttpClient ()
    use content = createUploadContent ()

    use! response = httpClient.PostAsync ("/", content)
    let! body = response.Content.ReadAsStringAsync ()

    Assert.Equal (HttpStatusCode.BadRequest, response.StatusCode)
    Assert.Contains ("blocked as a potential Cross-Site Request Forgery (CSRF)", body, StringComparison.Ordinal)
}

[<Fact>]
let ``Server executes a multipart file upload with a preflight header`` () : Task = task {
    use httpClient = TestHosts.createIntegrationHttpClient ()
    use content = createUploadContent ()
    use request = new HttpRequestMessage (HttpMethod.Post, "/", Content = content)
    request.Headers.Add (CsrfPreventionHeaders.GraphQLPreflight, "1")

    use! response = httpClient.SendAsync request
    let! body = response.Content.ReadAsStringAsync ()

    Assert.Equal (HttpStatusCode.OK, response.StatusCode)
    Assert.Contains (FileContent, body, StringComparison.Ordinal)
}

[<Fact>]
let ``Server executes a multipart file upload the GraphQL client sends`` () : Task = task {
    use httpClient = TestHosts.createIntegrationHttpClient ()
    use connection = new GraphQLClientConnection (httpClient)
    use upload = createUpload ()
    let request = {
        createRequest UploadMutation [| "file", box upload |] with
            ServerUrl = TestHosts.integrationServerUrl
    }

    // The client throws on a status code other than success, so a blocked upload fails here
    use! response = GraphQLClient.sendMultipartRequestAsync CancellationToken.None connection request
    let! body = response.Content.ReadAsStringAsync ()

    Assert.Contains (FileContent, body, StringComparison.Ordinal)
}
