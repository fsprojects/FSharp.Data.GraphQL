/// The requests that the tests of the HTTP requests of the client send, and what these requests carry
module internal FSharp.Data.GraphQL.IntegrationTests.ClientRequests

open System.Net.Mime
open System.Text

open FSharp.Data.GraphQL

[<Literal>]
let ServerUrl = "http://localhost/graphql"

[<Literal>]
let UploadMutation = "mutation ($file: File!) { singleUpload(file: $file) { contentAsText } }"

[<Literal>]
let FileContent = "Hello, CSRF prevention!"

/// The client of these tests does not read the response
[<Literal>]
let EmptyResponse = """{"data":{}}"""

/// A header with which a caller authenticates itself to a server, and its value
[<Literal>]
let ApiKeyHeader = "X-Api-Key"

[<Literal>]
let ApiKey = "secret"

/// The values of the header that the request carried
let headerValuesOf (name : string) (request : RecordedRequest) : string seq =
    match request.Headers.TryGetValues name with
    | true, values -> values
    | false, _ -> Seq.empty

/// The values of the preflight header that the request carried
let preflightValuesOf (request : RecordedRequest) : string seq =
    headerValuesOf CsrfPreventionHeaders.GraphQLPreflight request

let createRequest (query : string) (variables : (string * obj)[]) = {
    ServerUrl = ServerUrl
    HttpHeaders = Seq.empty
    OperationName = None
    Query = query
    Variables = variables
}

let createUpload () =
    new Upload (Encoding.UTF8.GetBytes FileContent, "hello.txt", "hello", MediaTypeNames.Text.Plain)
