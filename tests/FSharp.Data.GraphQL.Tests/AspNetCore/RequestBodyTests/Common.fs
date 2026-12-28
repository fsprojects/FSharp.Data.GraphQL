/// Helpers of the tests of how the request handler reads the body of a request
module internal FSharp.Data.GraphQL.Tests.AspNetCore.RequestBodyTests.Common

open System
open System.IO
open System.Net.Mime
open System.Text.Json
open System.Threading.Tasks
open Microsoft.AspNetCore.Http
open Microsoft.AspNetCore.Http.Features
open Microsoft.Net.Http.Headers
open Xunit

open FSharp.Data.GraphQL.Server.AspNetCore
open FSharp.Data.GraphQL.Tests.AspNetCore
open FSharp.Data.GraphQL.Tests.AspNetCore.RequestHandlerHelpers

/// Text placed into request bodies that no response may repeat back
[<Literal>]
let Marker = "BODY-MARKER-5f0c2a"

[<Literal>]
let Boundary = "graphql-test-boundary"

[<Literal>]
let MultipartContentType = MediaTypeNames.Multipart.FormData + "; boundary=" + Boundary

[<Literal>]
let ValidOperations = """{"query":"{ hero(id: \"1000\") { id } }"}"""

/// The form field that maps files to the variables they stand for, as the GraphQL multipart request specification names it
[<Literal>]
let MapField = "map"

[<Literal>]
let ValidMap = """{"0":["variables.file"]}"""

/// One form field of a multipart body, terminated by the line break that precedes the next boundary
let formPart (name : string) (value : string) =
    $"--%s{Boundary}\r\n{HeaderNames.ContentDisposition}: form-data; name=\"%s{name}\"\r\n\r\n%s{value}\r\n"

/// One file of a multipart body, terminated by the line break that precedes the next boundary
let filePart (name : string) (fileName : string) (content : string) =
    $"--%s{Boundary}\r\n{HeaderNames.ContentDisposition}: form-data; name=\"%s{name}\"; filename=\"%s{fileName}\"\r\n"
    + $"{HeaderNames.ContentType}: {MediaTypeNames.Text.Plain}\r\n\r\n%s{content}\r\n"

let closingBoundary = $"--%s{Boundary}--\r\n"

/// One field of a URL-encoded form body
let urlEncodedField (name : string) (value : string) = $"%s{name}=%s{Uri.EscapeDataString value}"

let multipartBody (parts : string seq) =
    String.Concat (
        seq {
            yield! parts
            yield closingBoundary
        }
    )

/// The content type and the body of a form request that has the given fields, each a name and a value
let formRequest (multipart : bool) (fields : struct (string * string) array) =
    if multipart then
        let parts =
            fields
            |> Seq.map (fun struct (name, value) -> formPart name value)
        struct (MultipartContentType, multipartBody parts)
    else
        let encodedFields =
            fields
            |> Seq.map (fun struct (name, value) -> urlEncodedField name value)
        struct (MediaTypeNames.Application.FormUrlEncoded, String.Join ("&", encodedFields))

/// The parts of a request that the client of this repository sends: operations, a map keyed by index,
/// and the file named by its upload name rather than by its map key, so the server must not insist on the
/// two matching.
let clientStyleParts (map : string) = [|
    formPart RequestBody.OperationsField ValidOperations
    formPart MapField map
    filePart "3f2b7a90-upload" "notes.txt" Marker
|]

/// <summary>What a client gets, as <see cref="executeOutcome"/> returns it</summary>
type WrittenResponse = (struct {| StatusCode : int; ContentType : string; Body : string |})

let setFormOptions (options : FormOptions) (ctx : HttpContext) = (ctx :?> DefaultHttpContext).FormOptions <- options

/// Creates the default handler of a POST request with the given body, with the HTTP context it runs in and what to dispose once
/// the request is answered
let createPostHandler (contentType : string) (body : Stream) (configureRequest : HttpContext -> unit) =
    let responseFeature = new CompletingResponseFeature ()
    let struct (handler, _, ctx, scope) =
        createHandlerFor<DefaultGraphQLRequestHandler<Root>> (fun ctx ->
            ctx.Features.Set<IHttpResponseFeature> responseFeature
            ctx.Request.Method <- HttpMethods.Post
            ctx.Request.ContentType <- contentType
            ctx.Request.Body <- body

            if body.CanSeek then
                ctx.Request.ContentLength <- body.Length

            configureRequest ctx
        )

    let cleanup = {
        new IDisposable with
            member _.Dispose () =
                (responseFeature :> IDisposable).Dispose ()
                scope.Dispose ()
    }

    struct (handler, ctx, cleanup)

/// Sends a POST request with the given body through the default handler and writes the result it
/// answers with, success or error, into a response the test can inspect.
let postAsync (contentType : string) (body : Stream) (configureRequest : HttpContext -> unit) : Task<WrittenResponse> = task {
    let struct (handler, ctx, cleanup) = createPostHandler contentType body configureRequest
    use _ = cleanup

    let! outcome = task {
        try
            return! handler.HandleAsync ()
        with ex ->
            return failwith $"Expected HandleAsync to answer with a response, but it threw %s{ex.GetType().FullName}: %s{ex.Message}"
    }

    return! executeOutcome ctx outcome
}

let postTextAsync (contentType : string) (body : string) = postAsync contentType (bodyStream body) ignore

let assertStatus (expectedStatus : int) (response : WrittenResponse) =
    if response.StatusCode <> expectedStatus then
        fail $"Expected status %d{expectedStatus}, but the response has status %d{response.StatusCode} and body:\n%s{response.Body}"

/// <summary>Asserts that the response holds the hero that <see cref="ValidOperations"/> asks for</summary>
let assertExecuted (response : WrittenResponse) =
    assertStatus StatusCodes.Status200OK response
    Assert.Contains ("\"1000\"", response.Body, StringComparison.Ordinal)

/// Asserts the response is a problem details document with the given status and title
let assertProblem (expectedStatus : int) (expectedTitle : string) (response : WrittenResponse) =
    assertStatus expectedStatus response

    if response.ContentType <> MediaTypeNames.Application.ProblemJson then
        fail $"Expected a problem details response, but the content type is '%s{response.ContentType}' and the body is:\n%s{response.Body}"

    use document = JsonDocument.Parse response.Body
    let root = document.RootElement
    let title = root.GetProperty("title").GetString()

    if title <> expectedTitle then
        fail $"Expected the problem title '%s{expectedTitle}', but it is '%s{title}' in:\n%s{response.Body}"

    let status = root.GetProperty("status").GetInt32()

    if status <> expectedStatus then
        fail $"Expected the problem status %d{expectedStatus}, but it is %d{status} in:\n%s{response.Body}"

/// The detail of a problem details response
let problemDetail (response : WrittenResponse) : string =
    use document = JsonDocument.Parse response.Body
    document.RootElement.GetProperty("detail").GetString () |> nonNull

let assertDoesNotEcho (text : string) (response : WrittenResponse) =
    if response.Body.Contains (text, StringComparison.Ordinal) then
        fail $"Expected the response not to repeat '%s{text}' from the request body, but it does:\n%s{response.Body}"
