module FSharp.Data.GraphQL.Tests.AspNetCore.RequestBodyTests.LimitTests

open System
open System.Net.Mime
open System.Text.Json
open System.Threading.Tasks
open Microsoft.AspNetCore.Http
open Microsoft.AspNetCore.Http.Features
open Microsoft.AspNetCore.WebUtilities
open Microsoft.Net.Http.Headers
open Xunit

open FSharp.Data.GraphQL.Server.AspNetCore
open FSharp.Data.GraphQL.Tests.AspNetCore.RequestBodyTests.Common
open FSharp.Data.GraphQL.Tests.AspNetCore.RequestHandlerHelpers

[<Fact>]
let ``Multipart request over the form body length limit is answered with 413`` () : Task = task {
    let body = bodyStream (multipartBody (clientStyleParts ValidMap))

    let! response = postAsync MultipartContentType body (setFormOptions (FormOptions (MultipartBodyLengthLimit = 16L)))

    response
    |> assertProblem StatusCodes.Status413PayloadTooLarge RequestBody.BodyTooLargeTitle
    response |> assertDoesNotEcho Marker
}

[<Fact>]
let ``Multipart request over the form value count limit is answered with 413`` () : Task = task {
    let body = bodyStream (multipartBody (clientStyleParts ValidMap))

    let! response = postAsync MultipartContentType body (setFormOptions (FormOptions (ValueCountLimit = 1)))

    response
    |> assertProblem StatusCodes.Status413PayloadTooLarge RequestBody.BodyTooLargeTitle
}

/// Sends a URL-encoded body that breaks a limit of the form options, and asserts that it is answered with 413 without repeating the
/// marker. The reader of such a form reports each limit with an exception of the type it reports a malformed body with, so only
/// the message tells them apart, and the message of every limit must be recognized
let private assertUrlEncodedOverLimit (body : string) (options : FormOptions) : Task = task {
    let! response = postAsync MediaTypeNames.Application.FormUrlEncoded (bodyStream body) (setFormOptions options)

    response
    |> assertProblem StatusCodes.Status413PayloadTooLarge RequestBody.BodyTooLargeTitle
    response |> assertDoesNotEcho Marker
}

[<Fact>]
let ``URL-encoded request over the form value count limit is answered with 413`` () : Task =
    let body =
        String.Join (
            "&",
            urlEncodedField RequestBody.OperationsField ValidOperations,
            urlEncodedField RequestBody.MapField Marker
        )

    assertUrlEncodedOverLimit body (FormOptions (ValueCountLimit = 1))

[<Fact>]
let ``URL-encoded request with a field name over the form key length limit is answered with 413`` () : Task =
    assertUrlEncodedOverLimit (urlEncodedField Marker ValidOperations) (FormOptions (KeyLengthLimit = Marker.Length - 1))

[<Fact>]
let ``URL-encoded request with a field value over the form value length limit is answered with 413`` () : Task =
    assertUrlEncodedOverLimit
        (urlEncodedField RequestBody.OperationsField Marker)
        (FormOptions (ValueLengthLimit = Marker.Length - 1))

[<Fact>]
let ``URL-encoded request with a text over the form key and value length limits is answered with 413`` () : Task =
    // The reader cannot tell a key from a value in a text without the equals sign, and names both limits in its message
    let options = FormOptions (KeyLengthLimit = Marker.Length, ValueLengthLimit = Marker.Length)

    assertUrlEncodedOverLimit (String.replicate 3 Marker) options

/// A multipart body of the operations alone, delimited by the given boundary
let private operationsBodyWith (boundary : string) =
    $"--%s{boundary}\r\n{HeaderNames.ContentDisposition}: form-data; name=\"{RequestBody.OperationsField}\"\r\n\r\n%s{ValidOperations}\r\n--%s{boundary}--\r\n"

[<Fact>]
let ``Multipart request with a boundary over the form boundary length limit is answered with 400`` () : Task = task {
    // The limit is on a parameter of the Content-Type header, not on the size of the body
    let boundary = String ('b', 200)
    let contentType = $"{MediaTypeNames.Multipart.FormData}; boundary=%s{boundary}"

    let! response = postTextAsync contentType (operationsBodyWith boundary)

    response
    |> assertProblem StatusCodes.Status400BadRequest RequestBody.UnreadableBodyTitle
}

[<Fact>]
let ``Multipart request with a boundary longer than the buffer of the form reader is answered with 400`` () : Task = task {
    // A boundary length limit raised above the buffer of the multipart reader lets through a boundary that the reader
    // then refuses with an exception repeating the boundary
    let boundary = String.replicate 300 Marker
    let contentType = $"{MediaTypeNames.Multipart.FormData}; boundary=%s{boundary}"
    let body = bodyStream (operationsBodyWith boundary)

    let! response = postAsync contentType body (setFormOptions (FormOptions (MultipartBoundaryLengthLimit = 10_000)))

    response
    |> assertProblem StatusCodes.Status400BadRequest RequestBody.UnreadableBodyTitle
    response |> assertDoesNotEcho Marker
}

[<Fact>]
let ``Multipart request with text after a delimiter on its line is answered with 400`` () : Task = task {
    // The form reader limits the rest of a delimiter line to 100 characters, which is no limit on the size of the body
    let body =
        String.Concat (formPart RequestBody.OperationsField ValidOperations, $"--%s{Boundary}%s{String ('x', 200)}\r\n", closingBoundary)

    let! response = postTextAsync MultipartContentType body

    response
    |> assertProblem StatusCodes.Status400BadRequest RequestBody.UnreadableBodyTitle
}

/// Sends the operations and a part with headers of the given total length, over the given limit for them
let private postPartHeadersAsync (headersLengthLimit : int) (headerLines : string array) : Task<WrittenResponse> =
    let body =
        multipartBody [|
            formPart RequestBody.OperationsField ValidOperations
            $"--%s{Boundary}\r\n%s{String.Concat headerLines}\r\ncontent\r\n"
        |]

    postAsync MultipartContentType (bodyStream body) (setFormOptions (FormOptions (MultipartHeadersLengthLimit = headersLengthLimit)))

/// One header line over the limit, or lines within it that are over it together. The form reader reports them as headers
/// over their length limit, or, when what is left of the limit is smaller than its buffer, as a line over a length limit
[<Theory>]
[<InlineData(200, 1)>]
[<InlineData(200, 3)>]
[<InlineData(MultipartReader.DefaultHeadersLengthLimit, 1)>]
[<InlineData(MultipartReader.DefaultHeadersLengthLimit, 8)>]
let ``Multipart request with part headers over the form headers length limit is answered with 413``
    (headersLengthLimit : int, lineCount : int)
    : Task =
    task {
        let headerValue = String ('x', headersLengthLimit / lineCount)
        let headerLines = Array.init lineCount (fun line -> $"X-Long-%i{line}: %s{headerValue}\r\n")

        let! response = postPartHeadersAsync headersLengthLimit headerLines

        response
        |> assertProblem StatusCodes.Status413PayloadTooLarge RequestBody.BodyTooLargeTitle
        response |> assertDoesNotEcho headerValue
    }

[<Fact>]
let ``Multipart request with a part with headers over the form headers count limit is answered with 413`` () : Task = task {
    let body =
        multipartBody [|
            formPart RequestBody.OperationsField ValidOperations
            $"--%s{Boundary}\r\nX-First: 1\r\nX-Second: %s{Marker}\r\n\r\ncontent\r\n"
        |]

    let! response = postAsync MultipartContentType (bodyStream body) (setFormOptions (FormOptions (MultipartHeadersCountLimit = 1)))

    response
    |> assertProblem StatusCodes.Status413PayloadTooLarge RequestBody.BodyTooLargeTitle
    response |> assertDoesNotEcho Marker
}

/// The form reader says the same of a header line when 100 characters are left of the limit as of text after a delimiter, which it
/// limits to 100 characters and which is about a malformed request, so nothing tells the two apart
[<Fact>]
let ``Multipart request with a part header over a headers length limit of 100 is answered with 400`` () : Task = task {
    let! response = postPartHeadersAsync 100 [| $"X-Long: %s{String ('x', 200)}\r\n" |]

    response
    |> assertProblem StatusCodes.Status400BadRequest RequestBody.UnreadableBodyTitle
}

[<Fact>]
let ``Multipart request with a malformed part header reading like a limit message is answered with 400`` () : Task = task {
    // The form reader quotes a malformed header line, so text of the client must not decide the status code
    let body =
        multipartBody [|
            formPart RequestBody.OperationsField ValidOperations
            $"--%s{Boundary}\r\nx limit 1 exceeded.\r\n\r\ncontent\r\n"
        |]

    let! response = postTextAsync MultipartContentType body

    response
    |> assertProblem StatusCodes.Status400BadRequest RequestBody.UnreadableBodyTitle
}

[<Fact>]
let ``Multipart request over the form buffer limit is answered with 413 when bound directly`` () : Task = task {
    // The request handler buffers a body without a limit before it binds it, so the buffer limit of the form options
    // only applies when an application binds the body itself
    let body = forwardOnlyBodyStream (multipartBody (clientStyleParts ValidMap))
    let options = FormOptions (BufferBody = true, BufferBodyLengthLimit = 100L)
    let struct (_, ctx, cleanup) = createPostHandler MultipartContentType body (setFormOptions options)
    use _ = cleanup

    match! ctx.TryBindJsonAsync<JsonElement> "{}" with
    | Ok _ -> fail "Expected the body over the buffer limit not to be bound, but it was"
    | Error result ->
        let! response = executeOutcome ctx (Error result)
        response
        |> assertProblem StatusCodes.Status413PayloadTooLarge RequestBody.BodyTooLargeTitle
        response |> assertDoesNotEcho Marker
}

[<Theory>]
[<InlineData(MediaTypeNames.Application.Json)>]
[<InlineData(MultipartContentType)>]
let ``Request body over the server body size limit is answered with 413`` (contentType : string) : Task = task {
    // Kestrel reports a body over MaxRequestBodySize by throwing BadHttpRequestException from the body stream
    let error =
        BadHttpRequestException ("Request body too large. The max request body size is 16 bytes.", StatusCodes.Status413PayloadTooLarge)

    let! response = postAsync contentType (rejectedBody error) ignore

    response
    |> assertProblem StatusCodes.Status413PayloadTooLarge RequestBody.BodyTooLargeTitle
}
