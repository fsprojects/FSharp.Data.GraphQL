module FSharp.Data.GraphQL.Tests.AspNetCore.RequestBodyTests.UnreadableBodyTests

open System
open System.IO
open System.Net.Mime
open System.Text
open System.Text.Json
open System.Threading
open System.Threading.Tasks
open Microsoft.AspNetCore.Http
open Microsoft.AspNetCore.Http.Features
open Microsoft.AspNetCore.RequestDecompression
open Microsoft.Extensions.DependencyInjection
open Microsoft.Net.Http.Headers
open Xunit

open FSharp.Data.GraphQL.Server.AspNetCore
open FSharp.Data.GraphQL.Tests.AspNetCore
open FSharp.Data.GraphQL.Tests.AspNetCore.RequestBodyTests.Common
open FSharp.Data.GraphQL.Tests.AspNetCore.RequestHandlerHelpers

[<Theory>]
[<InlineData(false)>]
[<InlineData(true)>]
let ``Multipart request without any part is answered with 400`` (readByOtherMiddleware : bool) : Task = task {
    let! response =
        postAsync MultipartContentType (forwardOnlyBodyStream (multipartBody [||])) (fun ctx ->
            if readByOtherMiddleware then
                Assert.Empty ctx.Request.Form
        )

    response
    |> assertProblem StatusCodes.Status400BadRequest RequestBody.InvalidMultipartTitle
}

[<Fact>]
let ``Multipart request without an operations part is answered with 400`` () : Task = task {
    let body = multipartBody [| formPart RequestBody.MapField ValidMap; filePart "0" "notes.txt" Marker |]

    let! response = postTextAsync MultipartContentType body

    response
    |> assertProblem StatusCodes.Status400BadRequest RequestBody.InvalidMultipartTitle
    Assert.Contains ($"'%s{RequestBody.OperationsField}'", problemDetail response, StringComparison.Ordinal)
    response |> assertDoesNotEcho Marker
}

[<Fact>]
let ``Multipart request without a boundary is answered with 400`` () : Task = task {
    let! response = postTextAsync MediaTypeNames.Multipart.FormData (multipartBody (clientStyleParts ValidMap))

    response
    |> assertProblem StatusCodes.Status400BadRequest RequestBody.UnreadableBodyTitle
    response |> assertDoesNotEcho Marker
}

[<Fact>]
let ``Multipart request with a boundary the body does not use is answered with 400`` () : Task = task {
    let contentType = $"{MediaTypeNames.Multipart.FormData}; boundary=another-boundary"

    let! response = postTextAsync contentType (multipartBody (clientStyleParts ValidMap))

    response
    |> assertProblem StatusCodes.Status400BadRequest RequestBody.UnreadableBodyTitle
    Assert.Equal (RequestForm.UnexpectedEndOfMultipartBodyDetail, problemDetail response)
    response |> assertDoesNotEcho Marker
}

[<Fact>]
let ``Truncated multipart request is answered with 400`` () : Task = task {
    let body = multipartBody (clientStyleParts ValidMap)
    let truncatedBody = body.Substring (0, body.Length - closingBoundary.Length - 4)

    let! response = postTextAsync MultipartContentType truncatedBody

    response
    |> assertProblem StatusCodes.Status400BadRequest RequestBody.UnreadableBodyTitle
    Assert.Equal (RequestForm.UnexpectedEndOfMultipartBodyDetail, problemDetail response)
    response |> assertDoesNotEcho Marker
}

// The platform refuses UTF-7, as it is insecure, instead of reading it as UTF-8, as it does with a character set it does not know

[<Fact>]
let ``URL-encoded request that declares UTF-7 is answered with 400`` () : Task = task {
    let contentType = $"{MediaTypeNames.Application.FormUrlEncoded}; charset=utf-7"

    let! response = postTextAsync contentType (urlEncodedField RequestBody.OperationsField ValidOperations)

    response
    |> assertProblem StatusCodes.Status400BadRequest RequestBody.UnreadableBodyTitle
}

[<Fact>]
let ``Multipart request with a field that declares UTF-7 is answered with 400`` () : Task = task {
    let operationsInUtf7 =
        $"--%s{Boundary}\r\n{HeaderNames.ContentDisposition}: form-data; name=\"{RequestBody.OperationsField}\"\r\n"
        + $"{HeaderNames.ContentType}: {MediaTypeNames.Application.Json}; charset=utf-7\r\n\r\n%s{ValidOperations}\r\n"

    let! response = postTextAsync MultipartContentType (multipartBody [| operationsInUtf7 |])

    response
    |> assertProblem StatusCodes.Status400BadRequest RequestBody.UnreadableBodyTitle
}

/// <summary>
/// Replaces the body with the stream that decompresses it, as the request decompression middleware of ASP.NET Core does
/// </summary>
let private decompress (contentEncoding : string) (ctx : HttpContext) =
    use services =
        ServiceCollection().AddLogging().AddRequestDecompression().BuildServiceProvider()
    let provider = services.GetRequiredService<IRequestDecompressionProvider>()

    ctx.Request.Headers.ContentEncoding <- contentEncoding
    ctx.Request.Body <- nonNull (provider.GetDecompressionStream ctx)

[<Theory>]
[<InlineData("br", MediaTypeNames.Application.Json)>]
[<InlineData("br", MultipartContentType)>]
[<InlineData("deflate", MediaTypeNames.Application.Json)>]
[<InlineData("deflate", MultipartContentType)>]
[<InlineData("gzip", MediaTypeNames.Application.Json)>]
[<InlineData("gzip", MultipartContentType)>]
let ``Body that is not compressed the way it declares is answered with 400`` (contentEncoding : string, contentType : string) : Task = task {
    // The handler meets the problem when it checks whether there is a body
    let! response = postAsync contentType (forwardOnlyBodyStream ValidOperations) (decompress contentEncoding)

    response
    |> assertProblem StatusCodes.Status400BadRequest RequestBody.UnreadableBodyTitle

    // An application that binds the body itself meets it when the body is deserialized
    let struct (_, ctx, cleanup) =
        createPostHandler contentType (forwardOnlyBodyStream ValidOperations) (decompress contentEncoding)
    use _ = cleanup

    match! ctx.TryBindJsonAsync<JsonElement> "{}" with
    | Ok value -> fail $"Expected the body not to be bound, but got %A{value}"
    | Error result ->
        let! response = executeOutcome ctx (Error result)
        response
        |> assertProblem StatusCodes.Status400BadRequest RequestBody.UnreadableBodyTitle
}

[<Theory>]
[<InlineData(MediaTypeNames.Application.Json)>]
[<InlineData(MultipartContentType)>]
let ``Request body that ends before its declared length is answered with 400`` (contentType : string) : Task = task {
    // Kestrel reports a body shorter than its Content-Length by throwing BadHttpRequestException from the body stream
    let error =
        BadHttpRequestException ("Unexpected end of request content.", StatusCodes.Status400BadRequest)

    let! response = postAsync contentType (rejectedBody error) ignore

    response
    |> assertProblem StatusCodes.Status400BadRequest RequestBody.UnreadableBodyTitle
}

/// <summary>
/// Tells whether a result is a problem details response with status 400, such as the ones that <see cref="RequestBody"/> builds
/// </summary>
let private isBadRequest (result : IResult) =
    match result with
    | :? HttpResults.ProblemHttpResult as problem -> problem.StatusCode = StatusCodes.Status400BadRequest
    | _ -> false

/// What marks the exception of the form reader for a body that ends too early as a problem with the request is its message,
/// so every point where a client can stop sending must be recognized by it
[<Fact>]
let ``Multipart request truncated anywhere is answered with 400 or read as it is`` () : Task = task {
    let content = Encoding.UTF8.GetBytes (multipartBody (clientStyleParts ValidMap))
    let unexpected = ResizeArray<string> ()

    for length in 0 .. content.Length do
        use responseFeature = new CompletingResponseFeature ()
        let ctx = DefaultHttpContext ()
        ctx.Features.Set<IHttpResponseFeature> responseFeature
        ctx.Request.ContentType <- MultipartContentType
        ctx.Request.Body <- new ForwardOnlyRequestBody (content[0 .. length - 1])

        try
            match! RequestForm.readFormAsync CancellationToken.None ctx.Request with
            | Ok _ -> ()
            | Error result when isBadRequest result -> ()
            | Error result -> unexpected.Add $"Truncated to %i{length} of %i{content.Length} bytes, answered with %A{result}"
        with ex ->
            unexpected.Add $"Truncated to %i{length} of %i{content.Length} bytes, threw %s{ex.GetType().FullName}: %s{ex.Message}"

    Assert.Empty unexpected
}

[<Fact>]
let ``Multipart request with a malformed part header quotes at most a short excerpt of it`` () : Task = task {
    // The multipart reader repeats a header line without a colon in the message of the exception it throws
    let longHeaderLine = String.replicate 100 Marker
    let body =
        multipartBody [|
            formPart RequestBody.OperationsField ValidOperations
            $"--%s{Boundary}\r\n%s{longHeaderLine}\r\n\r\ncontent\r\n"
        |]

    let! response = postTextAsync MultipartContentType body

    response
    |> assertProblem StatusCodes.Status400BadRequest RequestBody.UnreadableBodyTitle
    response |> assertDoesNotEcho longHeaderLine

    // The excerpt, followed by the ellipsis that marks it as cut
    let detail = problemDetail response
    Assert.Contains (Marker, detail, StringComparison.Ordinal)
    Assert.InRange (detail.Length, Marker.Length, RequestBody.MaxQuotedReasonLength + "...".Length)
}
