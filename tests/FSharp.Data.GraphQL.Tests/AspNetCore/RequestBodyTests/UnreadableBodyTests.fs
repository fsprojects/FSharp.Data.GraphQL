module FSharp.Data.GraphQL.Tests.AspNetCore.RequestBodyTests.UnreadableBodyTests

open System
open System.Net.Mime
open System.Text.Json
open System.Threading.Tasks
open Microsoft.AspNetCore.Http
open Microsoft.AspNetCore.RequestDecompression
open Microsoft.Extensions.DependencyInjection
open Xunit

open FSharp.Data.GraphQL.Server.AspNetCore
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
    |> assertProblem StatusCodes.Status400BadRequest RequestBody.InvalidJsonTitle
}

[<Fact>]
let ``Multipart request without a boundary is answered with 400`` () : Task = task {
    let! response = postTextAsync MediaTypeNames.Multipart.FormData (multipartBody (clientStyleParts ValidMap))

    response
    |> assertProblem StatusCodes.Status400BadRequest RequestBody.UnreadableBodyTitle
    response |> assertDoesNotEcho Marker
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
