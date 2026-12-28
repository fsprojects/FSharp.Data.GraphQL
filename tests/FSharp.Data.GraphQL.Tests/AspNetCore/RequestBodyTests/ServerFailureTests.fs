module FSharp.Data.GraphQL.Tests.AspNetCore.RequestBodyTests.ServerFailureTests

open System
open System.IO
open System.Net.Mime
open System.Text
open System.Text.Json
open System.Threading.Tasks
open Microsoft.AspNetCore.Http
open Microsoft.AspNetCore.Http.Features
open Xunit

open FSharp.Data.GraphQL.Server.AspNetCore
open FSharp.Data.GraphQL.Tests.AspNetCore
open FSharp.Data.GraphQL.Tests.AspNetCore.RequestBodyTests.Common
open FSharp.Data.GraphQL.Tests.AspNetCore.RequestHandlerHelpers

/// <summary>
/// Sends a POST request as <see cref="postAsync"/> does, for a request that the default handler must not answer, as the
/// failure it meets is of the server and not a problem with the request. Returns the exception the handler throws, and fails
/// with the response the handler gave instead when it throws nothing.
/// </summary>
let private postForExceptionAsync (contentType : string) (body : Stream) : Task<exn> = task {
    let struct (handler, ctx, cleanup) = createPostHandler contentType body ignore
    use _ = cleanup

    let! outcome : Result<Result<IResult, IResult>, exn> = task {
        try
            let! outcome = handler.HandleAsync ()
            return Ok outcome
        with ex ->
            return Error ex
    }

    match outcome with
    | Error ex -> return ex
    | Ok outcome ->
        let! response = executeOutcome ctx outcome
        let answer = $"status %d{response.StatusCode} and body:\n%s{response.Body}"

        return failwith $"Expected HandleAsync to throw the exception of the server failure, but it answered with {answer}"
}

// The form reader reports a body that ends too early with an IOException, and the file system reports a failure of the server
// the same way, such as a full disk under the temporary file that buffers an upload. Only the first is a problem with the
// request. The second must reach the server's own handling and logging, so it must never be answered with 400.

[<Theory>]
[<InlineData(true)>]
[<InlineData(false)>]
let ``Form request whose body fails with an IOException of the server is not answered with 400`` (multipart : bool) : Task = task {
    let error = IOException "There is not enough space on the disk."
    let struct (contentType, body) =
        formRequest multipart [|
            struct (RequestBody.OperationsField, ValidOperations)
            struct (RequestBody.MapField, ValidMap)
        |]
    let content = Encoding.UTF8.GetBytes body
    use failing = new FailingMemoryStream (content, content.Length / 2, error)

    let! thrown = postForExceptionAsync contentType (new ForwardOnlyRequestBody (failing))

    Assert.Same (error, thrown)
}

[<Fact>]
let ``Multipart request that cannot be buffered into a temporary file is not answered with 400`` () : Task = task {
    let error = DirectoryNotFoundException "The temporary directory is missing."
    let content = Encoding.UTF8.GetBytes (multipartBody (clientStyleParts ValidMap))
    use failing = new FailingMemoryStream (content, 1, error)

    let! thrown = postForExceptionAsync MultipartContentType (new ForwardOnlyRequestBody (failing))

    Assert.Same (error, thrown)
}

/// The form reader throws ArgumentOutOfRangeException for a boundary too long for its buffer, which is a problem with the request,
/// and the stream that buffers a file part throws it for a memory threshold below zero, which is a mistake of the server. The
/// request handler buffers the body itself and never lets the form reader buffer a file part, so the body is bound directly.
[<Fact>]
let ``Multipart request that the form options make impossible to buffer is not answered with 400 when bound directly`` () : Task = task {
    let body = forwardOnlyBodyStream (multipartBody (clientStyleParts ValidMap))
    let struct (_, ctx, cleanup) =
        createPostHandler MultipartContentType body (setFormOptions (FormOptions (MemoryBufferThreshold = -1)))
    use _ = cleanup

    let! _ = Assert.ThrowsAsync<ArgumentOutOfRangeException> (fun () -> ctx.TryBindJsonAsync<JsonElement> "{}" :> Task)
    ()
}
