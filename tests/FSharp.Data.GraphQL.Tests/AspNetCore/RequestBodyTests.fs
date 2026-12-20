module FSharp.Data.GraphQL.Tests.AspNetCore.RequestBodyTests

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
open Microsoft.AspNetCore.WebUtilities
open Microsoft.Extensions.DependencyInjection
open Microsoft.Net.Http.Headers
open Xunit

open FSharp.Data.GraphQL.Server.AspNetCore
open FSharp.Data.GraphQL.Tests.AspNetCore.RequestHandlerExtensibilityTests

/// Text placed into request bodies that no response may repeat back
[<Literal>]
let private Marker = "BODY-MARKER-5f0c2a"

[<Literal>]
let private Boundary = "graphql-test-boundary"

[<Literal>]
let private MultipartContentType = MediaTypeNames.Multipart.FormData + "; boundary=" + Boundary

[<Literal>]
let private ValidOperations = """{"query":"{ hero(id: \"1000\") { id } }"}"""

[<Literal>]
let private ValidMap = """{"0":["variables.file"]}"""

/// One form field of a multipart body, terminated by the line break that precedes the next boundary
let private formPart (name : string) (value : string) =
    $"--%s{Boundary}\r\n{HeaderNames.ContentDisposition}: form-data; name=\"%s{name}\"\r\n\r\n%s{value}\r\n"

/// One file of a multipart body, terminated by the line break that precedes the next boundary
let private filePart (name : string) (fileName : string) (content : string) =
    $"--%s{Boundary}\r\n{HeaderNames.ContentDisposition}: form-data; name=\"%s{name}\"; filename=\"%s{fileName}\"\r\n"
    + $"{HeaderNames.ContentType}: {MediaTypeNames.Text.Plain}\r\n\r\n%s{content}\r\n"

let private closingBoundary = $"--%s{Boundary}--\r\n"

/// The character that a byte order mark decodes to, which a request body encodes back to the bytes EF BB BF
let private byteOrderMark = string (char 0xFEFF)

/// One field of a URL-encoded form body
let private urlEncodedField (name : string) (value : string) = $"%s{name}=%s{Uri.EscapeDataString value}"

let private multipartBody (parts : string seq) =
    String.Concat (
        seq {
            yield! parts
            yield closingBoundary
        }
    )

/// The content type and the body of a form request that has the given fields, each a name and a value
let private formRequest (multipart : bool) (fields : struct (string * string) array) =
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
let private clientStyleParts (map : string) = [|
    formPart RequestBody.OperationsField ValidOperations
    formPart RequestBody.MapField map
    filePart "3f2b7a90-upload" "notes.txt" Marker
|]

/// What a result wrote into the HTTP response
type private WrittenResponse = { StatusCode : int; ContentType : string; Body : string }

/// <summary>
/// The response of a request without a server. The server runs the callbacks of a completed response, with which ASP.NET Core
/// deletes the temporary files of the body, and here <see cref="IDisposable.Dispose"/> does.
/// </summary>
type private CompletingResponseFeature () =
    inherit HttpResponseFeature ()

    let callbacks = ResizeArray<struct (Func<obj, Task> * obj)> ()

    override _.OnCompleted (callback, state) = callbacks.Add (struct (callback, state))

    interface IDisposable with
        member _.Dispose () =
            for struct (callback, state) in Seq.rev callbacks do
                callback.Invoke(state).GetAwaiter().GetResult()

/// A request body that reads from the given stream, or from the given content, but can only be read forward, as the body stream
/// of Kestrel, so that the form reader buffers it
type private ForwardOnlyRequestBody (inner : Stream) =
    inherit Stream ()

    new (content : byte array) = new ForwardOnlyRequestBody (new MemoryStream (content))

    override _.CanRead = true
    override _.CanSeek = false
    override _.CanWrite = false
    override _.Length = raise (NotSupportedException ())

    override _.Position
        with get () = raise (NotSupportedException ())
        and set _ = raise (NotSupportedException ())

    override _.Flush () = ()
    override _.Read (buffer : byte[], offset : int, count : int) : int = inner.Read (buffer, offset, count)
    override _.Seek (_ : int64, _ : SeekOrigin) : int64 = raise (NotSupportedException ())
    override _.SetLength (_ : int64) = raise (NotSupportedException ())
    override _.Write (_ : byte[], _ : int, _ : int) = raise (NotSupportedException ())

/// <summary>
/// A stream over the given content that fails with the given error once it was read up to the given offset, as the body of a
/// request does when the server breaks halfway through reading it
/// </summary>
type private FailingMemoryStream (content : byte array, failAfter : int, error : exn) =
    inherit MemoryStream (content)

    override stream.Read (buffer : byte[], offset : int, count : int) : int =
        let position = int stream.Position

        if position >= failAfter then
            raise error

        base.Read (buffer, offset, min count (failAfter - position))

/// <summary>
/// A request body that the server refuses to read, as Kestrel's body stream does once a read breaks a server limit such as
/// <see cref="Microsoft.AspNetCore.Server.Kestrel.Core.KestrelServerLimits.MaxRequestBodySize"/> or the connection ends too early
/// </summary>
let private rejectedBody (error : exn) : Stream = new ForwardOnlyRequestBody (new FailingMemoryStream ([||], 0, error))

let private bodyStream (body : string) : Stream = new MemoryStream (Encoding.UTF8.GetBytes body)

let private forwardOnlyBodyStream (body : string) : Stream = new ForwardOnlyRequestBody (Encoding.UTF8.GetBytes body)

/// Writes the result a request is answered with into the response of the request, so that the test can inspect it
let private writeAsync (ctx : HttpContext) (result : IResult) : Task<WrittenResponse> = task {
    let responseBody = new MemoryStream ()
    ctx.Response.Body <- responseBody
    do! result.ExecuteAsync ctx

    return {
        StatusCode = ctx.Response.StatusCode
        ContentType =
            match ctx.Response.ContentType with
            | null -> ""
            | contentType -> contentType
        Body = Encoding.UTF8.GetString (responseBody.ToArray ())
    }
}

let private setFormOptions (options : FormOptions) (ctx : HttpContext) = (ctx :?> DefaultHttpContext).FormOptions <- options

/// Creates the default handler of a POST request with the given body, with the HTTP context it runs in and what to dispose once
/// the request is answered
let private createPostHandler (contentType : string) (body : Stream) (configureRequest : HttpContext -> unit) =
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
let private postAsync (contentType : string) (body : Stream) (configureRequest : HttpContext -> unit) : Task<WrittenResponse> = task {
    let struct (handler, ctx, cleanup) = createPostHandler contentType body configureRequest
    use _ = cleanup

    let! outcome = task {
        try
            return! handler.HandleAsync ()
        with ex ->
            return failwith $"Expected HandleAsync to answer with a response, but it threw %s{ex.GetType().FullName}: %s{ex.Message}"
    }

    let result =
        match outcome with
        | Ok result
        | Error result -> result

    return! writeAsync ctx result
}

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
    | Ok (Ok result | Error result) ->
        let! response = writeAsync ctx result
        let answer = $"status %d{response.StatusCode} and body:\n%s{response.Body}"

        return failwith $"Expected HandleAsync to throw the exception of the server failure, but it answered with {answer}"
}

let private postTextAsync (contentType : string) (body : string) = postAsync contentType (bodyStream body) ignore

let private assertStatus (expectedStatus : int) (response : WrittenResponse) =
    if response.StatusCode <> expectedStatus then
        fail $"Expected status %d{expectedStatus}, but the response has status %d{response.StatusCode} and body:\n%s{response.Body}"

/// <summary>Asserts that the response holds the hero that <see cref="ValidOperations"/> asks for</summary>
let private assertExecuted (response : WrittenResponse) =
    assertStatus StatusCodes.Status200OK response
    Assert.Contains ("\"1000\"", response.Body, StringComparison.Ordinal)

/// Asserts the response is a problem details document with the given status and title
let private assertProblem (expectedStatus : int) (expectedTitle : string) (response : WrittenResponse) =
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
let private problemDetail (response : WrittenResponse) : string =
    use document = JsonDocument.Parse response.Body
    document.RootElement.GetProperty("detail").GetString () |> nonNull

let private assertDoesNotEcho (text : string) (response : WrittenResponse) =
    if response.Body.Contains (text, StringComparison.Ordinal) then
        fail $"Expected the response not to repeat '%s{text}' from the request body, but it does:\n%s{response.Body}"

[<Fact>]
let ``Multipart request that follows the client format is executed`` () : Task = task {
    let! response = postTextAsync MultipartContentType (multipartBody (clientStyleParts ValidMap))

    assertExecuted response
}

// Middleware that logs requests, for example, enables buffering to read the body and rewinds it. When it only enables buffering,
// the length of the body is zero until something reads it
[<Theory>]
[<InlineData(false)>]
[<InlineData(true)>]
let ``Body that other middleware has buffered is executed`` (alreadyRead : bool) : Task = task {
    let! response =
        postAsync MediaTypeNames.Application.Json (forwardOnlyBodyStream ValidOperations) (fun ctx ->
            ctx.Request.EnableBuffering ()

            if alreadyRead then
                ctx.Request.Body.ReadByte () |> ignore
                ctx.Request.Body.Position <- 0L
        )

    assertExecuted response
}

// Middleware that checks antiforgery tokens, for example, reads the form, which leaves the body at its end
[<Theory>]
[<InlineData(true)>]
[<InlineData(false)>]
let ``Form that other middleware has read is executed`` (multipart : bool) : Task = task {
    let struct (contentType, body) =
        formRequest multipart [| struct (RequestBody.OperationsField, ValidOperations) |]

    let! response = postAsync contentType (forwardOnlyBodyStream body) (fun ctx -> ctx.Request.Form |> ignore)

    assertExecuted response
}

[<Theory>]
[<InlineData(false)>]
[<InlineData(true)>]
let ``Request without a body is answered with the schema`` (buffered : bool) : Task = task {
    let! response =
        postAsync MediaTypeNames.Application.Json (forwardOnlyBodyStream "") (fun ctx ->
            if buffered then
                ctx.Request.EnableBuffering ()
        )

    assertStatus StatusCodes.Status200OK response
    Assert.Contains ("\"__schema\"", response.Body, StringComparison.Ordinal)
}

[<Theory>]
[<InlineData(MediaTypeNames.Application.FormUrlEncoded, false)>]
[<InlineData(MediaTypeNames.Application.FormUrlEncoded, true)>]
// Without a length, the form reader fails on a multipart body without a boundary
[<InlineData(MultipartContentType, true)>]
let ``Request without a body is answered with the schema when other middleware has read its form`` (contentType : string) (declaresLength : bool) : Task = task {
    let! response =
        postAsync contentType (forwardOnlyBodyStream "") (fun ctx ->
            if declaresLength then
                ctx.Request.ContentLength <- 0L

            Assert.Empty ctx.Request.Form
        )

    assertStatus StatusCodes.Status200OK response
    Assert.Contains ("\"__schema\"", response.Body, StringComparison.Ordinal)
}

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
    Assert.Equal (RequestBody.UnexpectedEndOfMultipartBodyDetail, problemDetail response)
    response |> assertDoesNotEcho Marker
}

[<Fact>]
let ``Truncated multipart request is answered with 400`` () : Task = task {
    let body = multipartBody (clientStyleParts ValidMap)
    let truncatedBody = body.Substring (0, body.Length - closingBoundary.Length - 4)

    let! response = postTextAsync MultipartContentType truncatedBody

    response
    |> assertProblem StatusCodes.Status400BadRequest RequestBody.UnreadableBodyTitle
    Assert.Equal (RequestBody.UnexpectedEndOfMultipartBodyDetail, problemDetail response)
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
        let! response = writeAsync ctx result
        response
        |> assertProblem StatusCodes.Status400BadRequest RequestBody.UnreadableBodyTitle
}

[<Fact>]
let ``Multipart request with a map that is not JSON is answered with 400`` () : Task = task {
    let body = multipartBody (clientStyleParts ("""{"0": ["variables.file"], """ + Marker))

    let! response = postTextAsync MultipartContentType body

    response
    |> assertProblem StatusCodes.Status400BadRequest RequestBody.InvalidMultipartTitle
    response |> assertDoesNotEcho Marker
}

[<Theory>]
[<InlineData(true, RequestBody.OperationsField)>]
[<InlineData(true, RequestBody.MapField)>]
[<InlineData(false, RequestBody.OperationsField)>]
[<InlineData(false, RequestBody.MapField)>]
let ``Form request with a repeated field is answered with 400`` (multipart : bool, field : string) : Task = task {
    let repeated =
        if String.Equals (field, RequestBody.OperationsField, StringComparison.Ordinal) then
            ValidOperations
        else
            ValidMap
    let struct (contentType, body) =
        formRequest multipart [|
            struct (RequestBody.OperationsField, ValidOperations)
            struct (RequestBody.MapField, ValidMap)
            struct (field, repeated)
        |]

    let! response = postTextAsync contentType body

    response
    |> assertProblem StatusCodes.Status400BadRequest RequestBody.InvalidMultipartTitle
    Assert.Contains ($"'%s{field}'", problemDetail response, StringComparison.Ordinal)
}

[<Theory>]
[<InlineData(true)>]
[<InlineData(false)>]
let ``JSON null binds to an empty nullable`` (form : bool) : Task = task {
    let struct (contentType, body) =
        if form then
            formRequest false [| struct (RequestBody.OperationsField, "null") |]
        else
            struct (MediaTypeNames.Application.Json, "null")
    let struct (_, ctx, cleanup) = createPostHandler contentType (bodyStream body) ignore
    use _ = cleanup

    match! ctx.TryBindJsonAsync<Nullable<int>> "null" with
    | Ok value -> Assert.False (value.HasValue, "Expected an empty nullable for JSON null")
    | Error result -> fail $"Expected JSON null to bind successfully, but got %A{result}"
}

[<Fact>]
let ``Cached form binding observes cancellation`` () : Task = task {
    let struct (contentType, body) =
        formRequest false [| struct (RequestBody.OperationsField, ValidOperations) |]
    let struct (_, ctx, cleanup) = createPostHandler contentType (bodyStream body) ignore
    use _ = cleanup

    let! _ = ctx.Request.ReadFormAsync ()
    use cancellation = new CancellationTokenSource ()
    cancellation.Cancel ()
    ctx.RequestAborted <- cancellation.Token

    let! _ = Assert.ThrowsAnyAsync<OperationCanceledException> (fun () -> ctx.TryBindJsonAsync<JsonElement> "{}" :> Task)
    ()
}

[<Theory>]
[<InlineData("""[["variables.file"]]""")>]
[<InlineData("""{"0":"variables.file"}""")>]
[<InlineData("""{"0":[]}""")>]
[<InlineData("""{"0":[0]}""")>]
[<InlineData("""{"0":["query"]}""")>]
[<InlineData("""{"0":["variables"]}""")>]
[<InlineData("""{"0":["variables."]}""")>]
[<InlineData("""{"0":["variables..file"]}""")>]
[<InlineData("""{"0":["0.variables.file"]}""")>]
let ``Multipart request with a map that is not an object of variable paths is answered with 400`` (map : string) : Task = task {
    let! response = postTextAsync MultipartContentType (multipartBody (clientStyleParts map))

    response
    |> assertProblem StatusCodes.Status400BadRequest RequestBody.InvalidMultipartTitle
}

// The JSON parser accepts an escape sequence that is half of a surrogate pair, and the string only fails to decode when a path
// is read from it: the decoder throws InvalidOperationException, which is not a JsonException
[<Theory>]
[<InlineData("""{"0":["variables.\uD800"]}""")>]
[<InlineData("""{"0":["variables.\uDC00"]}""")>]
[<InlineData("""{"0":["variables.\uD800x"]}""")>]
[<InlineData("""{"0":["variables.\uD800\u0041"]}""")>]
[<InlineData("""{"0":["variables.file"],"1":["variables.\uD800"]}""")>]
let ``Multipart request with a map path that has an unpaired surrogate is answered with 400`` (map : string) : Task = task {
    let! response = postTextAsync MultipartContentType (multipartBody (clientStyleParts map))

    response
    |> assertProblem StatusCodes.Status400BadRequest RequestBody.InvalidMultipartTitle
    Assert.Contains ($"'%s{RequestBody.MapField}'", problemDetail response, StringComparison.Ordinal)
}

[<Fact>]
let ``URL-encoded request with a map path that has an unpaired surrogate is answered with 400`` () : Task = task {
    let struct (contentType, body) =
        formRequest false [|
            struct (RequestBody.OperationsField, ValidOperations)
            struct (RequestBody.MapField, """{"0":["variables.\uD800"]}""")
        |]

    let! response = postTextAsync contentType body

    response
    |> assertProblem StatusCodes.Status400BadRequest RequestBody.InvalidMultipartTitle
    Assert.Contains ($"'%s{RequestBody.MapField}'", problemDetail response, StringComparison.Ordinal)
}

// The reader of a URL-encoded body keeps a byte order mark as the character U+FEFF in a field value, and the JSON parser of a
// string rejects it, while the stream deserializer that read the field before skipped the mark. The reader of a multipart part
// drops the mark itself
[<Theory>]
[<InlineData(true)>]
[<InlineData(false)>]
let ``Form request whose fields start with byte order marks is executed`` (multipart : bool) : Task = task {
    let struct (contentType, body) =
        formRequest multipart [|
            struct (RequestBody.OperationsField, byteOrderMark + ValidOperations)
            struct (RequestBody.MapField, byteOrderMark + ValidMap)
        |]

    let! response = postTextAsync contentType body

    assertExecuted response
}

// The stream deserializer skipped one mark, so a second one is no JSON, as it was before
[<Fact>]
let ``URL-encoded request whose operations field starts with two byte order marks is answered with 400`` () : Task = task {
    let struct (contentType, body) =
        formRequest false [| struct (RequestBody.OperationsField, byteOrderMark + byteOrderMark + ValidOperations) |]

    let! response = postTextAsync contentType body

    response
    |> assertProblem StatusCodes.Status400BadRequest RequestBody.InvalidJsonTitle
}

// A mark at the start of the body is part of the name of the first field, so that field is not the operations, as it was before
[<Fact>]
let ``URL-encoded body that starts with a byte order mark does not carry its first field as operations`` () : Task = task {
    let struct (contentType, body) =
        formRequest false [| struct (RequestBody.OperationsField, ValidOperations) |]

    let! response = postTextAsync contentType (byteOrderMark + body)

    response
    |> assertProblem StatusCodes.Status400BadRequest RequestBody.InvalidMultipartTitle
    Assert.Contains ($"'%s{RequestBody.OperationsField}'", problemDetail response, StringComparison.Ordinal)
}

// A form request is read from its operations field alone, so a JSON body sent with a form content type, as `curl -d` and
// `Invoke-RestMethod` send it unless told otherwise, is no GraphQL request, with or without a byte order mark
[<Theory>]
[<InlineData(false)>]
[<InlineData(true)>]
let ``JSON body with a URL-encoded content type is answered with 400 naming the operations field`` (withByteOrderMark : bool) : Task = task {
    let body = if withByteOrderMark then byteOrderMark + ValidOperations else ValidOperations

    let! response = postTextAsync MediaTypeNames.Application.FormUrlEncoded body

    response
    |> assertProblem StatusCodes.Status400BadRequest RequestBody.InvalidMultipartTitle
    let detail = problemDetail response
    Assert.Contains ($"'%s{RequestBody.OperationsField}'", detail, StringComparison.Ordinal)
    // The client is told what to do about it
    Assert.Contains (MediaTypeNames.Application.Json, detail, StringComparison.Ordinal)
}

// The form readers replace what they cannot decode, so the handler never gets such a string, but the validation takes any string.
// The inline data holds the code unit instead of the character, since a lone surrogate cannot be written into a test report.
[<Theory>]
[<InlineData(0xD800)>]
[<InlineData(0xDC00)>]
let ``Map text with an unpaired surrogate character is invalid`` (codeUnit : int) =
    let map = String.Concat ("""{"0":["variables.""", string (char codeUnit), """"]}""")

    match RequestBody.validateMap map with
    | Error detail -> Assert.Contains ($"'%s{RequestBody.MapField}'", detail, StringComparison.Ordinal)
    | Ok () -> fail $"Expected a map holding the unpaired surrogate U+%04X{codeUnit} to be invalid, but it is valid"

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

// One header line over the limit, or lines within it that are over it together. The form reader reports them as headers
// over their length limit, or, when what is left of the limit is smaller than its buffer, as a line over a length limit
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

// The form reader says the same of a header line when 100 characters are left of the limit as of text after a delimiter, which it
// limits to 100 characters and which is about a malformed request, so nothing tells the two apart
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
        let! response = writeAsync ctx result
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

// The form reader throws ArgumentOutOfRangeException for a boundary too long for its buffer, which is a problem with the request,
// and the stream that buffers a file part throws it for a memory threshold below zero, which is a mistake of the server. The
// request handler buffers the body itself and never lets the form reader buffer a file part, so the body is bound directly.
[<Fact>]
let ``Multipart request that the form options make impossible to buffer is not answered with 400 when bound directly`` () : Task = task {
    let body = forwardOnlyBodyStream (multipartBody (clientStyleParts ValidMap))
    let struct (_, ctx, cleanup) =
        createPostHandler MultipartContentType body (setFormOptions (FormOptions (MemoryBufferThreshold = -1)))
    use _ = cleanup

    let! _ = Assert.ThrowsAsync<ArgumentOutOfRangeException> (fun () -> ctx.TryBindJsonAsync<JsonElement> "{}" :> Task)
    ()
}

/// <summary>
/// Tells whether a result is a problem details response with status 400, such as the ones that <see cref="RequestBody"/> builds
/// </summary>
let private isBadRequest (result : IResult) =
    match result with
    | :? HttpResults.ProblemHttpResult as problem -> problem.StatusCode = StatusCodes.Status400BadRequest
    | _ -> false

// What marks the exception of the form reader for a body that ends too early as a problem with the request is its message,
// so every point where a client can stop sending must be recognized by it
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
            match! RequestBody.readFormAsync CancellationToken.None ctx.Request with
            | Ok _ -> ()
            | Error result when isBadRequest result -> ()
            | Error result -> unexpected.Add $"Truncated to %i{length} of %i{content.Length} bytes, answered with %A{result}"
        with ex ->
            unexpected.Add $"Truncated to %i{length} of %i{content.Length} bytes, threw %s{ex.GetType().FullName}: %s{ex.Message}"

    Assert.Empty unexpected
}

[<Fact>]
let ``JSON body with a syntax error is answered with 400 without repeating the body`` () : Task = task {
    let body = $$"""{"query":"{ hero(id: \"1000\") { id } }","variables":{"token":"{{Marker}}"} oops"""

    let! response = postTextAsync MediaTypeNames.Application.Json body

    response
    |> assertProblem StatusCodes.Status400BadRequest RequestBody.InvalidJsonTitle
    response |> assertDoesNotEcho Marker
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

[<Theory>]
[<InlineData("null")>]
[<InlineData("""{"query":null}""")>]
let ``JSON body that is null or has a null query is answered with 400`` (body : string) : Task = task {
    let! response = postTextAsync MediaTypeNames.Application.Json body

    assertStatus StatusCodes.Status400BadRequest response
}

[<Fact>]
let ``GraphQL syntax error is answered with 400 quoting at most a short excerpt of the query`` () : Task = task {
    // The parser error quotes the line around the error position, which here is a single very long line
    let longTail = String.replicate 100 Marker
    let body = JsonSerializer.Serialize {| query = "{ hero(id: \"1000\") { id ! " + longTail + " } }" |}

    let! response = postTextAsync MediaTypeNames.Application.Json body

    response
    |> assertProblem StatusCodes.Status400BadRequest "Cannot parse GraphQL query"
    response |> assertDoesNotEcho longTail
}

[<Fact>]
let ``Multipart operations with a syntax error are answered with 400 without repeating the body`` () : Task = task {
    let struct (contentType, body) =
        formRequest true [|
            struct (RequestBody.OperationsField,
                    $$"""{"query":"{ hero(id: \"1000\") { id } }","variables":{"token":"{{Marker}}"} oops""")
            struct (RequestBody.MapField, "{}")
        |]

    let! response = postTextAsync contentType body

    response
    |> assertProblem StatusCodes.Status400BadRequest RequestBody.InvalidJsonTitle
    response |> assertDoesNotEcho Marker
}
