/// Converts recognized request body errors to problem details without repeating the body.
/// Server I/O failures are left to the host.
module internal FSharp.Data.GraphQL.Server.AspNetCore.RequestBody

open System
open System.IO
open System.Net.Mime
open Microsoft.AspNetCore.Http
open Microsoft.AspNetCore.Http.Features
open Microsoft.Extensions.Primitives
open Microsoft.Net.Http.Headers

open FSharp.Data.GraphQL

/// <summary>
/// The longest text that a problem response quotes from the reason a deserializer or a form reader gives.
/// </summary>
/// <remarks>
/// Such a reason can quote the request body: System.Text.Json names the JSON path of the failure, which is built
/// from property names of the body, and the multipart reader repeats a malformed header line. Cutting the reason
/// keeps a response from reflecting more than a short excerpt of the body, whatever the size of the body.
/// </remarks>
[<Literal>]
let MaxQuotedReasonLength = 256

[<Literal>]
let InvalidJsonTitle = "Invalid JSON body"

[<Literal>]
let InvalidMultipartTitle = "Invalid multipart request"

[<Literal>]
let UnreadableBodyTitle = "Unreadable request body"

[<Literal>]
let BodyTooLargeTitle = "Request body too large"

/// The form field that carries the GraphQL request JSON, as the GraphQL multipart request specification names it
[<Literal>]
let OperationsField = "operations"

/// The form field that maps files to the variables they stand for, as the GraphQL multipart request specification names it
[<Literal>]
let MapField = "map"

/// <summary>Cuts a reason that may quote the request body to at most <see cref="MaxQuotedReasonLength"/> characters</summary>
let quote (reason : string) =
    if reason.Length <= MaxQuotedReasonLength then
        reason
    else
        // Cutting between the halves of a surrogate pair would leave an invalid character at the end
        let length =
            if Char.IsHighSurrogate (reason[MaxQuotedReasonLength - 1]) then
                MaxQuotedReasonLength - 1
            else
                MaxQuotedReasonLength
        String.Concat (reason.AsSpan (0, length), "...".AsSpan())

/// A problem details response for the path of the request
let problem (request : HttpRequest) (statusCode : int) (title : string) (detail : string) : IResult =
    Results.Problem (detail, request.Path.Value, statusCode, title)

/// The response to a body that is not JSON of the expected shape: it shows the expected shape and the reason
/// of the deserializer, cut to a short excerpt, but never the body itself.
let invalidJson (request : HttpRequest) (expectedJson : string) (reason : string) : IResult =
    Results.Problem (
        $"Expected JSON similar to the value in 'expected': %s{quote reason}",
        request.Path.Value,
        StatusCodes.Status400BadRequest,
        InvalidJsonTitle,
        extensions = [| kvpObj "expected" expectedJson |]
    )

/// <summary>
/// The response to the exception a server throws from the body stream with the status code to answer with:
/// Kestrel answers a body over <see cref="Microsoft.AspNetCore.Server.Kestrel.Core.KestrelServerLimits.MaxRequestBodySize"/>
/// with 413, and a body that ends before its Content-Length with 400
/// </summary>
let ofBadHttpRequest (request : HttpRequest) (ex : BadHttpRequestException) : IResult =
    let title =
        if ex.StatusCode = StatusCodes.Status413PayloadTooLarge then
            BodyTooLargeTitle
        else
            UnreadableBodyTitle
    problem request ex.StatusCode title (quote ex.Message)

/// <summary>
/// The message of the exception that <see cref="System.IO.Compression.BrotliStream"/> throws for damaged data. The streams
/// of the other compressions throw <see cref="InvalidDataException"/> for it.
/// </summary>
[<Literal>]
let private BrotliInvalidDataMessage = "Decoder ran into invalid data."

/// <summary>
/// Matches an exception with which the stream of a body reports a problem with what the client sent, and gives the response
/// to it. Any other exception of the stream is a failure of the server.
/// </summary>
/// <remarks>
/// The stream is the one of the server, which throws <see cref="BadHttpRequestException"/>, or the one with which the
/// request decompression middleware replaces it, which throws for a body that is damaged or not compressed the way its
/// <c>Content-Encoding</c> declares.
/// </remarks>
[<return: Struct>]
let (|UnreadableBody|_|) (request : HttpRequest) (ex : exn) : IResult voption =
    match ex with
    | :? BadHttpRequestException as ex -> ValueSome (ofBadHttpRequest request ex)
    | :? InvalidDataException -> ValueSome (problem request StatusCodes.Status400BadRequest UnreadableBodyTitle (quote ex.Message))
    | :? InvalidOperationException when String.Equals (ex.Message, BrotliInvalidDataMessage, StringComparison.Ordinal) ->
        ValueSome (problem request StatusCodes.Status400BadRequest UnreadableBodyTitle ex.Message)
    | _ -> ValueNone

let private isMultipart (request : HttpRequest) =
    match MediaTypeHeaderValue.TryParse (StringSegment request.ContentType) with
    | true, contentType -> contentType.MediaType.Equals (MediaTypeNames.Multipart.FormData, StringComparison.OrdinalIgnoreCase)
    | false, _ -> false

/// <summary>
/// Tells whether other middleware, such as the one that checks antiforgery tokens, has read a form from the body already.
/// The body is at its end then and seems empty, but the form stays with the request, where reading it again finds it.
/// </summary>
/// <remarks>
/// A URL-encoded form without a field comes from an empty body, as the reader finds a field in any text. A multipart form
/// without one still comes from a body, since it has a boundary at least: the reader keeps no form for an empty body.
/// </remarks>
let hasReadForm (request : HttpRequest) =
    match request.HttpContext.Features.Get<IFormFeature>() with
    | null -> false
    | feature ->
        match feature.Form with
        | null -> false
        | form -> form.Count > 0 || form.Files.Count > 0 || isMultipart request
