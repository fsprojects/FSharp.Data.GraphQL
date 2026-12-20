[<AutoOpen>]
module FSharp.Data.GraphQL.Server.AspNetCore.HttpContextExtensions

open System
open System.Collections.Generic
open System.Collections.Immutable
open System.IO
open System.Net.Mime
open System.Runtime.CompilerServices
open System.Text.Json
open System.Threading
open System.Threading.Tasks
open Microsoft.AspNetCore.Http
open Microsoft.AspNetCore.Http.Features
open Microsoft.Extensions.DependencyInjection
open Microsoft.Extensions.Options
open Microsoft.Extensions.Primitives
open Microsoft.Net.Http.Headers

open FSharp.Core
open FsToolkit.ErrorHandling

open FSharp.Data.GraphQL

/// Converts recognized request body errors to problem details without repeating the body.
/// Server I/O failures are left to the host.
module internal RequestBody =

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

    /// The detail of the 400 response to a multipart body that ends where more of it is due
    [<Literal>]
    let UnexpectedEndOfMultipartBodyDetail =
        "The multipart body ends before its closing boundary, or its parts are not delimited by the boundary its Content-Type declares."

    /// The form field that carries the GraphQL request JSON, as the GraphQL multipart request specification names it
    [<Literal>]
    let OperationsField = "operations"

    /// The form field that maps files to the variables they stand for, as the GraphQL multipart request specification names it
    [<Literal>]
    let MapField = "map"

    [<Literal>]
    let private VariablesPathPrefix = "variables."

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
        let extensions =
            seq { kvpObj "expected" expectedJson }
            |> ImmutableDictionary.CreateRange

        Results.Problem (
            $"Expected JSON similar to the value in 'expected': %s{quote reason}",
            request.Path.Value,
            StatusCodes.Status400BadRequest,
            InvalidJsonTitle,
            extensions = extensions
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
    /// The body is at its end then and seems empty, but the form stays with the request, where
    /// <see cref="readFormAsync"/> finds it.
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

    /// <summary>
    /// The message of the exception the multipart reader throws when the rest of a delimiter line is longer than the 100
    /// characters it allows there
    /// </summary>
    [<Literal>]
    let private DelimiterLineTooLongMessage = "Line length limit 100 exceeded."

    /// <summary>
    /// The beginnings of the messages with which the form reader reports a body over a size limit of
    /// <see cref="Microsoft.AspNetCore.Http.Features.FormOptions"/>; each goes on with the limit and ends with
    /// <c>" exceeded."</c>.
    /// </summary>
    /// <remarks>
    /// <para>
    /// The form reader reports a broken limit with <see cref="InvalidDataException"/>, the same type it reports a malformed
    /// body with, so only the message tells them apart. ASP.NET Core does not localize these messages.
    /// </para>
    /// <para>
    /// <c>Line length limit</c> is how the multipart reader reports a part header line over what is left of
    /// <see cref="Microsoft.AspNetCore.Http.Features.FormOptions.MultipartHeadersLengthLimit"/> when that is less than it
    /// buffers at a time. It reports a delimiter line followed by too much other text the same way, which is about a
    /// malformed request, so the message with the limit of that line is excluded.
    /// </para>
    /// <para>
    /// Only the limits on the size of the body are listed. The other limit messages are about a malformed request:
    /// <c>Multipart boundary length limit</c> is on a parameter of the <c>Content-Type</c> header, and
    /// <c>Multipart header length limit</c> is for a body that does not start with its boundary. The messages that quote
    /// the body, such as the one of a malformed part header, never start with one of these.
    /// </para>
    /// </remarks>
    let private sizeLimitMessagePrefixes = [|
        "Multipart body length limit "
        "Multipart headers length limit "
        "Multipart headers count limit "
        "Line length limit "
        "Form value count limit "
        "Form key length limit "
        "Form value length limit "
        "Form key or value length limit "
    |]

    /// Tells whether the form reader rejected the body because it breaks a size limit of the form options
    let private isFormSizeLimitExceeded (ex : InvalidDataException) =
        let message = ex.Message
        message.EndsWith (" exceeded.", StringComparison.Ordinal)
        && not (String.Equals (message, DelimiterLineTooLongMessage, StringComparison.Ordinal))
        && sizeLimitMessagePrefixes
           |> Array.exists (fun prefix -> message.StartsWith (prefix, StringComparison.Ordinal))

    /// <summary>
    /// The message of the exception the buffer of a request body throws once the body grows over
    /// <see cref="Microsoft.AspNetCore.Http.Features.FormOptions.BufferBodyLengthLimit"/>
    /// </summary>
    [<Literal>]
    let private BufferLimitExceededMessage = "Buffer limit exceeded."

    /// <summary>
    /// The beginning of the message of the exception the multipart reader throws when the body ends where more of it is due:
    /// before the closing boundary, or without the boundary its <c>Content-Type</c> declares ever showing up
    /// </summary>
    /// <remarks>
    /// <para>
    /// The reader reports it with an <see cref="IOException"/>, the type the file system reports a failure of the server
    /// with, such as a full disk or a missing directory under the temporary file that buffers an upload, so only the
    /// message tells them apart. ASP.NET Core does not localize it, and no other component of it throws it.
    /// </para>
    /// <para>
    /// The message goes on with a hint and ends with a space, so only its beginning is matched. The hint says that another
    /// component may have read the body before, which the reader cannot tell from a body cut short, and neither can this match.
    /// </para>
    /// </remarks>
    [<Literal>]
    let private UnexpectedEndOfStreamMessagePrefix = "Unexpected end of Stream"

    /// <summary>
    /// The name of the parameter that the multipart reader names in the <see cref="ArgumentOutOfRangeException"/> it throws
    /// for a boundary too long for its buffer
    /// </summary>
    [<Literal>]
    let private MultipartReaderBufferSizeParameter = "bufferSize"

    /// The beginning of the message of the exception that the platform throws for a form or a part of it whose content type
    /// declares UTF-7, which is disabled as insecure. The form readers take a character set that is unknown for UTF-8.
    [<Literal>]
    let private Utf7DisabledMessagePrefix = "Support for UTF-7 is disabled"

    /// Reads the form of a multipart or URL-encoded request, answering a body the form reader cannot parse
    /// with 400 and a body over a server or form size limit with 413. A failure of the server while it reads the body,
    /// such as the file system failing under the temporary file that buffers an upload, is no problem with the request:
    /// it is not answered but propagates as the exception it is.
    let readFormAsync (cancellationToken : CancellationToken) (request : HttpRequest) : Task<Result<IFormCollection, IResult>> = task {
        try
            let! form = request.ReadFormAsync cancellationToken
            return Ok form
        with
        | :? InvalidDataException as ex when isFormSizeLimitExceeded ex ->
            return Error (problem request StatusCodes.Status413PayloadTooLarge BodyTooLargeTitle (quote ex.Message))
        // The form reader reports a malformed body with InvalidDataException too. BadHttpRequestException derives from
        // IOException, so this must come before the cases of that type
        | UnreadableBody request problem -> return Error problem
        | :? IOException as ex when String.Equals (ex.Message, BufferLimitExceededMessage, StringComparison.Ordinal) ->
            return Error (problem request StatusCodes.Status413PayloadTooLarge BodyTooLargeTitle BufferLimitExceededMessage)
        | :? IOException as ex when ex.Message.StartsWith (UnexpectedEndOfStreamMessagePrefix, StringComparison.Ordinal) ->
            // The multipart reader throws IOException with this message when the body ends before the closing boundary,
            // which is also what a boundary the body does not use looks like. Any other IOException is not caught: it comes
            // from the server, such as the file system failing under the temporary file that buffers a file part.
            return Error (problem request StatusCodes.Status400BadRequest UnreadableBodyTitle UnexpectedEndOfMultipartBodyDetail)
        | :? ArgumentOutOfRangeException as ex when String.Equals (ex.ParamName, MultipartReaderBufferSizeParameter, StringComparison.Ordinal) ->
            // The multipart reader throws it for a boundary too long for its buffer, which only a
            // FormOptions.MultipartBoundaryLengthLimit raised above the buffer size lets through; its message repeats
            // the boundary, so it is not quoted. The buffer of a file part throws the same type for a form option that the
            // server set to a value it refuses, such as a negative memory threshold, which is no problem with the request,
            // so only the parameter the exception names tells them apart.
            return
                Error (
                    problem
                        request
                        StatusCodes.Status400BadRequest
                        UnreadableBodyTitle
                        "The multipart boundary its Content-Type declares is too long."
                )
        | :? NotSupportedException as ex when ex.Message.StartsWith (Utf7DisabledMessagePrefix, StringComparison.Ordinal) ->
            return
                Error (
                    problem
                        request
                        StatusCodes.Status400BadRequest
                        UnreadableBodyTitle
                        "The form declares the character set UTF-7, which is not supported."
                )
    }

    /// A map path names a variable of the single operation a request carries, such as variables.file or variables.files.0
    let private isVariablePath (path : string) =
        path.Length > VariablesPathPrefix.Length
        && path.StartsWith (VariablesPathPrefix, StringComparison.Ordinal)
        && not (path.EndsWith (".", StringComparison.Ordinal))
        && not (path.Contains ("..", StringComparison.Ordinal))

    let private isVariablePathArray (value : JsonElement) =
        value.ValueKind = JsonValueKind.Array
        && value.GetArrayLength () > 0
        && value.EnumerateArray ()
           |> Seq.forall (fun path ->
               // GetString throws for any kind but String and Null, so the kind is checked first; it also throws for a string that
               // does not decode, which validateMap answers
               path.ValueKind = JsonValueKind.String
               && (match path.GetString () with
                   | null -> false
                   | path -> isVariablePath path)
           )

    /// <summary>
    /// Checks that the <c>map</c> field of a GraphQL multipart request is a JSON object whose values are
    /// non-empty arrays of variable paths.
    /// </summary>
    /// <remarks>
    /// The keys are not checked against the files of the request: files are looked up by the name a variable gives
    /// (see <see cref="HttpContextRequestExecutionContext"/>), and the client of this library names its <c>map</c>
    /// keys by index while it names the file fields by upload name.
    /// </remarks>
    let validateMap (map : string) : Result<unit, string> =
        try
            use document = JsonDocument.Parse map
            let root = document.RootElement

            if
                root.ValueKind = JsonValueKind.Object
                && root.EnumerateObject () |> Seq.forall (fun property -> isVariablePathArray property.Value)
            then
                Ok ()
            else
                Error
                    """The 'map' field must be a JSON object whose values are non-empty arrays of variable paths, such as { "0": ["variables.file"] }."""
        with
        | :? JsonException -> Error "The 'map' field is not valid JSON."
        // Text that parses can still fail to decode, which is not a JsonException: GetString throws InvalidOperationException
        // for an escape sequence that is half of a surrogate pair, such as "\uD800", and Parse throws ArgumentException for such
        // a character in the text itself, which the form readers never produce, as they replace what they cannot decode
        | :? InvalidOperationException
        | :? ArgumentException ->
            Error "The 'map' field contains a string that is not valid Unicode text, such as an unpaired surrogate."

    /// The character that the byte order mark of UTF-8 text, the bytes EF BB BF, decodes to
    let private byteOrderMark = char 0xFEFF

    /// <summary>
    /// The text of a form field without the one byte order mark it may start with. The JSON serializer skips one mark at the
    /// start of a UTF-8 stream, which is how this library read the field before, but rejects it at the start of a string.
    /// </summary>
    /// <remarks>
    /// The reader of a URL-encoded body keeps the mark as the character U+FEFF at the start of a field value, such as in
    /// <c>operations=%EF%BB%BF{...}</c>. The reader of a multipart part drops the first mark itself.
    /// </remarks>
    let private withoutByteOrderMark (text : string) =
        if text.StartsWith byteOrderMark then
            text.Substring 1
        else
            text

    /// The text of a form field, nothing if the form does not have it, or what is wrong with it
    let private tryGetField (field : string) (form : IFormCollection) : Result<string voption, string> =
        match form.TryGetValue field with
        | true, values when values.Count > 1 -> Error $"The '%s{field}' field must occur only once."
        | true, values when values.Count = 1 ->
            match values[0] with
            | null -> Error $"The '%s{field}' field is empty."
            | text -> Ok (ValueSome (withoutByteOrderMark text))
        | _ -> Ok ValueNone

    /// Reads the GraphQL request JSON from the operations field of a form request, after checking its map field
    let readOperationsAsync (cancellationToken : CancellationToken) (request : HttpRequest) : Task<Result<string, IResult>> = taskResult {
        let! form = readFormAsync cancellationToken request
        cancellationToken.ThrowIfCancellationRequested ()

        let invalidMultipart detail = problem request StatusCodes.Status400BadRequest InvalidMultipartTitle detail

        let! operations =
            match form |> tryGetField OperationsField with
            | Ok (ValueSome operations) -> Ok operations
            | Ok ValueNone ->
                Error (
                    invalidMultipart (
                        $"A form request must carry the GraphQL request as JSON in its '%s{OperationsField}' field. "
                        + $"A JSON body is sent with the Content-Type %s{MediaTypeNames.Application.Json}."
                    )
                )
            | Error detail -> Error (invalidMultipart detail)

        do!
            match form |> tryGetField MapField with
            | Ok (ValueSome map) -> validateMap map
            | Ok ValueNone -> Ok ()
            | Error detail -> Error detail
            |> Result.mapError invalidMultipart

        return operations
    }

type HttpContext with

    /// <summary>
    /// Uses the serializer options of <see cref="IGraphQLOptions"/> to deserialize the body of the
    /// <see cref="Microsoft.AspNetCore.Http.HttpRequest"/> asynchronously into an object of type 'T.
    /// A multipart or URL-encoded form request carries the JSON in its <c>operations</c> field,
    /// as the GraphQL multipart request specification defines.
    /// </summary>
    /// <remarks>
    /// <para>
    /// Recognized problems with the body are answered with a problem details result:
    /// 400 for a body that is not JSON of the expected shape, for a form without an <c>operations</c> field, with
    /// a <c>map</c> field that is not an object of variable paths or with either of them repeated, for a body the form reader
    /// cannot parse, and for a body that the request decompression middleware cannot decompress;
    /// 413 for a body over the server's request body size limit or over a
    /// <see cref="Microsoft.AspNetCore.Http.Features.FormOptions"/> limit. A header line that exceeds a remaining
    /// header budget of 100 may instead receive 400 because the form reader reports it identically to an oversized
    /// malformed delimiter line.
    /// The form buffer limit only applies when the form reader installs the buffer.
    /// </para>
    /// <para>
    /// The result never repeats the body. It quotes at most the first 256 characters of the reason the deserializer
    /// or the form reader gives, because such a reason can name parts of the body.
    /// </para>
    /// <para>
    /// A failure of the server while it reads the body, such as the file system failing under the temporary file that
    /// buffers an upload because the disk is full or the temporary directory is missing, is no problem with the body.
    /// It is not answered but propagates as the exception it is, for the exception handling of the application and
    /// the logging of the server to deal with.
    /// </para>
    /// </remarks>
    /// <typeparam name="'T">Type to deserialize to</typeparam>
    /// <param name="expectedJson">An example of the expected JSON, which a 400 result shows the client.</param>
    /// <returns>
    /// The deserialized object, or the problem details <see cref="IResult"/> that tells why the body could not be deserialized.
    /// </returns>
    [<Extension>]
    member ctx.TryBindJsonAsync<'T> (expectedJson : string) : Task<Result<'T, IResult>> = task {
        let serializerOptions = ctx.RequestServices.GetRequiredService<IOptions<IGraphQLOptions>>().Value.SerializerOptions
        let request = ctx.Request

        try
            if request.HasFormContentType then
                match! RequestBody.readOperationsAsync ctx.RequestAborted request with
                | Error problem -> return Error problem
                | Ok operations ->
                    ctx.RequestAborted.ThrowIfCancellationRequested ()
                    return Ok (JsonSerializer.Deserialize<'T>(operations, serializerOptions))
            else
                if not request.Body.CanSeek then
                    request.EnableBuffering ()

                let! value = JsonSerializer.DeserializeAsync<'T>(request.Body, serializerOptions, ctx.RequestAborted)
                return Ok value
        with
        | :? JsonException as ex -> return Error (RequestBody.invalidJson request expectedJson ex.Message)
        | RequestBody.UnreadableBody request problem -> return Error problem
    }
