/// Reads the GraphQL request from the fields of a form, and tells the problems with the request that the form reader reports
/// from failures of the server.
module internal FSharp.Data.GraphQL.Server.AspNetCore.RequestForm

open System
open System.IO
open System.Net.Mime
open System.Text.Json
open System.Threading
open System.Threading.Tasks
open Microsoft.AspNetCore.Http

open FsToolkit.ErrorHandling

open FSharp.Data.GraphQL.Server.AspNetCore.RequestBody

/// The detail of the 400 response to a multipart body that ends where more of it is due
[<Literal>]
let UnexpectedEndOfMultipartBodyDetail =
    "The multipart body ends before its closing boundary, or its parts are not delimited by the boundary its Content-Type declares."

[<Literal>]
let private VariablesPathPrefix = "variables."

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

/// Matches the exception of the form reader for a body that breaks a size limit of the form options
let private (|FormSizeLimitExceeded|_|) (ex : exn) =
    let message = ex.Message
    ex :? InvalidDataException
    && message.EndsWith (" exceeded.", StringComparison.Ordinal)
    && not (String.Equals (message, DelimiterLineTooLongMessage, StringComparison.Ordinal))
    && sizeLimitMessagePrefixes
       |> Array.exists (fun prefix -> message.StartsWith (prefix, StringComparison.Ordinal))

/// <summary>
/// The message of the exception the buffer of a request body throws once the body grows over
/// <see cref="Microsoft.AspNetCore.Http.Features.FormOptions.BufferBodyLengthLimit"/>
/// </summary>
[<Literal>]
let private BufferLimitExceededMessage = "Buffer limit exceeded."

/// Matches the exception of the buffer that the form reader puts the body into once the body grows over the limit of the buffer
let private (|BufferLimitExceeded|_|) (ex : exn) =
    ex :? IOException
    && String.Equals (ex.Message, BufferLimitExceededMessage, StringComparison.Ordinal)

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

/// Matches the exception of the multipart reader for a body that ends before its closing boundary, which is also what a
/// boundary the body does not use looks like
let private (|UnexpectedEndOfStream|_|) (ex : exn) =
    ex :? IOException
    && ex.Message.StartsWith (UnexpectedEndOfStreamMessagePrefix, StringComparison.Ordinal)

/// <summary>
/// The name of the parameter that the multipart reader names in the <see cref="ArgumentOutOfRangeException"/> it throws
/// for a boundary too long for its buffer
/// </summary>
[<Literal>]
let private MultipartReaderBufferSizeParameter = "bufferSize"

/// <summary>
/// Matches the exception of the multipart reader for a boundary too long for its buffer, which only a
/// <see cref="Microsoft.AspNetCore.Http.Features.FormOptions.MultipartBoundaryLengthLimit"/> raised above the size of the
/// buffer lets through
/// </summary>
/// <remarks>
/// The buffer of a file part throws the same type for a form option that the server set to a value it refuses, such as a
/// negative memory threshold, which is no problem with the request, so only the parameter the exception names tells them apart.
/// </remarks>
let private (|BoundaryTooLong|_|) (ex : exn) =
    match ex with
    | :? ArgumentOutOfRangeException as ex ->
        String.Equals (ex.ParamName, MultipartReaderBufferSizeParameter, StringComparison.Ordinal)
    | _ -> false

/// The beginning of the message of the exception that the platform throws for a form or a part of it whose content type
/// declares UTF-7, which is disabled as insecure. The form readers take a character set that is unknown for UTF-8.
[<Literal>]
let private Utf7DisabledMessagePrefix = "Support for UTF-7 is disabled"

/// Matches the exception of the platform for a form, or a part of it, that declares UTF-7
let private (|Utf7Disabled|_|) (ex : exn) =
    ex :? NotSupportedException
    && ex.Message.StartsWith (Utf7DisabledMessagePrefix, StringComparison.Ordinal)

/// Matches an exception with which the form reader reports a problem with the request, and gives the response to it. Any other
/// exception is a failure of the server.
[<return: Struct>]
let private (|UnreadableForm|_|) (request : HttpRequest) (ex : exn) : IResult voption =
    let tooLarge detail =
        ValueSome (problem request StatusCodes.Status413PayloadTooLarge BodyTooLargeTitle detail)
    let malformed detail =
        ValueSome (problem request StatusCodes.Status400BadRequest UnreadableBodyTitle detail)

    match ex with
    | FormSizeLimitExceeded -> tooLarge (quote ex.Message)
    // The form reader reports a malformed body with the same type as a body over a limit, so this comes after that case. It
    // comes before the cases of IOException, from which BadHttpRequestException derives
    | UnreadableBody request result -> ValueSome result
    | BufferLimitExceeded -> tooLarge BufferLimitExceededMessage
    | UnexpectedEndOfStream -> malformed UnexpectedEndOfMultipartBodyDetail
    // The message of the exception repeats the boundary, so it is not quoted
    | BoundaryTooLong -> malformed "The multipart boundary its Content-Type declares is too long."
    | Utf7Disabled -> malformed "The form declares the character set UTF-7, which is not supported."
    | _ -> ValueNone

/// Reads the form of a multipart or URL-encoded request, answering a body the form reader cannot parse
/// with 400 and a body over a server or form size limit with 413. A failure of the server while it reads the body,
/// such as the file system failing under the temporary file that buffers an upload, is no problem with the request:
/// it is not answered but propagates as the exception it is.
let readFormAsync (cancellationToken : CancellationToken) (request : HttpRequest) : Task<Result<IFormCollection, IResult>> = task {
    try
        let! form = request.ReadFormAsync cancellationToken
        return Ok form
    with UnreadableForm request problem ->
        return Error problem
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
                    $"A form request must carry the GraphQL request as JSON in its '%s{OperationsField}' field. A JSON body is sent with the Content-Type %s{MediaTypeNames.Application.Json}."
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
