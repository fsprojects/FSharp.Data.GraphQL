[<AutoOpen>]
module FSharp.Data.GraphQL.Server.AspNetCore.HttpContextExtensions

open System.Runtime.CompilerServices
open System.Text.Json
open System.Text.Json.Serialization.Metadata
open System.Threading.Tasks
open Microsoft.AspNetCore.Http
open Microsoft.Extensions.DependencyInjection
open Microsoft.Extensions.Options

open FSharp.Core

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
    member ctx.TryBindJsonAsync<'T> (expectedJson : string) : Task<Result<'T, IResult>> =
        ctx.TryBindJsonAsync<'T> (expectedJson, JsonTypeInfo.ofOptions<'T>)

    /// <summary>
    /// Does what the other overload does, but reads the JSON the way that <paramref name="getTypeInfo"/> gives for the serializer
    /// options of <see cref="IGraphQLOptions"/>.
    /// </summary>
    member internal ctx.TryBindJsonAsync<'T>
        (expectedJson : string, getTypeInfo : JsonSerializerOptions -> JsonTypeInfo<'T>)
        : Task<Result<'T, IResult>> = task {
        let typeInfo = getTypeInfo (ctx.RequestServices.GetRequiredService<IOptions<IGraphQLOptions>>().Value.SerializerOptions)
        let request = ctx.Request

        try
            if request.HasFormContentType then
                match! RequestForm.readOperationsAsync ctx.RequestAborted request with
                | Error problem -> return Error problem
                | Ok operations ->
                    ctx.RequestAborted.ThrowIfCancellationRequested ()
                    return Ok (JsonSerializer.Deserialize<'T>(operations, typeInfo))
            else
                if not request.Body.CanSeek then
                    request.EnableBuffering ()

                let! value = JsonSerializer.DeserializeAsync<'T>(request.Body, typeInfo, ctx.RequestAborted)
                return Ok value
        with
        | :? JsonException as ex -> return Error (RequestBody.invalidJson request expectedJson ex.Message)
        | RequestBody.UnreadableBody request problem -> return Error problem
    }
