[<AutoOpen>]
module FSharp.Data.GraphQL.Server.AspNetCore.HttpContextExtensions

open System
open System.IO
open System.Runtime.CompilerServices
open System.Text.Json
open Microsoft.AspNetCore.Http
open Microsoft.Extensions.DependencyInjection
open Microsoft.Extensions.Options

open FSharp.Core
open FsToolkit.ErrorHandling

open FSharp.Data.GraphQL

/// Converts recognized request body errors to problem details without repeating the body.
module internal RequestBody =

    /// <summary>
    /// The longest text that a problem response quotes from the reason a deserializer gives.
    /// </summary>
    /// <remarks>
    /// Such a reason can quote the request body: System.Text.Json names the JSON path of the failure, which is built
    /// from property names of the body. Cutting the reason keeps a response from reflecting more than a short excerpt of the
    /// body, whatever the size of the body.
    /// </remarks>
    [<Literal>]
    let MaxQuotedReasonLength = 256

    [<Literal>]
    let InvalidJsonTitle = "Invalid JSON body"

    /// The form field that carries the GraphQL request JSON, as the GraphQL multipart request specification names it
    [<Literal>]
    let OperationsField = "operations"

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

type HttpContext with

    /// <summary>
    /// Uses the serializer options of <see cref="IGraphQLOptions"/> to deserialize the body of the
    /// <see cref="Microsoft.AspNetCore.Http.HttpRequest"/> asynchronously into an object of type 'T.
    /// A multipart or URL-encoded form request carries the JSON in its <c>operations</c> field,
    /// as the GraphQL multipart request specification defines. The body of a form request without that field is taken for the JSON.
    /// </summary>
    /// <remarks>
    /// A body that is not JSON of the expected shape is answered with a 400 problem details result. The result never repeats the
    /// body. It quotes at most the first 256 characters of the reason the deserializer gives, because such a reason can name parts
    /// of the body.
    /// </remarks>
    /// <typeparam name="'T">Type to deserialize to</typeparam>
    /// <param name="expectedJson">An example of the expected JSON, which a 400 result shows the client.</param>
    /// <returns>
    /// The deserialized object, or the problem details <see cref="IResult"/> that tells why the body could not be deserialized.
    /// </returns>
    [<Extension>]
    member ctx.TryBindJsonAsync<'T>(expectedJson : string) = taskResult {
        let serializerOptions = ctx.RequestServices.GetRequiredService<IOptions<IGraphQLOptions>>().Value.SerializerOptions
        let request = ctx.Request

        try
            let! jsonStream =
                task {
                    if request.HasFormContentType then
                        let! form = request.ReadFormAsync(ctx.RequestAborted)
                        match form.TryGetValue(RequestBody.OperationsField) with
                        | true, values when values.Count > 0 ->
                            let bytes = System.Text.Encoding.UTF8.GetBytes(values[0])
                            return new MemoryStream(bytes) :> Stream
                        | _ ->
                            return request.Body
                    else
                        if not request.Body.CanSeek then
                            request.EnableBuffering()
                        return request.Body
                }

            return! JsonSerializer.DeserializeAsync<'T>(jsonStream, serializerOptions, ctx.RequestAborted)
        with :? JsonException as ex ->
            return! Error (RequestBody.invalidJson request expectedJson ex.Message)
    }
