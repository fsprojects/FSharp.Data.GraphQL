[<AutoOpen>]
module FSharp.Data.GraphQL.Server.AspNetCore.HttpContextExtensions

open System.IO
open System.Runtime.CompilerServices
open System.Text.Json
open Microsoft.AspNetCore.Http
open Microsoft.Extensions.DependencyInjection
open Microsoft.Extensions.Options

open FSharp.Core
open FsToolkit.ErrorHandling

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
