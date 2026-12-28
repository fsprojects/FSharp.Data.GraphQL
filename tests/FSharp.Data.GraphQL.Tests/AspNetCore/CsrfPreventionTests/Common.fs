/// Helpers of the tests of the CSRF prevention of the request handler
module internal FSharp.Data.GraphQL.Tests.AspNetCore.CsrfPreventionTests.Common

open System
open System.Collections.Generic
open System.IO
open System.Net.Http
open System.Net.Mime
open System.Text
open System.Text.Json
open System.Threading.Tasks
open Microsoft.AspNetCore.Http
open Microsoft.Extensions.Primitives
open Microsoft.Net.Http.Headers
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Server.AspNetCore
open FSharp.Data.GraphQL.Tests.AspNetCore
open FSharp.Data.GraphQL.Tests.AspNetCore.RequestHandlerHelpers

let private operationJson = requestBody "query { hero(id: \"1000\") { id } }"

/// <summary>
/// The body of a GraphQL request of each media type the handler reads: a URL-encoded and a multipart form carry the
/// operation in the <see cref="RequestBody.OperationsField"/> field, as the GraphQL multipart request specification does,
/// and a JSON body is the operation itself. The <c>Content-Type</c> header is given apart, so it may claim another type.
/// </summary>
let bodyOf (mediaType : string) : Task<byte array> =
    match mediaType with
    | MediaTypeNames.Application.FormUrlEncoded ->
        (new FormUrlEncodedContent ([| KeyValuePair (RequestBody.OperationsField, operationJson) |])).ReadAsByteArrayAsync ()
    | MediaTypeNames.Multipart.FormData ->
        let content = new MultipartFormDataContent (RequestBodyTests.Common.Boundary)
        content.Add (new StringContent (operationJson), RequestBody.OperationsField)
        content.ReadAsByteArrayAsync ()
    | MediaTypeNames.Application.Json -> Task.FromResult (Encoding.UTF8.GetBytes operationJson)
    | mediaType -> raise (ArgumentOutOfRangeException (nameof mediaType, mediaType, "Unknown request body media type"))

/// <summary>
/// Runs one request through the handler that the real registration of the services provides, executes the
/// <see cref="IResult"/> it returns into the response, as the Giraffe and Oxpecker integrations do, and returns the
/// status code of the response with its JSON body.
/// </summary>
let send
    (configureOptions : GraphQLOptions<Root> -> GraphQLOptions<Root>)
    (method : string)
    (headers : struct (string * StringValues) IReadOnlyList)
    (body : byte array)
    : Task<struct {| StatusCode : int; Body : JsonElement |}> = task {
    let struct (handler, _, ctx, scope) =
        createConfiguredHandlerFor<DefaultGraphQLRequestHandler<Root>> configureOptions (fun ctx ->
            ctx.Request.Method <- method
            for struct (name, values) in headers do
                ctx.Request.Headers.Add (name, values)
            ctx.Request.Body <- new MemoryStream (body)
            ctx.Request.ContentLength <- int64 body.Length
        )
    use _ = scope

    let! outcome = handler.HandleAsync ()
    let! response = executeOutcome ctx outcome

    if response.Body = "" then
        return struct {| StatusCode = response.StatusCode; Body = JsonElement () |}
    else
        use document = JsonDocument.Parse response.Body
        return struct {| StatusCode = response.StatusCode; Body = document.RootElement.Clone () |}
}

let sendWithDefaults method headers body = send id method headers body

let contentType (value : string) = struct (HeaderNames.ContentType, StringValues value)
