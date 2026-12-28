module FSharp.Data.GraphQL.Tests.AspNetCore.RequestBodyTests.LimitTests

open System.Net.Mime
open System.Threading.Tasks
open Microsoft.AspNetCore.Http
open Xunit

open FSharp.Data.GraphQL.Server.AspNetCore
open FSharp.Data.GraphQL.Tests.AspNetCore.RequestBodyTests.Common
open FSharp.Data.GraphQL.Tests.AspNetCore.RequestHandlerHelpers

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
