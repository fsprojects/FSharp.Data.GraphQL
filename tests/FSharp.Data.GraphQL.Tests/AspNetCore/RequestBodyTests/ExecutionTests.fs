module FSharp.Data.GraphQL.Tests.AspNetCore.RequestBodyTests.ExecutionTests

open System
open System.IO
open System.Net.Mime
open System.Threading.Tasks
open Microsoft.AspNetCore.Http
open Xunit

open FSharp.Data.GraphQL.Server.AspNetCore
open FSharp.Data.GraphQL.Tests.AspNetCore
open FSharp.Data.GraphQL.Tests.AspNetCore.RequestBodyTests.Common
open FSharp.Data.GraphQL.Tests.AspNetCore.RequestHandlerHelpers

[<Fact>]
let ``Multipart request that follows the client format is executed`` () : Task = task {
    let! response = postTextAsync MultipartContentType (multipartBody (clientStyleParts ValidMap))

    assertExecuted response
}

/// Middleware that logs requests, for example, enables buffering to read the body, and should rewind it, but may not do it. When it
/// only enables buffering, the length of the body is zero until something reads it
[<Theory>]
[<InlineData(false, false)>]
[<InlineData(true, true)>]
[<InlineData(true, false)>]
let ``Body that other middleware has buffered is executed`` (alreadyRead : bool) (rewound : bool) : Task = task {
    let! response =
        postAsync MediaTypeNames.Application.Json (forwardOnlyBodyStream ValidOperations) (fun ctx ->
            ctx.Request.EnableBuffering ()

            if alreadyRead then
                ctx.Request.Body.CopyTo Stream.Null

            if rewound then
                ctx.Request.Body.Position <- 0L
        )

    assertExecuted response
}

[<Fact>]
let ``Request is executed after a derived handler has checked its operation type`` () : Task = task {
    let struct (handler, ctx, cleanup) =
        createPostHandler MediaTypeNames.Application.Json (forwardOnlyBodyStream ValidOperations) ignore
    use _ = cleanup

    let! _ = handler.CheckOperationType ()
    let! outcome = handler.HandleAsync ()
    let! response = executeOutcome ctx outcome

    assertExecuted response
}

/// Middleware that checks antiforgery tokens, for example, reads the form, which leaves the body at its end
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
