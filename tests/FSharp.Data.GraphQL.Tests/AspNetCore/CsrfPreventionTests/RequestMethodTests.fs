module FSharp.Data.GraphQL.Tests.AspNetCore.CsrfPreventionTests.RequestMethodTests

open System.Net.Mime
open System.Text.Json
open System.Threading.Tasks
open Microsoft.AspNetCore.Http
open Microsoft.Extensions.Primitives
open Microsoft.Net.Http.Headers
open Xunit

open FSharp.Data.GraphQL.Server.AspNetCore
open FSharp.Data.GraphQL.Tests.AspNetCore
open FSharp.Data.GraphQL.Tests.AspNetCore.CsrfPreventionTests.Common
open FSharp.Data.GraphQL.Tests.AspNetCore.RequestHandlerHelpers

/// The headers of the CORS preflight that a browser sends before a POST request
let private corsPreflightHeaders = [|
    struct (HeaderNames.Origin, "https://example.com")
    struct (HeaderNames.AccessControlRequestMethod, HttpMethods.Post)
|]

[<Fact>]
let ``A CORS preflight is answered without executing anything`` () : Task = task {
    // A preflight is an OPTIONS request without the custom headers of the request it asks about, so it must not be blocked
    let! body = bodyOf "json"

    let! response =
        sendWithDefaults
            HttpMethods.Options
            [|
                yield! corsPreflightHeaders
                contentType MediaTypeNames.Text.Plain
            |]
            body

    Assert.Equal (StatusCodes.Status204NoContent, response.StatusCode)
    Assert.Equal (JsonValueKind.Undefined, response.Body.ValueKind)
}

[<Fact>]
let ``A CORS preflight is not to be executed by an override of HandleAsync`` () =
    let struct (handler, _, _, scope) =
        createHandlerFor<DefaultGraphQLRequestHandler<Root>> (fun ctx ->
            ctx.Request.Method <- HttpMethods.Options
            for struct (name, value) in corsPreflightHeaders do
                ctx.Request.Headers[name] <- StringValues value
        )
    use _ = scope

    match handler.CheckCsrfPrevention () with
    | Error result -> Assert.IsType<HttpResults.NoContent> result |> ignore
    | Ok () -> fail "Expected a CORS preflight to be answered instead of executed"
