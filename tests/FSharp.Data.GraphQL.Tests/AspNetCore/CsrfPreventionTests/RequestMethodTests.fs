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
    struct (HeaderNames.Origin, StringValues "https://example.com")
    struct (HeaderNames.AccessControlRequestMethod, StringValues HttpMethods.Post)
|]

[<Fact>]
let ``A CORS preflight is answered without executing anything`` () : Task = task {
    // A preflight is an OPTIONS request without the custom headers of the request it asks about, so it must not be blocked
    let! body = bodyOf MediaTypeNames.Application.Json
    // The handler asks for the root to execute an operation, so this notices one whose result is dropped
    let executions = ref 0
    let countExecutions (options : GraphQLOptions<Root>) = {
        options with
            RootFactory =
                fun ctx ->
                    executions.Value <- executions.Value + 1
                    options.RootFactory ctx
    }

    let! response =
        send
            countExecutions
            HttpMethods.Options
            [|
                yield! corsPreflightHeaders
                contentType MediaTypeNames.Text.Plain
            |]
            body

    Assert.Equal (StatusCodes.Status204NoContent, response.StatusCode)
    Assert.Equal (JsonValueKind.Undefined, response.Body.ValueKind)
    Assert.Equal (0, executions.Value)

    // The same body is executed when an ordinary request carries it
    let! executed = send countExecutions HttpMethods.Post [| contentType MediaTypeNames.Application.Json |] body

    Assert.Equal (StatusCodes.Status200OK, executed.StatusCode)
    Assert.Equal (1, executions.Value)
}

[<Fact>]
let ``A CORS preflight is not to be executed by an override of HandleAsync`` () =
    let struct (handler, _, _, scope) =
        createHandlerFor<DefaultGraphQLRequestHandler<Root>> (fun ctx ->
            ctx.Request.Method <- HttpMethods.Options
            for struct (name, values) in corsPreflightHeaders do
                ctx.Request.Headers[name] <- values
        )
    use _ = scope

    match handler.CheckCsrfPrevention () with
    | Error result -> Assert.IsType<HttpResults.NoContent> result |> ignore
    | Ok () -> fail "Expected a CORS preflight to be answered instead of executed"
