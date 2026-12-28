module FSharp.Data.GraphQL.Tests.AspNetCore.CsrfPreventionTests.PreflightHeaderTests

open System
open System.Collections.Immutable
open System.Net.Mime
open System.Threading.Tasks
open Microsoft.AspNetCore.Http
open Microsoft.Extensions.Hosting
open Microsoft.Extensions.Options
open Microsoft.Extensions.Primitives
open Microsoft.Net.Http.Headers
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Server.AspNetCore
open FSharp.Data.GraphQL.Tests.AspNetCore
open FSharp.Data.GraphQL.Tests.AspNetCore.CsrfPreventionTests.Common

let private withRequestHeaders (headerNames : ImmutableHashSet<string>) (options : GraphQLOptions<Root>) = {
    options with
        CsrfPrevention = ValueSome { RequestHeaders = headerNames }
}

[<Fact>]
let ``POST with an empty preflight header is blocked`` () : Task = task {
    let! body = bodyOf MediaTypeNames.Application.Json

    let! response =
        sendWithDefaults
            HttpMethods.Post
            [|
                contentType MediaTypeNames.Text.Plain
                struct (CsrfPreventionHeaders.GraphQLPreflight, StringValues "")
            |]
            body

    assertBlocked response |> ignore
}

[<Fact>]
let ``POST with a preflight header sent twice with empty values is blocked`` () : Task = task {
    let! body = bodyOf MediaTypeNames.Application.Json

    let! response =
        sendWithDefaults
            HttpMethods.Post
            [|
                contentType MediaTypeNames.Text.Plain
                struct (CsrfPreventionHeaders.GraphQLPreflight, StringValues [| ""; "" |])
            |]
            body

    assertBlocked response |> ignore
}

[<Theory>]
[<InlineData(CsrfPreventionHeaders.GraphQLPreflight)>]
// Spelled out, as its case differs from the constant on purpose
[<InlineData("graphql-preflight")>]
[<InlineData(CsrfPreventionHeaders.ApolloRequirePreflight)>]
[<InlineData(CsrfPreventionHeaders.ApolloOperationName)>]
let ``Each default preflight header lets a request a browser does not preflight through`` (headerName : string) : Task = task {
    let! body = bodyOf MediaTypeNames.Application.Json

    let! response =
        sendWithDefaults HttpMethods.Post [| contentType MediaTypeNames.Text.Plain; struct (headerName, StringValues "true") |] body

    assertOperationExecuted response
}

[<Fact>]
let ``The error of a blocked request explains how to get through`` () : Task = task {
    let! response = sendWithDefaults HttpMethods.Get [||] [||]

    let message = assertBlocked response
    // Both lists are in ordinal order, whatever order the sets they come from enumerate in
    let expected =
        String.Concat (
            "This operation has been blocked as a potential Cross-Site Request Forgery (CSRF). ",
            $"Please either specify one '{HeaderNames.ContentType}' header with a valid media type that is not one of ",
            $"{MediaTypeNames.Application.FormUrlEncoded}, {MediaTypeNames.Multipart.FormData}, {MediaTypeNames.Text.Plain}, ",
            "or provide a non-empty value for one of the following headers: ",
            $"{CsrfPreventionHeaders.ApolloRequirePreflight}, {CsrfPreventionHeaders.GraphQLPreflight}, ",
            $"{CsrfPreventionHeaders.ApolloOperationName}."
        )
    Assert.Equal (expected, message)
}

/// A header of an application, which only its own clients send
[<Literal>]
let private AppPreflightHeader = "X-App-Preflight"

[<Fact>]
let ``Configured request headers replace the default ones`` () : Task = task {
    let sendWithAppHeader = send (withRequestHeaders (ImmutableHashSet.Create AppPreflightHeader)) HttpMethods.Post
    let! body = bodyOf MediaTypeNames.Application.Json

    // A default header does not let a request through any more
    let! defaultHeaderResponse = sendWithAppHeader [| contentType MediaTypeNames.Text.Plain; preflight |] body
    let message = assertBlocked defaultHeaderResponse
    Assert.EndsWith ($"for one of the following headers: {AppPreflightHeader}.", message, StringComparison.Ordinal)

    // The configured one does
    let! appHeaderResponse =
        sendWithAppHeader [| contentType MediaTypeNames.Text.Plain; struct (AppPreflightHeader, StringValues "1") |] body
    assertOperationExecuted appHeaderResponse
}

[<Theory>]
[<InlineData("Content-Type")>]
// Spelled out, as its case differs from the constant on purpose
[<InlineData("origin")>]
[<InlineData("Sec-Fetch-Mode")>]
[<InlineData("X-Requested-With")>]
[<InlineData("Intervention")>]
[<InlineData("Attribution-Reporting-Eligible")>]
[<InlineData("Available-Dictionary")>]
let ``A configured request header a browser sends without a preflight is rejected`` (headerName : string) : Task = task {
    let withUnsuitableHeader = withRequestHeaders (ImmutableHashSet.Create (AppPreflightHeader, headerName))

    let! error =
        Assert.ThrowsAsync<OptionsValidationException> (fun () ->
            send withUnsuitableHeader HttpMethods.Post [| contentType MediaTypeNames.Application.Json |] [||] :> Task
        )

    Assert.EndsWith ($"sends these without a preflight: {headerName}.", error.Message, StringComparison.Ordinal)
}

[<Theory>]
[<InlineData("")>]
[<InlineData("X-App-Preflight ")>]
[<InlineData(" X-App-Preflight")>]
[<InlineData("X App Preflight")>]
[<InlineData("X-App-Preflight:")>]
[<InlineData("X-App-Preflight=1")>]
[<InlineData("X-Äpp-Preflight")>]
let ``A configured request header that is not an HTTP header name is rejected`` (headerName : string) : Task = task {
    let! error =
        Assert.ThrowsAsync<OptionsValidationException> (fun () ->
            send
                (withRequestHeaders (ImmutableHashSet.Create headerName))
                HttpMethods.Post
                [| contentType MediaTypeNames.Application.Json |]
                [||]
            :> Task
        )

    Assert.EndsWith ($"these are not: '{headerName}'.", error.Message, StringComparison.Ordinal)
}

[<Fact>]
let ``A server with a configured request header a browser sends without a preflight does not start`` () : Task = task {
    let builder = Host.CreateEmptyApplicationBuilder null
    builder.Services.AddGraphQL<Root> (
        TestSchema.executor,
        (fun _ -> { RequestId = "test" }),
        Func<_, _> (withRequestHeaders (ImmutableHashSet.Create HeaderNames.Origin))
    )
    |> ignore
    use host = builder.Build ()

    let! error = Assert.ThrowsAsync<OptionsValidationException> (fun () -> host.StartAsync TestContext.Current.CancellationToken)

    Assert.EndsWith ($"sends these without a preflight: {HeaderNames.Origin}.", error.Message, StringComparison.Ordinal)
}

[<Fact>]
let ``No configured request header lets only requests a browser preflights through`` () : Task = task {
    let sendWithoutHeaders = send (withRequestHeaders ImmutableHashSet<string>.Empty) HttpMethods.Post
    let! body = bodyOf MediaTypeNames.Application.Json

    let! simpleResponse = sendWithoutHeaders [| contentType MediaTypeNames.Text.Plain; preflight |] body
    let message = assertBlocked simpleResponse
    Assert.DoesNotContain ("following headers", message, StringComparison.Ordinal)

    let! jsonResponse = sendWithoutHeaders [| contentType MediaTypeNames.Application.Json |] body
    assertOperationExecuted jsonResponse
}
