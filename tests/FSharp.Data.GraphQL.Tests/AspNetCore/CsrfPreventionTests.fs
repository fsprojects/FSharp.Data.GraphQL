module FSharp.Data.GraphQL.Tests.AspNetCore.CsrfPreventionTests

open System
open System.Collections.Generic
open System.Collections.Immutable
open System.IO
open System.Linq
open System.Net.Http
open System.Net.Mime
open System.Text
open System.Text.Json
open System.Threading.Tasks
open Microsoft.AspNetCore.Http
open Microsoft.Extensions.Options
open Microsoft.Extensions.Primitives
open Microsoft.Net.Http.Headers
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Server.AspNetCore
open FSharp.Data.GraphQL.Tests.AspNetCore.RequestHandlerExtensibilityTests

[<Literal>]
let private Boundary = "csrf-test-boundary"

let private operationJson = JsonSerializer.Serialize {| query = "query { hero(id: \"1000\") { id } }" |}

/// <summary>
/// The body of a GraphQL request in each encoding the handler reads: <c>form</c> and <c>multipart</c> carry the
/// operation in the <c>operations</c> field as the GraphQL multipart request specification does, and <c>json</c>
/// is the operation itself, whatever <c>Content-Type</c> the request claims.
/// </summary>
let private bodyOf (encoding : string) : Task<byte array> =
    match encoding with
    | "form" -> (new FormUrlEncodedContent ([| KeyValuePair ("operations", operationJson) |])).ReadAsByteArrayAsync()
    | "multipart" ->
        let content = new MultipartFormDataContent (Boundary)
        content.Add (new StringContent (operationJson), "operations")
        content.ReadAsByteArrayAsync ()
    | "json" -> Task.FromResult (Encoding.UTF8.GetBytes operationJson)
    | encoding -> raise (ArgumentOutOfRangeException (nameof encoding, encoding, "Unknown request body encoding"))

/// <summary>
/// Runs one request through the handler that the real registration of the services provides, executes the
/// <see cref="IResult"/> it returns into the response, as the Giraffe and Oxpecker integrations do, and returns the
/// status code of the response with its JSON body.
/// </summary>
let private send
    (configureOptions : GraphQLOptions<Root> -> GraphQLOptions<Root>)
    (method : string)
    (headers : struct (string * string) array)
    (body : byte array)
    : Task<struct {| StatusCode : int; Body : JsonElement |}> = task {
    // A header given several times is one header with several values
    let headersByName =
        headers.ToLookup ((fun struct (name, _) -> name), (fun struct (_, value) -> value), StringComparer.OrdinalIgnoreCase)
    let struct (handler, _, ctx, scope) =
        createConfiguredHandlerFor<DefaultGraphQLRequestHandler<Root>> configureOptions (fun ctx ->
            ctx.Request.Method <- method
            for header in headersByName do
                ctx.Request.Headers[header.Key] <- StringValues (Seq.toArray header)
            ctx.Request.Body <- new MemoryStream (body)
            ctx.Request.ContentLength <- int64 body.Length
        )
    use _ = scope
    use responseBody = new MemoryStream ()
    ctx.Response.Body <- responseBody

    let! outcome = handler.HandleAsync ()
    let result =
        match outcome with
        | Ok result
        | Error result -> result
    do! result.ExecuteAsync ctx

    responseBody.Position <- 0L
    if responseBody.Length = 0L then
        return struct {| StatusCode = ctx.Response.StatusCode; Body = JsonElement () |}
    else
        use! document = JsonDocument.ParseAsync responseBody
        return struct {| StatusCode = ctx.Response.StatusCode; Body = document.RootElement.Clone () |}
}

let private sendWithDefaults = send id

let private withoutCsrfPrevention (options : GraphQLOptions<Root>) = { options with CsrfPrevention = ValueNone }

let private withRequestHeaders (headerNames : string array) (options : GraphQLOptions<Root>) = {
    options with
        CsrfPrevention = ValueSome { RequestHeaders = ImmutableHashSet.CreateRange headerNames }
}

let private contentType (value : string) = struct (HeaderNames.ContentType, value)

/// The preflight header that the GraphQL client of this repository sends
let private preflight = struct (CsrfPreventionHeaders.GraphQLPreflight, "1")

/// The response body for a failure message, cut short so that a whole introspection result does not drown the message
let private describe (body : JsonElement) =
    let text = body.GetRawText ()
    if text.Length <= 300 then
        text
    else
        text.Substring (0, 300) + "…"

/// Asserts that the handler refused to execute the request as a potential cross-site request forgery and returns the error message
let private assertBlocked (response : struct {| StatusCode : int; Body : JsonElement |}) =
    Assert.Equal (StatusCodes.Status400BadRequest, response.StatusCode)
    let hasData, _ = response.Body.TryGetProperty "data"
    Assert.False (hasData, $"Expected a blocked request to produce no data, but got: {describe response.Body}")

    match response.Body.TryGetProperty "errors" with
    | true, errors ->
        let error = Assert.Single (errors.EnumerateArray ())
        let message = error.GetProperty("message").GetString()
        Assert.Contains ("blocked as a potential Cross-Site Request Forgery (CSRF)", message, StringComparison.Ordinal)

        // The code Apollo Server reports a blocked request with, which clients written for it may match
        Assert.Equal (CsrfPrevention.BlockedRequestCode, error.GetProperty("extensions").GetProperty("code").GetString ())
        message
    | false, _ ->
        fail $"Expected a GraphQL error explaining the block, but the response has no errors: {describe response.Body}"
        ""

/// Asserts that the handler executed the request and the response data carries the given root field
let private assertExecuted (rootField : string) (response : struct {| StatusCode : int; Body : JsonElement |}) =
    Assert.Equal (StatusCodes.Status200OK, response.StatusCode)
    let hasErrors, _ = response.Body.TryGetProperty "errors"
    Assert.False (hasErrors, $"Expected the request to be executed without errors, but got: {describe response.Body}")

    match response.Body.TryGetProperty "data" with
    | true, data ->
        let hasRootField, _ = data.TryGetProperty rootField
        Assert.True (hasRootField, $"Expected the data to contain '{rootField}', but got: {describe response.Body}")
    | false, _ -> fail $"Expected the response to carry data, but got: {describe response.Body}"

/// The operation the request bodies of these tests carry
let private assertOperationExecuted = assertExecuted "hero"

/// What the handler answers a request without an operation with
let private assertIntrospectionExecuted = assertExecuted "__schema"

/// Every simple Content-Type, in spellings a browser may send, with the encoding of a body the handler reads for it
let simpleContentTypes =
    TheoryData<string, string> [|
        struct (MediaTypeNames.Text.Plain, "json")
        struct ($"{MediaTypeNames.Text.Plain};charset=UTF-8", "json")
        // Spelled out, as its case differs from the constant on purpose
        struct ("Text/Plain", "json")
        struct ($" {MediaTypeNames.Text.Plain} ; charset=utf-8", "json")
        struct (MediaTypeNames.Application.FormUrlEncoded, "form")
        struct (MediaTypeNames.Application.FormUrlEncoded.ToUpperInvariant () + "; charset=utf-8", "form")
        struct ($"{MediaTypeNames.Multipart.FormData}; boundary={Boundary}", "multipart")
        // Spelled out, as its case differs from the constant on purpose
        struct ($"Multipart/Form-Data; boundary=\"{Boundary}\"", "multipart")
    |]

[<Theory>]
[<MemberData(nameof simpleContentTypes)>]
let ``POST with a content type a browser does not preflight is blocked without a preflight header`` (mediaType : string, encoding : string) : Task =
    task {
        let! body = bodyOf encoding

        let! response = sendWithDefaults HttpMethods.Post [| contentType mediaType |] body

        assertBlocked response |> ignore
    }

[<Theory>]
[<MemberData(nameof simpleContentTypes)>]
let ``POST with a content type a browser does not preflight is executed with a preflight header`` (mediaType : string, encoding : string) : Task =
    task {
        let! body = bodyOf encoding

        let! response = sendWithDefaults HttpMethods.Post [| contentType mediaType; preflight |] body

        assertOperationExecuted response
    }

/// The values of Content-Type headers that are not one valid media type, so that they do not show whether a browser preflighted
/// the request that carries them
let invalidContentTypes =
    TheoryData<string array> [|
        [| "" |]
        [| "garbage" |]
        [| $"{MediaTypeNames.Text.Plain} a" |]
        [| $"{MediaTypeNames.Text.Plain}, {MediaTypeNames.Text.Plain}" |]
        [| $"{MediaTypeNames.Text.Plain},{MediaTypeNames.Application.Json}" |]
        [| $"{MediaTypeNames.Text.Plain};,{MediaTypeNames.Application.Json}" |]
        [| MediaTypeNames.Text.Plain; MediaTypeNames.Text.Plain |]
        [| MediaTypeNames.Text.Plain; MediaTypeNames.Application.Json |]
        [| MediaTypeNames.Application.Json; MediaTypeNames.Text.Plain |]
        // The property of the request that joins the values leaves the empty ones out
        [| ""; MediaTypeNames.Application.Json |]
        [| MediaTypeNames.Application.Json; "" |]
        // The parser of ASP.NET Core skips the white space around the slash
        [| "application / json" |]
        [| "application /json" |]
        [| "application/ json; charset=utf-8" |]
    |]

[<Theory>]
[<MemberData(nameof invalidContentTypes)>]
let ``POST with a content type that is not one media type is blocked without a preflight header`` (values : string array) : Task = task {
    let! body = bodyOf "json"

    let! response = sendWithDefaults HttpMethods.Post (values |> Array.map contentType) body

    assertBlocked response |> ignore
}

[<Theory>]
[<MemberData(nameof invalidContentTypes)>]
let ``POST with a content type that is not one media type is executed with a preflight header`` (values : string array) : Task = task {
    let! body = bodyOf "json"

    let! response =
        sendWithDefaults
            HttpMethods.Post
            [|
                yield! values |> Seq.map contentType
                preflight
            |]
            body

    assertOperationExecuted response
}

[<Fact>]
let ``POST without a content type is blocked without a preflight header`` () : Task = task {
    let! body = bodyOf "json"

    let! response = sendWithDefaults HttpMethods.Post [||] body

    assertBlocked response |> ignore
}

[<Fact>]
let ``POST without a content type is executed with a preflight header`` () : Task = task {
    let! body = bodyOf "json"

    let! response = sendWithDefaults HttpMethods.Post [| preflight |] body

    assertOperationExecuted response
}

[<Fact>]
let ``POST with an empty preflight header is blocked`` () : Task = task {
    let! body = bodyOf "json"

    let! response =
        sendWithDefaults
            HttpMethods.Post
            [|
                contentType MediaTypeNames.Text.Plain
                struct (CsrfPreventionHeaders.GraphQLPreflight, "")
            |]
            body

    assertBlocked response |> ignore
}

[<Fact>]
let ``POST with a preflight header sent twice with empty values is blocked`` () : Task = task {
    let! body = bodyOf "json"

    let! response =
        sendWithDefaults
            HttpMethods.Post
            [|
                contentType MediaTypeNames.Text.Plain
                struct (CsrfPreventionHeaders.GraphQLPreflight, "")
                struct (CsrfPreventionHeaders.GraphQLPreflight, "")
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
    let! body = bodyOf "json"

    let! response =
        sendWithDefaults HttpMethods.Post [| contentType MediaTypeNames.Text.Plain; struct (headerName, "true") |] body

    assertOperationExecuted response
}

[<Fact>]
let ``GET is blocked without a preflight header`` () : Task = task {
    let! response = sendWithDefaults HttpMethods.Get [||] [||]

    assertBlocked response |> ignore
}

[<Fact>]
let ``GET is executed with a preflight header`` () : Task = task {
    let! response = sendWithDefaults HttpMethods.Get [| preflight |] [||]

    assertIntrospectionExecuted response
}

[<Fact>]
let ``GET with a content type a browser preflights is executed without a preflight header`` () : Task = task {
    let! response = sendWithDefaults HttpMethods.Get [| contentType MediaTypeNames.Application.Json |] [||]

    assertIntrospectionExecuted response
}

[<Theory>]
[<InlineData(MediaTypeNames.Application.Json)>]
[<InlineData(MediaTypeNames.Application.Json + "; charset=utf-8")>]
[<InlineData(MediaTypeNames.Application.Json + ";")>]
[<InlineData(" " + MediaTypeNames.Application.Json + " ; charset=utf-8")>]
// The media type of the GraphQL over HTTP specification, which nothing names yet
[<InlineData("application/graphql-response+json")>]
let ``POST with a content type a browser preflights is executed without a preflight header`` (mediaType : string) : Task = task {
    let! body = bodyOf "json"

    let! response = sendWithDefaults HttpMethods.Post [| contentType mediaType |] body

    assertOperationExecuted response
}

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
let ``A CORS preflight is answered without executing anything when CSRF prevention is off`` () : Task = task {
    let! response = send withoutCsrfPrevention HttpMethods.Options corsPreflightHeaders [||]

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

[<Fact>]
let ``An OPTIONS request without an origin is not a CORS preflight`` () : Task = task {
    let! response =
        sendWithDefaults HttpMethods.Options [| struct (HeaderNames.AccessControlRequestMethod, HttpMethods.Post) |] [||]

    assertBlocked response |> ignore
}

/// The methods a middleware overriding the method from a form field could give a form posted from another site
let overriddenMethods =
    TheoryData<string> [| HttpMethods.Put; HttpMethods.Delete; HttpMethods.Patch; HttpMethods.Options |]

[<Theory>]
[<MemberData(nameof overriddenMethods)>]
let ``A request with a content type a browser does not preflight is blocked whatever its method`` (method : string) : Task = task {
    let! body = bodyOf "form"

    let! response = sendWithDefaults method [| contentType MediaTypeNames.Application.FormUrlEncoded |] body

    assertBlocked response |> ignore
}

[<Fact>]
let ``The error of a blocked request explains how to get through`` () : Task = task {
    let! response = sendWithDefaults HttpMethods.Get [||] [||]

    let message = assertBlocked response
    // Both lists are in ordinal order, whatever order the sets they come from enumerate in
    Assert.Equal (
        "This operation has been blocked as a potential Cross-Site Request Forgery (CSRF). "
        + $"Please either specify one '{HeaderNames.ContentType}' header with a valid media type that is not one of "
        + $"{MediaTypeNames.Application.FormUrlEncoded}, {MediaTypeNames.Multipart.FormData}, {MediaTypeNames.Text.Plain}, "
        + "or provide a non-empty value for one of the following headers: "
        + $"{CsrfPreventionHeaders.ApolloRequirePreflight}, {CsrfPreventionHeaders.GraphQLPreflight}, "
        + $"{CsrfPreventionHeaders.ApolloOperationName}.",
        message
    )
}

[<Theory>]
[<MemberData(nameof simpleContentTypes)>]
let ``POST with a content type a browser does not preflight is executed without a preflight header when CSRF prevention is off``
    (mediaType : string, encoding : string)
    : Task = task {
    let! body = bodyOf encoding

    let! response = send withoutCsrfPrevention HttpMethods.Post [| contentType mediaType |] body

    assertOperationExecuted response
}

[<Fact>]
let ``POST without a content type is executed without a preflight header when CSRF prevention is off`` () : Task = task {
    let! body = bodyOf "json"

    let! response = send withoutCsrfPrevention HttpMethods.Post [||] body

    assertOperationExecuted response
}

[<Fact>]
let ``GET is executed without a preflight header when CSRF prevention is off`` () : Task = task {
    let! response = send withoutCsrfPrevention HttpMethods.Get [||] [||]

    assertIntrospectionExecuted response
}

/// A header of an application, which only its own clients send
[<Literal>]
let private AppPreflightHeader = "X-App-Preflight"

[<Fact>]
let ``Configured request headers replace the default ones`` () : Task = task {
    let sendWithAppHeader = send (withRequestHeaders [| AppPreflightHeader |]) HttpMethods.Post
    let! body = bodyOf "json"

    // A default header does not let a request through any more
    let! defaultHeaderResponse = sendWithAppHeader [| contentType MediaTypeNames.Text.Plain; preflight |] body
    let message = assertBlocked defaultHeaderResponse
    Assert.EndsWith ($"for one of the following headers: {AppPreflightHeader}.", message, StringComparison.Ordinal)

    // The configured one does
    let! appHeaderResponse =
        sendWithAppHeader [| contentType MediaTypeNames.Text.Plain; struct (AppPreflightHeader, "1") |] body
    assertOperationExecuted appHeaderResponse
}

[<Theory>]
[<InlineData("Content-Type")>]
// Spelled out, as its case differs from the constant on purpose
[<InlineData("origin")>]
[<InlineData("Sec-Fetch-Mode")>]
[<InlineData("X-Requested-With")>]
[<InlineData("Intervention")>]
let ``A configured request header a browser sends without a preflight is rejected`` (headerName : string) : Task = task {
    let withUnsuitableHeader = withRequestHeaders [| AppPreflightHeader; headerName |]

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
                (withRequestHeaders [| headerName |])
                HttpMethods.Post
                [| contentType MediaTypeNames.Application.Json |]
                [||]
            :> Task
        )

    Assert.EndsWith ($"these are not: '{headerName}'.", error.Message, StringComparison.Ordinal)
}

[<Fact>]
let ``No configured request header lets only requests a browser preflights through`` () : Task = task {
    let sendWithoutHeaders = send (withRequestHeaders [||]) HttpMethods.Post
    let! body = bodyOf "json"

    let! simpleResponse = sendWithoutHeaders [| contentType MediaTypeNames.Text.Plain; preflight |] body
    let message = assertBlocked simpleResponse
    Assert.DoesNotContain ("following headers", message, StringComparison.Ordinal)

    let! jsonResponse = sendWithoutHeaders [| contentType MediaTypeNames.Application.Json |] body
    assertOperationExecuted jsonResponse
}
