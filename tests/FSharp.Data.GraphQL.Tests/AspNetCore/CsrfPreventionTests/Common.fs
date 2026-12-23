/// Helpers of the tests of the CSRF prevention of the request handler
module internal FSharp.Data.GraphQL.Tests.AspNetCore.CsrfPreventionTests.Common

open System
open System.Collections.Generic
open System.IO
open System.Linq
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

[<Literal>]
let Boundary = "csrf-test-boundary"

let private operationJson = requestBody "query { hero(id: \"1000\") { id } }"

/// <summary>
/// The body of a GraphQL request in each encoding the handler reads: <c>form</c> and <c>multipart</c> carry the
/// operation in the <c>operations</c> field as the GraphQL multipart request specification does, and <c>json</c>
/// is the operation itself, whatever <c>Content-Type</c> the request claims.
/// </summary>
let bodyOf (encoding : string) : Task<byte array> =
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
let send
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

    let! outcome = handler.HandleAsync ()
    let! response = executeOutcome ctx outcome

    if response.Body = "" then
        return struct {| StatusCode = response.StatusCode; Body = JsonElement () |}
    else
        use document = JsonDocument.Parse response.Body
        return struct {| StatusCode = response.StatusCode; Body = document.RootElement.Clone () |}
}

let sendWithDefaults = send id

let withoutCsrfPrevention (options : GraphQLOptions<Root>) = { options with CsrfPrevention = ValueNone }

let contentType (value : string) = struct (HeaderNames.ContentType, value)

/// The preflight header that the GraphQL client of this repository sends
let preflight = struct (CsrfPreventionHeaders.GraphQLPreflight, "1")

/// The response body for a failure message, cut short so that a whole introspection result does not drown the message
let private describe (body : JsonElement) =
    let text = body.GetRawText ()
    if text.Length <= 300 then
        text
    else
        text.Substring (0, 300) + "…"

/// Asserts that the handler refused to execute the request as a potential cross-site request forgery and returns the error message
let assertBlocked (response : struct {| StatusCode : int; Body : JsonElement |}) =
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
let assertOperationExecuted = assertExecuted "hero"

/// What the handler answers a request without an operation with
let assertIntrospectionExecuted = assertExecuted "__schema"
