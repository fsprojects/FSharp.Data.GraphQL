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

let contentType (value : string) = struct (HeaderNames.ContentType, value)
