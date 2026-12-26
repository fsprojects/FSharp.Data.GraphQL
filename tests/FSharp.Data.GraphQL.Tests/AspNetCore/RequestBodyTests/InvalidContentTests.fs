module FSharp.Data.GraphQL.Tests.AspNetCore.RequestBodyTests.InvalidContentTests

open System.Net.Mime
open System.Threading.Tasks
open Microsoft.AspNetCore.Http
open Xunit

open FSharp.Data.GraphQL.Server.AspNetCore
open FSharp.Data.GraphQL.Tests.AspNetCore.RequestBodyTests.Common
open FSharp.Data.GraphQL.Tests.AspNetCore.RequestHandlerHelpers

[<Fact>]
let ``JSON body with a syntax error is answered with 400 without repeating the body`` () : Task = task {
    let body = $$"""{"query":"{ hero(id: \"1000\") { id } }","variables":{"token":"{{Marker}}"} oops"""

    let! response = postTextAsync MediaTypeNames.Application.Json body

    response
    |> assertProblem StatusCodes.Status400BadRequest RequestBody.InvalidJsonTitle
    response |> assertDoesNotEcho Marker
}

[<Theory>]
[<InlineData("null")>]
[<InlineData("""{"query":null}""")>]
let ``JSON body that is null or has a null query is answered with 400`` (body : string) : Task = task {
    let! response = postTextAsync MediaTypeNames.Application.Json body

    assertStatus StatusCodes.Status400BadRequest response
}

[<Fact>]
let ``GraphQL syntax error is answered with 400 quoting at most a short excerpt of the query`` () : Task = task {
    // The parser error quotes the line around the error position, which here is a single very long line
    let longTail = String.replicate 100 Marker
    let body = requestBody $$"""{ hero(id: "1000") { id ! {{longTail}} } }"""

    let! response = postTextAsync MediaTypeNames.Application.Json body

    response
    |> assertProblem StatusCodes.Status400BadRequest "Cannot parse GraphQL query"
    response |> assertDoesNotEcho longTail
}

[<Fact>]
let ``Multipart operations with a syntax error are answered with 400 without repeating the body`` () : Task = task {
    let struct (contentType, body) =
        formRequest true [|
            struct (RequestBody.OperationsField,
                    $$"""{"query":"{ hero(id: \"1000\") { id } }","variables":{"token":"{{Marker}}"} oops""")
            struct (RequestBody.MapField, "{}")
        |]

    let! response = postTextAsync contentType body

    response
    |> assertProblem StatusCodes.Status400BadRequest RequestBody.InvalidJsonTitle
    response |> assertDoesNotEcho Marker
}
