module FSharp.Data.GraphQL.Tests.AspNetCore.CsrfPreventionTests.ContentTypeTests

open System.Net.Mime
open System.Threading.Tasks
open Microsoft.AspNetCore.Http
open Microsoft.Extensions.Primitives
open Microsoft.Net.Http.Headers
open Xunit

open FSharp.Data.GraphQL.Tests.AspNetCore
open FSharp.Data.GraphQL.Tests.AspNetCore.CsrfPreventionTests.Common

/// Every simple Content-Type, in spellings a browser may send, with the media type of a body the handler reads for it
let simpleContentTypes =
    TheoryData<string, string> [|
        struct (MediaTypeNames.Text.Plain, MediaTypeNames.Application.Json)
        struct ($"{MediaTypeNames.Text.Plain};charset=UTF-8", MediaTypeNames.Application.Json)
        // Spelled out, as its case differs from the constant on purpose
        struct ("Text/Plain", MediaTypeNames.Application.Json)
        struct ($" {MediaTypeNames.Text.Plain} ; charset=utf-8", MediaTypeNames.Application.Json)
        struct (MediaTypeNames.Application.FormUrlEncoded, MediaTypeNames.Application.FormUrlEncoded)
        struct (
            MediaTypeNames.Application.FormUrlEncoded.ToUpperInvariant () + "; charset=utf-8",
            MediaTypeNames.Application.FormUrlEncoded
        )
        struct (RequestBodyTests.Common.MultipartContentType, MediaTypeNames.Multipart.FormData)
        // Spelled out, as its case differs from the constant on purpose
        struct ($"Multipart/Form-Data; boundary=\"{RequestBodyTests.Common.Boundary}\"", MediaTypeNames.Multipart.FormData)
    |]

[<Theory>]
[<MemberData(nameof simpleContentTypes)>]
let ``POST with a content type a browser does not preflight is blocked without a preflight header`` (mediaType : string, bodyType : string) : Task =
    task {
        let! body = bodyOf bodyType

        let! response = sendWithDefaults HttpMethods.Post [| contentType mediaType |] body

        assertBlocked response |> ignore
    }

[<Theory>]
[<MemberData(nameof simpleContentTypes)>]
let ``POST with a content type a browser does not preflight is executed with a preflight header`` (mediaType : string, bodyType : string) : Task =
    task {
        let! body = bodyOf bodyType

        let! response = sendWithDefaults HttpMethods.Post [| contentType mediaType; preflight |] body

        assertOperationExecuted response
    }

[<Theory>]
[<MemberData(nameof simpleContentTypes)>]
let ``POST with a content type a browser does not preflight is executed without a preflight header when CSRF prevention is off``
    (mediaType : string, bodyType : string)
    : Task = task {
    let! body = bodyOf bodyType

    let! response = send withoutCsrfPrevention HttpMethods.Post [| contentType mediaType |] body

    assertOperationExecuted response
}

/// One Content-Type header with the given values
let private contentTypeValues (values : string array) = struct (HeaderNames.ContentType, StringValues values)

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
    let! body = bodyOf MediaTypeNames.Application.Json

    let! response = sendWithDefaults HttpMethods.Post [| contentTypeValues values |] body

    assertBlocked response |> ignore
}

[<Theory>]
[<MemberData(nameof invalidContentTypes)>]
let ``POST with a content type that is not one media type is executed with a preflight header`` (values : string array) : Task = task {
    let! body = bodyOf MediaTypeNames.Application.Json

    let! response =
        sendWithDefaults HttpMethods.Post [| contentTypeValues values; preflight |] body

    assertOperationExecuted response
}

[<Fact>]
let ``POST without a content type is blocked without a preflight header`` () : Task = task {
    let! body = bodyOf MediaTypeNames.Application.Json

    let! response = sendWithDefaults HttpMethods.Post [||] body

    assertBlocked response |> ignore
}

[<Fact>]
let ``POST without a content type is executed with a preflight header`` () : Task = task {
    let! body = bodyOf MediaTypeNames.Application.Json

    let! response = sendWithDefaults HttpMethods.Post [| preflight |] body

    assertOperationExecuted response
}

[<Fact>]
let ``POST without a content type is executed without a preflight header when CSRF prevention is off`` () : Task = task {
    let! body = bodyOf MediaTypeNames.Application.Json

    let! response = send withoutCsrfPrevention HttpMethods.Post [||] body

    assertOperationExecuted response
}

[<Theory>]
[<InlineData(MediaTypeNames.Application.Json)>]
[<InlineData(MediaTypeNames.Application.Json + "; charset=utf-8")>]
[<InlineData(MediaTypeNames.Application.Json + ";")>]
[<InlineData(" " + MediaTypeNames.Application.Json + " ; charset=utf-8")>]
// The media type of the GraphQL over HTTP specification, which nothing names yet
[<InlineData("application/graphql-response+json")>]
let ``POST with a content type a browser preflights is executed without a preflight header`` (mediaType : string) : Task = task {
    let! body = bodyOf MediaTypeNames.Application.Json

    let! response = sendWithDefaults HttpMethods.Post [| contentType mediaType |] body

    assertOperationExecuted response
}
