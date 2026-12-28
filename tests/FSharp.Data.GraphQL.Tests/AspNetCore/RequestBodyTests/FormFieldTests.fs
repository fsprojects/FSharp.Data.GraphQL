module FSharp.Data.GraphQL.Tests.AspNetCore.RequestBodyTests.FormFieldTests

open System
open System.Net.Mime
open System.Threading.Tasks
open Microsoft.AspNetCore.Http
open Xunit

open FSharp.Data.GraphQL.Server.AspNetCore
open FSharp.Data.GraphQL.Tests.AspNetCore.RequestBodyTests.Common

/// The character that a byte order mark decodes to, which a request body encodes back to the bytes EF BB BF
let private byteOrderMark = string (char 0xFEFF)

[<Fact>]
let ``Multipart request with a map that is not JSON is answered with 400`` () : Task = task {
    let body = multipartBody (clientStyleParts $$"""{"0": ["variables.file"], {{Marker}}""")

    let! response = postTextAsync MultipartContentType body

    response
    |> assertProblem StatusCodes.Status400BadRequest RequestBody.InvalidMultipartTitle
    response |> assertDoesNotEcho Marker
}

[<Theory>]
[<InlineData(true, RequestBody.OperationsField)>]
[<InlineData(true, RequestBody.MapField)>]
[<InlineData(false, RequestBody.OperationsField)>]
[<InlineData(false, RequestBody.MapField)>]
let ``Form request with a repeated field is answered with 400`` (multipart : bool, field : string) : Task = task {
    let repeated =
        if String.Equals (field, RequestBody.OperationsField, StringComparison.Ordinal) then
            ValidOperations
        else
            ValidMap
    let struct (contentType, body) =
        formRequest multipart [|
            struct (RequestBody.OperationsField, ValidOperations)
            struct (RequestBody.MapField, ValidMap)
            struct (field, repeated)
        |]

    let! response = postTextAsync contentType body

    response
    |> assertProblem StatusCodes.Status400BadRequest RequestBody.InvalidMultipartTitle
    Assert.Contains ($"'%s{field}'", problemDetail response, StringComparison.Ordinal)
}

[<Theory>]
[<InlineData("""[["variables.file"]]""")>]
[<InlineData("""{"0":"variables.file"}""")>]
[<InlineData("""{"0":[]}""")>]
[<InlineData("""{"0":[0]}""")>]
[<InlineData("""{"0":["query"]}""")>]
[<InlineData("""{"0":["variables"]}""")>]
[<InlineData("""{"0":["variables."]}""")>]
[<InlineData("""{"0":["variables..file"]}""")>]
[<InlineData("""{"0":["0.variables.file"]}""")>]
let ``Multipart request with a map that is not an object of variable paths is answered with 400`` (map : string) : Task = task {
    let! response = postTextAsync MultipartContentType (multipartBody (clientStyleParts map))

    response
    |> assertProblem StatusCodes.Status400BadRequest RequestBody.InvalidMultipartTitle
}

// The JSON parser accepts an escape sequence that is half of a surrogate pair, and the string only fails to decode when a path
// is read from it: the decoder throws InvalidOperationException, which is not a JsonException

[<Theory>]
[<InlineData("""{"0":["variables.\uD800"]}""")>]
[<InlineData("""{"0":["variables.\uDC00"]}""")>]
[<InlineData("""{"0":["variables.\uD800x"]}""")>]
[<InlineData("""{"0":["variables.\uD800\u0041"]}""")>]
[<InlineData("""{"0":["variables.file"],"1":["variables.\uD800"]}""")>]
let ``Multipart request with a map path that has an unpaired surrogate is answered with 400`` (map : string) : Task = task {
    let! response = postTextAsync MultipartContentType (multipartBody (clientStyleParts map))

    response
    |> assertProblem StatusCodes.Status400BadRequest RequestBody.InvalidMultipartTitle
    Assert.Contains ($"'%s{RequestBody.MapField}'", problemDetail response, StringComparison.Ordinal)
}

[<Fact>]
let ``URL-encoded request with a map path that has an unpaired surrogate is answered with 400`` () : Task = task {
    let struct (contentType, body) =
        formRequest false [|
            struct (RequestBody.OperationsField, ValidOperations)
            struct (RequestBody.MapField, """{"0":["variables.\uD800"]}""")
        |]

    let! response = postTextAsync contentType body

    response
    |> assertProblem StatusCodes.Status400BadRequest RequestBody.InvalidMultipartTitle
    Assert.Contains ($"'%s{RequestBody.MapField}'", problemDetail response, StringComparison.Ordinal)
}

/// The reader of a URL-encoded body keeps a byte order mark as the character U+FEFF in a field value, and the JSON parser of a
/// string rejects it, while the stream deserializer that read the field before skipped the mark. The reader of a multipart part
/// drops the mark itself
[<Theory>]
[<InlineData(true)>]
[<InlineData(false)>]
let ``Form request whose fields start with byte order marks is executed`` (multipart : bool) : Task = task {
    let struct (contentType, body) =
        formRequest multipart [|
            struct (RequestBody.OperationsField, byteOrderMark + ValidOperations)
            struct (RequestBody.MapField, byteOrderMark + ValidMap)
        |]

    let! response = postTextAsync contentType body

    assertExecuted response
}

/// The stream deserializer skipped one mark, so a second one is no JSON, as it was before
[<Fact>]
let ``URL-encoded request whose operations field starts with two byte order marks is answered with 400`` () : Task = task {
    let struct (contentType, body) =
        formRequest false [| struct (RequestBody.OperationsField, byteOrderMark + byteOrderMark + ValidOperations) |]

    let! response = postTextAsync contentType body

    response
    |> assertProblem StatusCodes.Status400BadRequest RequestBody.InvalidJsonTitle
}

/// A mark at the start of the body is part of the name of the first field, so that field is not the operations, as it was before
[<Fact>]
let ``URL-encoded body that starts with a byte order mark does not carry its first field as operations`` () : Task = task {
    let struct (contentType, body) =
        formRequest false [| struct (RequestBody.OperationsField, ValidOperations) |]

    let! response = postTextAsync contentType (byteOrderMark + body)

    response
    |> assertProblem StatusCodes.Status400BadRequest RequestBody.InvalidMultipartTitle
    Assert.Contains ($"'%s{RequestBody.OperationsField}'", problemDetail response, StringComparison.Ordinal)
}

/// A form request is read from its operations field alone, so a JSON body sent with a form content type, as `curl -d` and
/// `Invoke-RestMethod` send it unless told otherwise, is no GraphQL request, with or without a byte order mark
[<Theory>]
[<InlineData(false)>]
[<InlineData(true)>]
let ``JSON body with a URL-encoded content type is answered with 400 naming the operations field`` (withByteOrderMark : bool) : Task = task {
    let body = if withByteOrderMark then byteOrderMark + ValidOperations else ValidOperations

    let! response = postTextAsync MediaTypeNames.Application.FormUrlEncoded body

    response
    |> assertProblem StatusCodes.Status400BadRequest RequestBody.InvalidMultipartTitle
    let detail = problemDetail response
    Assert.Contains ($"'%s{RequestBody.OperationsField}'", detail, StringComparison.Ordinal)
    // The client is told what to do about it
    Assert.Contains (MediaTypeNames.Application.Json, detail, StringComparison.Ordinal)
}

/// The form readers replace what they cannot decode, so the handler never gets such a string, but the validation takes any string.
/// The inline data holds the code unit instead of the character, since a lone surrogate cannot be written into a test report.
[<Theory>]
[<InlineData(0xD800)>]
[<InlineData(0xDC00)>]
let ``Map text with an unpaired surrogate character is invalid`` (codeUnit : int) =
    let map = String.Concat ("""{"0":["variables.""", string (char codeUnit), """"]}""")

    match RequestForm.validateMap map with
    | Error detail -> Assert.Contains ($"'%s{RequestBody.MapField}'", detail, StringComparison.Ordinal)
    | Ok () -> fail $"Expected a map holding the unpaired surrogate U+%04X{codeUnit} to be invalid, but it is valid"
