/// Converts recognized request body errors to problem details without repeating the body.
module internal FSharp.Data.GraphQL.Server.AspNetCore.RequestBody

open System
open Microsoft.AspNetCore.Http

open FSharp.Data.GraphQL

/// <summary>
/// The longest text that a problem response quotes from the reason a deserializer gives.
/// </summary>
/// <remarks>
/// Such a reason can quote the request body: System.Text.Json names the JSON path of the failure, which is built
/// from property names of the body. Cutting the reason keeps a response from reflecting more than a short excerpt of the
/// body, whatever the size of the body.
/// </remarks>
[<Literal>]
let MaxQuotedReasonLength = 256

[<Literal>]
let InvalidJsonTitle = "Invalid JSON body"

/// The form field that carries the GraphQL request JSON, as the GraphQL multipart request specification names it
[<Literal>]
let OperationsField = "operations"

/// <summary>Cuts a reason that may quote the request body to at most <see cref="MaxQuotedReasonLength"/> characters</summary>
let quote (reason : string) =
    if reason.Length <= MaxQuotedReasonLength then
        reason
    else
        // Cutting between the halves of a surrogate pair would leave an invalid character at the end
        let length =
            if Char.IsHighSurrogate (reason[MaxQuotedReasonLength - 1]) then
                MaxQuotedReasonLength - 1
            else
                MaxQuotedReasonLength
        String.Concat (reason.AsSpan (0, length), "...".AsSpan())

/// The response to a body that is not JSON of the expected shape: it shows the expected shape and the reason
/// of the deserializer, cut to a short excerpt, but never the body itself.
let invalidJson (request : HttpRequest) (expectedJson : string) (reason : string) : IResult =
    Results.Problem (
        $"Expected JSON similar to the value in 'expected': %s{quote reason}",
        request.Path.Value,
        StatusCodes.Status400BadRequest,
        InvalidJsonTitle,
        extensions = [| kvpObj "expected" expectedJson |]
    )
