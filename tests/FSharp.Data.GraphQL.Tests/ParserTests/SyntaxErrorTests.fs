/// The request error of a syntax error, which the executor, the HTTP handler and the WebSocket connection answer with as well
module FSharp.Data.GraphQL.Tests.ParserTests.SyntaxErrorTests

open System
open System.Text.Json
open System.Text.Json.Serialization
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Parser

/// Documents that the parser rejects, with the line and the column of the mistake: an ordinary syntax error, nesting past the
/// limit, which is found before parsing, a number that the grammar allows but the parser cannot hold, and an input object with
/// two fields of the same name
type SyntaxErrorCases () as cases =
    inherit TheoryData<string, int, int> ()

    do
        cases.Add ("{\r\n  hero(id: )\r\n}", 2, 12)
        cases.Add (String.replicate (DocumentLimitsDefaults.MaxNestingDepth + 1) "{ a ", 1, DocumentLimitsDefaults.MaxNestingDepth * 4 + 1)
        cases.Add ("{\n  hero(id: 9223372036854775808) { name }\n}", 2, 31)
        cases.Add ("{\n  hero(filter: { id: 1, id: 2 }) { name }\n}", 2, 32)

/// The request error that is expected for a document that the parser rejects at the given place
let syntaxErrorOf (query : string) (line : int) (column : int) = {
    GQLProblemDetails.CreateWithKind (tryParse query |> wantError, ErrorKind.Syntax) with
        Locations = Include [ { Line = line; Column = column } ]
}

/// Checks the request error of a document that the parser rejects at the given place as a client gets it
let assertSyntaxErrorJson (query : string) (line : int) (column : int) (error : JsonElement) =
    error.GetProperty("message").GetString () |> equals (tryParse query |> wantError)
    let location = Assert.Single (error.GetProperty("locations").EnumerateArray ())
    location.GetProperty("line").GetInt32 () |> equals line
    location.GetProperty("column").GetInt32 () |> equals column
    error.GetProperty("extensions").GetProperty(CustomErrorFields.Kind).GetString () |> equals (nameof ErrorKind.Syntax)

[<Theory>]
[<ClassData(typeof<SyntaxErrorCases>)>]
let ``A syntax error has the place that its message names`` (query : string, line : int, column : int) =
    match tryParseOrRequestError query with
    | Ok document -> fail $"Expected a syntax error, but the document parsed: %A{document}"
    | Error error ->
        error |> equals (syntaxErrorOf query line column)
        Assert.StartsWith ($"Error in Ln: %i{line} Col: %i{column}", error.Message, StringComparison.Ordinal)

[<Theory>]
[<ClassData(typeof<SyntaxErrorCases>)>]
let ``The exception of parse has the message of the syntax error`` (query : string, line : int, column : int) =
    let error = Assert.Throws<FormatException> (fun () -> parse query |> ignore)
    error.Message |> equals (syntaxErrorOf query line column).Message
