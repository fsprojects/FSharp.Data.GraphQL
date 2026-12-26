module FSharp.Data.GraphQL.Server.AspNetCore.Parser

open Microsoft.AspNetCore.Http
open FSharp.Data.GraphQL

/// <summary>
/// Parses the document of a request, returning the response with status 400 and the GraphQL request error when the document
/// is not valid GraphQL or is nested too deeply.
/// </summary>
/// <param name="query">The text of the document.</param>
let parseOrIResult (query : string) =
    Parser.tryParseOrRequestError query
    |> Result.mapError (fun error ->
        TypedResults.BadRequest (GQLResponse.RequestError (DocumentIds.NoDocument, [ error ])) :> IResult
    )
