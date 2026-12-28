namespace FSharp.Data.GraphQL.Shared

open System.Collections.Immutable
open System.Text.Json
open System.Text.Json.Serialization
open FSharp.Data.GraphQL

/// <summary>
/// A GraphQL request as a client sends it: the JSON of an HTTP request, or the payload of a <c>subscribe</c> message.
/// </summary>
[<Struct>]
type public GQLRequestContent = {
    /// The text of the document to execute.
    Query: string
    /// The name of the operation of the document to execute.
    OperationName: string Skippable
    /// The values of the variables by their names.
    Variables: ImmutableDictionary<string, JsonElement> Skippable
    /// <summary>
    /// What the client sends besides the operation, by the names of the extensions of the protocol. The specification leaves their
    /// meaning to the implementations.
    /// </summary>
    Extensions: ImmutableDictionary<string, JsonElement> Skippable
}

module GQLRequestContent =

    let expectedJSON = """{
        "query": "query { ... }",
        "operationName": "operationName", // when multiple operations defined in query
        "variables": { "variableName": "value" }, // when query has parameters
        "extensions": { "extensionName": "value" } // when the client sends extensions of the protocol
    }"""

/// <summary>A GraphQL request whose document has been parsed.</summary>
[<Struct>]
type public ParsedGQLQueryRequestContent = {
    /// The text of the document to execute.
    Query: string
    /// The parsed document.
    Ast: Ast.Document
    /// The name of the operation of the document to execute.
    OperationName: string Skippable
    /// The values of the variables by their names.
    Variables: ImmutableDictionary<string, JsonElement> Skippable
    /// <summary>
    /// What the client sends besides the operation, by the names of the extensions of the protocol; <see cref="Skip"/> when the
    /// request has none or null.
    /// </summary>
    Extensions: ImmutableDictionary<string, JsonElement> Skippable
}

[<Struct>]
type public OperationType =
    | IntrospectionQuery of Introspection: Ast.Document voption
    | OperationQuery of Operation: ParsedGQLQueryRequestContent
