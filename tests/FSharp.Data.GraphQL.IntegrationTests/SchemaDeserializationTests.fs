module FSharp.Data.GraphQL.IntegrationTests.SchemaDeserializationTests

open Xunit
open FSharp.Data.GraphQL.Client

/// The introspection of a schema with one directive, which has the given property among the others
let private schemaWithDirectiveProperty (property : string) =
    $$"""{
        "data": {
            "__schema": {
                "queryType": { "kind": "OBJECT", "name": "Query" },
                "types": [],
                "directives": [{ "name": "tag", {{property}} "locations": ["FIELD"], "args": [] }]
            }
        }
    }"""

// A server older than the October 2021 edition of the specification does not have the field
[<Theory>]
[<InlineData ("", false)>]
[<InlineData ("\"isRepeatable\": false,", false)>]
[<InlineData ("\"isRepeatable\": true,", true)>]
let ``Client takes a directive for repeatable only when the schema says so`` (property : string, expected : bool) =
    let schema = Serialization.deserializeSchema (schemaWithDirectiveProperty property)
    let directive = Assert.Single schema.Directives
    Assert.Equal (expected, directive.IsRepeatable)
