// The MIT License (MIT)

/// A skippable input field tells a value from a missing one. A value that is the default of its type, such as
/// <c>0</c> or <c>false</c>, is a value.
module FSharp.Data.GraphQL.Tests.SkippableInputValuesTests

open System
open System.Collections.Immutable
open System.Text.Json
open System.Text.Json.Serialization
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Types
open FSharp.Data.GraphQL.Parser

type Patch = {
    Name : string Skippable
    Count : int Skippable
    Enabled : bool Skippable
    Rate : float Skippable
    Id : Guid Skippable
}

let PatchType =
    Define.InputObject<Patch>(
        "Patch",
        [
            Define.SkippableInput ("name", StringType)
            Define.SkippableInput ("count", IntType)
            Define.SkippableInput ("enabled", BooleanType)
            Define.SkippableInput ("rate", FloatType)
            Define.SkippableInput ("id", GuidType)
        ]
    )

/// Writes down for each field whether the resolver got a value or <c>Skip</c>
let private describe (patch : Patch) =
    let describeField name (value : 'a Skippable) =
        match value with
        | Skip -> $"%s{name}=Skip"
        | Include value -> $"%s{name}=Include %A{value}"
    String.Join (
        "; ",
        [|
            describeField "name" patch.Name
            describeField "count" patch.Count
            describeField "enabled" patch.Enabled
            describeField "rate" patch.Rate
            describeField "id" patch.Id
        |]
    )

let private executor : Executor<unit> =
    Schema (
        query =
            Define.Object<unit>(
                "Query",
                [
                    Define.Field ("patch", StringType, [ Define.Input ("input", PatchType) ], fun ctx _ -> describe (ctx.Arg<Patch> "input"))
                ]
            )
    )
    |> Executor

[<Literal>]
let private SomeValuesLiteral =
    """{ name: "a", count: 5, enabled: true, rate: 1.5, id: "11111111-1111-1111-1111-111111111111" }"""

[<Literal>]
let private SomeValuesJson =
    """{ "name": "a", "count": 5, "enabled": true, "rate": 1.5, "id": "11111111-1111-1111-1111-111111111111" }"""

[<Literal>]
let private SomeValuesExpected =
    """name=Include "a"; count=Include 5; enabled=Include true; rate=Include 1.5; id=Include 11111111-1111-1111-1111-111111111111"""

[<Literal>]
let private DefaultsLiteral =
    """{ name: "", count: 0, enabled: false, rate: 0.0, id: "00000000-0000-0000-0000-000000000000" }"""

[<Literal>]
let private DefaultsJson =
    """{ "name": "", "count": 0, "enabled": false, "rate": 0.0, "id": "00000000-0000-0000-0000-000000000000" }"""

[<Literal>]
let private DefaultsExpected =
    """name=Include ""; count=Include 0; enabled=Include false; rate=Include 0.0; id=Include 00000000-0000-0000-0000-000000000000"""

[<Literal>]
let private AllSkipped = "name=Skip; count=Skip; enabled=Skip; rate=Skip; id=Skip"

let private assertPatch (expected : string) (query : string) (variables : string) =
    let variables =
        JsonDocument.Parse(variables).RootElement.Deserialize<ImmutableDictionary<string, JsonElement>>(serializerOptions)
    let result =
        sync
        <| executor.AsyncExecute (parse query, getMockInputContext, variables = variables)
    ensureDirect result
    <| fun data errors ->
        empty errors
        Assert.Equal (expected, data["patch"] |> unbox<string>)

[<Theory>]
[<InlineData(SomeValuesLiteral, SomeValuesExpected)>]
[<InlineData(DefaultsLiteral, DefaultsExpected)>]
[<InlineData("{ }", AllSkipped)>]
[<InlineData("{ name: null, count: null, enabled: null, rate: null, id: null }", AllSkipped)>]
let ``Skippable fields of an input object literal tell a default value from a missing one`` (literal : string, expected : string) =
    assertPatch expected $"{{ patch(input: %s{literal}) }}" "{}"

[<Theory>]
[<InlineData(SomeValuesJson, SomeValuesExpected)>]
[<InlineData(DefaultsJson, DefaultsExpected)>]
[<InlineData("{ }", AllSkipped)>]
[<InlineData("""{ "name": null, "count": null, "enabled": null, "rate": null, "id": null }""", AllSkipped)>]
let ``Skippable fields of an input object variable tell a default value from a missing one`` (json : string, expected : string) =
    assertPatch expected "query ($patch: Patch!) { patch(input: $patch) }" $"""{{ "patch": %s{json} }}"""

[<Theory>]
[<InlineData(SomeValuesJson, SomeValuesExpected)>]
[<InlineData(DefaultsJson, DefaultsExpected)>]
let ``Skippable fields of an input object literal tell a default value of a variable from a missing one`` (json : string, expected : string) =
    assertPatch
        expected
        "query ($name: String, $count: Int, $enabled: Boolean, $rate: Float, $id: Guid) { patch(input: { name: $name, count: $count, enabled: $enabled, rate: $rate, id: $id }) }"
        json
