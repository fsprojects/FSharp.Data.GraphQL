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

/// The fields whose value can be missing and can be <c>null</c> as well: the type of such a value is an option
type OptionalPatch = { Count : int option Skippable; Rate : float voption Skippable }

let OptionalPatchType =
    Define.InputObject<OptionalPatch>(
        "OptionalPatch",
        [ Define.SkippableInput ("count", Nullable IntType); Define.SkippableInput ("rate", Nullable FloatType) ]
    )

/// Writes down whether the resolver got a value or <c>Skip</c> for a field
let private describeField name (value : 'a Skippable) =
    match value with
    | Skip -> $"%s{name}=Skip"
    | Include value -> $"%s{name}=Include %A{value}"

/// Writes down for each field whether the resolver got a value or <c>Skip</c>
let private describe (patch : Patch) =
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

let private describeOptional (patch : OptionalPatch) =
    String.Join ("; ", [| describeField "count" patch.Count; describeField "rate" patch.Rate |])

let private executor : Executor<unit> =
    Schema (
        query =
            Define.Object<unit>(
                "Query",
                [
                    Define.Field ("patch", StringType, [ Define.Input ("input", PatchType) ], fun ctx _ -> describe (ctx.Arg<Patch> "input"))
                    Define.Field (
                        "optionalPatch",
                        StringType,
                        [ Define.Input ("input", OptionalPatchType) ],
                        fun ctx _ -> describeOptional (ctx.Arg<OptionalPatch> "input")
                    )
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

[<Literal>]
let private OptionalAllSkipped = "count=Skip; rate=Skip"

/// An explicit <c>null</c> is a value of an option, so it is not a missing field
[<Literal>]
let private OptionalAllNull = "count=Include None; rate=Include ValueNone"

[<Literal>]
let private OptionalSomeValues = "count=Include Some 5; rate=Include ValueSome 1.5"

[<Literal>]
let private OptionalDefaults = "count=Include Some 0; rate=Include ValueSome 0.0"

let private assertField (field : string) (expected : string) (query : string) (variables : string) =
    let variables =
        JsonDocument.Parse(variables).RootElement.Deserialize<ImmutableDictionary<string, JsonElement>>(serializerOptions)
    let result =
        sync
        <| executor.AsyncExecute (parse query, getMockInputContext, variables = variables)
    ensureDirect result
    <| fun data errors ->
        empty errors
        Assert.Equal (expected, data[field] |> unbox<string>)

let private assertPatch = assertField "patch"

let private assertOptionalPatch = assertField "optionalPatch"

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

[<Theory>]
[<InlineData("{ count: 5, rate: 1.5 }", OptionalSomeValues)>]
[<InlineData("{ count: 0, rate: 0.0 }", OptionalDefaults)>]
[<InlineData("{ }", OptionalAllSkipped)>]
[<InlineData("{ count: null, rate: null }", OptionalAllNull)>]
let ``Skippable fields of an option type in an input object literal give Skip for a missing field and an option for a null`` (
    literal : string,
    expected : string
) =
    assertOptionalPatch expected $"{{ optionalPatch(input: %s{literal}) }}" "{}"

[<Theory>]
[<InlineData("""{ "count": 5, "rate": 1.5 }""", OptionalSomeValues)>]
[<InlineData("""{ "count": 0, "rate": 0.0 }""", OptionalDefaults)>]
[<InlineData("{ }", OptionalAllSkipped)>]
[<InlineData("""{ "count": null, "rate": null }""", OptionalAllNull)>]
let ``Skippable fields of an option type in an input object variable give Skip for a missing field and an option for a null`` (
    json : string,
    expected : string
) =
    assertOptionalPatch
        expected
        "query ($patch: OptionalPatch!) { optionalPatch(input: $patch) }"
        $"""{{ "patch": %s{json} }}"""

[<Theory>]
[<InlineData("""{ "count": 5, "rate": 1.5 }""", OptionalSomeValues)>]
[<InlineData("""{ "count": null, "rate": null }""", OptionalAllNull)>]
let ``Skippable fields of an option type in an input object literal give an option for the variables that they use`` (
    json : string,
    expected : string
) =
    assertOptionalPatch
        expected
        "query ($count: Int, $rate: Float) { optionalPatch(input: { count: $count, rate: $rate }) }"
        json
