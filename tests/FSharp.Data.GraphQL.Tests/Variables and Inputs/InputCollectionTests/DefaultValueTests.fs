/// The default values of the input object fields, which have the types of the fields and not of the constructor parameters
module FSharp.Data.GraphQL.Tests.InputCollectionTests.DefaultValueTests

open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Types

type DefaultedNested = { Name : string }

/// Its fields have defaults: an option of a list for a parameter of another collection type, a list of options for a parameter
/// that is not optional, a value for a value option, and input objects that are an option and a value option
type Defaulted = {
    Items : option<ResizeArray<int>>
    Options : option<int>[]
    Count : int
    Limit : voption<int>
    Nested : option<DefaultedNested>
    StructNested : voption<DefaultedNested>
}

/// Its fields are mandatory, and have defaults
type DefaultedMandatory = { Items : ResizeArray<int>; Count : int }

let private defaultedNestedType =
    Define.InputObject<DefaultedNested>("DefaultedNested", [ Define.Input ("name", StringType) ])

let private defaultedType =
    Define.InputObject<Defaulted>(
        "Defaulted",
        [
            Define.Input ("items", Nullable (ListOf IntType : ListOfDef<int, list<int>>), defaultValue = Some [ 1 ])
            Define.Input (
                "options",
                Nullable (ListOf (Nullable IntType) : ListOfDef<option<int>, list<option<int>>>),
                defaultValue = Some [ Some 3; None ]
            )
            Define.Input ("count", IntType, defaultValue = 5)
            Define.Input ("limit", StructNullable IntType, defaultValue = ValueSome 7)
            Define.Input ("nested", Nullable defaultedNestedType, defaultValue = Some { Name = "default" })
            Define.Input ("structNested", StructNullable defaultedNestedType, defaultValue = ValueSome { Name = "struct default" })
        ]
    )

let private defaultedMandatoryType =
    Define.InputObject<DefaultedMandatory>(
        "DefaultedMandatory",
        [
            Define.Input ("items", (ListOf IntType : ListOfDef<int, list<int>>), defaultValue = [ 1; 2 ])
            Define.Input ("count", IntType, defaultValue = 5)
        ]
    )

let private describeDefaulted (input : Defaulted) =
    let items =
        input.Items
        |> Option.map describe
        |> Option.defaultValue "None"
    let options =
        match input.Options with
        | null -> "null"
        | options -> describeOptions options
    let nested =
        input.Nested
        |> Option.map _.Name
        |> Option.defaultValue "None"
    let structNested =
        input.StructNested
        |> ValueOption.map _.Name
        |> ValueOption.defaultValue "ValueNone"
    $"%s{items} | %s{options} | %i{input.Count} | %A{input.Limit} | %s{nested} | %s{structNested}"

// Lazy so that a type that cannot be converted fails the tests instead of the initialization of the module
let private schema =
    lazy
        createSchema [
            Define.Field (
                "defaulted",
                StringType,
                "",
                [ Define.Input ("input", defaultedType) ],
                fun ctx _ -> describeDefaulted (ctx.Arg<Defaulted> "input")
            )
            Define.Field (
                "mandatory",
                StringType,
                "",
                [ Define.Input ("input", defaultedMandatoryType) ],
                fun ctx _ ->
                    let input = ctx.Arg<DefaultedMandatory> "input"
                    $"%s{describe input.Items} | %i{input.Count}"
            )
        ]

/// Ensures that the field gives the same for the input object that is a literal, is given by a variable, and is the default
/// of a variable
let private ensureDefaulted (expected : string) (literal : string) (variable : string) =
    let expected = NameValueLookup.ofList [ "defaulted", upcast expected ]
    let query = "query Defaults($input: Defaulted!) { defaulted(input: $input) }"
    let queryWithDefault =
        $"query Defaults($input: Defaulted! = %s{literal}) {{ defaulted(input: $input) }}"

    executeOn schema.Value $"{{ defaulted(input: %s{literal}) }}" "{}"
    |> ensureData expected
    executeOn schema.Value query $"""{{ "input": %s{variable} }}"""
    |> ensureData expected
    executeOn schema.Value queryWithDefault "{}"
    |> ensureData expected

[<Fact>]
let ``Omitted input object fields must get their defaults converted to the types of their parameters`` () =
    ensureDefaulted "List`1: 1 | FSharpOption`1[]: Some(3), None | 5 | ValueSome 7 | default | struct default" "{}" "{}"

[<Fact>]
let ``Supplied input object fields must not get their defaults`` () =
    ensureDefaulted
        "List`1: 2 | FSharpOption`1[]: None | 6 | ValueSome 8 | supplied | struct supplied"
        """{ items: [2], options: [null], count: 6, limit: 8, nested: { name: "supplied" }, structNested: { name: "struct supplied" } }"""
        """{ "items": [2], "options": [null], "count": 6, "limit": 8, "nested": { "name": "supplied" }, "structNested": { "name": "struct supplied" } }"""

[<Fact>]
let ``Input object fields that are null must not get their defaults`` () =
    ensureDefaulted
        "None | null | 5 | ValueNone | None | ValueNone"
        "{ items: null, options: null, limit: null, nested: null, structNested: null }"
        """{ "items": null, "options": null, "limit": null, "nested": null, "structNested": null }"""

[<Fact>]
let ``Null variables must leave the mandatory fields of a literal input object to their defaults`` () =
    let query =
        "query Defaults($items: [Int!], $count: Int) { mandatory(input: { items: $items, count: $count }) }"
    let expected = NameValueLookup.ofList [ "mandatory", upcast "List`1: 1, 2 | 5" ]

    executeOn schema.Value query """{ "items": null, "count": null }"""
    |> ensureData expected
    executeOn schema.Value query "{}"
    |> ensureData expected
