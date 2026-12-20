module FSharp.Data.GraphQL.Tests.InputCollectionTests.DictionaryTests

open System
open System.Collections.Generic
open System.Collections.Immutable
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Types
open ErrorHelpers

type Dictionaries = {
    Immutable : ImmutableDictionary<int, string>
    Sorted : SortedDictionary<int, string>
    ReadOnly : IReadOnlyDictionary<int, string>
}

/// Its list has the dictionary type of the parameter itself
type DeclaredDictionaries = { Entries : SortedDictionary<int, string> }

let private entryType =
    Define.InputObject<KeyValuePair<int, string>>("Entry", [ Define.Input ("key", IntType); Define.Input ("value", StringType) ])

let private dictionaryField<'Dictionary when 'Dictionary :> seq<KeyValuePair<int, string>>> (name : string) (listType : InputDef<'Dictionary>) =
    Define.Field (name, StringType, "", [ Define.Input ("entries", listType) ], fun ctx _ -> describe (ctx.Arg<'Dictionary> "entries"))

let private dictionariesType =
    Define.InputObject<Dictionaries>(
        "Dictionaries",
        [
            Define.Input ("immutable", (ListOf entryType : InputDef<list<KeyValuePair<int, string>>>))
            Define.Input ("sorted", (ListOf entryType : InputDef<list<KeyValuePair<int, string>>>))
            Define.Input ("readOnly", (ListOf entryType : InputDef<list<KeyValuePair<int, string>>>))
        ]
    )

let private declaredDictionariesType =
    Define.InputObject<DeclaredDictionaries>(
        "DeclaredDictionaries",
        [ Define.Input ("entries", (ListOf entryType : InputDef<SortedDictionary<int, string>>)) ]
    )

/// Lists of lists of entries, whose collections are arrays of arrays of dictionaries
let private nestedDictionariesType =
    let dictionaries : InputDef<SortedDictionary<int, string>[]> =
        ListOf (ListOf entryType : InputDef<SortedDictionary<int, string>>)
    ListOf dictionaries : InputDef<SortedDictionary<int, string>[][]>

// Lazy so that a dictionary type that cannot be built fails the tests instead of the initialization of the module
let private schema =
    lazy
        createSchema [
            dictionaryField "immutableDictionary" (ListOf entryType : InputDef<ImmutableDictionary<int, string>>)
            dictionaryField "immutableSortedDictionary" (ListOf entryType : InputDef<ImmutableSortedDictionary<int, string>>)
            dictionaryField "iImmutableDictionary" (ListOf entryType : InputDef<IImmutableDictionary<int, string>>)
            dictionaryField "sortedDictionary" (ListOf entryType : InputDef<SortedDictionary<int, string>>)
            dictionaryField "sortedList" (ListOf entryType : InputDef<SortedList<int, string>>)
            dictionaryField "iDictionary" (ListOf entryType : InputDef<IDictionary<int, string>>)
            dictionaryField "iReadOnlyDictionary" (ListOf entryType : InputDef<IReadOnlyDictionary<int, string>>)
            Define.Field (
                "nestedDictionaries",
                StringType,
                "",
                [ Define.Input ("entries", nestedDictionariesType) ],
                fun ctx _ ->
                    let groups = ctx.Arg<SortedDictionary<int, string>[][]> "entries"
                    String.Join (
                        " | ",
                        groups
                        |> Seq.map (fun group -> String.Join (" & ", group |> Seq.map describe))
                    )
            )
            Define.Field (
                "dictionaries",
                StringType,
                "",
                [ Define.Input ("input", dictionariesType) ],
                fun ctx _ ->
                    let input = ctx.Arg<Dictionaries> "input"
                    String.Join (" | ", [| describe input.Immutable; describe input.Sorted; describe input.ReadOnly |])
            )
            Define.Field (
                "declaredDictionaries",
                StringType,
                "",
                [ Define.Input ("input", declaredDictionariesType) ],
                fun ctx _ -> describe (ctx.Arg<DeclaredDictionaries> "input").Entries
            )
        ]

let private execute (query : string) (variables : string) = executeOn schema.Value query variables

let private expectedDictionaries =
    NameValueLookup.ofList [
        "immutableDictionary", upcast "ImmutableDictionary`2: [1, a], [2, b]"
        "immutableSortedDictionary", upcast "ImmutableSortedDictionary`2: [1, a], [2, b]"
        "iImmutableDictionary", upcast "ImmutableDictionary`2: [1, a], [2, b]"
        "sortedDictionary", upcast "SortedDictionary`2: [1, a], [2, b]"
        "sortedList", upcast "SortedList`2: [1, a], [2, b]"
        "iDictionary", upcast "Dictionary`2: [2, b], [1, a]"
        "iReadOnlyDictionary", upcast "Dictionary`2: [2, b], [1, a]"
    ]

[<Fact>]
let ``Lists of entries must be built as dictionaries from literals`` () =
    let query =
        """{
          immutableDictionary(entries: [{ key: 2, value: "b" }, { key: 1, value: "a" }])
          immutableSortedDictionary(entries: [{ key: 2, value: "b" }, { key: 1, value: "a" }])
          iImmutableDictionary(entries: [{ key: 2, value: "b" }, { key: 1, value: "a" }])
          sortedDictionary(entries: [{ key: 2, value: "b" }, { key: 1, value: "a" }])
          sortedList(entries: [{ key: 2, value: "b" }, { key: 1, value: "a" }])
          iDictionary(entries: [{ key: 2, value: "b" }, { key: 1, value: "a" }])
          iReadOnlyDictionary(entries: [{ key: 2, value: "b" }, { key: 1, value: "a" }])
        }"""

    execute query "{}" |> ensureData expectedDictionaries

[<Fact>]
let ``Lists of entries must be built as dictionaries from variables`` () =
    let query =
        """query Dictionaries($entries: [Entry!]!) {
          immutableDictionary(entries: $entries)
          immutableSortedDictionary(entries: $entries)
          iImmutableDictionary(entries: $entries)
          sortedDictionary(entries: $entries)
          sortedList(entries: $entries)
          iDictionary(entries: $entries)
          iReadOnlyDictionary(entries: $entries)
        }"""

    execute query """{ "entries": [{ "key": 2, "value": "b" }, { "key": 1, "value": "a" }] }"""
    |> ensureData expectedDictionaries

[<Fact>]
let ``Input object fields must be copied into the dictionary types of their parameters`` () =
    let query =
        """{
          dictionaries(input: {
            immutable: [{ key: 2, value: "b" }, { key: 1, value: "a" }]
            sorted: [{ key: 2, value: "b" }, { key: 1, value: "a" }]
            readOnly: [{ key: 2, value: "b" }, { key: 1, value: "a" }]
          })
        }"""
    let expected =
        "ImmutableDictionary`2: [1, a], [2, b] | SortedDictionary`2: [1, a], [2, b] | Dictionary`2: [2, b], [1, a]"

    execute query "{}"
    |> ensureData (NameValueLookup.ofList [ "dictionaries", upcast expected ])

[<Fact>]
let ``Lists of dictionaries nested in lists must be built from literals and variables`` () =
    let literals =
        """{ nestedDictionaries(entries: [[[{ key: 2, value: "b" }]], [[], [{ key: 1, value: "a" }]]]) }"""
    let query = "query Dictionaries($entries: [[[Entry!]!]!]!) { nestedDictionaries(entries: $entries) }"
    let variables =
        """{ "entries": [[[{ "key": 2, "value": "b" }]], [[], [{ "key": 1, "value": "a" }]]] }"""
    let expected =
        NameValueLookup.ofList [
            "nestedDictionaries", upcast "SortedDictionary`2: [2, b] | SortedDictionary`2:  & SortedDictionary`2: [1, a]"
        ]

    execute literals "{}" |> ensureData expected
    execute query variables |> ensureData expected

/// Two entries that repeat the key, which no dictionary can hold, as a literal and as a value of a variable
let private repeatedEntries = """[{ key: 1, value: "a" }, { key: 1, value: "b" }]"""
let private repeatedEntriesJson = """[{ "key": 1, "value": "a" }, { "key": 1, "value": "b" }]"""

let private dictionaryFields = [|
    "immutableDictionary"
    "immutableSortedDictionary"
    "iImmutableDictionary"
    "sortedDictionary"
    "sortedList"
    "iDictionary"
    "iReadOnlyDictionary"
|]

[<Fact>]
let ``Repeated key of a literal list of entries must be reported with the argument`` () =
    for field in dictionaryFields do
        ensureRequestError (execute $"{{ %s{field}(entries: %s{repeatedEntries}) }}" "{}")
        <| fun errors ->
            Assert.Single errors
            |> ensureRepeatedKeyError (Argument "entries") []

[<Fact>]
let ``Repeated key of a variable list of entries must be reported with the argument`` () =
    for field in dictionaryFields do
        let query = $"query Dictionaries($entries: [Entry!]!) {{ %s{field}(entries: $entries) }}"
        ensureRequestError (execute query $"""{{ "entries": %s{repeatedEntriesJson} }}""")
        <| fun errors ->
            Assert.Single errors
            |> ensureRepeatedKeyError (Argument "entries") []

[<Fact>]
let ``Entry repeated with the same value must be accepted by the immutable dictionaries only`` () =
    let sameEntries = """[{ key: 1, value: "a" }, { key: 1, value: "a" }]"""
    let immutableFields = [| "immutableDictionary"; "immutableSortedDictionary"; "iImmutableDictionary" |]

    for field in dictionaryFields do
        let result = execute $"{{ %s{field}(entries: %s{sameEntries}) }}" "{}"
        if immutableFields |> Array.contains field then
            ensureDirect result
            <| fun data errors ->
                empty errors
                Assert.EndsWith ("Dictionary`2: [1, a]", string data[field], StringComparison.Ordinal)
        else
            ensureRequestError result
            <| fun errors ->
                Assert.Single errors
                |> ensureRepeatedKeyError (Argument "entries") []

[<Fact>]
let ``Repeated key of an input object field must be reported with the field`` () =
    // The field is a list that is copied into the dictionary of the parameter
    let literals =
        $"{{ dictionaries(input: {{ immutable: [], sorted: %s{repeatedEntries}, readOnly: [] }}) }}"
    ensureRequestError (execute literals "{}")
    <| fun errors ->
        let error = Assert.Single errors
        ensureRepeatedKeyError (Argument "input") [ box "sorted" ] error
        ensureFieldDetails "Dictionaries!" "[Entry!]!" error

    let query = "query Dictionaries($input: Dictionaries!) { dictionaries(input: $input) }"
    let variables =
        $"""{{ "input": {{ "immutable": [], "sorted": %s{repeatedEntriesJson}, "readOnly": [] }} }}"""
    ensureRequestError (execute query variables)
    <| fun errors ->
        let error = Assert.Single errors
        ensureRepeatedKeyError (Variable "input") [ box "sorted" ] error
        ensureFieldDetails "Dictionaries!" "[Entry!]!" error

[<Fact>]
let ``Repeated key of an input object field of a dictionary type must be reported with the field`` () =
    // The list of the field is the dictionary itself
    ensureRequestError (execute $"{{ declaredDictionaries(input: {{ entries: %s{repeatedEntries} }}) }}" "{}")
    <| fun errors ->
        let error = Assert.Single errors
        ensureRepeatedKeyError (Argument "input") [ box "entries" ] error
        ensureFieldDetails "DeclaredDictionaries!" "[Entry!]!" error

    let query = "query Dictionaries($input: DeclaredDictionaries!) { declaredDictionaries(input: $input) }"
    ensureRequestError (execute query $"""{{ "input": {{ "entries": %s{repeatedEntriesJson} }} }}""")
    <| fun errors ->
        let error = Assert.Single errors
        ensureRepeatedKeyError (Variable "input") [ box "entries" ] error
        ensureFieldDetails "DeclaredDictionaries!" "[Entry!]!" error

[<Fact>]
let ``Repeated keys of nested lists of entries must be reported with the paths to their lists`` () =
    let literals =
        $"""{{ nestedDictionaries(entries: [[[{{ key: 1, value: "a" }}]], [%s{repeatedEntries}, [], %s{repeatedEntries}]]) }}"""
    let query = "query Dictionaries($entries: [[[Entry!]!]!]!) { nestedDictionaries(entries: $entries) }"
    let variables =
        $"""{{ "entries": [[[{{ "key": 1, "value": "a" }}]], [%s{repeatedEntriesJson}, [], %s{repeatedEntriesJson}]] }}"""

    for result in [| execute literals "{}"; execute query variables |] do
        ensureRequestError result
        <| fun errors ->
            Assert.Collection (
                errors,
                ensureRepeatedKeyError (Argument "entries") [ box 1; box 0 ],
                ensureRepeatedKeyError (Argument "entries") [ box 1; box 2 ]
            )
