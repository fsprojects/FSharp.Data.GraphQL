module FSharp.Data.GraphQL.Tests.InputCollectionTests

open System
open System.Collections
open System.Collections.Generic
open System.Collections.Immutable
open System.Collections.ObjectModel
open System.Diagnostics
open System.IO
open System.Text.Json
open System.Text.Json.Serialization
open System.Threading
open System.Threading.Tasks
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Parser
open FSharp.Data.GraphQL.Types
open ErrorHelpers

/// A collection that only a collection initializer builds
type Bag () =
    let items = ResizeArray<int>()
    member _.Add (item : int) = items.Add item
    interface IEnumerable<int> with
        member _.GetEnumerator () : IEnumerator<int> = items.GetEnumerator ()
    interface IEnumerable with
        member _.GetEnumerator () : IEnumerator = items.GetEnumerator ()

/// A collection whose Add returns a new collection instead of changing this one
type ImmutableBag (items : int list) =
    new () = ImmutableBag ([])
    member _.Add (item : int) = ImmutableBag (items @ [ item ])
    interface IEnumerable<int> with
        member _.GetEnumerator () : IEnumerator<int> = (items :> int seq).GetEnumerator()
    interface IEnumerable with
        member _.GetEnumerator () : IEnumerator = (items :> IEnumerable).GetEnumerator()

/// A collection whose static Add does not add to it
type StaticBag () =
    static member Add (_ : int) = ()
    interface IEnumerable<int> with
        member _.GetEnumerator () : IEnumerator<int> = Seq.empty<int>.GetEnumerator ()
    interface IEnumerable with
        member _.GetEnumerator () : IEnumerator = (Seq.empty<int> :> IEnumerable).GetEnumerator ()

type Dictionaries = {
    Immutable : ImmutableDictionary<int, string>
    Sorted : SortedDictionary<int, string>
    ReadOnly : IReadOnlyDictionary<int, string>
}

type Collections = {
    ResizeArray : ResizeArray<int>
    Array : int[]
    Set : Set<int>
    Immutable : ImmutableArray<int>
    Optional : ResizeArray<int> option
}

/// Its only list is optional and has a default that is an option too
type Defaulted = { Items : ResizeArray<int> option }

/// Its list has the dictionary type of the parameter itself
type DeclaredDictionaries = { Entries : SortedDictionary<int, string> }

type Grid = { Cells : int[,] }

/// Describes a collection as the name of its type and its items
let private describe (collection : IEnumerable) =
    let items = collection |> Seq.cast<obj> |> Seq.map string
    $"""%s{collection.GetType().Name}: %s{String.Join (", ", items)}"""

let private collectionField<'Collection when 'Collection :> int seq> (name : string) (listType : ListOfDef<int, 'Collection>) =
    Define.Field (name, StringType, "", [ Define.Input ("values", listType) ], fun ctx _ -> describe (ctx.Arg<'Collection> "values"))

let private collectionsType =
    Define.InputObject<Collections>(
        "Collections",
        [
            Define.Input ("resizeArray", (ListOf IntType : ListOfDef<int, int list>))
            Define.Input ("array", (ListOf IntType : ListOfDef<int, int list>))
            Define.Input ("set", (ListOf IntType : ListOfDef<int, int list>))
            Define.Input ("immutable", (ListOf IntType : ListOfDef<int, int list>))
            Define.Input ("optional", Nullable (ListOf IntType : ListOfDef<int, int list>))
        ]
    )

let private schema =
    Schema (
        Define.Object<unit>(
            "Query",
            [
                collectionField "array" (ListOf IntType : ListOfDef<int, int[]>)
                collectionField "resizeArray" (ListOf IntType : ListOfDef<int, ResizeArray<int>>)
                collectionField "set" (ListOf IntType : ListOfDef<int, Set<int>>)
                collectionField "hashSet" (ListOf IntType : ListOfDef<int, HashSet<int>>)
                collectionField "immutableArray" (ListOf IntType : ListOfDef<int, ImmutableArray<int>>)
                collectionField "readOnlyList" (ListOf IntType : ListOfDef<int, IReadOnlyList<int>>)
                collectionField "list" (ListOf IntType : ListOfDef<int, IList<int>>)
                collectionField "iSet" (ListOf IntType : ListOfDef<int, ISet<int>>)
                collectionField "bag" (ListOf IntType : ListOfDef<int, Bag>)
                collectionField "iImmutableList" (ListOf IntType : ListOfDef<int, IImmutableList<int>>)
                collectionField "iImmutableSet" (ListOf IntType : ListOfDef<int, IImmutableSet<int>>)
                collectionField "iImmutableQueue" (ListOf IntType : ListOfDef<int, IImmutableQueue<int>>)
                collectionField "iImmutableStack" (ListOf IntType : ListOfDef<int, IImmutableStack<int>>)
                Define.Field (
                    "collections",
                    StringType,
                    "",
                    [ Define.Input ("input", collectionsType) ],
                    fun ctx _ ->
                        let input = ctx.Arg<Collections> "input"
                        let optional =
                            input.Optional
                            |> Option.map describe
                            |> Option.defaultValue "None"
                        String.Join (
                            " | ",
                            [
                                describe input.ResizeArray
                                describe input.Array
                                describe input.Set
                                describe input.Immutable
                                optional
                            ]
                        )
                )
            ]
        )
    )

let private executeOn (schema : Schema<unit>) (query : string) (variables : string) =
    let variables =
        JsonDocument.Parse(variables).RootElement.Deserialize<ImmutableDictionary<string, JsonElement>>(serializerOptions)
    sync
    <| Executor(schema).AsyncExecute(parse query, getMockInputContext, variables = variables)

let private execute (query : string) (variables : string) = executeOn schema query variables

let private expectedCollections =
    NameValueLookup.ofList [
        "array", upcast "Int32[]: 3, 1, 2"
        "resizeArray", upcast "List`1: 3, 1, 2"
        "set", upcast "FSharpSet`1: 1, 2, 3"
        "hashSet", upcast "HashSet`1: 3, 1, 2"
        "immutableArray", upcast "ImmutableArray`1: 3, 1, 2"
        "readOnlyList", upcast "FSharpList`1: 3, 1, 2"
        "list", upcast "List`1: 3, 1, 2"
        "iSet", upcast "HashSet`1: 3, 1, 2"
        "bag", upcast "Bag: 3, 1, 2"
    ]

[<Fact>]
let ``Lists must be built as the collection types of their definitions from literals`` () =
    let query =
        """{
          array(values: [3, 1, 2])
          resizeArray(values: [3, 1, 2])
          set(values: [3, 1, 2])
          hashSet(values: [3, 1, 2])
          immutableArray(values: [3, 1, 2])
          readOnlyList(values: [3, 1, 2])
          list(values: [3, 1, 2])
          iSet(values: [3, 1, 2])
          bag(values: [3, 1, 2])
        }"""
    ensureDirect (execute query "{}")
    <| fun data errors ->
        empty errors
        data |> equals (upcast expectedCollections)

[<Fact>]
let ``Lists must be built as the collection types of their definitions from variables`` () =
    let query =
        """query Collections($values: [Int!]!) {
          array(values: $values)
          resizeArray(values: $values)
          set(values: $values)
          hashSet(values: $values)
          immutableArray(values: $values)
          readOnlyList(values: $values)
          list(values: $values)
          iSet(values: $values)
          bag(values: $values)
        }"""
    ensureDirect (execute query """{ "values": [3, 1, 2] }""")
    <| fun data errors ->
        empty errors
        data |> equals (upcast expectedCollections)

[<Fact>]
let ``Single value must be built as a collection of one item`` () =
    let query =
        "query Collections($values: [Int!]!) { resizeArray(values: $values) immutableArray(values: $values) }"
    ensureDirect (execute query """{ "values": 3 }""")
    <| fun data errors ->
        empty errors
        data
        |> equals (upcast NameValueLookup.ofList [ "resizeArray", upcast "List`1: 3"; "immutableArray", upcast "ImmutableArray`1: 3" ])

let private expectedInputObject =
    NameValueLookup.ofList [
        "collections", upcast "List`1: 3, 1 | Int32[]: 3, 1 | FSharpSet`1: 1, 3 | ImmutableArray`1: 3, 1 | List`1: 2"
    ]

[<Fact>]
let ``Input object fields must be copied into the collection types of their parameters from literals`` () =
    let query =
        "{ collections(input: { resizeArray: [3, 1], array: [3, 1], set: [3, 1], immutable: [3, 1], optional: [2] }) }"
    ensureDirect (execute query "{}")
    <| fun data errors ->
        empty errors
        data |> equals (upcast expectedInputObject)

[<Fact>]
let ``Input object fields must be copied into the collection types of their parameters from variables`` () =
    let query = "query Collections($input: Collections!) { collections(input: $input) }"
    let variables =
        """{ "input": { "resizeArray": [3, 1], "array": [3, 1], "set": [3, 1], "immutable": [3, 1], "optional": [2] } }"""
    ensureDirect (execute query variables)
    <| fun data errors ->
        empty errors
        data |> equals (upcast expectedInputObject)

let private expectedImmutableInterfaces =
    NameValueLookup.ofList [
        "iImmutableList", upcast "ImmutableList`1: 3, 1, 2"
        "iImmutableSet", upcast "ImmutableHashSet`1: 1, 2, 3"
        "iImmutableQueue", upcast "ImmutableQueue`1: 3, 1, 2"
        // A stack enumerates its items from the last pushed one
        "iImmutableStack", upcast "ImmutableStack`1: 2, 1, 3"
    ]

[<Fact>]
let ``Interfaces that name a collection builder must be built by it`` () =
    let literals =
        """{
          iImmutableList(values: [3, 1, 2])
          iImmutableSet(values: [3, 1, 2])
          iImmutableQueue(values: [3, 1, 2])
          iImmutableStack(values: [3, 1, 2])
        }"""
    let variables =
        """query Collections($values: [Int!]!) {
          iImmutableList(values: $values)
          iImmutableSet(values: $values)
          iImmutableQueue(values: $values)
          iImmutableStack(values: $values)
        }"""
    for result in [ execute literals "{}"; execute variables """{ "values": [3, 1, 2] }""" ] do
        ensureDirect result
        <| fun data errors ->
            empty errors
            data |> equals (upcast expectedImmutableInterfaces)

let private entryType =
    Define.InputObject<KeyValuePair<int, string>>("Entry", [ Define.Input ("key", IntType); Define.Input ("value", StringType) ])

let private dictionaryField<'Dictionary when 'Dictionary :> KeyValuePair<int, string> seq>
    (name : string)
    (listType : InputDef<'Dictionary>)
    =
    Define.Field (name, StringType, "", [ Define.Input ("entries", listType) ], fun ctx _ -> describe (ctx.Arg<'Dictionary> "entries"))

let private dictionariesType =
    Define.InputObject<Dictionaries>(
        "Dictionaries",
        [
            Define.Input ("immutable", (ListOf entryType : InputDef<KeyValuePair<int, string> list>))
            Define.Input ("sorted", (ListOf entryType : InputDef<KeyValuePair<int, string> list>))
            Define.Input ("readOnly", (ListOf entryType : InputDef<KeyValuePair<int, string> list>))
        ]
    )

let private declaredDictionariesType =
    Define.InputObject<DeclaredDictionaries>(
        "DeclaredDictionaries",
        [ Define.Input ("entries", (ListOf entryType : InputDef<SortedDictionary<int, string>>)) ]
    )

// Lazy so that a dictionary type that cannot be built fails only the tests of dictionaries
let private dictionarySchema =
    lazy
        Schema (
            Define.Object<unit>(
                "Query",
                [
                    dictionaryField "immutableDictionary" (ListOf entryType : InputDef<ImmutableDictionary<int, string>>)
                    dictionaryField "immutableSortedDictionary" (ListOf entryType : InputDef<ImmutableSortedDictionary<int, string>>)
                    dictionaryField "iImmutableDictionary" (ListOf entryType : InputDef<IImmutableDictionary<int, string>>)
                    dictionaryField "sortedDictionary" (ListOf entryType : InputDef<SortedDictionary<int, string>>)
                    dictionaryField "sortedList" (ListOf entryType : InputDef<SortedList<int, string>>)
                    dictionaryField "iDictionary" (ListOf entryType : InputDef<IDictionary<int, string>>)
                    dictionaryField "iReadOnlyDictionary" (ListOf entryType : InputDef<IReadOnlyDictionary<int, string>>)
                    Define.Field (
                        "dictionaries",
                        StringType,
                        "",
                        [ Define.Input ("input", dictionariesType) ],
                        fun ctx _ ->
                            let input = ctx.Arg<Dictionaries> "input"
                            String.Join (" | ", [ describe input.Immutable; describe input.Sorted; describe input.ReadOnly ])
                    )
                    Define.Field (
                        "declaredDictionaries",
                        StringType,
                        "",
                        [ Define.Input ("input", declaredDictionariesType) ],
                        fun ctx _ -> describe (ctx.Arg<DeclaredDictionaries> "input").Entries
                    )
                ]
            )
        )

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
    ensureDirect (executeOn dictionarySchema.Value query "{}")
    <| fun data errors ->
        empty errors
        data |> equals (upcast expectedDictionaries)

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
    ensureDirect (executeOn dictionarySchema.Value query """{ "entries": [{ "key": 2, "value": "b" }, { "key": 1, "value": "a" }] }""")
    <| fun data errors ->
        empty errors
        data |> equals (upcast expectedDictionaries)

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
    ensureDirect (executeOn dictionarySchema.Value query "{}")
    <| fun data errors ->
        empty errors
        data
        |> equals (
            upcast
                NameValueLookup.ofList [
                    "dictionaries",
                    upcast "ImmutableDictionary`2: [1, a], [2, b] | SortedDictionary`2: [1, a], [2, b] | Dictionary`2: [2, b], [1, a]"
                ]
        )

/// Two entries that repeat the key, which no dictionary can hold
let private repeatedEntries = """[{ key: 1, value: "a" }, { key: 1, value: "b" }]"""

let private dictionaryFields =
    [
        "immutableDictionary"
        "immutableSortedDictionary"
        "iImmutableDictionary"
        "sortedDictionary"
        "sortedList"
        "iDictionary"
        "iReadOnlyDictionary"
    ]

/// Ensures that an error reports a list that its collection type refused, with the reason the type gives
let private ensureCollectionError (path : FieldPath) (error : GQLProblemDetails) =
    Assert.StartsWith ("The items of the list cannot be collected: ", error.Message)
    // The dictionary types word the reason differently, but all of them name the key
    Assert.Contains ("same key", error.Message)
    match error.Extensions with
    | Skip -> fail "Expected extensions to be present"
    | Include extensions ->
        equals InputCoercion (unbox extensions[CustomErrorFields.Kind])
        if not path.IsEmpty then
            equals path (unbox extensions[CustomErrorFields.Path])

/// Ensures that an error reports a refused list, and names the argument or the variable that it is about
let private ensureCollectionErrorFrom (errorSource : ErrorSource) (path : FieldPath) (error : GQLProblemDetails) =
    ensureCollectionError path error
    match error.Extensions with
    | Skip -> fail "Expected extensions to be present"
    | Include extensions ->
        match errorSource with
        | Variable name -> equals name (unbox extensions[CustomErrorFields.VariableName])
        | Argument name -> equals name (unbox extensions[CustomErrorFields.ArgumentName])

/// Ensures that an error names the input object and the type of the field it is about
let private ensureFieldDetails (objectType : string) (fieldType : string) (error : GQLProblemDetails) =
    match error.Extensions with
    | Skip -> fail "Expected extensions to be present"
    | Include extensions ->
        equals objectType (unbox extensions[CustomErrorFields.ObjectType])
        equals fieldType (unbox extensions[CustomErrorFields.FieldType])

[<Fact>]
let ``Repeated key of a literal list of entries must be reported with the argument`` () =
    for field in dictionaryFields do
        let query = $"{{ %s{field}(entries: %s{repeatedEntries}) }}"
        ensureRequestError (executeOn dictionarySchema.Value query "{}")
        <| fun errors -> Assert.Single errors |> ensureCollectionErrorFrom (Argument "entries") []

[<Fact>]
let ``Repeated key of a variable list of entries must be reported with the argument`` () =
    let variables = """{ "entries": [{ "key": 1, "value": "a" }, { "key": 1, "value": "b" }] }"""
    for field in dictionaryFields do
        let query = $"query Dictionaries($entries: [Entry!]!) {{ %s{field}(entries: $entries) }}"
        ensureRequestError (executeOn dictionarySchema.Value query variables)
        <| fun errors -> Assert.Single errors |> ensureCollectionErrorFrom (Argument "entries") []

[<Fact>]
let ``Repeated key of an input object field must be reported with the field from literals`` () =
    let query =
        $"""{{ dictionaries(input: {{ immutable: [], sorted: %s{repeatedEntries}, readOnly: [] }}) }}"""
    ensureRequestError (executeOn dictionarySchema.Value query "{}")
    <| fun errors ->
        let error = Assert.Single errors
        ensureCollectionErrorFrom (Argument "input") [ box "sorted" ] error
        ensureFieldDetails "Dictionaries!" "[Entry!]!" error

[<Fact>]
let ``Repeated key of an input object field must be reported with the field from variables`` () =
    let query = "query Dictionaries($input: Dictionaries!) { dictionaries(input: $input) }"
    let variables =
        """{ "input": { "immutable": [], "sorted": [{ "key": 1, "value": "a" }, { "key": 1, "value": "b" }], "readOnly": [] } }"""
    ensureRequestError (executeOn dictionarySchema.Value query variables)
    <| fun errors ->
        let error = Assert.Single errors
        ensureCollectionErrorFrom (Variable "input") [ box "sorted" ] error
        ensureFieldDetails "Dictionaries!" "[Entry!]!" error

[<Fact>]
let ``Repeated key of an input object field of a dictionary type must be reported with the field`` () =
    let literals = $"""{{ declaredDictionaries(input: {{ entries: %s{repeatedEntries} }}) }}"""
    ensureRequestError (executeOn dictionarySchema.Value literals "{}")
    // The input object field is compiled without an argument, so the error of a literal names the field only
    <| fun errors -> Assert.Single errors |> ensureCollectionError [ box "entries" ]
    let variables =
        """{ "input": { "entries": [{ "key": 1, "value": "a" }, { "key": 1, "value": "b" }] } }"""
    ensureRequestError (
        executeOn
            dictionarySchema.Value
            "query Dictionaries($input: DeclaredDictionaries!) { declaredDictionaries(input: $input) }"
            variables
    )
    <| fun errors -> Assert.Single errors |> ensureCollectionErrorFrom (Variable "input") [ box "entries" ]

[<Fact>]
let ``Collection factory must refuse a type whose only Add is static`` () =
    Assert.True ((ReflectionHelper.tryCreateCollectionFactory typeof<StaticBag>).IsNone, "a static Add fills no collection")

[<Fact>]
let ``Collection factory must refuse types it cannot build`` () =
    Assert.True ((ReflectionHelper.tryCreateCollectionFactory typeof<string>).IsNone, "a string is not a collection")
    Assert.True (
        (ReflectionHelper.tryCreateCollectionFactory typeof<ReadOnlyCollection<int>>).IsNone,
        "ReadOnlyCollection has neither a constructor taking IEnumerable nor a collection initializer"
    )
    Assert.True (
        (ReflectionHelper.tryCreateCollectionFactory typeof<ImmutableBag>).IsNone,
        "an Add that returns a new collection does not fill the one it is called on"
    )

[<Fact>]
let ``Collection factory must refuse an array that is not a vector`` () =
    Assert.True (
        (ReflectionHelper.tryCreateCollectionFactory typeof<int[,]>).IsNone,
        "a factory builds vectors, which are not rectangular arrays"
    )
    Assert.False (
        ReflectionHelper.isAssignableWithUnwrap typeof<int list> typeof<int[,]>,
        "a list cannot be copied into a rectangular array"
    )

[<Fact>]
let ``Input object with a rectangular array must be rejected when the schema is created`` () =
    let gridType =
        Define.InputObject<Grid>("Grid", [ Define.Input ("cells", (ListOf IntType : ListOfDef<int, int list>)) ])
    let root =
        Define.Object ("Query", [ Define.Field ("grid", StringType, "", [ Define.Input ("input", gridType) ], fun _ _ -> "") ])
    let error = throws<InvalidInputTypeException> (fun () -> Executor (Schema (root)) |> ignore)
    Assert.Contains ("Parameter 'cells'", error.Message)

let private defaultedType =
    Define.InputObject<Defaulted>(
        "Defaulted",
        [ Define.Input ("items", Nullable (ListOf IntType : ListOfDef<int, int list>), defaultValue = Some [ 1 ]) ]
    )

// Lazy so that a type that cannot be converted fails only the tests of conversions
let private conversionSchema =
    lazy
        Schema (
            Define.Object<unit>(
                "Query",
                [
                    Define.Field (
                        "defaulted",
                        StringType,
                        "",
                        [ Define.Input ("input", defaultedType) ],
                        fun ctx _ ->
                            match (ctx.Arg<Defaulted> "input").Items with
                            | Some items -> describe items
                            | None -> "None"
                    )
                    Define.Field (
                        "jagged",
                        StringType,
                        "",
                        [ Define.Input ("values", (ListOf (ListOf IntType : ListOfDef<int, int[]>) : ListOfDef<int[], int[][]>)) ],
                        fun ctx _ ->
                            let values = ctx.Arg<int[][]> "values"
                            $"""%s{values.GetType().Name}: %s{String.Join (" | ", values |> Seq.map describe)}"""
                    )
                    Define.Field (
                        "nullableJagged",
                        StringType,
                        "",
                        [
                            Define.Input (
                                "values",
                                (ListOf (Nullable (ListOf IntType : ListOfDef<int, int[]>)) : ListOfDef<int[] option, int[] option[]>)
                            )
                        ],
                        fun ctx _ ->
                            let values = ctx.Arg<int[] option[]> "values"
                            let items = values |> Seq.map (Option.map describe >> Option.defaultValue "null")
                            $"""%s{values.GetType().Name}: %s{String.Join (" | ", items)}"""
                    )
                ]
            )
        )

[<Fact>]
let ``Omitted optional list with a default that is an option must be copied into the collection type of its parameter`` () =
    let query = "query Defaults($input: Defaulted!) { defaulted(input: $input) }"
    ensureDirect (executeOn conversionSchema.Value query """{ "input": {} }""")
    <| fun data errors ->
        empty errors
        data |> equals (upcast NameValueLookup.ofList [ "defaulted", upcast "List`1: 1" ])

[<Fact>]
let ``Nested lists must be built as the collection types of their definitions from literals and variables`` () =
    let expected = NameValueLookup.ofList [ "jagged", upcast "Int32[][]: Int32[]: 1, 2 | Int32[]: 3" ]
    let variables = "query Nested($values: [[Int!]!]!) { jagged(values: $values) }"
    for result in
        [
            executeOn conversionSchema.Value "{ jagged(values: [[1, 2], [3]]) }" "{}"
            executeOn conversionSchema.Value variables """{ "values": [[1, 2], [3]] }"""
        ] do
        ensureDirect result
        <| fun data errors ->
            empty errors
            data |> equals (upcast expected)

[<Fact>]
let ``Nested lists of nullable lists must be built as the collection types of their definitions from variables`` () =
    let query = "query Nested($values: [[Int!]]!) { nullableJagged(values: $values) }"
    ensureDirect (executeOn conversionSchema.Value query """{ "values": [[1, 2], null, [3]] }""")
    <| fun data errors ->
        empty errors
        data
        |> equals (upcast NameValueLookup.ofList [ "nullableJagged", upcast "FSharpOption`1[]: Int32[]: 1, 2 | null | Int32[]: 3" ])

/// The items are written with the case that they hold, as `string` of a value option leaves the case out
let private describeValueOptions (collection : seq<int voption>) =
    let items =
        collection
        |> Seq.map (function
            | ValueSome value -> $"ValueSome(%i{value})"
            | ValueNone -> "ValueNone")
    $"""%s{collection.GetType().Name}: %s{String.Join (", ", items)}"""

let private valueOptionField<'Collection when 'Collection :> int voption seq>
    (name : string)
    (listType : ListOfDef<int voption, 'Collection>)
    =
    Define.Field (name, StringType, "", [ Define.Input ("values", listType) ], fun ctx _ -> describeValueOptions (ctx.Arg<'Collection> "values"))

let private valueOptionList = ListOf (StructNullable IntType) : ListOfDef<int voption, ResizeArray<int voption>>

// Lazy so that a type that cannot be converted fails only the tests of value options
let private valueOptionSchema =
    lazy
        Schema (
            Define.Object<unit>(
                "Query",
                [
                    valueOptionField "array" (ListOf (StructNullable IntType) : ListOfDef<int voption, int voption[]>)
                    valueOptionField "resizeArray" valueOptionList
                    valueOptionField "list" (ListOf (StructNullable IntType) : ListOfDef<int voption, int voption list>)
                    valueOptionField "immutableArray" (ListOf (StructNullable IntType) : ListOfDef<int voption, ImmutableArray<int voption>>)
                    valueOptionField "set" (ListOf (StructNullable IntType) : ListOfDef<int voption, Set<int voption>>)
                    Define.Field (
                        "nested",
                        StringType,
                        "",
                        [
                            Define.Input (
                                "values",
                                (ListOf (StructNullable valueOptionList)
                                : ListOfDef<ResizeArray<int voption> voption, ResizeArray<ResizeArray<int voption> voption>>)
                            )
                        ],
                        fun ctx _ ->
                            let values = ctx.Arg<ResizeArray<ResizeArray<int voption> voption>> "values"
                            let items = values |> Seq.map (ValueOption.map describeValueOptions >> ValueOption.defaultValue "null")
                            $"""%s{values.GetType().Name}: %s{String.Join (" | ", items)}"""
                    )
                ]
            )
        )

let private expectedValueOptions =
    NameValueLookup.ofList [
        "array", upcast "FSharpValueOption`1[]: ValueSome(3), ValueNone, ValueSome(2)"
        "resizeArray", upcast "List`1: ValueSome(3), ValueNone, ValueSome(2)"
        "list", upcast "FSharpList`1: ValueSome(3), ValueNone, ValueSome(2)"
        "immutableArray", upcast "ImmutableArray`1: ValueSome(3), ValueNone, ValueSome(2)"
        "set", upcast "FSharpSet`1: ValueNone, ValueSome(2), ValueSome(3)"
    ]

[<Fact>]
let ``Nullable items of a variable list must be built as the value options of the collection types of their definitions`` () =
    let literals =
        """{
          array(values: [3, null, 2])
          resizeArray(values: [3, null, 2])
          list(values: [3, null, 2])
          immutableArray(values: [3, null, 2])
          set(values: [3, null, 2])
        }"""
    // A variable wraps the items of its nullable list into options, as the type of the variable does not know the definition it is used for
    let variables =
        """query ValueOptions($values: [Int]!) {
          array(values: $values)
          resizeArray(values: $values)
          list(values: $values)
          immutableArray(values: $values)
          set(values: $values)
        }"""
    for result in
        [
            executeOn valueOptionSchema.Value literals "{}"
            executeOn valueOptionSchema.Value variables """{ "values": [3, null, 2] }"""
        ] do
        ensureDirect result
        <| fun data errors ->
            empty errors
            data |> equals (upcast expectedValueOptions)

[<Fact>]
let ``Nested nullable lists of nullable items of a variable must be built as the value options of their collection types`` () =
    let expected =
        NameValueLookup.ofList [
            "nested",
            upcast "List`1: List`1: ValueSome(3), ValueNone | null | List`1: ValueSome(2)"
        ]
    let variables = "query ValueOptions($values: [[Int]]!) { nested(values: $values) }"
    for result in
        [
            executeOn valueOptionSchema.Value "{ nested(values: [[3, null], null, [2]]) }" "{}"
            executeOn valueOptionSchema.Value variables """{ "values": [[3, null], null, [2]] }"""
        ] do
        ensureDirect result
        <| fun data errors ->
            empty errors
            data |> equals (upcast expected)

[<Fact>]
let ``Optional values must be converted between options and value options`` () =
    // The results are compared as text, as it writes the case of a value option, which `string` of one leaves out
    let convert (outputType : Type) (value : obj) = $"%A{Values.normalizeOptional outputType value}"
    Assert.Equal ("ValueSome 3", convert typeof<int voption> (Some 3))
    // An option none is null
    Assert.Equal ("ValueNone", convert typeof<int voption> null)
    Assert.Equal ("Some 3", convert typeof<int option> (ValueSome 3))
    Assert.Null (Values.normalizeOptional typeof<int option> (ValueNone : int voption))
    // The wrappers are kept for the same kind, and are added to and taken off a plain value
    Assert.Equal ("ValueSome 3", convert typeof<int voption> (ValueSome 3))
    Assert.Equal ("Some 3", convert typeof<int option> (Some 3))
    Assert.Equal ("ValueSome 3", convert typeof<int voption> 3)
    Assert.Equal ("3", convert typeof<int> (ValueSome 3))
    Assert.Equal ("3", convert typeof<int> (Some 3))

[<Fact>]
let ``Single literal must be normalized into the nullable items of its collection`` () =
    // Validation rejects a single value in place of a list, so the compiled input is run without it
    let listDef =
        (ListOf (Nullable IntType) : ListOfDef<int option, ResizeArray<int option>>) :> InputDef
    let executeInput = Values.compileByType [] InputSource.Unknown (listDef, listDef) getMockInputContext
    match executeInput getMockInputContext (Ast.IntValue 3L) ImmutableDictionary.Empty with
    | Ok (:? IEnumerable as collection) -> equals "List`1: Some(3)" (describe collection)
    | Ok value -> fail $"Expected a collection but got '%A{value}'"
    | Error errors -> fail $"Expected a collection but got\n%A{errors}"

/// Starting `dotnet fsi` takes seconds, and a script that hangs must not hold up the run
let private scriptTimeout = TimeSpan.FromMinutes 3.0

/// <summary>
/// Runs a script of the test project in a process of its own, with the assemblies of the tests to reference.
/// </summary>
/// <remarks>
/// A stack overflow cannot be caught and ends the process that overflows, so a test that may overflow
/// the stack must not run in the process of the tests: it would end the whole run instead of failing.
/// </remarks>
let private runScriptAsync (scriptName : string) : Task<struct {| ExitCode : int; Output : string; Errors : string |}> = task {
    let startInfo =
        ProcessStartInfo (
            "dotnet",
            [ "fsi"; "--noninteractive"; $"--lib:%s{AppContext.BaseDirectory}"; Path.Combine (AppContext.BaseDirectory, scriptName) ],
            UseShellExecute = false,
            RedirectStandardOutput = true,
            RedirectStandardError = true,
            WorkingDirectory = AppContext.BaseDirectory
        )
    use script = nonNull (Process.Start startInfo)
    // Both streams are read while the script runs, since it blocks once a pipe is full
    let output = script.StandardOutput.ReadToEndAsync ()
    let errors = script.StandardError.ReadToEndAsync ()
    use timeout = new CancellationTokenSource (scriptTimeout)
    try
        do! script.WaitForExitAsync timeout.Token
    with :? OperationCanceledException ->
        script.Kill true
        fail $"The script '%s{scriptName}' did not end within %O{scriptTimeout}."
    let! output = output
    let! errors = errors
    return struct {| ExitCode = script.ExitCode; Output = output; Errors = errors |}
}

[<Fact>]
let ``Lists of collections of their own items must not overflow the stack when the schema is created`` () : Task = task {
    // The script defines a collection of its own items and two that hold each other, and lists of them
    let! run = runScriptAsync "InputCollectionScripts/SelfEnumeratingItems.fsx"
    if run.ExitCode <> 0 then
        // A stack overflow prints the frames that repeat to the error output
        fail $"The script ended with exit code %i{run.ExitCode} instead of 0 and this error output:\n%s{run.Errors}"
    let lines = run.Output.Split ([| '\r'; '\n' |], StringSplitOptions.RemoveEmptyEntries)
    Assert.Equal<string[]> ([| "nodes: 2"; "nodes: 3"; "arrays: 2 | 1"; "arrays: 2 | 1"; "pings: 2"; "pings: 3" |], lines)
}
