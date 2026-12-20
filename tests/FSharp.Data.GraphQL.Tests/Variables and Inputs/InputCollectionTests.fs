module FSharp.Data.GraphQL.Tests.InputCollectionTests

open System
open System.Collections
open System.Collections.Generic
open System.Collections.Immutable
open System.Collections.ObjectModel
open System.Diagnostics
open System.IO
open System.Runtime.CompilerServices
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
type ImmutableBag (items : list<int>) =
    new () = ImmutableBag ([])
    member _.Add (item : int) = ImmutableBag (items @ [ item ])
    interface IEnumerable<int> with
        member _.GetEnumerator () : IEnumerator<int> = (items :> seq<int>).GetEnumerator()
    interface IEnumerable with
        member _.GetEnumerator () : IEnumerator = (items :> IEnumerable).GetEnumerator()

/// A collection whose static Add does not add to it
type StaticBag () =
    static member Add (_ : int) = ()
    interface IEnumerable<int> with
        member _.GetEnumerator () : IEnumerator<int> = Seq.empty<int>.GetEnumerator ()
    interface IEnumerable with
        member _.GetEnumerator () : IEnumerator = (Seq.empty<int> :> IEnumerable).GetEnumerator ()

/// A collection whose generic Add has the parameter of the other one, and no type argument that could be told
type GenericAddBag () =
    let items = ResizeArray<int>()
    member _.Add (item : int) = items.Add item
    member _.Add<'Tag> (item : int) = items.Add -item
    interface IEnumerable<int> with
        member _.GetEnumerator () : IEnumerator<int> = items.GetEnumerator ()
    interface IEnumerable with
        member _.GetEnumerator () : IEnumerator = items.GetEnumerator ()

/// A collection whose only Add is generic
type OnlyGenericAddBag () =
    member _.Add<'Tag> (_ : int) = ()
    interface IEnumerable<int> with
        member _.GetEnumerator () : IEnumerator<int> = Seq.empty<int>.GetEnumerator ()
    interface IEnumerable with
        member _.GetEnumerator () : IEnumerator = (Seq.empty<int> :> IEnumerable).GetEnumerator ()

/// Two collections of objects and of comparable items that can be built from comparable ones only. They implement the
/// interfaces in both orders, as either of their item types may come first
type ComparableFirstBag (items : IEnumerable<IComparable>) =
    interface IEnumerable<IComparable> with
        member _.GetEnumerator () : IEnumerator<IComparable> = items.GetEnumerator ()
    interface IEnumerable<obj> with
        member _.GetEnumerator () : IEnumerator<obj> = (Seq.cast<obj> items).GetEnumerator ()
    interface IEnumerable with
        member _.GetEnumerator () : IEnumerator = (items :> IEnumerable).GetEnumerator ()

type ObjectFirstBag (items : IEnumerable<IComparable>) =
    interface IEnumerable<obj> with
        member _.GetEnumerator () : IEnumerator<obj> = (Seq.cast<obj> items).GetEnumerator ()
    interface IEnumerable<IComparable> with
        member _.GetEnumerator () : IEnumerator<IComparable> = items.GetEnumerator ()
    interface IEnumerable with
        member _.GetEnumerator () : IEnumerator = (items :> IEnumerable).GetEnumerator ()

type ComparableBags = { ComparableFirst : ComparableFirstBag; ObjectFirst : ObjectFirstBag }

/// A collection that enumerates the numbers and the texts that are added to it, each through an interface of its own.
/// The interface that is not generic enumerates the texts only
type MixedBag () =
    let numbers = ResizeArray<int>()
    let texts = ResizeArray<string>()
    member _.Add (number : int) = numbers.Add number
    member _.Add (text : string) = texts.Add text
    interface IEnumerable<int> with
        member _.GetEnumerator () : IEnumerator<int> = numbers.GetEnumerator ()
    interface IEnumerable<string> with
        member _.GetEnumerator () : IEnumerator<string> = texts.GetEnumerator ()
    interface IEnumerable with
        member _.GetEnumerator () : IEnumerator = texts.GetEnumerator ()

type MixedBags = { Texts : MixedBag; Numbers : MixedBag }

/// Its lists are copied from the collections that the fields have
type CopiedBags = { Texts : ResizeArray<string>; Numbers : ResizeArray<int> }

/// A builder whose only CreateRange method builds collections of value types
type ValueBagBuilder =
    static member CreateRange<'Item when 'Item : struct> (items : IEnumerable<'Item>) = items

/// A collection of texts whose builder cannot be closed over them, so it is built through its constructor
[<CollectionBuilder (typeof<ValueBagBuilder>, "CreateRange")>]
type TextBag (items : IEnumerable<string>) =
    interface IEnumerable<string> with
        member _.GetEnumerator () : IEnumerator<string> = items.GetEnumerator ()
    interface IEnumerable with
        member _.GetEnumerator () : IEnumerator = (items :> IEnumerable).GetEnumerator ()

/// A collection of words that only its builder, whose CreateRange method is not generic, can build
[<CollectionBuilder (typeof<WordBagBuilder>, "CreateRange")>]
type WordBag private (words : string list) =
    static member OfWords (words : string seq) = WordBag (List.ofSeq words)
    interface IEnumerable<string> with
        member _.GetEnumerator () : IEnumerator<string> = (words :> seq<string>).GetEnumerator ()
    interface IEnumerable with
        member _.GetEnumerator () : IEnumerator = (words :> IEnumerable).GetEnumerator ()

and WordBagBuilder =
    static member CreateRange (words : IEnumerable<string>) = WordBag.OfWords words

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
    Optional : option<ResizeArray<int>>
}

type DefaultedNested = { Name : string }

/// Its fields have defaults: an option of a list for a parameter of another collection type, a list of options for a parameter
/// that is not optional, a value for a value option, and an input object
type Defaulted = {
    Items : option<ResizeArray<int>>
    Options : option<int>[]
    Count : int
    Limit : voption<int>
    Nested : option<DefaultedNested>
}

/// Its list has the dictionary type of the parameter itself
type DeclaredDictionaries = { Entries : SortedDictionary<int, string> }

type Grid = { Cells : int[,] }

/// Each of the following input objects has a single optional list, whose items are options or value options,
/// and the collection type of the parameter of the list is the only difference between them
type ListInput<'Item> = { Items : option<list<'Item>> }
type ArrayInput<'Item> = { Items : option<'Item[]> }
type ResizeArrayInput<'Item> = { Items : option<ResizeArray<'Item>> }
type ImmutableArrayInput<'Item> = { Items : option<ImmutableArray<'Item>> }
type SkippableListInput<'Item> = { Items : Skippable<ResizeArray<'Item>> }

/// Its list holds the nullable lists, whose type is the type argument
type NestedListInput<'Nested> = { Items : option<ResizeArray<'Nested>> }

/// Describes a collection as the name of its type and its items
let private describe (collection : IEnumerable) =
    let items = collection |> Seq.cast<obj> |> Seq.map string
    $"""%s{collection.GetType().Name}: %s{String.Join (", ", items)}"""

let private collectionField<'Collection when 'Collection :> seq<int>> (name : string) (listType : ListOfDef<int, 'Collection>) =
    Define.Field (name, StringType, "", [ Define.Input ("values", listType) ], fun ctx _ -> describe (ctx.Arg<'Collection> "values"))

let private collectionsType =
    Define.InputObject<Collections>(
        "Collections",
        [
            Define.Input ("resizeArray", (ListOf IntType : ListOfDef<int, list<int>>))
            Define.Input ("array", (ListOf IntType : ListOfDef<int, list<int>>))
            Define.Input ("set", (ListOf IntType : ListOfDef<int, list<int>>))
            Define.Input ("immutable", (ListOf IntType : ListOfDef<int, list<int>>))
            Define.Input ("optional", Nullable (ListOf IntType : ListOfDef<int, list<int>>))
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

let private executeWith (executor : Executor<unit>) (query : string) (variables : string) =
    use document = JsonDocument.Parse variables
    let variables = document.RootElement.Deserialize<ImmutableDictionary<string, JsonElement>>(serializerOptions)
    sync
    <| executor.AsyncExecute(parse query, getMockInputContext, variables = variables)

let private executeOn (schema : Schema<unit>) (query : string) (variables : string) = executeWith (Executor schema) query variables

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

let private dictionaryField<'Dictionary when 'Dictionary :> seq<KeyValuePair<int, string>>>
    (name : string)
    (listType : InputDef<'Dictionary>)
    =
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
                        "nestedDictionaries",
                        StringType,
                        "",
                        [
                            Define.Input (
                                "entries",
                                (ListOf (ListOf (ListOf entryType : InputDef<SortedDictionary<int, string>>) : InputDef<SortedDictionary<int, string>[]>)
                                : InputDef<SortedDictionary<int, string>[][]>)
                            )
                        ],
                        fun ctx _ ->
                            let groups = ctx.Arg<SortedDictionary<int, string>[][]> "entries"
                            String.Join (" | ", groups |> Seq.map (fun group -> String.Join (" & ", group |> Seq.map describe)))
                    )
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
        if path.IsEmpty then
            Assert.DoesNotContain (CustomErrorFields.Path, extensions)
        else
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
let ``Entry repeated with the same value must be accepted by the immutable dictionaries only`` () =
    let sameEntries = """[{ key: 1, value: "a" }, { key: 1, value: "a" }]"""
    let immutableFields = [| "immutableDictionary"; "immutableSortedDictionary"; "iImmutableDictionary" |]
    for field in dictionaryFields do
        let result = executeOn dictionarySchema.Value $"{{ %s{field}(entries: %s{sameEntries}) }}" "{}"
        if immutableFields |> Array.contains field then
            ensureDirect result
            <| fun data errors ->
                empty errors
                Assert.EndsWith ("Dictionary`2: [1, a]", string data[field])
        else
            ensureRequestError result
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
let ``Lists of dictionaries nested in lists must be built from literals and variables`` () =
    let literals = """{ nestedDictionaries(entries: [[[{ key: 2, value: "b" }]], [[], [{ key: 1, value: "a" }]]]) }"""
    let query = "query Dictionaries($entries: [[[Entry!]!]!]!) { nestedDictionaries(entries: $entries) }"
    let variables = """{ "entries": [[[{ "key": 2, "value": "b" }]], [[], [{ "key": 1, "value": "a" }]]] }"""
    let expected = NameValueLookup.ofList [ "nestedDictionaries", upcast "SortedDictionary`2: [2, b] | SortedDictionary`2:  & SortedDictionary`2: [1, a]" ]
    for result in [ executeOn dictionarySchema.Value literals "{}"; executeOn dictionarySchema.Value query variables ] do
        ensureDirect result
        <| fun data errors ->
            empty errors
            data |> equals (upcast expected)

[<Fact>]
let ``Repeated keys of nested lists of entries must be reported with the paths to their lists`` () =
    let literals =
        $"""{{ nestedDictionaries(entries: [[[{{ key: 1, value: "a" }}]], [%s{repeatedEntries}, [], %s{repeatedEntries}]]) }}"""
    let query = "query Dictionaries($entries: [[[Entry!]!]!]!) { nestedDictionaries(entries: $entries) }"
    let repeated = """[{ "key": 1, "value": "a" }, { "key": 1, "value": "b" }]"""
    let variables = $"""{{ "entries": [[[{{ "key": 1, "value": "a" }}]], [%s{repeated}, [], %s{repeated}]] }}"""
    for result in [ executeOn dictionarySchema.Value literals "{}"; executeOn dictionarySchema.Value query variables ] do
        ensureRequestError result
        <| fun errors ->
            Assert.Collection (
                errors,
                (fun error -> ensureCollectionErrorFrom (Argument "entries") [ box 1; box 0 ] error),
                (fun error -> ensureCollectionErrorFrom (Argument "entries") [ box 1; box 2 ] error)
            )

[<Fact>]
let ``Collection factory must refuse a type whose only Add is static`` () =
    Assert.True ((ReflectionHelper.tryCreateCollectionFactory typeof<StaticBag> typeof<int>).IsNone, "a static Add fills no collection")

[<Fact>]
let ``Collection factory must fill a collection through the Add that is not generic`` () =
    let create = ReflectionHelper.tryCreateCollectionFactory typeof<GenericAddBag> typeof<int>
    let bag = Assert.IsType<GenericAddBag> (create.Value [ box 3; box 1 ])
    Assert.Equal<int> ([| 3; 1 |], bag)
    Assert.True (
        (ReflectionHelper.tryCreateCollectionFactory typeof<OnlyGenericAddBag> typeof<int>).IsNone,
        "nothing tells the type arguments of a generic Add"
    )

[<Fact>]
let ``Collection factory must refuse types it cannot build`` () =
    Assert.True ((ReflectionHelper.tryCreateCollectionFactory typeof<string> typeof<char>).IsNone, "a string is not a collection")
    Assert.True (
        (ReflectionHelper.tryCreateCollectionFactory typeof<ReadOnlyCollection<int>> typeof<int>).IsNone,
        "ReadOnlyCollection has neither a constructor taking IEnumerable nor a collection initializer"
    )
    Assert.True (
        (ReflectionHelper.tryCreateCollectionFactory typeof<ImmutableBag> typeof<int>).IsNone,
        "an Add that returns a new collection does not fill the one it is called on"
    )

[<Fact>]
let ``Collection factory must refuse an array that is not a vector`` () =
    Assert.True (
        (ReflectionHelper.tryCreateCollectionFactory typeof<int[,]> typeof<int>).IsNone,
        "a factory builds vectors, which are not rectangular arrays"
    )
    Assert.False (
        ReflectionHelper.isAssignableWithUnwrap (ValueSome typeof<int>) typeof<list<int>> typeof<int[,]>,
        "a list cannot be copied into a rectangular array"
    )

[<Fact>]
let ``Input object with a rectangular array must be rejected when the schema is created`` () =
    let gridType =
        Define.InputObject<Grid>("Grid", [ Define.Input ("cells", (ListOf IntType : ListOfDef<int, list<int>>)) ])
    let root =
        Define.Object ("Query", [ Define.Field ("grid", StringType, "", [ Define.Input ("input", gridType) ], fun _ _ -> "") ])
    let error = throws<InvalidInputTypeException> (fun () -> Executor (Schema (root)) |> ignore)
    Assert.Contains ("Parameter 'cells'", error.Message)

let private defaultedNestedType = Define.InputObject<DefaultedNested>("DefaultedNested", [ Define.Input ("name", StringType) ])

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
        ]
    )

/// The items are written with the case that they hold, as `string` of an option leaves a none out
let private describeOptions (collection : seq<option<int>>) =
    let items =
        collection
        |> Seq.map (function
            | Some value -> $"Some(%i{value})"
            | None -> "None")
    $"""%s{collection.GetType().Name}: %s{String.Join (", ", items)}"""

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
    $"%s{items} | %s{options} | %i{input.Count} | %A{input.Limit} | %s{nested}"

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
                        fun ctx _ -> describeDefaulted (ctx.Arg<Defaulted> "input")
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
                                (ListOf (Nullable (ListOf IntType : ListOfDef<int, int[]>)) : ListOfDef<option<int[]>, option<int[]>[]>)
                            )
                        ],
                        fun ctx _ ->
                            let values = ctx.Arg<option<int[]>[]> "values"
                            let items = values |> Seq.map (Option.map describe >> Option.defaultValue "null")
                            $"""%s{values.GetType().Name}: %s{String.Join (" | ", items)}"""
                    )
                ]
            )
        )

/// Ensures that the field gives the same for the input object that is a literal, is given by a variable, and is the default
/// of a variable
let private ensureDefaulted (expected : string) (literal : string) (variable : string) =
    for result in
        [|
            executeOn conversionSchema.Value $"{{ defaulted(input: %s{literal}) }}" "{}"
            executeOn
                conversionSchema.Value
                "query Defaults($input: Defaulted!) { defaulted(input: $input) }"
                $"""{{ "input": %s{variable} }}"""
            executeOn conversionSchema.Value $"query Defaults($input: Defaulted! = %s{literal}) {{ defaulted(input: $input) }}" "{}"
        |] do
        ensureDirect result
        <| fun data errors ->
            empty errors
            data |> equals (upcast NameValueLookup.ofList [ "defaulted", upcast expected ])

[<Fact>]
let ``Omitted input object fields must get their defaults converted to the types of their parameters`` () =
    ensureDefaulted "List`1: 1 | FSharpOption`1[]: Some(3), None | 5 | ValueSome 7 | default" "{}" "{}"

[<Fact>]
let ``Supplied input object fields must not get their defaults`` () =
    ensureDefaulted
        "List`1: 2 | FSharpOption`1[]: None | 6 | ValueSome 8 | supplied"
        """{ items: [2], options: [null], count: 6, limit: 8, nested: { name: "supplied" } }"""
        """{ "items": [2], "options": [null], "count": 6, "limit": 8, "nested": { "name": "supplied" } }"""
    // A null is a value that is supplied
    ensureDefaulted
        "None | null | 5 | ValueNone | None"
        "{ items: null, options: null, limit: null, nested: null }"
        """{ "items": null, "options": null, "limit": null, "nested": null }"""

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
let private describeValueOptions (collection : seq<voption<int>>) =
    let items =
        collection
        |> Seq.map (function
            | ValueSome value -> $"ValueSome(%i{value})"
            | ValueNone -> "ValueNone")
    $"""%s{collection.GetType().Name}: %s{String.Join (", ", items)}"""

let private valueOptionField<'Collection when 'Collection :> seq<voption<int>>>
    (name : string)
    (listType : ListOfDef<voption<int>, 'Collection>)
    =
    Define.Field (name, StringType, "", [ Define.Input ("values", listType) ], fun ctx _ -> describeValueOptions (ctx.Arg<'Collection> "values"))

let private valueOptionList = ListOf (StructNullable IntType) : ListOfDef<voption<int>, ResizeArray<voption<int>>>

// Lazy so that a type that cannot be converted fails only the tests of value options
let private valueOptionSchema =
    lazy
        Schema (
            Define.Object<unit>(
                "Query",
                [
                    valueOptionField "array" (ListOf (StructNullable IntType) : ListOfDef<voption<int>, voption<int>[]>)
                    valueOptionField "resizeArray" valueOptionList
                    valueOptionField "list" (ListOf (StructNullable IntType) : ListOfDef<voption<int>, list<voption<int>>>)
                    valueOptionField "immutableArray" (ListOf (StructNullable IntType) : ListOfDef<voption<int>, ImmutableArray<voption<int>>>)
                    valueOptionField "set" (ListOf (StructNullable IntType) : ListOfDef<voption<int>, Set<voption<int>>>)
                    Define.Field (
                        "nested",
                        StringType,
                        "",
                        [
                            Define.Input (
                                "values",
                                (ListOf (StructNullable valueOptionList)
                                : ListOfDef<voption<ResizeArray<voption<int>>>, ResizeArray<voption<ResizeArray<voption<int>>>>>)
                            )
                        ],
                        fun ctx _ ->
                            let values = ctx.Arg<ResizeArray<voption<ResizeArray<voption<int>>>>> "values"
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
    Assert.Equal ("ValueSome 3", convert typeof<voption<int>> (Some 3))
    // An option none is null
    Assert.Equal ("ValueNone", convert typeof<voption<int>> null)
    Assert.Equal ("Some 3", convert typeof<option<int>> (ValueSome 3))
    Assert.Null (Values.normalizeOptional typeof<option<int>> (ValueNone : voption<int>))
    // The wrappers are kept for the same kind, and are added to and taken off a plain value
    Assert.Equal ("ValueSome 3", convert typeof<voption<int>> (ValueSome 3))
    Assert.Equal ("Some 3", convert typeof<option<int>> (Some 3))
    Assert.Equal ("ValueSome 3", convert typeof<voption<int>> 3)
    Assert.Equal ("3", convert typeof<int> (ValueSome 3))
    Assert.Equal ("3", convert typeof<int> (Some 3))

let private describeOptionalList<'Item, 'Collection when 'Collection :> seq<'Item>>
    (describeItems : seq<'Item> -> string)
    (items : option<'Collection>)
    =
    items
    |> Option.map (fun items -> describeItems (items :> seq<'Item>))
    |> Option.defaultValue "None"

let private inputField<'Input> (name : string) (inputType : InputObjectDefinition<'Input>) (describeInput : 'Input -> string) =
    Define.Field (name, StringType, "", [ Define.Input ("input", inputType) ], fun ctx _ -> describeInput (ctx.Arg<'Input> "input"))

/// Creates the schema that has a field for each collection type of the list of an input object, and the items of the list
/// are the options or the value options that the definitions give
let private createListInputSchema<'Item, 'Nested>
    (item : InputDef<'Item>)
    (nested : InputDef<'Nested>)
    (describeItems : seq<'Item> -> string)
    (describeNested : 'Nested -> string)
    =
    Schema (
        Define.Object<unit>(
            "Query",
            [
                inputField
                    "list"
                    (Define.InputObject<ListInput<'Item>>(
                        "ListInput",
                        [ Define.Input ("items", Nullable (ListOf item : InputDef<list<'Item>>)) ]
                    ))
                    (fun input -> describeOptionalList describeItems input.Items)
                inputField
                    "array"
                    (Define.InputObject<ArrayInput<'Item>>(
                        "ArrayInput",
                        [ Define.Input ("items", Nullable (ListOf item : InputDef<'Item[]>)) ]
                    ))
                    (fun input -> describeOptionalList describeItems input.Items)
                inputField
                    "resizeArray"
                    (Define.InputObject<ResizeArrayInput<'Item>>(
                        "ResizeArrayInput",
                        [ Define.Input ("items", Nullable (ListOf item : InputDef<ResizeArray<'Item>>)) ]
                    ))
                    (fun input -> describeOptionalList describeItems input.Items)
                inputField
                    "immutableArray"
                    (Define.InputObject<ImmutableArrayInput<'Item>>(
                        "ImmutableArrayInput",
                        [ Define.Input ("items", Nullable (ListOf item : InputDef<ImmutableArray<'Item>>)) ]
                    ))
                    (fun input -> describeOptionalList describeItems input.Items)
                // The field has the F# list, which the parameter of another collection type gets the items copied into
                inputField
                    "converted"
                    (Define.InputObject<ResizeArrayInput<'Item>>(
                        "ConvertedInput",
                        [ Define.Input ("items", Nullable (ListOf item : InputDef<list<'Item>>)) ]
                    ))
                    (fun input -> describeOptionalList describeItems input.Items)
                inputField
                    "skippable"
                    (Define.InputObject<SkippableListInput<'Item>>(
                        "SkippableListInput",
                        [ Define.SkippableInput ("items", (ListOf item : InputDef<ResizeArray<'Item>>)) ]
                    ))
                    (fun input ->
                        match input.Items with
                        | Include items -> describeItems items
                        | Skip -> "Skip")
                inputField
                    "nested"
                    (Define.InputObject<NestedListInput<'Nested>>(
                        "NestedListInput",
                        [ Define.Input ("items", Nullable (ListOf nested : InputDef<ResizeArray<'Nested>>)) ]
                    ))
                    (fun input ->
                        match input.Items with
                        | Some lists -> $"""%s{lists.GetType().Name}: %s{String.Join (" | ", lists |> Seq.map describeNested)}"""
                        | None -> "None")
            ]
        )
    )

/// The items of the lists are options or value options, the executor of the schema of which and the way to write them are given
type private ListFlavor = {
    /// Lazy so that a schema that cannot be created fails only the tests of its flavor
    Executor : Executor<unit> Lazy
    /// The name of the type of the items of an array
    ItemType : string
    /// The way to write the item 3, a missing item, and the item 2
    Three : string
    Missing : string
    Two : string
}

let private valueOptionFlavor = {
    Executor =
        lazy
            (let item : InputDef<voption<int>> = upcast (StructNullable IntType)
             let nested : InputDef<voption<ResizeArray<voption<int>>>> = StructNullable (ListOf item : InputDef<ResizeArray<voption<int>>>)
             Executor (
                 createListInputSchema item nested describeValueOptions (ValueOption.map describeValueOptions >> ValueOption.defaultValue "null")
             ))
    ItemType = "FSharpValueOption`1"
    Three = "ValueSome(3)"
    Missing = "ValueNone"
    Two = "ValueSome(2)"
}

let private optionFlavor = {
    Executor =
        lazy
            (let item : InputDef<option<int>> = upcast (Nullable IntType)
             let nested : InputDef<option<ResizeArray<option<int>>>> = Nullable (ListOf item : InputDef<ResizeArray<option<int>>>)
             Executor (createListInputSchema item nested describeOptions (Option.map describeOptions >> Option.defaultValue "null")))
    ItemType = "FSharpOption`1"
    Three = "Some(3)"
    Missing = "None"
    Two = "Some(2)"
}

/// The fields and the input objects of the kinds of lists that the schemas have, except for the nested ones
let private listInputs = [
    struct ("list", "ListInput")
    struct ("array", "ArrayInput")
    struct ("resizeArray", "ResizeArrayInput")
    struct ("immutableArray", "ImmutableArrayInput")
    struct ("converted", "ConvertedInput")
    struct ("skippable", "SkippableListInput")
]

let private nestedInputs = [ struct ("nested", "NestedListInput") ]

/// Writes what a request gives for the field, or the way it has failed, so that a difference between the requests can be read
let private describeResult (field : string) (result : GQLExecutionResult) =
    match result with
    | Direct (ValueSome data, []) -> $"%s{field}: %O{data[field]}"
    | Direct (_, errors)
    | RequestError errors -> $"""%s{field}: failed with %s{String.Join (" | ", errors |> Seq.map _.Message)}"""
    | result -> $"%s{field}: unexpected %A{result.Content}"

/// Requests every field with the input object that is written as a literal, is given by a variable, and is the default
/// of a variable, and writes what the requests give, a line for a field
let private describeInputs
    (executor : Executor<unit>)
    (inputs : struct (string * string) list)
    (literal : string)
    (variable : string)
    : struct (string * string * string) =
    let describeAll describe = String.Join ("\n", inputs |> List.map (fun struct (field, inputType) -> describe field inputType))
    let literals =
        describeAll (fun field _ -> describeResult field (executeWith executor $"{{ %s{field}(input: %s{literal}) }}" "{}"))
    let variables =
        describeAll (fun field inputType ->
            let query = $"query Inputs($input: %s{inputType}!) {{ %s{field}(input: $input) }}"
            describeResult field (executeWith executor query $"""{{ "input": %s{variable} }}"""))
    let defaults =
        describeAll (fun field inputType ->
            let query = $"query Inputs($input: %s{inputType}! = %s{literal}) {{ %s{field}(input: $input) }}"
            describeResult field (executeWith executor query "{}"))
    struct (literals, variables, defaults)

/// The literal has the expected result, and the variable object and the default of a variable give the same
let private ensureSameAsLiteral (expected : string) (struct (literals : string, variables : string, defaults : string)) =
    Assert.Equal (expected, literals)
    Assert.Equal (literals, variables)
    Assert.Equal (literals, defaults)

let private expectedLists (flavor : ListFlavor) (items : string) =
    String.Join (
        "\n",
        [
            $"list: FSharpList`1: %s{items}"
            $"array: %s{flavor.ItemType}[]: %s{items}"
            $"resizeArray: List`1: %s{items}"
            $"immutableArray: ImmutableArray`1: %s{items}"
            $"converted: List`1: %s{items}"
            $"skippable: List`1: %s{items}"
        ]
    )

let private expectedNoLists =
    String.Join ("\n", [ "list: None"; "array: None"; "resizeArray: None"; "immutableArray: None"; "converted: None"; "skippable: Skip" ])

let private ensureListsBuilt (flavor : ListFlavor) =
    let items = $"%s{flavor.Three}, %s{flavor.Missing}, %s{flavor.Two}"
    describeInputs flavor.Executor.Value listInputs "{ items: [3, null, 2] }" """{ "items": [3, null, 2] }"""
    |> ensureSameAsLiteral (expectedLists flavor items)

let private ensureSingleValueBuilt (flavor : ListFlavor) =
    // A single value is not valid in place of a list in a literal, so the literal of the list of one item is the one to equal
    describeInputs flavor.Executor.Value listInputs "{ items: [3] }" """{ "items": 3 }"""
    |> ensureSameAsLiteral (expectedLists flavor flavor.Three)

let private ensureNoListsBuilt (flavor : ListFlavor) =
    describeInputs flavor.Executor.Value listInputs "{ items: null }" """{ "items": null }"""
    |> ensureSameAsLiteral expectedNoLists
    describeInputs flavor.Executor.Value listInputs "{}" "{}" |> ensureSameAsLiteral expectedNoLists

let private ensureNestedListsBuilt (flavor : ListFlavor) =
    let nested = $"nested: List`1: List`1: %s{flavor.Three}, %s{flavor.Missing} | null | List`1: %s{flavor.Two}"
    describeInputs flavor.Executor.Value nestedInputs "{ items: [[3, null], null, [2]] }" """{ "items": [[3, null], null, [2]] }"""
    |> ensureSameAsLiteral nested
    // A single value is the only item of the only list
    describeInputs flavor.Executor.Value nestedInputs "{ items: [[3]] }" """{ "items": 3 }"""
    |> ensureSameAsLiteral $"nested: List`1: List`1: %s{flavor.Three}"
    describeInputs flavor.Executor.Value nestedInputs "{ items: null }" """{ "items": null }"""
    |> ensureSameAsLiteral "nested: None"
    describeInputs flavor.Executor.Value nestedInputs "{}" "{}" |> ensureSameAsLiteral "nested: None"

[<Fact>]
let ``Lists of value options of a variable object must be built as the lists of a literal object`` () =
    ensureListsBuilt valueOptionFlavor

[<Fact>]
let ``A single value of a variable object must be built as the list of one value option`` () =
    ensureSingleValueBuilt valueOptionFlavor

[<Fact>]
let ``Null and omitted lists of value options of a variable object must be built as those of a literal object`` () =
    ensureNoListsBuilt valueOptionFlavor

[<Fact>]
let ``Nested lists of value options of a variable object must be built as those of a literal object`` () =
    ensureNestedListsBuilt valueOptionFlavor

[<Fact>]
let ``Lists of options of a variable object must still be built as the lists of a literal object`` () =
    ensureListsBuilt optionFlavor
    ensureSingleValueBuilt optionFlavor
    ensureNoListsBuilt optionFlavor
    ensureNestedListsBuilt optionFlavor

[<Fact>]
let ``Single literal must be normalized into the nullable items of its collection`` () =
    // Validation rejects a single value in place of a list, so the compiled input is run without it
    let listDef =
        (ListOf (Nullable IntType) : ListOfDef<option<int>, ResizeArray<option<int>>>) :> InputDef
    let executeInput = Values.compileByType [] InputSource.Unknown (listDef, listDef) getMockInputContext
    match executeInput getMockInputContext (Ast.IntValue 3L) ImmutableDictionary.Empty with
    | Ok (:? IEnumerable as collection) -> equals "List`1: Some(3)" (describe collection)
    | Ok value -> fail $"Expected a collection but got '%A{value}'"
    | Error errors -> fail $"Expected a collection but got\n%A{errors}"

/// Writes the items of each of the interfaces of the collection
let private describeMixedBag (bag : MixedBag) =
    let numbers = String.Join (", ", (bag :> IEnumerable<int>))
    let texts = String.Join (", ", (bag :> IEnumerable<string>))
    $"numbers: %s{numbers}; texts: %s{texts}"

let private mixedBagsType =
    Define.InputObject<MixedBags>(
        "MixedBags",
        [
            Define.Input ("texts", (ListOf StringType : ListOfDef<string, list<string>>))
            Define.Input ("numbers", (ListOf IntType : ListOfDef<int, list<int>>))
        ]
    )

let private copiedBagsType =
    Define.InputObject<CopiedBags>(
        "CopiedBags",
        [
            Define.Input ("texts", (ListOf StringType : ListOfDef<string, MixedBag>))
            Define.Input ("numbers", (ListOf IntType : ListOfDef<int, MixedBag>))
        ]
    )

let private comparableBagsType =
    Define.InputObject<ComparableBags>(
        "ComparableBags",
        [
            Define.Input ("comparableFirst", (ListOf IntType : ListOfDef<int, list<int>>))
            Define.Input ("objectFirst", (ListOf IntType : ListOfDef<int, list<int>>))
        ]
    )

// Lazy so that a collection that cannot be built fails only the tests of these collections
let private bagSchema =
    lazy
        Schema (
            Define.Object<unit>(
                "Query",
                [
                    Define.Field (
                        "textBag",
                        StringType,
                        "",
                        [ Define.Input ("values", (ListOf StringType : ListOfDef<string, MixedBag>)) ],
                        fun ctx _ -> describeMixedBag (ctx.Arg<MixedBag> "values")
                    )
                    Define.Field (
                        "numberBag",
                        StringType,
                        "",
                        [ Define.Input ("values", (ListOf IntType : ListOfDef<int, MixedBag>)) ],
                        fun ctx _ -> describeMixedBag (ctx.Arg<MixedBag> "values")
                    )
                    Define.Field (
                        "nestedTextBags",
                        StringType,
                        "",
                        [ Define.Input ("values", (ListOf (ListOf StringType : ListOfDef<string, MixedBag>) : ListOfDef<MixedBag, MixedBag[]>)) ],
                        fun ctx _ -> String.Join (" | ", ctx.Arg<MixedBag[]> "values" |> Seq.map describeMixedBag)
                    )
                    Define.Field (
                        "mixedBags",
                        StringType,
                        "",
                        [ Define.Input ("input", mixedBagsType) ],
                        fun ctx _ ->
                            let input = ctx.Arg<MixedBags> "input"
                            $"%s{describeMixedBag input.Texts} | %s{describeMixedBag input.Numbers}"
                    )
                    Define.Field (
                        "copiedBags",
                        StringType,
                        "",
                        [ Define.Input ("input", copiedBagsType) ],
                        fun ctx _ ->
                            let input = ctx.Arg<CopiedBags> "input"
                            $"%s{describe input.Texts} | %s{describe input.Numbers}"
                    )
                    Define.Field (
                        "comparableBags",
                        StringType,
                        "",
                        [ Define.Input ("input", comparableBagsType) ],
                        fun ctx _ ->
                            let input = ctx.Arg<ComparableBags> "input"
                            $"%s{describe input.ComparableFirst} | %s{describe input.ObjectFirst}"
                    )
                    Define.Field (
                        "constrainedBuilder",
                        StringType,
                        "",
                        [ Define.Input ("values", (ListOf StringType : ListOfDef<string, TextBag>)) ],
                        fun ctx _ -> describe (ctx.Arg<TextBag> "values")
                    )
                    Define.Field (
                        "nonGenericBuilder",
                        StringType,
                        "",
                        [ Define.Input ("values", (ListOf StringType : ListOfDef<string, WordBag>)) ],
                        fun ctx _ -> describe (ctx.Arg<WordBag> "values")
                    )
                ]
            )
        )

[<Fact>]
let ``Collection with several item types must be built for the item type of its definition`` () =
    let literals =
        """{
          textBag(values: ["b", "a"])
          numberBag(values: [2, 1])
          nestedTextBags(values: [["b"], ["a"]])
          mixedBags(input: { texts: ["b"], numbers: [1] })
        }"""
    let query =
        """query Bags($texts: [String!]!, $numbers: [Int!]!, $nested: [[String!]!]!, $input: MixedBags!) {
          textBag(values: $texts)
          numberBag(values: $numbers)
          nestedTextBags(values: $nested)
          mixedBags(input: $input)
        }"""
    let variables =
        """{ "texts": ["b", "a"], "numbers": [2, 1], "nested": [["b"], ["a"]], "input": { "texts": ["b"], "numbers": [1] } }"""
    let expected =
        NameValueLookup.ofList [
            "textBag", upcast "numbers: ; texts: b, a"
            "numberBag", upcast "numbers: 2, 1; texts: "
            "nestedTextBags", upcast "numbers: ; texts: b | numbers: ; texts: a"
            "mixedBags", upcast "numbers: ; texts: b | numbers: 1; texts: "
        ]
    for result in [ executeOn bagSchema.Value literals "{}"; executeOn bagSchema.Value query variables ] do
        ensureDirect result
        <| fun data errors ->
            empty errors
            data |> equals (upcast expected)

[<Fact>]
let ``Collection with several item types must be copied through the interface of the item type of its definition`` () =
    let expected = NameValueLookup.ofList [ "copiedBags", upcast "List`1: b, a | List`1: 2, 1" ]
    let query = "query Bags($input: CopiedBags!) { copiedBags(input: $input) }"
    for result in
        [|
            executeOn bagSchema.Value """{ copiedBags(input: { texts: ["b", "a"], numbers: [2, 1] }) }""" "{}"
            executeOn bagSchema.Value query """{ "input": { "texts": ["b", "a"], "numbers": [2, 1] } }"""
        |] do
        ensureDirect result
        <| fun data errors ->
            empty errors
            data |> equals (upcast expected)

[<Fact>]
let ``Collection with several wider item types must be built for the one that it can be built from`` () =
    ensureDirect (executeOn bagSchema.Value "{ comparableBags(input: { comparableFirst: [2, 1], objectFirst: [4, 3] }) }" "{}")
    <| fun data errors ->
        empty errors
        data
        |> equals (upcast NameValueLookup.ofList [ "comparableBags", upcast "ComparableFirstBag: 2, 1 | ObjectFirstBag: 4, 3" ])

[<Fact>]
let ``Collection whose builder cannot be closed over its items must be built by its constructor`` () =
    ensureDirect (executeOn bagSchema.Value """{ constrainedBuilder(values: ["b", "a"]) }""" "{}")
    <| fun data errors ->
        empty errors
        data |> equals (upcast NameValueLookup.ofList [ "constrainedBuilder", upcast "TextBag: b, a" ])

[<Fact>]
let ``Collection whose builder has a method that is not generic must be built by it`` () =
    ensureDirect (executeOn bagSchema.Value """{ nonGenericBuilder(values: ["b", "a"]) }""" "{}")
    <| fun data errors ->
        empty errors
        data |> equals (upcast NameValueLookup.ofList [ "nonGenericBuilder", upcast "WordBag: b, a" ])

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
