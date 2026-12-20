/// The collections that are not of the framework: the ones with several item types and with builders of their own
module FSharp.Data.GraphQL.Tests.InputCollectionTests.CustomCollectionTests

open System
open System.Collections
open System.Collections.Generic
open System.Runtime.CompilerServices
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Types

/// Two collections of objects and of comparable items that can be built from comparable ones only. They implement the
/// interfaces in both orders, as either of their item types may come first
type ComparableFirstBag (items : IEnumerable<IComparable>) =
    interface IEnumerable<IComparable> with
        member _.GetEnumerator () : IEnumerator<IComparable> = items.GetEnumerator ()
    interface IEnumerable<obj> with
        member _.GetEnumerator () : IEnumerator<obj> = (Seq.cast<obj> items).GetEnumerator()
    interface IEnumerable with
        member _.GetEnumerator () : IEnumerator = (items :> IEnumerable).GetEnumerator()

type ObjectFirstBag (items : IEnumerable<IComparable>) =
    interface IEnumerable<obj> with
        member _.GetEnumerator () : IEnumerator<obj> = (Seq.cast<obj> items).GetEnumerator()
    interface IEnumerable<IComparable> with
        member _.GetEnumerator () : IEnumerator<IComparable> = items.GetEnumerator ()
    interface IEnumerable with
        member _.GetEnumerator () : IEnumerator = (items :> IEnumerable).GetEnumerator()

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
[<CollectionBuilder(typeof<ValueBagBuilder>, "CreateRange")>]
type TextBag (items : IEnumerable<string>) =
    interface IEnumerable<string> with
        member _.GetEnumerator () : IEnumerator<string> = items.GetEnumerator ()
    interface IEnumerable with
        member _.GetEnumerator () : IEnumerator = (items :> IEnumerable).GetEnumerator()

/// A collection of words that only its builder, whose CreateRange method is not generic, can build
[<CollectionBuilder(typeof<WordBagBuilder>, "CreateRange")>]
type WordBag private (words : IEnumerable<string>) =
    static member OfWords (words : IEnumerable<string>) = WordBag words
    interface IEnumerable<string> with
        member _.GetEnumerator () : IEnumerator<string> = words.GetEnumerator ()
    interface IEnumerable with
        member _.GetEnumerator () : IEnumerator = (words :> IEnumerable).GetEnumerator()

and WordBagBuilder =
    static member CreateRange (words : IEnumerable<string>) = WordBag.OfWords words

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

// Lazy so that a collection that cannot be built fails the tests instead of the initialization of the module
let private schema =
    lazy
        createSchema [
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
                [
                    Define.Input ("values", (ListOf (ListOf StringType : ListOfDef<string, MixedBag>) : ListOfDef<MixedBag, MixedBag[]>))
                ],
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

let private execute (query : string) (variables : string) = executeOn schema.Value query variables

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

    execute literals "{}" |> ensureData expected
    execute query variables |> ensureData expected

[<Fact>]
let ``Collection with several item types must be copied through the interface of the item type of its definition`` () =
    let query = "query Bags($input: CopiedBags!) { copiedBags(input: $input) }"
    let expected = NameValueLookup.ofList [ "copiedBags", upcast "List`1: b, a | List`1: 2, 1" ]

    execute """{ copiedBags(input: { texts: ["b", "a"], numbers: [2, 1] }) }""" "{}"
    |> ensureData expected
    execute query """{ "input": { "texts": ["b", "a"], "numbers": [2, 1] } }"""
    |> ensureData expected

[<Fact>]
let ``Collection with several wider item types must be built for the one that it can be built from`` () =
    execute "{ comparableBags(input: { comparableFirst: [2, 1], objectFirst: [4, 3] }) }" "{}"
    |> ensureData (NameValueLookup.ofList [ "comparableBags", upcast "ComparableFirstBag: 2, 1 | ObjectFirstBag: 4, 3" ])

[<Fact>]
let ``Collection whose builder cannot be closed over its items must be built by its constructor`` () =
    execute """{ constrainedBuilder(values: ["b", "a"]) }""" "{}"
    |> ensureData (NameValueLookup.ofList [ "constrainedBuilder", upcast "TextBag: b, a" ])

[<Fact>]
let ``Collection whose builder has a method that is not generic must be built by it`` () =
    execute """{ nonGenericBuilder(values: ["b", "a"]) }""" "{}"
    |> ensureData (NameValueLookup.ofList [ "nonGenericBuilder", upcast "WordBag: b, a" ])
