/// The collections that the factory must not build, or must not take a wrong way to build, and the definitions of lists
/// that are rejected because of it when the schema is created
module FSharp.Data.GraphQL.Tests.InputCollectionTests.CollectionFactoryTests

open System
open System.Collections
open System.Collections.Generic
open System.Collections.Immutable
open System.Collections.ObjectModel
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Types

/// A collection whose static Add does not add to it
type StaticBag () =
    static member Add (_ : int) = ()
    interface IEnumerable<int> with
        member _.GetEnumerator () : IEnumerator<int> = Seq.empty<int>.GetEnumerator()
    interface IEnumerable with
        member _.GetEnumerator () : IEnumerator = (Seq.empty<int> :> IEnumerable).GetEnumerator()

/// A collection whose Add returns a new collection instead of changing this one. The constructor that takes the items is
/// private, as through a public one the collection could be built, and its Add would not matter
type ImmutableBag private (items : IEnumerable<int>) =
    new () = ImmutableBag Seq.empty
    member _.Add (item : int) =
        ImmutableBag (
            seq {
                yield! items
                item
            }
        )
    interface IEnumerable<int> with
        member _.GetEnumerator () : IEnumerator<int> = items.GetEnumerator ()
    interface IEnumerable with
        member _.GetEnumerator () : IEnumerator = (items :> IEnumerable).GetEnumerator()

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
        member _.GetEnumerator () : IEnumerator<int> = Seq.empty<int>.GetEnumerator()
    interface IEnumerable with
        member _.GetEnumerator () : IEnumerator = (Seq.empty<int> :> IEnumerable).GetEnumerator()

/// A collection whose constructor takes an object to synchronize on, which the items must not be taken for
type SynchronizedBag (syncRoot : obj) =
    let items = ResizeArray<int>()
    new () = SynchronizedBag (obj ())
    member _.Add (item : int) = lock syncRoot (fun () -> items.Add item)
    interface IEnumerable<int> with
        member _.GetEnumerator () : IEnumerator<int> = items.GetEnumerator ()
    interface IEnumerable with
        member _.GetEnumerator () : IEnumerator = items.GetEnumerator ()

/// A collection with two constructors and two methods that take its items, none of which is more specific than the other
type AmbiguousBag () =
    new (_ : IEnumerable<IComparable>) = AmbiguousBag ()
    new (_ : IEnumerable<IConvertible>) = AmbiguousBag ()
    member _.Add (_ : IComparable) = ()
    member _.Add (_ : IConvertible) = ()
    interface IEnumerable<string> with
        member _.GetEnumerator () : IEnumerator<string> = Seq.empty<string>.GetEnumerator()
    interface IEnumerable with
        member _.GetEnumerator () : IEnumerator = (Seq.empty<string> :> IEnumerable).GetEnumerator()

type Grid = { Cells : int[,] }
type ReadOnlyNumbers = { Values : ReadOnlyCollection<int> }
type ImmutableNumbers = { Values : ImmutableArray<int> }

let private tryCreate<'Collection, 'Item> () = ReflectionHelper.tryCreateCollectionFactory typeof<'Collection> typeof<'Item>

[<Fact>]
let ``Collection factory must refuse a type whose only Add is static`` () =
    Assert.True ((tryCreate<StaticBag, int>()).IsNone, "a static Add fills no collection")

[<Fact>]
let ``Collection factory must fill a collection through the Add that is not generic`` () =
    let bag = Assert.IsType<GenericAddBag>((tryCreate<GenericAddBag, int>()).Value [| 3; 1 |])
    Assert.Equal<int>([| 3; 1 |], bag)

    Assert.True ((tryCreate<OnlyGenericAddBag, int>()).IsNone, "nothing tells the type arguments of a generic Add")

[<Fact>]
let ``Collection factory must not take a constructor of any object for one of the items`` () =
    let bag = Assert.IsType<SynchronizedBag>((tryCreate<SynchronizedBag, int>()).Value [| 3; 1 |])
    Assert.Equal<int>([| 3; 1 |], bag)

[<Fact>]
let ``Collection factory must refuse a type whose constructors and methods are ambiguous for the items`` () =
    Assert.True ((tryCreate<AmbiguousBag, string>()).IsNone, "a call of either would not compile")

[<Fact>]
let ``Collection factory must refuse types it cannot build`` () =
    Assert.True ((tryCreate<string, char>()).IsNone, "a string is not a collection")
    Assert.True (
        (tryCreate<ReadOnlyCollection<int>, int>()).IsNone,
        "ReadOnlyCollection has neither a constructor taking IEnumerable nor a collection initializer"
    )
    Assert.True ((tryCreate<ImmutableBag, int>()).IsNone, "an Add that returns a new collection does not fill the one it is called on")

[<Fact>]
let ``Collection factory must refuse an array that is not a vector`` () =
    Assert.True ((tryCreate<int[,], int>()).IsNone, "a factory builds vectors, which are not rectangular arrays")
    Assert.False (
        ReflectionHelper.isAssignableWithUnwrap (ValueSome typeof<int>) typeof<list<int>> typeof<int[,]>,
        "a list cannot be copied into a rectangular array"
    )

/// Creates the executor of a schema whose only field has the argument, and returns the error that rejects the schema
let private getSchemaError (argument : InputFieldDef) =
    let schema = createSchema [ Define.Field ("field", StringType, "", [ argument ], (fun _ _ -> "")) ]
    throws<InvalidInputTypeException>(fun () -> Executor schema |> ignore)

[<Fact>]
let ``Input object with a rectangular array must be rejected when the schema is created`` () =
    let gridType =
        Define.InputObject<Grid>("Grid", [ Define.Input ("cells", (ListOf IntType : ListOfDef<int, list<int>>)) ])

    let error = getSchemaError (Define.Input ("input", gridType))

    Assert.Contains ("Parameter 'cells'", error.Message)

[<Fact>]
let ``Lists of a collection type that cannot be built must be rejected when the schema is created`` () =
    let listType : ListOfDef<int, ReadOnlyCollection<int>> = ListOf IntType
    let inputType =
        Define.InputObject<ReadOnlyNumbers>("ReadOnlyNumbers", [ Define.Input ("values", listType) ])
    let nestedType : ListOfDef<ReadOnlyCollection<int>, list<ReadOnlyCollection<int>>> = ListOf listType

    for argument : InputFieldDef in
        [|
            Define.Input ("values", listType)
            Define.Input ("input", inputType)
            Define.Input ("lists", nestedType)
        |] do
        let error = getSchemaError argument
        Assert.StartsWith ($"List '[Int!]!' refers to type '%O{typeof<ReadOnlyCollection<int>>}'", error.Message)

[<Fact>]
let ``Nullable list with a default must be rejected for an immutable array that has no value for a null`` () =
    let inputType =
        Define.InputObject<ImmutableNumbers>(
            "ImmutableNumbers",
            [
                Define.Input ("values", Nullable (ListOf IntType : ListOfDef<int, list<int>>), defaultValue = Some [ 1 ])
            ]
        )

    let error = getSchemaError (Define.Input ("input", inputType))

    Assert.Contains ("constructor parameters for optional GraphQL fields 'values' are not optional", error.Message)
