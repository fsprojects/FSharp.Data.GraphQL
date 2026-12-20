namespace FSharp.Data.GraphQL.Tests.InputCollectionTests

open System.Collections
open System.Collections.Generic

/// <summary>
/// The base of the collections of these tests. It enumerates the items, so a collection that derives from it has only what its
/// tests are about, such as the constructors and the methods that it can be built through.
/// </summary>
[<AbstractClass>]
type TestCollection<'Item>
    /// <param name="items">The items to enumerate, which can be a list that the collection adds its items to.</param>
    (items : IEnumerable<'Item>) =

    interface IEnumerable<'Item> with
        member _.GetEnumerator () : IEnumerator<'Item> = items.GetEnumerator ()

    interface IEnumerable with
        member _.GetEnumerator () : IEnumerator = (items :> IEnumerable).GetEnumerator()
