/// What the tests put in place of a memory cache and of its clock
module internal FSharp.Data.GraphQL.Tests.MemoryCacheHelpers

open System
open System.Threading
open Microsoft.Extensions.Caching.Memory
open Microsoft.Extensions.Internal

/// <summary>
/// Creates the clock of a memory cache, which takes an <see cref="ISystemClock"/>, from a time provider that a test advances.
/// </summary>
let clockOf (time : TimeProvider) = {
    new ISystemClock with
        member _.UtcNow = time.GetUtcNow ()
}

/// A memory cache that counts the entries offered to it
type CountingMemoryCache (inner : IMemoryCache) =
    let mutable offers = 0

    member _.Offers = Volatile.Read &offers

    interface IMemoryCache with
        member _.TryGetValue (key : obj, value : byref<obj>) = inner.TryGetValue (key, &value)
        member _.CreateEntry key =
            Interlocked.Increment &offers |> ignore
            inner.CreateEntry key
        member _.Remove key = inner.Remove key
        member _.Dispose () = inner.Dispose ()
