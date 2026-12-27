/// What the tests put in place of the clock of a memory cache
module internal FSharp.Data.GraphQL.Tests.MemoryCacheHelpers

open System
open Microsoft.Extensions.Internal

/// <summary>
/// Creates the clock of a memory cache, which takes an <see cref="ISystemClock"/>, from a time provider that a test advances.
/// </summary>
let clockOf (time : TimeProvider) = {
    new ISystemClock with
        member _.UtcNow = time.GetUtcNow ()
}
