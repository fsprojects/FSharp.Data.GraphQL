/// The results that the cache keeps, and for how long
module FSharp.Data.GraphQL.Tests.ValidationCacheTests.CachedResultTests

open System
open Microsoft.Extensions.Caching.Memory
open Microsoft.Extensions.Time.Testing
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Tests.MemoryCacheHelpers
open FSharp.Data.GraphQL.Validation

/// A validation without errors that counts its runs
type private CountedValidation () =
    member val Runs = 0 with get, set

    member this.Run () : ValidationResult<GQLProblemDetails> =
        this.Runs <- this.Runs + 1
        Success

[<Fact>]
let ``Cache hit refreshes the sliding expiration of a validation result`` () =
    let time = FakeTimeProvider ()
    use memoryCache = new MemoryCache (MemoryCacheOptions (Clock = clockOf time))
    let cache = MemoryValidationResultCache (memoryCache, TimeSpan.FromSeconds 30.0) :> IValidationResultCache
    let key = keyOf "{ f(x: 1) }"
    let validation = CountedValidation ()
    cache.GetOrAdd validation.Run key |> ignore

    time.Advance (TimeSpan.FromSeconds 20.0)
    cache.GetOrAdd validation.Run key |> ignore
    Assert.Equal (1, validation.Runs)

    // 40 s after the result was cached, but 20 s after it was last used
    time.Advance (TimeSpan.FromSeconds 20.0)
    cache.GetOrAdd validation.Run key |> ignore
    Assert.Equal (1, validation.Runs)

    // 31 s after the last use
    time.Advance (TimeSpan.FromSeconds 31.0)
    cache.GetOrAdd validation.Run key |> ignore
    Assert.Equal (2, validation.Runs)
