/// The results that the cache keeps: for how long, and which of them have room in it
module FSharp.Data.GraphQL.Tests.ValidationCacheTests.CachedResultTests

open System
open System.Text.Json.Serialization
open System.Threading
open Microsoft.Extensions.Caching.Memory
open Microsoft.Extensions.Time.Testing
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Parser
open FSharp.Data.GraphQL.Tests.MemoryCacheHelpers
open FSharp.Data.GraphQL.Validation

/// A validation that counts its runs, and finds the errors that it is given, or none
type private CountedValidation (errors : GQLProblemDetails list) =
    new () = CountedValidation []

    member val Runs = 0 with get, set

    member this.Run () : ValidationResult<GQLProblemDetails> =
        this.Runs <- this.Runs + 1
        match errors with
        | [] -> Success
        | errors -> ValidationError errors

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

[<Fact>]
let ``Validation results declare the size of their documents to a memory cache with a size limit`` () =
    let first = keyOf "{ f(x: 1) }"
    let second = keyOf "{ f(x: 2) }"
    // Room for one of the two documents. With nothing to compact the first one stays, whatever the timing
    let options =
        MemoryCacheOptions (SizeLimit = first.DocumentSize + second.DocumentSize - 1L, CompactionPercentage = 0.0)
    use memoryCache = new MemoryCache (options)
    let cache = MemoryValidationResultCache (memoryCache) :> IValidationResultCache
    let validation = CountedValidation ()

    cache.GetOrAdd validation.Run first |> ignore
    cache.GetOrAdd validation.Run first |> ignore
    Assert.Equal (1, validation.Runs)

    // The second document does not fit beside the first, so it is validated on every request
    cache.GetOrAdd validation.Run second |> ignore
    cache.GetOrAdd validation.Run second |> ignore
    Assert.Equal (3, validation.Runs)
    Assert.Equal (1, memoryCache.Count)

/// The size limit of a cache whose largest entry has the size
let private limitOfLargestEntry (size : int64) = int64 (float size / MemoryValidationResultCache.MaximumEntryShare)

[<Fact>]
let ``Document over the largest share of the size limit is validated on every request`` () =
    let small = keyOf "{ f }"
    let large = keyOf "{ f(x: 1) }"
    // The largest entry is between the sizes of the two documents, which have 3 and 5 nodes
    let sizeLimit = limitOfLargestEntry (small.DocumentSize + 1L)
    let cache = MemoryValidationResultCache (TimeSpan.FromMinutes 1.0, sizeLimit) :> IValidationResultCache
    let validation = CountedValidation ()

    // The small document is validated once
    cache.GetOrAdd validation.Run small |> ignore
    cache.GetOrAdd validation.Run small |> ignore
    Assert.Equal (1, validation.Runs)

    // The large one is validated on every request, although there is room for it
    cache.GetOrAdd validation.Run large |> ignore
    cache.GetOrAdd validation.Run large |> ignore
    Assert.Equal (3, validation.Runs)

    // It has not evicted the small one either
    cache.GetOrAdd validation.Run small |> ignore
    Assert.Equal (3, validation.Runs)

[<Fact>]
let ``Document of the largest share of the size limit finds room in a full cache`` () =
    let large = keyOf "{ a: f(x: 1) b: f(x: 1) c: f(x: 1) d: f(x: 1) }"
    let sizeLimit = limitOfLargestEntry large.DocumentSize
    let cache = MemoryValidationResultCache (TimeSpan.FromMinutes 1.0, sizeLimit) :> IValidationResultCache

    // Small documents fill the cache
    let small = Array.init 100 (fun i -> keyOf $"{{ f(x: %d{i}) }}")
    for key in small do
        cache.GetOrAdd (fun () -> Success) key |> ignore

    // The first request for the large document makes the cache evict small ones in the background. A single eviction has to
    // make enough room, as the cache does not evict more until it is full again
    let isCached () =
        let validated = ref false
        let producer () =
            validated.Value <- true
            Success
        cache.GetOrAdd producer large |> ignore
        not validated.Value
    Assert.True (SpinWait.SpinUntil (isCached, timeout), "Expected the large document to be cached once small ones are evicted")

[<Fact>]
let ``Validation result declares the memory of its errors to the memory cache`` () =
    use memoryCache = new MemoryCache (MemoryCacheOptions (TrackStatistics = true, SizeLimit = 1_000_000L))
    let cache = MemoryValidationResultCache (memoryCache) :> IValidationResultCache
    let key = keyOf "{ f(x: 1) }"

    // Ten errors, whose messages have a thousand characters, two bytes each
    let errors = List.init 10 (fun _ -> GQLProblemDetails.Create (String ('m', 1_000), [ box "f" ]))
    cache.GetOrAdd (fun () -> ValidationError errors) key
    |> ignore

    let statistics = nonNull (memoryCache.GetCurrentStatistics ())
    let errorsSize = statistics.CurrentEstimatedSize.Value - key.DocumentSize
    Assert.InRange (errorsSize, 20_000L, 30_000L)

[<Fact>]
let ``Validation result declares the memory of the names in the paths of its errors to the memory cache`` () =
    use memoryCache = new MemoryCache (MemoryCacheOptions (TrackStatistics = true, SizeLimit = 1_000_000L))
    let cache = MemoryValidationResultCache (memoryCache) :> IValidationResultCache
    let key = keyOf "{ f(x: 1) }"

    // Ten errors with a path of one name of a thousand characters, two bytes each, which no document holds
    let errors = List.init 10 (fun _ -> GQLProblemDetails.Create ("Invalid", [ box (String ('n', 1_000)) ]))
    cache.GetOrAdd (fun () -> ValidationError errors) key
    |> ignore

    let statistics = nonNull (memoryCache.GetCurrentStatistics ())
    let errorsSize = statistics.CurrentEstimatedSize.Value - key.DocumentSize
    Assert.InRange (errorsSize, 20_000L, 30_000L)

/// An error as validation reports it, found by validating a document that does not pass
let private reportedError () =
    match Validation.Ast.validateDocument (introspected intArgumentSchema) (parse "{ f(x: true) }") with
    | ValidationError (error :: _) -> error
    | result -> failwith $"Expected the document to fail validation, but got %A{result}"

/// <summary>
/// Requests the validation result with the error twice from a cache that holds nothing yet, and returns how many times the
/// validation ran: once if the first request cached the result, and twice if it did not.
/// </summary>
let private runsOfTwoRequestsFinding (error : GQLProblemDetails) =
    let cache = MemoryValidationResultCache () :> IValidationResultCache
    let key = keyOf "{ f(x: 1) }"
    let validation = CountedValidation [ error ]

    // Whether the result is cached or not, every request gets the error that was found
    for _ in 1..2 do
        match cache.GetOrAdd validation.Run key with
        | ValidationError [ found ] -> Assert.Same (error, found)
        | result -> fail $"Expected the error that was found, but got %A{result}"
    validation.Runs

[<Fact>]
let ``Validation result with the errors that validation reports is cached`` () =
    Assert.Equal (1, runsOfTwoRequestsFinding (reportedError ()))

[<Fact>]
let ``Validation result with an exception is returned but not cached`` () =
    // The memory of an exception, with its stack trace and the exceptions inside it, is not estimated
    let reported = reportedError ()
    let error = { reported with Exception = ValueSome (InvalidOperationException "Validation failed") }

    Assert.Equal (2, runsOfTwoRequestsFinding error)

[<Fact>]
let ``Validation result with a path segment that is neither a name nor an index is returned but not cached`` () =
    // The memory of a value of another type is not known
    let reported = reportedError ()
    let error = { reported with Path = Include [ box "f"; box [| 1.5 |] ] }

    Assert.Equal (2, runsOfTwoRequestsFinding error)

[<Fact>]
let ``Validation result with names and indexes in the path is cached`` () =
    let reported = reportedError ()
    let error = { reported with Path = Include [ box "f"; box 0 ] }

    Assert.Equal (1, runsOfTwoRequestsFinding error)

[<Fact>]
let ``Validation result with locations is returned but not cached`` () =
    let reported = reportedError ()
    let error = { reported with Locations = Include [ { Line = 1; Column = 1 } ] }

    Assert.Equal (2, runsOfTwoRequestsFinding error)

[<Fact>]
let ``Validation result with extensions other than the kind is returned but not cached`` () =
    // The values of extensions are of any type and size
    let extensions = readOnlyDict [ CustomErrorFields.Kind, box ErrorKind.Validation; "detail", box (String ('d', 100_000)) ]
    let reported = reportedError ()
    let error = { reported with Extensions = Include extensions }

    Assert.Equal (2, runsOfTwoRequestsFinding error)

[<Fact>]
let ``Validation result with a kind that is not an error kind is returned but not cached`` () =
    let extensions = readOnlyDict [ CustomErrorFields.Kind, box (String ('k', 100_000)) ]
    let reported = reportedError ()
    let error = { reported with Extensions = Include extensions }

    Assert.Equal (2, runsOfTwoRequestsFinding error)

[<Fact>]
let ``Document over the largest share of a supplied memory cache is not offered to it`` () =
    let small = keyOf "{ f }"
    let large = keyOf "{ f(x: 1) }"
    let sizeLimit = limitOfLargestEntry (small.DocumentSize + 1L)
    use memoryCache = new MemoryCache (MemoryCacheOptions (SizeLimit = sizeLimit))
    let counting = new CountingMemoryCache (memoryCache)
    let cache =
        MemoryValidationResultCache (counting, TimeSpan.FromMinutes 1.0, sizeLimit) :> IValidationResultCache
    let producer () = Success

    let result = cache.GetOrAdd producer large
    Assert.True (result.IsSuccess, $"Expected the large document to be validated, but got %A{result}")
    Assert.Equal (0, counting.Offers)

    cache.GetOrAdd producer small |> ignore
    Assert.Equal (1, counting.Offers)
