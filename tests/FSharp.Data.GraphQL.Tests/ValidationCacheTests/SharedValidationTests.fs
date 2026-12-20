/// The requests for one key that come while its document is validated: they share the validation, and its exception
module FSharp.Data.GraphQL.Tests.ValidationCacheTests.SharedValidationTests

open System
open System.Threading
open System.Threading.Tasks
open Microsoft.Extensions.Caching.Memory
open Microsoft.Extensions.Time.Testing
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Tests.MemoryCacheHelpers
open FSharp.Data.GraphQL.Validation

/// A validation without errors that does not finish until the test lets it, and that counts its runs
type private PausedValidation () =
    let started = new ManualResetEventSlim false
    let released = new ManualResetEventSlim false
    let mutable runs = 0

    member _.Runs = Volatile.Read &runs

    member _.Run () : ValidationResult<GQLProblemDetails> =
        Interlocked.Increment &runs |> ignore
        started.Set ()
        released.Wait timeout |> ignore
        Success

    /// Waits until a request starts the validation
    member _.WaitForStart () = Assert.True (started.Wait timeout, "No request started the validation")

    /// Lets the validation finish
    member _.Release () = released.Set ()

    interface IDisposable with
        member _.Dispose () =
            started.Dispose ()
            released.Dispose ()

/// Counts the requests that hold a validation, so that a test releases it only once every caller shares it
let private countFlightJoins (cache : MemoryValidationResultCache) =
    let joins = new CountdownEvent (1)
    cache.FlightJoined <- fun () -> joins.AddCount ()
    fun (expected : int) ->
        // The count starts at one, as an event whose count reached zero cannot be added to
        Assert.True (
            SpinWait.SpinUntil ((fun () -> joins.CurrentCount > expected), timeout),
            $"Expected %d{expected} requests to hold the validation, but got %d{joins.CurrentCount - 1}"
        )

/// Requests the key on a thread of its own, as the validation it runs or waits for blocks until the test releases it
let private startRequest (cache : IValidationResultCache) (producer : ValidationResultProducer) (key : ValidationResultKey) =
    Task.Factory.StartNew<ValidationResult<GQLProblemDetails>> ((fun () -> cache.GetOrAdd producer key), TaskCreationOptions.LongRunning)

[<Fact>]
let ``Concurrent requests for one key run the validation once`` () : Task = task {
    let callers = 8
    let memoryValidationCache = MemoryValidationResultCache ()
    let cache = memoryValidationCache :> IValidationResultCache
    let key = keyOf "{ f(x: 1) }"

    // All callers ask for the key at the same time
    use validation = new PausedValidation ()
    let waitForJoins = countFlightJoins memoryValidationCache
    use barrier = new Barrier (callers)
    let requests =
        Array.init callers (fun _ ->
            Task.Factory.StartNew<ValidationResult<GQLProblemDetails>>(
                (fun () ->
                    barrier.SignalAndWait ()
                    cache.GetOrAdd validation.Run key
                ),
                TaskCreationOptions.LongRunning
            )
        )

    // The validation finishes once every caller waits for it
    validation.WaitForStart ()
    waitForJoins callers
    validation.Release ()
    let! results = Task.WhenAll requests

    Assert.All (results, fun result -> Assert.True (result.IsSuccess, $"Expected every caller to get the shared result, but got %A{result}"))
    Assert.Equal (1, validation.Runs)
}

[<Fact>]
let ``Validation that outlasts the sliding expiration is shared and its result is cached from when it finished`` () : Task = task {
    let time = FakeTimeProvider ()
    use memoryCache = new MemoryCache (MemoryCacheOptions (Clock = clockOf time))
    let memoryValidationCache = MemoryValidationResultCache (memoryCache, TimeSpan.FromSeconds 30.0)
    let cache = memoryValidationCache :> IValidationResultCache
    let key = keyOf "{ f(x: 1) }"

    // The validation takes twice the sliding expiration, and the second request comes before it finishes
    use validation = new PausedValidation ()
    let waitForJoins = countFlightJoins memoryValidationCache
    let first = startRequest cache validation.Run key
    validation.WaitForStart ()
    time.Advance (TimeSpan.FromSeconds 60.0)
    let second = startRequest cache validation.Run key
    waitForJoins 2
    validation.Release ()
    let! _ = Task.WhenAll [| first; second |]
    Assert.Equal (1, validation.Runs)

    // 20 s after the validation finished, although 80 s after it started
    time.Advance (TimeSpan.FromSeconds 20.0)
    cache.GetOrAdd validation.Run key |> ignore
    Assert.Equal (1, validation.Runs)
}

[<Fact>]
let ``Concurrent requests share one validation whose result cannot be cached`` () : Task = task {
    let callers = 8
    let key = keyOf "{ f(x: 1) }"
    // No room for the document, so its result is never cached
    use memoryCache = new MemoryCache (MemoryCacheOptions (SizeLimit = key.DocumentSize - 1L, CompactionPercentage = 0.0))
    let memoryValidationCache = MemoryValidationResultCache (memoryCache)
    let cache = memoryValidationCache :> IValidationResultCache

    // The validation finishes once every caller waits for it
    use validation = new PausedValidation ()
    let waitForJoins = countFlightJoins memoryValidationCache
    let requests = Array.init callers (fun _ -> startRequest cache validation.Run key)
    validation.WaitForStart ()
    waitForJoins callers
    validation.Release ()
    let! results = Task.WhenAll requests

    Assert.All (results, fun result -> Assert.True (result.IsSuccess, $"Expected every request to get the shared result, but got %A{result}"))
    Assert.Equal (1, validation.Runs)
    Assert.Equal (0, memoryCache.Count)
}

[<Fact>]
let ``Flight ends with its validation, whichever request runs it`` () : Task = task {
    let memoryValidationCache = MemoryValidationResultCache ()
    let cache = memoryValidationCache :> IValidationResultCache
    let key = keyOf "{ f(x: 1) }"
    let runs = ref 0
    let producer () =
        if Interlocked.Increment runs = 1 then
            failwith "Validation failed"
        else
            Success

    // Pauses the request that starts the flight before it runs the validation
    use joined = new ManualResetEventSlim false
    use resume = new ManualResetEventSlim false
    let joins = ref 0
    memoryValidationCache.FlightJoined <-
        fun () ->
            if Interlocked.Increment joins = 1 then
                joined.Set ()
                resume.Wait timeout |> ignore
    let first = startRequest cache producer key
    Assert.True (joined.Wait timeout, "The first request did not start a validation")

    // The second request runs the validation of the first one's flight, which throws
    throws<Exception> (fun () -> cache.GetOrAdd producer key |> ignore)
    |> ignore

    // The third one validates again although the first one has not returned yet
    let result = cache.GetOrAdd producer key
    Assert.True (result.IsSuccess, $"Expected a request after a failed validation to succeed, but got %A{result}")
    Assert.Equal (2, runs.Value)

    // The first one gets the exception of its flight
    resume.Set ()
    let! _ = Assert.ThrowsAnyAsync<Exception> (fun () -> first :> Task)
    ()
}

[<Fact>]
let ``Validation that throws is run again by the next request`` () =
    let cache = MemoryValidationResultCache () :> IValidationResultCache
    let key = keyOf "{ f(x: 1) }"
    let runs = ref 0
    let producer () =
        runs.Value <- runs.Value + 1
        if runs.Value = 1 then
            failwith "Validation failed"
        else
            Success

    throws<Exception>(fun () -> cache.GetOrAdd producer key |> ignore)
    |> ignore

    let result = cache.GetOrAdd producer key
    Assert.True (result.IsSuccess, $"Expected the request after a failed validation to succeed, but got %A{result}")
    Assert.Equal (2, runs.Value)
