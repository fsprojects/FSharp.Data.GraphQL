module FSharp.Data.GraphQL.Tests.ValidationCacheTests

open System
open System.Collections
open System.Collections.Generic
open System.Threading
open System.Threading.Tasks
open Microsoft.Extensions.Caching.Memory
open Microsoft.Extensions.DependencyInjection
open Microsoft.Extensions.Internal
open Microsoft.Extensions.Time.Testing
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Ast
open FSharp.Data.GraphQL.Parser
open FSharp.Data.GraphQL.Types
open FSharp.Data.GraphQL.Validation

/// <summary>A schema with the single field <c>f(x): Int</c>, whose argument <c>x</c> is the given one</summary>
let private createSchema (argument : InputFieldDef) =
    Schema (Define.Object<unit>("Query", [ Define.Field ("f", IntType, "Returns 1", [ argument ], fun _ () -> 1) ]))

/// <summary>A schema with the single field <c>f(x: Int): Int</c>, so that a Boolean literal for <c>x</c> fails validation</summary>
let private intArgumentSchema = createSchema (Define.Input ("x", Nullable IntType))

let private introspected (schema : ISchema) = schema.Introspected

let private keyOf (query : string) = ValidationResultKey (introspected intArgumentSchema, parse query)

/// How long a test waits for another thread before it fails
let private timeout = TimeSpan.FromSeconds 10.0

let private coercionErrorMessage =
    "Argument field or value named 'x' can not be coerced. It does not match a valid literal representation for the type."

/// <summary>
/// Creates two documents that differ only in the literal for <c>x</c>: the first one passes an Int, which is valid, and
/// the second one passes <c>true</c>, which is not. Both documents have the same <c>GetHashCode ()</c>, so a cache that
/// identifies documents by it gives one of them the result of the other.
/// </summary>
/// <remarks>
/// The hash code of <c>IntValue n</c> is the one of <c>IntValue 0</c> plus <c>n</c>, if <c>n</c> is not negative and has 32
/// bits at most. So the Int that has the hash code of <c>true</c> is the difference between the hash codes of <c>true</c>
/// and of <c>0</c>, taken as an unsigned number.
/// </remarks>
let private collidingDocuments () =
    let collidingInt =
        ((BooleanValue true).GetHashCode() - (IntValue 0L).GetHashCode())
        |> uint32
        |> int64
    let valid = parse $"{{ f(x: %d{collidingInt}) }}"
    let invalid = parse "{ f(x: true) }"

    // The tests using these documents require them to have equal structural hash codes
    Assert.Equal (invalid.GetHashCode (), valid.GetHashCode ())
    struct (valid, invalid)

let private ensureAccepted (description : string) (result : Result<ExecutionPlan, struct (int * GQLProblemDetails list)>) =
    match result with
    | Ok _ -> ()
    | Error struct (_, errors) -> fail $"Expected %s{description} to pass validation, but it was rejected with %A{errors}"

let private ensureRejected (description : string) (result : Result<ExecutionPlan, struct (int * GQLProblemDetails list)>) =
    match result with
    | Ok _ -> fail $"Expected %s{description} to be rejected by validation, but an execution plan was created"
    | Error struct (_, errors) -> hasError coercionErrorMessage errors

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

[<Fact>]
let ``Document whose hash collides with a cached valid document is still rejected`` () =
    let struct (valid, invalid) = collidingDocuments ()
    let executor = Executor (intArgumentSchema)

    executor.CreateExecutionPlan valid
    |> ensureAccepted "the valid document"
    executor.CreateExecutionPlan invalid
    |> ensureRejected "the invalid document validated right after a colliding valid one"
    executor.CreateExecutionPlan valid
    |> ensureAccepted "the valid document validated again"

[<Fact>]
let ``Document whose hash collides with a cached invalid document is still accepted`` () =
    let struct (valid, invalid) = collidingDocuments ()
    let executor = Executor (intArgumentSchema)

    executor.CreateExecutionPlan invalid
    |> ensureRejected "the invalid document"
    executor.CreateExecutionPlan valid
    |> ensureAccepted "the valid document validated right after a colliding invalid one"

[<Fact>]
let ``Same document is validated separately against each schema sharing the cache`` () =
    let cache = MemoryValidationResultCache () :> IValidationResultCache
    let intExecutor = Executor (intArgumentSchema, [], ValueSome cache)
    let booleanExecutor =
        Executor (createSchema (Define.Input ("x", Nullable BooleanType)), [], ValueSome cache)
    let document = parse "{ f(x: 1) }"

    intExecutor.CreateExecutionPlan document
    |> ensureAccepted "the document with an Int argument against the Int schema"
    booleanExecutor.CreateExecutionPlan document
    |> ensureRejected "the document with an Int argument against the Boolean schema"

[<Fact>]
let ``Keys of documents with colliding structural hash codes are different`` () =
    let schema = introspected intArgumentSchema
    let zero = parse "{ f(x: 0) }"
    let colliding = parse "{ f(x: 4294967297) }"
    // The test requires documents with equal structural hash codes
    Assert.Equal (zero.GetHashCode (), colliding.GetHashCode ())

    Assert.NotEqual (ValidationResultKey (schema, zero), ValidationResultKey (schema, colliding))

[<Fact>]
let ``Keys of different documents with equal hash codes are different`` () =
    // A hash code only buckets the keys, and any two keys can share one, so equality must compare the documents
    let schema = introspected intArgumentSchema
    let first = ValidationResultKey (schema, parse "{ f(x: 1) }", 42)
    let second = ValidationResultKey (schema, parse "{ f(x: 2) }", 42)
    // The test requires keys with equal hash codes
    Assert.Equal (first.GetHashCode (), second.GetHashCode ())

    Assert.NotEqual (first, second)

[<Fact>]
let ``Keys of equal documents parsed separately are equal`` () =
    let query =
        "query Q($v: Int) { a: f(x: $v) @include(if: true) ...F } fragment F on Query { f(x: [1.5, \"s\", { y: null }]) }"

    let first = keyOf query
    let second = keyOf query

    Assert.Equal (first, second)
    Assert.Equal (first.GetHashCode (), second.GetHashCode ())

[<Fact>]
let ``Keys of one document and two schema instances are different`` () =
    let document = parse "{ f(x: 1) }"
    let first = introspected (createSchema (Define.Input ("x", Nullable IntType)))
    let second = introspected (createSchema (Define.Input ("x", Nullable IntType)))
    // The test requires structurally equal schemas
    Assert.Equal (first, second)

    Assert.NotEqual (ValidationResultKey (first, document), ValidationResultKey (second, document))

/// <summary>Creates the key of the document <c>{ f(x: value) }</c>, whatever of the value the parser can read</summary>
let private keyOfValue (value : InputValue) =
    let field = {
        Alias = ValueNone
        Name = "f"
        Arguments = [ { Name = "x"; Value = value } ]
        Directives = []
        SelectionSet = []
    }
    let operation = {
        OperationType = Query
        Name = ValueNone
        VariableDefinitions = []
        Directives = []
        SelectionSet = [ Field field ]
    }
    ValidationResultKey (introspected intArgumentSchema, { Definitions = [ OperationDefinition operation ] })

[<Fact>]
let ``Nested lists and objects with different items have different hash codes`` () =
    let nulls = List.replicate 4 NullValue
    // A float is mixed into the hash code by its bits, which are the number ten here
    let ten = FloatValue (BitConverter.Int64BitsToDouble 10L)

    // The items of each list are the same values as the items and the lengths of the other one. While the length of a list
    // was mixed in after its items, both gave the same sequence of values, so the hash codes were equal with any seed
    let first = keyOfValue (ListValue [ ListValue nulls; ListValue [ ten; ListValue [ yield! nulls; IntValue 4L ] ] ])
    let second = keyOfValue (ListValue [ ListValue [ yield! nulls; IntValue 10L ]; ListValue [ ListValue nulls; IntValue 5L ] ])
    Assert.NotEqual (first.GetHashCode (), second.GetHashCode ())

    let inner = keyOfValue (ObjectValue (Map [ "a", ObjectValue (Map [ "b", NullValue ]) ]))
    let outer = keyOfValue (ObjectValue (Map [ "a", ObjectValue Map.empty; "b", NullValue ]))
    Assert.NotEqual (inner.GetHashCode (), outer.GetHashCode ())

[<Fact>]
let ``Document size estimates the memory of the nodes and strings of the document`` () =
    let withInt = keyOf "{ f(x: 1) }"

    // The documents have the same nodes, with an Int and a String value for x, so they differ by the characters of the
    // string, two bytes each: a document with a single large literal must count as large
    let characters = String ('s', 100_000)
    let withString = keyOf $"{{ f(x: \"%s{characters}\") }}"
    Assert.Equal (200_000L, withString.DocumentSize - withInt.DocumentSize)

    let complex =
        keyOf "query Q($v: [Int!]) { a: f(x: $v) @include(if: true) ...F } fragment F on Query { f }"
    Assert.True (
        complex.DocumentSize > withInt.DocumentSize,
        $"Expected a document with more nodes to be larger, but got %d{complex.DocumentSize} and %d{withInt.DocumentSize}"
    )

[<Fact>]
let ``Concurrent requests for one key run the validation once`` () : Task = task {
    let callers = 8
    let memoryValidationCache = MemoryValidationResultCache ()
    let cache = memoryValidationCache :> IValidationResultCache
    let key = keyOf "{ f(x: 1) }"

    // A validation that does not finish until the test lets it
    let runs = ref 0
    use started = new ManualResetEventSlim false
    use release = new ManualResetEventSlim false
    let producer () =
        Interlocked.Increment runs |> ignore
        started.Set ()
        release.Wait timeout |> ignore
        Success

    // All callers ask for the key at the same time
    let waitForJoins = countFlightJoins memoryValidationCache
    use barrier = new Barrier (callers)
    let requests =
        Array.init callers (fun _ ->
            Task.Factory.StartNew<ValidationResult<GQLProblemDetails>>(
                (fun () ->
                    barrier.SignalAndWait ()
                    cache.GetOrAdd producer key
                ),
                TaskCreationOptions.LongRunning
            )
        )

    // The validation finishes once every caller waits for it
    Assert.True (started.Wait timeout, "No caller started the validation")
    waitForJoins callers
    release.Set ()
    let! results = Task.WhenAll requests

    Assert.All (results, fun result -> Assert.True (result.IsSuccess, $"Expected every caller to get the shared result, but got %A{result}"))
    Assert.Equal (1, runs.Value)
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

/// The size limit of a cache whose largest entry has the size
let private limitOfLargestEntry (size : int64) = int64 (float size / MemoryValidationResultCache.MaximumEntryShare)

[<Fact>]
let ``Document over the largest share of the size limit is validated on every request`` () =
    let small = keyOf "{ f }"
    let large = keyOf "{ f(x: 1) }"
    // The largest entry is between the sizes of the two documents, which have 3 and 5 nodes
    let sizeLimit = limitOfLargestEntry (small.DocumentSize + 1L)
    let cache = MemoryValidationResultCache (TimeSpan.FromMinutes 1.0, sizeLimit) :> IValidationResultCache
    let runs = ref 0
    let producer () =
        runs.Value <- runs.Value + 1
        Success

    // The small document is validated once
    cache.GetOrAdd producer small |> ignore
    cache.GetOrAdd producer small |> ignore
    Assert.Equal (1, runs.Value)

    // The large one is validated on every request, although there is room for it
    cache.GetOrAdd producer large |> ignore
    cache.GetOrAdd producer large |> ignore
    Assert.Equal (3, runs.Value)

    // It has not evicted the small one either
    cache.GetOrAdd producer small |> ignore
    Assert.Equal (3, runs.Value)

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

/// <summary>
/// Creates the clock of a memory cache, which takes an <see cref="ISystemClock"/>, from a time provider that a test advances.
/// </summary>
let private clockOf (time : TimeProvider) = {
    new ISystemClock with
        member _.UtcNow = time.GetUtcNow ()
}

/// A memory cache that counts the entries offered to it
type private CountingMemoryCache (inner : IMemoryCache) =
    let mutable offers = 0

    member _.Offers = Volatile.Read &offers

    interface IMemoryCache with
        member _.TryGetValue (key : obj, value : byref<obj>) = inner.TryGetValue (key, &value)
        member _.CreateEntry key =
            Interlocked.Increment &offers |> ignore
            inner.CreateEntry key
        member _.Remove key = inner.Remove key
        member _.Dispose () = inner.Dispose ()

/// Requests the key on a thread of its own, as the validation it runs or waits for blocks until the test releases it
let private startRequest (cache : IValidationResultCache) (producer : ValidationResultProducer) (key : ValidationResultKey) =
    Task.Factory.StartNew<ValidationResult<GQLProblemDetails>> ((fun () -> cache.GetOrAdd producer key), TaskCreationOptions.LongRunning)

[<Fact>]
let ``Cache hit refreshes the sliding expiration of a validation result`` () =
    let time = FakeTimeProvider ()
    use memoryCache = new MemoryCache (MemoryCacheOptions (Clock = clockOf time))
    let cache = MemoryValidationResultCache (memoryCache, TimeSpan.FromSeconds 30.0) :> IValidationResultCache
    let key = keyOf "{ f(x: 1) }"
    let runs = ref 0
    let producer () =
        runs.Value <- runs.Value + 1
        Success
    cache.GetOrAdd producer key |> ignore

    time.Advance (TimeSpan.FromSeconds 20.0)
    cache.GetOrAdd producer key |> ignore
    Assert.Equal (1, runs.Value)

    // 40 s after the result was cached, but 20 s after it was last used
    time.Advance (TimeSpan.FromSeconds 20.0)
    cache.GetOrAdd producer key |> ignore
    Assert.Equal (1, runs.Value)

    // 31 s after the last use
    time.Advance (TimeSpan.FromSeconds 31.0)
    cache.GetOrAdd producer key |> ignore
    Assert.Equal (2, runs.Value)

[<Fact>]
let ``Validation results declare the size of their documents to a memory cache with a size limit`` () =
    let first = keyOf "{ f(x: 1) }"
    let second = keyOf "{ f(x: 2) }"
    // Room for one of the two documents. With nothing to compact the first one stays, whatever the timing
    let options =
        MemoryCacheOptions (SizeLimit = first.DocumentSize + second.DocumentSize - 1L, CompactionPercentage = 0.0)
    use memoryCache = new MemoryCache (options)
    let cache = MemoryValidationResultCache (memoryCache) :> IValidationResultCache
    let runs = ref 0
    let producer () =
        runs.Value <- runs.Value + 1
        Success

    cache.GetOrAdd producer first |> ignore
    cache.GetOrAdd producer first |> ignore
    Assert.Equal (1, runs.Value)

    // The second document does not fit beside the first, so it is validated on every request
    cache.GetOrAdd producer second |> ignore
    cache.GetOrAdd producer second |> ignore
    Assert.Equal (3, runs.Value)
    Assert.Equal (1, memoryCache.Count)

[<Fact>]
let ``Validation that outlasts the sliding expiration is shared and its result is cached from when it finished`` () : Task = task {
    let time = FakeTimeProvider ()
    use memoryCache = new MemoryCache (MemoryCacheOptions (Clock = clockOf time))
    let memoryValidationCache = MemoryValidationResultCache (memoryCache, TimeSpan.FromSeconds 30.0)
    let cache = memoryValidationCache :> IValidationResultCache
    let key = keyOf "{ f(x: 1) }"

    // A validation that does not finish until the test lets it
    let runs = ref 0
    use started = new ManualResetEventSlim false
    use release = new ManualResetEventSlim false
    let producer () =
        Interlocked.Increment runs |> ignore
        started.Set ()
        release.Wait timeout |> ignore
        Success

    // The validation takes twice the sliding expiration, and the second request comes before it finishes
    let waitForJoins = countFlightJoins memoryValidationCache
    let first = startRequest cache producer key
    Assert.True (started.Wait timeout, "The validation did not start")
    time.Advance (TimeSpan.FromSeconds 60.0)
    let second = startRequest cache producer key
    waitForJoins 2
    release.Set ()
    let! _ = Task.WhenAll [| first; second |]
    Assert.Equal (1, runs.Value)

    // 20 s after the validation finished, although 80 s after it started
    time.Advance (TimeSpan.FromSeconds 20.0)
    cache.GetOrAdd producer key |> ignore
    Assert.Equal (1, runs.Value)
}

[<Fact>]
let ``Concurrent requests share one validation whose result cannot be cached`` () : Task = task {
    let callers = 8
    let key = keyOf "{ f(x: 1) }"
    // No room for the document, so its result is never cached
    use memoryCache = new MemoryCache (MemoryCacheOptions (SizeLimit = key.DocumentSize - 1L, CompactionPercentage = 0.0))
    let memoryValidationCache = MemoryValidationResultCache (memoryCache)
    let cache = memoryValidationCache :> IValidationResultCache

    // A validation that does not finish until the test lets it
    let runs = ref 0
    use started = new ManualResetEventSlim false
    use release = new ManualResetEventSlim false
    let producer () =
        Interlocked.Increment runs |> ignore
        started.Set ()
        release.Wait timeout |> ignore
        Success

    // The validation finishes once every caller waits for it
    let waitForJoins = countFlightJoins memoryValidationCache
    let requests = Array.init callers (fun _ -> startRequest cache producer key)
    Assert.True (started.Wait timeout, "No request started the validation")
    waitForJoins callers
    release.Set ()
    let! results = Task.WhenAll requests

    Assert.All (results, fun result -> Assert.True (result.IsSuccess, $"Expected every request to get the shared result, but got %A{result}"))
    Assert.Equal (1, runs.Value)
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

[<Fact>]
let ``Executor caches validation results in a keyed memory cache of the service provider`` () =
    let serviceKey = "GraphQL validation results"
    let services = ServiceCollection ()
    services.AddKeyedSingleton<IMemoryCache> (
        serviceKey,
        fun _ _ -> new MemoryCache (MemoryCacheOptions (SizeLimit = MemoryValidationResultCache.DefaultSizeLimit)) :> IMemoryCache
    )
    |> ignore
    use provider = services.BuildServiceProvider ()
    let memoryCache = provider.GetRequiredKeyedService<IMemoryCache> serviceKey
    let validationCache = MemoryValidationResultCache (memoryCache) :> IValidationResultCache
    let executor = Executor (intArgumentSchema, [], ValueSome validationCache)

    executor.CreateExecutionPlan "{ f(x: 1) }"
    |> ensureAccepted "the document"

    Assert.Equal (1, (memoryCache :?> MemoryCache).Count)

/// A schema whose introspected representation is that of the schema currently set, as a custom schema can change it
let private replaceableSchema (schema : ISchema<unit>) (current : ISchema ref) = {
    new ISchema<unit> with
        member _.Query = schema.Query
        member _.Mutation = schema.Mutation
        member _.Subscription = schema.Subscription
    interface ISchema with
        member _.TypeMap = schema.TypeMap
        member _.Query = (schema :> ISchema).Query
        member _.Mutation = (schema :> ISchema).Mutation
        member _.Subscription = (schema :> ISchema).Subscription
        member _.Directives = schema.Directives
        member _.TryFindType typeName = schema.TryFindType typeName
        member _.GetPossibleTypes typeDef = schema.GetPossibleTypes typeDef
        member _.IsPossibleType abstractDef objectDef = schema.IsPossibleType abstractDef objectDef
        member _.Introspected = current.Value.Introspected
        member _.ParseError path error = schema.ParseError path error
        member _.SubscriptionProvider = schema.SubscriptionProvider
        member _.LiveFieldSubscriptionProvider = schema.LiveFieldSubscriptionProvider
    interface IEnumerable<NamedDef> with
        member _.GetEnumerator () = (schema :> IEnumerable<NamedDef>).GetEnumerator()
    interface IEnumerable with
        member _.GetEnumerator () = (schema :> IEnumerable).GetEnumerator()
}

[<Fact>]
let ``Executor validates against the current introspected schema`` () =
    let schema = createSchema (Define.Input ("x", Nullable IntType)) :> ISchema<unit>
    let current = ref (schema :> ISchema)
    let executor = Executor (replaceableSchema schema current)
    let document = parse "{ f(x: true) }"

    executor.CreateExecutionPlan document
    |> ensureRejected "a Boolean literal for an Int argument"

    current.Value <- createSchema (Define.Input ("x", Nullable BooleanType))
    executor.CreateExecutionPlan document
    |> ensureAccepted "the document after the argument became a Boolean one"
