/// The executor with the cache: every document gets the result of its own validation against the schema it is executed with
module FSharp.Data.GraphQL.Tests.ValidationCacheTests.ExecutorTests

open System
open System.Collections
open System.Collections.Generic
open System.Text.Json.Serialization
open Microsoft.Extensions.Caching.Memory
open Microsoft.Extensions.DependencyInjection
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Ast
open FSharp.Data.GraphQL.Parser
open FSharp.Data.GraphQL.Types
open FSharp.Data.GraphQL.Validation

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
    let collidingInt = uint32 ((BooleanValue true).GetHashCode () - (IntValue 0L).GetHashCode ())
    let valid = parse $"{{ f(x: %d{collidingInt}) }}"
    let invalid = parse "{ f(x: true) }"

    // The tests using these documents require them to have equal structural hash codes
    Assert.Equal (invalid.GetHashCode (), valid.GetHashCode ())
    struct (valid, invalid)

let private ensureAccepted (description : string) (result : Result<ExecutionPlan, struct (Skippable<int> * GQLProblemDetails list)>) =
    match result with
    | Ok _ -> ()
    | Error struct (_, errors) -> fail $"Expected %s{description} to pass validation, but it was rejected with %A{errors}"

let private ensureRejected (description : string) (result : Result<ExecutionPlan, struct (Skippable<int> * GQLProblemDetails list)>) =
    match result with
    | Ok _ -> fail $"Expected %s{description} to be rejected by validation, but an execution plan was created"
    | Error struct (_, errors) -> hasError coercionErrorMessage errors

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

/// A custom schema that gets its introspected representation from one schema and everything else from another one, each time
/// that it is asked for them
let private customSchema (getSchema : unit -> ISchema<unit>) (getIntrospected : unit -> ISchema) = {
    new ISchema<unit> with
        member _.Query = getSchema().Query
        member _.Mutation = getSchema().Mutation
        member _.Subscription = getSchema().Subscription
    interface ISchema with
        member _.TypeMap = getSchema().TypeMap
        member _.Query = (getSchema () :> ISchema).Query
        member _.Mutation = (getSchema () :> ISchema).Mutation
        member _.Subscription = (getSchema () :> ISchema).Subscription
        member _.Directives = getSchema().Directives
        member _.TryFindType typeName = getSchema().TryFindType typeName
        member _.GetPossibleTypes typeDef = getSchema().GetPossibleTypes typeDef
        member _.IsPossibleType abstractDef objectDef = getSchema().IsPossibleType abstractDef objectDef
        member _.Introspected = getIntrospected().Introspected
        member _.ParseError path error = getSchema().ParseError path error
        member _.SubscriptionProvider = getSchema().SubscriptionProvider
        member _.LiveFieldSubscriptionProvider = getSchema().LiveFieldSubscriptionProvider
    interface IEnumerable<NamedDef> with
        member _.GetEnumerator () = (getSchema () :> IEnumerable<NamedDef>).GetEnumerator()
    interface IEnumerable with
        member _.GetEnumerator () = (getSchema () :> IEnumerable).GetEnumerator()
}

/// <summary>A schema whose argument <c>x</c> is of a custom scalar that accepts the given literals</summary>
let private decimalSchema (acceptedLiterals : InputLiteralKinds) =
    let decimalType =
        Define.Scalar<decimal> (
            name = "Decimal",
            coerceInput = (fun _ -> Ok 0m : Result<decimal, string>),
            coerceOutput = (unbox<decimal> >> Some),
            acceptedLiterals = acceptedLiterals
        )
    createSchema (Define.Input ("x", decimalType)) :> ISchema<unit>

[<Fact>]
let ``Schemas that share their introspection do not share validation results`` () =
    // The introspection does not tell the literals that a scalar accepts, and a custom schema can return that of another one
    let numberSchema = decimalSchema InputLiteralKinds.Int
    let stringSchema = decimalSchema InputLiteralKinds.String
    let cache = MemoryValidationResultCache () :> IValidationResultCache
    let numberExecutor = Executor (numberSchema, [], ValueSome cache)
    let stringExecutor =
        Executor (customSchema (fun () -> stringSchema) (fun () -> numberSchema), [], ValueSome cache)
    let document = parse "{ f(x: 1) }"

    numberExecutor.CreateExecutionPlan document
    |> ensureAccepted "the document against the scalar that accepts an Int literal"
    stringExecutor.CreateExecutionPlan document
    |> ensureRejected "the document against the scalar that accepts a String literal only"

[<Fact>]
let ``Validation results are cached for a schema that makes a new introspection and new types on every call`` () =
    let createIntSchema () = createSchema (Define.Input ("x", Nullable IntType)) :> ISchema<unit>
    let cache = MemoryValidationResultCache () :> IValidationResultCache
    let validations = ref 0
    let countingCache = {
        new IValidationResultCache with
            member _.GetOrAdd producer key =
                let countingProducer () =
                    validations.Value <- validations.Value + 1
                    producer ()
                cache.GetOrAdd countingProducer key
    }
    let schema = customSchema createIntSchema (fun () -> createIntSchema ())
    let executor = Executor (schema, [], ValueSome countingCache)

    executor.CreateExecutionPlan "{ f(x: 1) }"
    |> ensureAccepted "the document"
    executor.CreateExecutionPlan "{ f(x: 1) }"
    |> ensureAccepted "the document requested again"

    Assert.Equal (1, validations.Value)

[<Fact>]
let ``Executor reads a custom schema again after its introspection has failed`` () =
    let schema = createSchema (Define.Input ("x", Nullable IntType)) :> ISchema<unit>
    let reads = ref 0
    let getIntrospected () =
        reads.Value <- reads.Value + 1
        if reads.Value = 1 then
            invalidOp "The introspection is not available yet"
        schema :> ISchema
    let executor = Executor (customSchema (fun () -> schema) getIntrospected)

    Assert.Throws<InvalidOperationException> (fun () -> executor.CreateExecutionPlan "{ f(x: 1) }" |> ignore)
    |> ignore
    executor.CreateExecutionPlan "{ f(x: 1) }"
    |> ensureAccepted "the document requested again"
    executor.CreateExecutionPlan "{ f(x: 2) }"
    |> ensureAccepted "another document"

    // The introspection that was read is kept
    Assert.Equal (2, reads.Value)

/// <summary>A schema with the single field <c>f(x): String</c>, which returns the text of its argument</summary>
let private echoSchema (argument : InputFieldDef) =
    let query =
        Define.Object<unit> (
            "Query",
            [ Define.Field ("f", StringType, "Returns the text of x", [ argument ], fun ctx () -> string ctx.Args["x"]) ]
        )
    Schema (query) :> ISchema<unit>

let private ensureReturns (expected : string) (result : Async<GQLExecutionResult>) =
    ensureDirect (sync result) <| fun data errors ->
        empty errors
        data |> equals (upcast NameValueLookup.ofList [ "f", upcast expected ])

[<Fact>]
let ``Changed schema is validated and executed by a new executor and not validated by the old one`` () =
    let current = ref (echoSchema (Define.Input ("x", IntType)))
    let schema = customSchema (fun () -> current.Value) (fun () -> current.Value)
    let executor = Executor (schema)
    executor.AsyncExecute ("{ f(x: 1) }", getMockInputContext)
    |> ensureReturns "1"

    current.Value <- echoSchema (Define.Input ("x", BooleanType))
    let newExecutor = Executor (schema)

    // The old executor has compiled the Int argument. The document is another one, so its result is not cached yet
    executor.CreateExecutionPlan "{ f(x: true) }"
    |> ensureRejected "a Boolean literal for the argument that the executor has compiled as an Int one"
    // An argument read as an Int one would give another text
    newExecutor.AsyncExecute ("{ f(x: true) }", getMockInputContext)
    |> ensureReturns "True"
