/// The executor with the cache: every document gets the result of its own validation against the schema it is executed with
module FSharp.Data.GraphQL.Tests.ValidationCacheTests.ExecutorTests

open System.Collections
open System.Collections.Generic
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

let private ensureAccepted (description : string) (result : Result<ExecutionPlan, struct (int * GQLProblemDetails list)>) =
    match result with
    | Ok _ -> ()
    | Error struct (_, errors) -> fail $"Expected %s{description} to pass validation, but it was rejected with %A{errors}"

let private ensureRejected (description : string) (result : Result<ExecutionPlan, struct (int * GQLProblemDetails list)>) =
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

/// A schema whose introspected representation and types are those of the schemas currently set, as a custom schema can change
/// them
let private replaceableSchema (schema : ISchema<unit>) (introspected : ISchema ref) (types : ISchema ref) = {
    new ISchema<unit> with
        member _.Query = schema.Query
        member _.Mutation = schema.Mutation
        member _.Subscription = schema.Subscription
    interface ISchema with
        member _.TypeMap = types.Value.TypeMap
        member _.Query = (schema :> ISchema).Query
        member _.Mutation = (schema :> ISchema).Mutation
        member _.Subscription = (schema :> ISchema).Subscription
        member _.Directives = schema.Directives
        member _.TryFindType typeName = schema.TryFindType typeName
        member _.GetPossibleTypes typeDef = schema.GetPossibleTypes typeDef
        member _.IsPossibleType abstractDef objectDef = schema.IsPossibleType abstractDef objectDef
        member _.Introspected = introspected.Value.Introspected
        member _.ParseError path error = schema.ParseError path error
        member _.SubscriptionProvider = schema.SubscriptionProvider
        member _.LiveFieldSubscriptionProvider = schema.LiveFieldSubscriptionProvider
    interface IEnumerable<NamedDef> with
        member _.GetEnumerator () = (schema :> IEnumerable<NamedDef>).GetEnumerator()
    interface IEnumerable with
        member _.GetEnumerator () = (schema :> IEnumerable).GetEnumerator()
}

/// <summary>A schema whose argument <c>x</c> is of a custom scalar of the given name that accepts the given literals</summary>
let private scalarSchema (name : string) (acceptedLiterals : InputLiteralKinds) =
    let decimalType =
        Define.Scalar<decimal> (
            name = name,
            coerceInput = (fun _ -> Ok 0m : Result<decimal, string>),
            coerceOutput = (unbox<decimal> >> Some),
            acceptedLiterals = acceptedLiterals
        )
    createSchema (Define.Input ("x", decimalType)) :> ISchema<unit>

[<Fact>]
let ``Schemas that share their introspection do not share validation results`` () =
    // The introspection does not tell the literals that a scalar accepts, and a custom schema can return that of another one
    let numberSchema = scalarSchema "Decimal" InputLiteralKinds.Int
    let stringSchema = scalarSchema "Decimal" InputLiteralKinds.String
    let introspected = ref (numberSchema :> ISchema)
    let cache = MemoryValidationResultCache () :> IValidationResultCache
    let numberExecutor = Executor (replaceableSchema numberSchema introspected (ref (numberSchema :> ISchema)), [], ValueSome cache)
    let stringExecutor = Executor (replaceableSchema stringSchema introspected (ref (stringSchema :> ISchema)), [], ValueSome cache)
    let document = parse "{ f(x: 1) }"

    numberExecutor.CreateExecutionPlan document
    |> ensureAccepted "the document against the scalar that accepts an Int literal"
    stringExecutor.CreateExecutionPlan document
    |> ensureRejected "the document against the scalar that accepts a String literal only"

[<Fact>]
let ``Schema that changes before the validation does not get its result cached for the old introspection`` () =
    // The scalars have different names: a validation with the introspection of one schema and the types of the other one does not
    // find the scalar among the types and accepts any literal for it
    let intSchema = scalarSchema "Number" InputLiteralKinds.Int
    let booleanSchema = scalarSchema "Flag" InputLiteralKinds.Boolean
    let current = ref (intSchema :> ISchema)
    let cache = MemoryValidationResultCache () :> IValidationResultCache
    // The executor has created the key when it calls the cache, and the cache has not started the validation yet
    let changingCache = {
        new IValidationResultCache with
            member _.GetOrAdd producer key =
                current.Value <- booleanSchema
                cache.GetOrAdd producer key
    }
    let document = parse "{ f(x: true) }"

    let changingExecutor = Executor (replaceableSchema intSchema current current, [], ValueSome changingCache)
    changingExecutor.CreateExecutionPlan document
    |> ensureRejected "a Boolean literal for the scalar that accepts an Int literal only, which the argument had when the key was created"
    changingExecutor.CreateExecutionPlan document
    |> ensureAccepted "the document after the argument got the scalar that accepts a Boolean literal"

[<Fact>]
let ``Result for a schema caught in the middle of a change is not served before or after the change`` () =
    let intSchema = scalarSchema "Number" InputLiteralKinds.Int
    let booleanSchema = scalarSchema "Flag" InputLiteralKinds.Boolean
    let introspected = ref (intSchema :> ISchema)
    let types = ref (intSchema :> ISchema)
    let executor = Executor (replaceableSchema intSchema introspected types)
    let document = parse "{ f(x: true) }"

    // What a request gets that reads the introspection before the change and the types after it: the scalar of the introspection
    // is not among the types, so any literal is accepted for it
    types.Value <- booleanSchema
    executor.CreateExecutionPlan document
    |> ensureAccepted "a Boolean literal for a scalar that is not among the types"

    // What a request gets that read both before the change
    types.Value <- intSchema
    executor.CreateExecutionPlan document
    |> ensureRejected "a Boolean literal for the scalar that accepts an Int literal only"

[<Fact>]
let ``Executor validates against the current introspected schema`` () =
    let schema = createSchema (Define.Input ("x", Nullable IntType)) :> ISchema<unit>
    let current = ref (schema :> ISchema)
    let executor = Executor (replaceableSchema schema current current)
    let document = parse "{ f(x: true) }"

    executor.CreateExecutionPlan document
    |> ensureRejected "a Boolean literal for an Int argument"

    current.Value <- createSchema (Define.Input ("x", Nullable BooleanType))
    executor.CreateExecutionPlan document
    |> ensureAccepted "the document after the argument became a Boolean one"
