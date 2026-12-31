/// The executor with the cache: every document gets the result of its own validation against the schema it is executed with
module FSharp.Data.GraphQL.Tests.ValidationCacheTests.ExecutorTests

open System
open System.Text.Json.Serialization
open System.Threading.Tasks
open Microsoft.Extensions.Caching.Memory
open Microsoft.Extensions.DependencyInjection
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Ast
open FSharp.Data.GraphQL.Parser
open FSharp.Data.GraphQL.Server
open FSharp.Data.GraphQL.Server.Middleware
open FSharp.Data.GraphQL.Tests.SchemaHelpers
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
        Executor (customSchema (fun () -> stringSchema) (fun () -> numberSchema.Introspected), [], ValueSome cache)
    let document = parse "{ f(x: 1) }"

    numberExecutor.CreateExecutionPlan document
    |> ensureAccepted "the document against the scalar that accepts an Int literal"
    stringExecutor.CreateExecutionPlan document
    |> ensureRejected "the document against the scalar that accepts a String literal only"

/// A cache that counts the validations of the documents that it does not have
let private countingCache (validations : int ref) =
    let cache = MemoryValidationResultCache () :> IValidationResultCache
    {
        new IValidationResultCache with
            member _.GetOrAdd producer key =
                let countingProducer () =
                    validations.Value <- validations.Value + 1
                    producer ()
                cache.GetOrAdd countingProducer key
    }

[<Fact>]
let ``Validation results are cached for a schema that makes a new introspection and new types on every call`` () =
    let createIntSchema () = createSchema (Define.Input ("x", Nullable IntType)) :> ISchema<unit>
    let validations = ref 0
    let schema = customSchema createIntSchema (fun () -> createIntSchema().Introspected)
    let executor = Executor (schema, [], ValueSome (countingCache validations))

    executor.CreateExecutionPlan "{ f(x: 1) }"
    |> ensureAccepted "the document"
    executor.CreateExecutionPlan "{ f(x: 1) }"
    |> ensureAccepted "the document requested again"

    Assert.Equal (1, validations.Value)

[<Fact>]
let ``Executors whose middlewares change no type share validation results`` () =
    let validations = ref 0
    let cache = ValueSome (countingCache validations)
    let passOn =
        Define.ExecutorMiddleware (compile = (fun context next -> next context), postCompile = (fun schema next -> next schema))
    let executor = Executor (intArgumentSchema, [], cache)
    let middlewareExecutor =
        Executor (intArgumentSchema, [ passOn; Define.LiveQueryMiddleware () ], cache)

    executor.CreateExecutionPlan "{ f(x: 1) }"
    |> ensureAccepted "the document"
    middlewareExecutor.CreateExecutionPlan "{ f(x: 1) }"
    |> ensureAccepted "the document requested from the other executor"

    Assert.Equal (1, validations.Value)

[<Fact>]
let ``Scalar that a middleware overwrites is not validated with the results of another executor`` () =
    // The introspection does not tell the literals that a scalar accepts, so only the types tell the executors apart
    let schema = decimalSchema InputLiteralKinds.Int
    let stringDecimalType = decimalSchema(InputLiteralKinds.String).TypeMap["Decimal"]
    let acceptStrings =
        Define.ExecutorMiddleware (
            compile =
                fun context next ->
                    context.TypeMap.AddType (stringDecimalType, overwrite = true)
                    next context
        )
    let cache = ValueSome (MemoryValidationResultCache () :> IValidationResultCache)
    let numberExecutor = Executor (schema, [], cache)
    let stringExecutor = Executor (schema, [ acceptStrings ], cache)
    let document = parse "{ f(x: 1) }"

    numberExecutor.CreateExecutionPlan document
    |> ensureAccepted "the document by the executor that does not change the scalar"
    stringExecutor.CreateExecutionPlan document
    |> ensureRejected "the document by the executor whose scalar accepts a String literal only"

[<Fact>]
let ``Executor can be created again after the introspection of a custom schema has failed`` () =
    let schema = createSchema (Define.Input ("x", Nullable IntType)) :> ISchema<unit>
    let reads = ref 0
    let getIntrospection () =
        reads.Value <- reads.Value + 1
        if reads.Value = 1 then
            invalidOp "The introspection is not available yet"
        schema.Introspected
    let failingSchema = customSchema (fun () -> schema) getIntrospection

    Assert.Throws<InvalidOperationException> (fun () -> Executor failingSchema |> ignore)
    |> ignore
    let executor = Executor failingSchema
    executor.CreateExecutionPlan "{ f(x: 1) }"
    |> ensureAccepted "a document"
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

let private ensureReturns (expected : string) (execution : Async<GQLExecutionResult>) : Task = task {
    let! result = execution

    ensureDirect result <| fun data errors ->
        empty errors
        data |> equals (upcast NameValueLookup.ofList [ "f", upcast expected ])
}

[<Fact>]
let ``Changed schema is used by a new executor only, and the old one goes on with what the schema was`` () : Task = task {
    let current = ref (echoSchema (Define.Input ("x", IntType)))
    let schema = customSchema (fun () -> current.Value) (fun () -> current.Value.Introspected)
    let executor = Executor (schema)
    do!
        executor.AsyncExecute ("{ f(x: 1) }", getMockInputContext)
        |> ensureReturns "1"

    current.Value <- echoSchema (Define.Input ("x", BooleanType))
    let newExecutor = Executor (schema)

    // The old executor has compiled the Int argument. The document is another one, so its result is not cached yet
    executor.CreateExecutionPlan "{ f(x: true) }"
    |> ensureRejected "a Boolean literal for the argument that the executor has compiled as an Int one"
    // An argument read as an Int one would give another text
    do!
        newExecutor.AsyncExecute ("{ f(x: true) }", getMockInputContext)
        |> ensureReturns "True"

    // This document is validated and planned only now
    do!
        executor.AsyncExecute ("{ f(x: 2) }", getMockInputContext)
        |> ensureReturns "2"
}
