/// Executors of one schema: what the middlewares of one of them change is not seen by the others, nor is a later change of the schema
module FSharp.Data.GraphQL.Tests.ExecutorSchemaTests.IsolationTests

open System.Threading.Tasks
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Server
open FSharp.Data.GraphQL.Tests.SchemaHelpers
open FSharp.Data.GraphQL.Types
open FSharp.Data.GraphQL.Types.Introspection

let private plainQuery = "{ items { name } }"

let private ensureRejectsFilter (executor : Executor<unit>) : Task = task {
    let! result = executor |> execute filterQuery

    ensureRequestError result (hasError "'filter'")
}

[<Fact>]
let ``Filter middleware of a later executor does not change an earlier one`` () : Task = task {
    let schema = createSchema ()
    let plainExecutor = Executor schema
    let filterExecutor = Executor (schema, [ filterMiddleware () ])

    do! plainExecutor |> ensureRejectsFilter
    do! plainExecutor |> ensurePublishesArguments []
    do! filterExecutor |> ensureAppliesFilter
    do! filterExecutor |> ensurePublishesArguments [ "filter" ]
}

[<Fact>]
let ``Filter middleware works for a schema that has already served another executor`` () : Task = task {
    let schema = createSchema ()
    let plainExecutor = Executor schema
    do! plainExecutor |> execute plainQuery |> ensureItem "all"

    let filterExecutor = Executor (schema, [ filterMiddleware () ])

    do! filterExecutor |> ensureAppliesFilter
    do! plainExecutor |> ensureRejectsFilter
}

[<Fact>]
let ``Filter middleware of an earlier executor does not change a later one`` () : Task = task {
    let schema = createSchema ()
    let filterExecutor = Executor (schema, [ filterMiddleware () ])
    let plainExecutor = Executor schema

    do! plainExecutor |> ensureRejectsFilter
    do! filterExecutor |> ensureAppliesFilter
}

[<Fact>]
let ``Middleware that runs after the compilation gets the types of its executor`` () =
    let schema = createSchema ()
    let arguments = ref []
    let readArguments =
        Define.ExecutorMiddleware (
            postCompile =
                fun schema next ->
                    match schema.TypeMap.TryFindField ("Query", "items") with
                    | ValueSome field -> arguments.Value <- field.Args |> Seq.map _.Name |> List.ofSeq
                    | ValueNone -> fail "Expected the schema to have the field"
                    next schema
        )

    Executor (schema, [ filterMiddleware (); readArguments ])
    |> ignore
    Assert.Equal<string list> ([ "filter" ], arguments.Value)
    Executor (schema, [ readArguments ]) |> ignore
    Assert.Empty arguments.Value

[<Theory>]
[<InlineData(false)>]
[<InlineData(true)>]
let ``Middleware that runs after the compilation gets the introspection that the executor publishes`` (isCustom : bool) : Task = task {
    let schema =
        if isCustom then
            createSchema () |> withIntrospection (decorate "Boolean")
        else
            createSchema ()
    let exported = ref ValueNone
    let published = ref ValueNone
    // The introspection of a schema is made once, when it is asked for, which is before the filter middleware here
    let readIntrospection =
        Define.ExecutorMiddleware (
            compile =
                fun context next ->
                    context.Schema.Introspected |> ignore
                    next context
        )
    let readPublished =
        Define.ExecutorMiddleware (
            execute =
                fun _ context next ->
                    published.Value <- ValueSome context.Schema.Introspected
                    next context
        )
    let executor =
        Executor (schema, [ readIntrospection; filterMiddleware (); exportIntrospection exported; readPublished ])

    do! executor |> ensureAppliesFilter

    Assert.True (exported.Value.IsSome, "Expected the middleware to run after the compilation")
    Assert.Equal<IntrospectionSchema voption> (published.Value, exported.Value)
}

[<Fact>]
let ``Custom schema that changes is seen by an earlier executor as it was`` () : Task = task {
    let current = ref (createSchema ())
    let schema = customSchema (fun () -> current.Value) (fun () -> current.Value.Introspected)
    let executor = Executor schema

    let size = Define.Field ("size", IntType, "The number of items", [ Define.Input ("unit", StringType) ], fun _ () -> 1)
    current.Value <- Schema (Define.Object<unit> ("Query", [ size ]))

    do! executor |> execute plainQuery |> ensureItem "all"
    do! executor |> ensurePublishesArguments []
}
