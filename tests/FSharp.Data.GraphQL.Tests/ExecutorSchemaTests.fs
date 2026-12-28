/// Executors of one schema: what the middlewares of one of them change is not seen by the others
module FSharp.Data.GraphQL.Tests.ExecutorSchemaTests

open System.Threading.Tasks
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Server
open FSharp.Data.GraphQL.Server.Middleware
open FSharp.Data.GraphQL.Tests.SchemaHelpers
open FSharp.Data.GraphQL.Types
open FSharp.Data.GraphQL.Types.Introspection

type Item = { Name : string }

let private ItemType =
    Define.Object<Item> ("Item", [ Define.Field ("name", StringType, fun _ item -> item.Name) ], "A thing")

/// The name of the only item tells whether the resolver got a filter
let private itemsField =
    Define.Field (
        "items",
        ListOf ItemType,
        fun ctx () -> Seq.singleton { Name = if ctx.Filter.IsSome then "filtered" else "all" }
    )

let private createSchema () =
    Schema (Define.Object<unit> ("Query", [ itemsField ])) :> ISchema<unit>

let private filterMiddleware () = Define.ObjectListFilterMiddleware<unit, Item> ()

let private plainQuery = "{ items { name } }"

let private filterQuery = """{ items (filter : { name : "first" }) { name } }"""

let private execute (query : string) (executor : Executor<unit>) =
    executor.AsyncExecute (query, getMockInputContext)

let private ensureItem (expected : string) (execution : Async<GQLExecutionResult>) : Task = task {
    let! result = execution

    ensureDirect result
    <| fun data errors ->
        empty errors
        data
        |> equals (upcast NameValueLookup.ofList [ "items", upcast [ box (NameValueLookup.ofList [ "name", upcast expected ]) ] ])
}

let private ensureAppliesFilter (executor : Executor<unit>) = executor |> execute filterQuery |> ensureItem "filtered"

let private ensureRejectsFilter (executor : Executor<unit>) : Task = task {
    let! result = executor |> execute filterQuery

    ensureRequestError result (hasError "'filter'")
}

/// Checks the names of the arguments of `items` in the introspection that the executor publishes
let private ensurePublishesArguments (expected : string list) (executor : Executor<unit>) : Task = task {
    let arguments = expected |> List.map (fun name -> box (NameValueLookup.ofList [ "name", upcast name ]))
    let field = NameValueLookup.ofList [ "args", upcast arguments ]

    let! result = executor |> execute """{ __type (name : "Query") { fields { args { name } } } }"""

    ensureDirect result
    <| fun data errors ->
        empty errors
        data
        |> equals (upcast NameValueLookup.ofList [ "__type", upcast NameValueLookup.ofList [ "fields", upcast [ box field ] ] ])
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

type Animal = abstract Sound : string

type Cat () =
    interface Animal with
        member _.Sound = "meow"

type Dog () =
    interface Animal with
        member _.Sound = "woof"

let private AnimalType =
    Define.Interface<Animal> ("Animal", [ Define.Field ("sound", StringType) ])

let private animalType<'Animal when 'Animal :> Animal> (name : string) =
    Define.Object<'Animal> (
        name,
        [ Define.Field ("sound", StringType, fun _ (animal : 'Animal) -> animal.Sound) ],
        interfaces = [ AnimalType ],
        isTypeOf = (fun value -> value :? 'Animal)
    )

[<Fact>]
let ``Object type that a middleware adds is a possible type of its interface for its own executor only`` () : Task = task {
    let config = { SchemaConfig.Default with Types = [ animalType<Cat> "Cat" ] }
    let animalField = Define.Field ("animal", AnimalType, fun _ () -> Dog () :> Animal)
    let schema = Schema (Define.Object<unit> ("Query", [ animalField ]), config = config)
    let addDog =
        Define.ExecutorMiddleware (
            compile =
                fun context next ->
                    context.TypeMap.AddType (animalType<Dog> "Dog")
                    next context
        )
    let query = """{ __type (name : "Animal") { possibleTypes { name } } }"""
    let ensurePossibleTypes (names : string list) (executor : Executor<unit>) : Task = task {
        let possibleTypes = names |> List.map (fun name -> box (NameValueLookup.ofList [ "name", upcast name ]))

        let! result = executor |> execute query

        ensureDirect result
        <| fun data errors ->
            empty errors
            data
            |> equals (
                upcast NameValueLookup.ofList [ "__type", upcast NameValueLookup.ofList [ "possibleTypes", upcast possibleTypes ] ]
            )
    }

    let dogExecutor = Executor (schema, [ addDog ])
    let catExecutor = Executor schema

    // The last type of the type map comes first
    do! dogExecutor |> ensurePossibleTypes [ "Dog"; "Cat" ]
    do! catExecutor |> ensurePossibleTypes [ "Cat" ]

    let! result = dogExecutor |> execute "{ animal { sound ... on Dog { __typename } } }"

    ensureDirect result
    <| fun data errors ->
        empty errors
        let dog = NameValueLookup.ofList [ "sound", upcast "woof"; "__typename", upcast "Dog" ]
        data |> equals (upcast NameValueLookup.ofList [ "animal", upcast dog ])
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

/// The introspection without the type and with another description of the other types
let private decorate (hiddenType : string) (introspection : IntrospectionSchema) = {
    introspection with
        Types =
            introspection.Types
            |> Seq.where (fun introspected -> introspected.Name <> hiddenType)
            |> Seq.map (fun introspected -> { introspected with Description = ValueSome "Described by the application" })
            |> Seq.toArray
}

[<Fact>]
let ``Middleware of a custom schema changes only the introspection of the types that it changes`` () : Task = task {
    let schema = createSchema ()
    let customSchema = customSchema (fun () -> schema) (fun () -> decorate "Boolean" schema.Introspected)
    let executor = Executor (customSchema, [ filterMiddleware () ])
    let expected =
        NameValueLookup.ofList [
            "unchanged", upcast NameValueLookup.ofList [ "description", upcast "Described by the application" ]
            "hidden", null
            "added", upcast NameValueLookup.ofList [ "kind", upcast "SCALAR" ]
        ]

    do! executor |> ensureAppliesFilter
    do! executor |> ensurePublishesArguments [ "filter" ]

    let! result =
        executor
        |> execute
            """{
              unchanged: __type (name : "Item") { description }
              hidden: __type (name : "Boolean") { name }
              added: __type (name : "ObjectListFilter") { kind }
            }"""

    ensureDirect result
    <| fun data errors ->
        empty errors
        data |> equals (upcast expected)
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
