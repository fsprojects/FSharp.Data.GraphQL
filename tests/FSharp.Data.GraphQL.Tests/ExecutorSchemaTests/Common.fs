/// What the tests of the types of an executor share: the schema with its items, custom schemas, middlewares and checks
[<AutoOpen>]
module internal FSharp.Data.GraphQL.Tests.ExecutorSchemaTests.Common

open System.Threading.Tasks
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Server
open FSharp.Data.GraphQL.Server.Middleware
open FSharp.Data.GraphQL.Tests.SchemaHelpers
open FSharp.Data.GraphQL.Types
open FSharp.Data.GraphQL.Types.Introspection

type Item = { Name : string }

let ItemType =
    Define.Object<Item> ("Item", [ Define.Field ("name", StringType, fun _ item -> item.Name) ], "A thing")

/// The name of the only item tells whether the resolver got a filter
let itemsField =
    Define.Field (
        "items",
        ListOf ItemType,
        fun ctx () -> Seq.singleton { Name = if ctx.Filter.IsSome then "filtered" else "all" }
    )

let createSchema () =
    Schema (Define.Object<unit> ("Query", [ itemsField ])) :> ISchema<unit>

/// A schema whose query type also has the given fields
let createSchemaWith (fields : FieldDef<unit> list) =
    Schema (Define.Object<unit> ("Query", [ yield! fields; itemsField ])) :> ISchema<unit>

/// A custom schema that returns what the function makes of the introspection of the given one
let withIntrospection (change : IntrospectionSchema -> IntrospectionSchema) (schema : ISchema<unit>) =
    customSchema (fun () -> schema) (fun () -> change schema.Introspected)

let filterMiddleware () = Define.ObjectListFilterMiddleware<unit, Item> ()

let filterQuery = """{ items (filter : { name : "first" }) { name } }"""

let execute (query : string) (executor : Executor<unit>) =
    executor.AsyncExecute (query, getMockInputContext)

let ensureItem (expected : string) (execution : Async<GQLExecutionResult>) : Task = task {
    let! result = execution

    ensureDirect result
    <| fun data errors ->
        empty errors
        data
        |> equals (upcast NameValueLookup.ofList [ "items", upcast [ box (NameValueLookup.ofList [ "name", upcast expected ]) ] ])
}

let ensureAppliesFilter (executor : Executor<unit>) = executor |> execute filterQuery |> ensureItem "filtered"

/// Checks the names of the arguments of `items` in the introspection that the executor publishes
let ensurePublishesArguments (expected : string list) (executor : Executor<unit>) : Task = task {
    let arguments = expected |> List.map (fun name -> box (NameValueLookup.ofList [ "name", upcast name ]))
    let field = NameValueLookup.ofList [ "args", upcast arguments ]

    let! result = executor |> execute """{ __type (name : "Query") { fields { args { name } } } }"""

    ensureDirect result
    <| fun data errors ->
        empty errors
        data
        |> equals (upcast NameValueLookup.ofList [ "__type", upcast NameValueLookup.ofList [ "fields", upcast [ box field ] ] ])
}

/// Checks what the executor publishes about something
let ensurePublishes (expected : (string * obj) list) (query : string) (executor : Executor<unit>) : Task = task {
    let! result = executor |> execute query

    ensureDirect result
    <| fun data errors ->
        empty errors
        data |> equals (upcast NameValueLookup.ofList expected)
}

/// The introspection without the type and with another description of the other types
let decorate (hiddenType : string) (introspection : IntrospectionSchema) = {
    introspection with
        Types =
            introspection.Types
            |> Seq.where (fun introspected -> introspected.Name <> hiddenType)
            |> Seq.map (fun introspected -> { introspected with Description = ValueSome "Described by the application" })
            |> Seq.toArray
}

/// The introspection with the fields of its types that the function returns for them
let withFields (change : IntrospectionField -> IntrospectionField voption) (introspection : IntrospectionSchema) =
    let changeFields (introspected : IntrospectionType) =
        { introspected with Fields = introspected.Fields |> ValueOption.map (Seq.vchoose change >> Seq.toArray) }
    { introspection with Types = introspection.Types |> Array.map changeFields }

/// Overwrites a type with another one of the same name
let overwrite (createType : TypeMap -> NamedDef) =
    Define.ExecutorMiddleware (
        compile =
            fun context next ->
                context.TypeMap.AddType (createType context.TypeMap, overwrite = true)
                next context
    )

/// Keeps the introspection that a middleware gets once the schema is compiled
let exportIntrospection (exported : IntrospectionSchema voption ref) =
    Define.ExecutorMiddleware (
        postCompile =
            fun schema next ->
                exported.Value <- ValueSome schema.Introspected
                next schema
    )
