/// Fields that a middleware adds to a type: they are planned and executed, and what depends on the query type still finds it
module FSharp.Data.GraphQL.Tests.ExecutorSchemaTests.AddedFieldTests

open System.Threading.Tasks
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Server
open FSharp.Data.GraphQL.Server.Middleware
open FSharp.Data.GraphQL.Types

/// Adds the field `added` to the root type
let private addRootField (typeName : string) =
    overwrite (fun types ->
        match types.TryFind<ObjectDef<unit>> typeName with
        | ValueSome root -> upcast root.WithFields [ Define.Field ("added", StringType, fun _ () -> "by the middleware") ]
        | ValueNone -> failwith $"Expected the schema to have the type '%s{typeName}'."
    )

[<Theory>]
[<InlineData("query", "Query", false)>]
[<InlineData("query", "Query", true)>]
[<InlineData("mutation", "Mutation", false)>]
[<InlineData("mutation", "Mutation", true)>]
let ``Field that a middleware adds to a root type is executed`` (operation : string) (typeName : string) (isCustom : bool) : Task = task {
    let mutation = Define.Object<unit> ("Mutation", [ Define.Field ("change", StringType, fun _ () -> "changed") ])
    let librarySchema = Schema (Define.Object<unit> ("Query", [ itemsField ]), mutation) :> ISchema<unit>
    let schema = if isCustom then librarySchema |> withIntrospection id else librarySchema
    let executor = Executor (schema, [ addRootField typeName ])

    do! executor |> ensurePublishes [ "added", upcast "by the middleware" ] $"%s{operation} {{ added }}"
}

[<Fact>]
let ``Field that a middleware adds to the type of another field is executed`` () : Task = task {
    let addItemField =
        overwrite (fun types ->
            match types.TryFind<ObjectDef<Item>> "Item" with
            | ValueSome itemType ->
                upcast itemType.WithFields [ Define.Field ("length", IntType, fun _ (item : Item) -> item.Name.Length) ]
            | ValueNone -> failwith "Expected the schema to have the type 'Item'."
        )
    let executor = Executor (createSchema (), [ addItemField ])
    let item = NameValueLookup.ofList [ "name", upcast "all"; "length", upcast 3 ]

    do! executor |> ensurePublishes [ "items", upcast [ box item ] ] "{ items { name length } }"
}

[<Fact>]
let ``Field that a middleware adds to the subscription type is executed`` () : Task = task {
    let subscriptionField (name : string) =
        Define.SubscriptionField (name, Define.Object<unit> ("Root", [ itemsField ]), StringType, fun _ () (value : string) -> Some value)
    let subscription = Define.SubscriptionObject<unit> ("Subscription", [ subscriptionField "changed" ])
    let schema = Schema (Define.Object<unit> ("Query", [ itemsField ]), subscription = subscription)
    let addSubscription =
        overwrite (fun _ -> upcast Define.SubscriptionObject<unit> ("Subscription", [ subscriptionField "changed"; subscriptionField "added" ]))
    let executor = Executor (schema, [ addSubscription ])

    let! result = executor |> execute "subscription { added }"

    match result with
    | Stream _ -> ()
    | response -> fail $"Expected a stream of the subscription, but got %A{response}"
}

[<Fact>]
let ``Root types of the schema of an executor have the fields that a middleware adds`` () =
    let mutation = Define.Object<unit> ("Mutation", [ Define.Field ("change", StringType, fun _ () -> "changed") ])
    let schema = Schema (Define.Object<unit> ("Query", [ itemsField ]), mutation)
    let fieldNames = ref struct ([||], [||])
    let readRoots =
        Define.ExecutorMiddleware (
            postCompile =
                fun schema next ->
                    let namesOf (root : ObjectDef) = root.Fields.Keys |> Seq.toArray
                    let mutationFields = schema.Mutation |> ValueOption.map namesOf |> ValueOption.defaultValue [||]
                    fieldNames.Value <- struct (namesOf schema.Query, mutationFields)
                    next schema
        )

    Executor (schema, [ addRootField "Query"; addRootField "Mutation"; readRoots ])
    |> ignore

    let struct (queryFields, mutationFields) = fieldNames.Value
    Assert.Equal<string> ([| "added"; "items" |], queryFields)
    Assert.Equal<string> ([| "added"; "change" |], mutationFields)

#nowarn 40 // The type refers to itself
/// Executes a query whose type has a field of the query type itself, and a list whose filter argument a middleware adds
let private executeRecursive (middlewares : IExecutorMiddleware list) (query : string) =
    let root = { Name = "root" }
    let rec queryType : ObjectDef<Item> =
        DefineRec.Object<Item> (
            "Query",
            fieldsFn =
                fun () -> [
                    Define.Field("size", IntType, fun _ (_ : Item) -> 1).WithQueryWeight 10.0
                    Define.Field ("items", ListOf ItemType, fun _ (item : Item) -> Seq.singleton item)
                    Define.Field ("query", queryType, fun _ (item : Item) -> item)
                ]
        )
    let executor =
        Executor (Schema queryType, [ yield Define.ObjectListFilterMiddleware<Item, Item> (); yield! middlewares ])
    executor.AsyncExecute (query, getMockInputContext, data = root)
#warnon 40

[<Fact>]
let ``Introspection is found below a field of the query type that a middleware has changed`` () : Task = task {
    let! result = "{ query { __schema { queryType { name } } } }" |> executeRecursive []

    let queryType = NameValueLookup.ofList [ "queryType", upcast NameValueLookup.ofList [ "name", upcast "Query" ] ]
    ensureDirect result
    <| fun data errors ->
        empty errors
        data
        |> equals (upcast NameValueLookup.ofList [ "query", upcast NameValueLookup.ofList [ "__schema", upcast queryType ] ])
}

[<Theory>]
[<InlineData("{ size }")>]
[<InlineData("{ query { size } }")>]
let ``Fields of the query type have no weight when a middleware has changed the type`` (query : string) : Task = task {
    let! result = query |> executeRecursive [ Define.QueryWeightMiddleware 5.0 ]

    ensureDirect result <| fun _ errors -> empty errors
}
