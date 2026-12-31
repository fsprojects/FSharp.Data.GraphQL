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

/// A custom schema that returns what the function makes of the introspection of the given one
let private withIntrospection (change : IntrospectionSchema -> IntrospectionSchema) (schema : ISchema<unit>) =
    customSchema (fun () -> schema) (fun () -> change schema.Introspected)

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

/// A schema with a cat, whose field returns a dog
let private createAnimalSchema () =
    let config = { SchemaConfig.Default with Types = [ animalType<Cat> "Cat" ] }
    let animalField = Define.Field ("animal", AnimalType, fun _ () -> Dog () :> Animal)
    Schema (Define.Object<unit> ("Query", [ animalField ]), config = config) :> ISchema<unit>

let private addDog =
    Define.ExecutorMiddleware (
        compile =
            fun context next ->
                context.TypeMap.AddType (animalType<Dog> "Dog")
                next context
    )

let private ensurePossibleTypes (names : string list) (executor : Executor<unit>) : Task = task {
    let possibleTypes = names |> List.map (fun name -> box (NameValueLookup.ofList [ "name", upcast name ]))

    let! result = executor |> execute """{ __type (name : "Animal") { possibleTypes { name } } }"""

    ensureDirect result
    <| fun data errors ->
        empty errors
        data
        |> equals (
            upcast NameValueLookup.ofList [ "__type", upcast NameValueLookup.ofList [ "possibleTypes", upcast possibleTypes ] ]
        )
}

[<Fact>]
let ``Object type that a middleware adds is a possible type of its interface for its own executor only`` () : Task = task {
    let schema = createAnimalSchema ()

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
let ``Object type that a middleware adds is a possible type in the introspection of a custom schema`` () : Task = task {
    let schema = createAnimalSchema () |> withIntrospection id
    let dogExecutor = Executor (schema, [ addDog ])

    do! dogExecutor |> ensurePossibleTypes [ "Cat"; "Dog" ]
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
    let schema = createSchema () |> withIntrospection (decorate "Boolean")
    let executor = Executor (schema, [ filterMiddleware () ])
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

/// A schema whose query type also has the given fields
let private createSchemaWith (fields : FieldDef<unit> list) =
    Schema (Define.Object<unit> ("Query", [ yield! fields; itemsField ])) :> ISchema<unit>

/// The introspection with the fields of its types that the function returns for them
let private withFields (change : IntrospectionField -> IntrospectionField voption) (introspection : IntrospectionSchema) =
    let changeFields (introspected : IntrospectionType) =
        { introspected with Fields = introspected.Fields |> ValueOption.map (Seq.vchoose change >> Seq.toArray) }
    { introspection with Types = introspection.Types |> Array.map changeFields }

/// Checks what the executor publishes about something
let private ensurePublishes (expected : (string * obj) list) (query : string) (executor : Executor<unit>) : Task = task {
    let! result = executor |> execute query

    ensureDirect result
    <| fun data errors ->
        empty errors
        data |> equals (upcast NameValueLookup.ofList expected)
}

[<Fact>]
let ``Field that a custom schema hides stays hidden when a middleware changes its type`` () : Task = task {
    let hideSecret = withFields (fun field -> if field.Name = "secret" then ValueNone else ValueSome field)
    let schema =
        createSchemaWith [ Define.Field ("secret", StringType, fun _ () -> "hidden by the application") ]
        |> withIntrospection hideSecret
    let executor = Executor (schema, [ filterMiddleware () ])

    let! result = executor |> execute "{ secret }"

    ensureRequestError result (hasError "'secret'")
    do! executor |> ensureAppliesFilter
}

[<Fact>]
let ``What a custom schema says about a field stays when a middleware changes another field of the type`` () : Task = task {
    let size = Define.Field ("size", IntType, "The size", [ Define.Input ("scale", IntType, 1) ], fun _ () -> 1)
    let describe (field : IntrospectionField) =
        let describeArgument (argument : IntrospectionInputVal) = {
            argument with
                Description = ValueSome "An argument of the application"
                DefaultValue = argument.DefaultValue |> ValueOption.map (fun _ -> "100")
        }
        ValueSome {
            field with
                Description = ValueSome "A field of the application"
                Args = field.Args |> Array.map describeArgument
        }
    let schema = createSchemaWith [ size ] |> withIntrospection (withFields describe)
    let executor = Executor (schema, [ filterMiddleware () ])

    let filter = NameValueLookup.ofList [ "name", upcast "filter"; "description", null; "defaultValue", null ]
    let scale =
        NameValueLookup.ofList [
            "name", upcast "scale"
            "description", upcast "An argument of the application"
            "defaultValue", upcast "100"
        ]
    let field (name : string) (arguments : obj list) =
        NameValueLookup.ofList [
            "name", upcast name
            "description", upcast "A field of the application"
            "args", upcast arguments
        ]
    let fields = NameValueLookup.ofList [ "fields", upcast [ box (field "items" [ filter ]); box (field "size" [ scale ]) ] ]

    do!
        executor
        |> ensurePublishes
            [ "__type", upcast fields ]
            """{ __type (name : "Query") { fields { name description args { name description defaultValue } } } }"""
}

/// Overwrites a type with another one of the same name
let private overwrite (createType : TypeMap -> NamedDef) =
    Define.ExecutorMiddleware (
        compile =
            fun context next ->
                context.TypeMap.AddType (createType context.TypeMap, overwrite = true)
                next context
    )

[<Fact>]
let ``What a custom schema says about a type stays when a middleware changes a scalar of its fields`` () : Task = task {
    let describedText (description : string) =
        Define.Scalar<string> (
            name = "Text",
            coerceInput = (fun _ -> Ok "" : Result<string, string>),
            coerceOutput = (unbox<string> >> Some),
            description = description
        )
    let schema =
        createSchemaWith [ Define.Field ("title", describedText "A text", fun _ () -> "title") ]
        |> withIntrospection (decorate "Boolean")
    let executor = Executor (schema, [ overwrite (fun _ -> describedText "Another text") ])
    let described (description : string) : obj = upcast NameValueLookup.ofList [ "description", upcast description ]

    do!
        executor
        |> ensurePublishes
            [ "query", described "Described by the application"; "text", described "Another text" ]
            """{
              query: __type (name : "Query") { description }
              text: __type (name : "Text") { description }
            }"""
}

// Not inside the test: a generic function there makes the task a dynamic state machine, which SDK 11 reports as FS3511
let private changedField (typeDef : #OutputDef<'Value>) (description : string) (arguments : InputFieldDef list) (value : 'Value) =
    Define.Field ("changed", typeDef, description, arguments, fun _ () -> value)

[<Fact>]
let ``Custom schema publishes what a middleware changes and removes in its types`` () : Task = task {
    let fieldBefore = changedField StringType "Before" [ Define.Input ("kept", IntType); Define.Input ("removed", IntType) ] "1"
    let fieldAfter = changedField IntType "After" [ Define.Input ("kept", StringType); Define.Input ("added", IntType) ] 1
    let schema =
        createSchemaWith [ fieldBefore; Define.Field ("removed", StringType, fun _ () -> "removed") ]
        |> withIntrospection (decorate "Boolean")
    let executor =
        Executor (schema, [ overwrite (fun _ -> upcast Define.Object<unit> ("Query", [ fieldAfter; itemsField ])) ])

    let typeOf (name : string) : string * obj =
        "type", upcast NameValueLookup.ofList [ "ofType", upcast NameValueLookup.ofList [ "name", upcast name ] ]
    let argument (name : string) (typeName : string) = box (NameValueLookup.ofList [ "name", upcast name; typeOf typeName ])
    let changed =
        NameValueLookup.ofList [
            "name", upcast "changed"
            "description", upcast "After"
            typeOf "Int"
            "args", upcast [ argument "kept" "String"; argument "added" "Int" ]
        ]
    let items =
        NameValueLookup.ofList [ "name", upcast "items"; "description", null; typeOf null; "args", upcast List.empty<obj> ]
    let query =
        NameValueLookup.ofList [
            "description", upcast "Described by the application"
            "fields", upcast [ box changed; box items ]
        ]

    do!
        executor
        |> ensurePublishes
            [ "__type", upcast query ]
            """{
              __type (name : "Query") {
                description
                fields { name description type { ofType { name } } args { name type { ofType { name } } } }
              }
            }"""
}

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
let ``Description that a custom schema gives an enum value stays when a middleware deprecates the value`` () : Task = task {
    let colorType (deprecationReason : string voption) =
        let red =
            match deprecationReason with
            | ValueSome reason -> Define.EnumValue ("RED", "red", "A color", reason)
            | ValueNone -> Define.EnumValue ("RED", "red", "A color")
        Define.Enum<string> ("Color", [ red ])
    let describe (introspection : IntrospectionSchema) =
        let describeValue (value : IntrospectionEnumVal) = { value with Description = ValueSome "A color of the application" }
        let describeType (introspected : IntrospectionType) =
            { introspected with EnumValues = introspected.EnumValues |> ValueOption.map (Array.map describeValue) }
        { introspection with Types = introspection.Types |> Array.map describeType }
    let schema =
        createSchemaWith [ Define.Field ("color", colorType ValueNone, fun _ () -> "red") ]
        |> withIntrospection describe
    let executor = Executor (schema, [ overwrite (fun _ -> upcast colorType (ValueSome "Too bright")) ])
    let red =
        NameValueLookup.ofList [
            "name", upcast "RED"
            "description", upcast "A color of the application"
            "isDeprecated", upcast true
            "deprecationReason", upcast "Too bright"
        ]

    do!
        executor
        |> ensurePublishes
            [ "__type", upcast NameValueLookup.ofList [ "enumValues", upcast [ box red ] ] ]
            """{
              __type (name : "Color") {
                enumValues (includeDeprecated : true) { name description isDeprecated deprecationReason }
              }
            }"""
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

/// Keeps the introspection that a middleware gets once the schema is compiled
let private exportIntrospection (exported : IntrospectionSchema voption ref) =
    Define.ExecutorMiddleware (
        postCompile =
            fun schema next ->
                exported.Value <- ValueSome schema.Introspected
                next schema
    )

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

let private petType (resolveType : (Animal -> ObjectDef) voption) (options : ObjectDef list) : UnionDef<Animal> =
    match resolveType with
    | ValueSome resolveType -> Define.Union ("Pet", options, id<Animal>, resolveType)
    | ValueNone -> Define.Union ("Pet", options, id<Animal>)

/// A schema whose union has only a cat, while its fields return a dog as well
let private createPetSchema () =
    let petType = petType ValueNone [ animalType<Cat> "Cat" ]
    createSchemaWith [
        Define.Field ("pet", petType, fun _ () -> Dog () :> Animal)
        Define.Field ("pets", ListOf petType, fun _ () -> seq<Animal> [ Cat (); Dog () ])
    ]

[<Theory>]
[<InlineData(false)>]
[<InlineData(true)>]
let ``Object type that a middleware adds to a union is executed`` (hasResolveType : bool) : Task = task {
    let catType = animalType<Cat> "Cat"
    let dogType = animalType<Dog> "Dog"
    let isResolvedByUnion = ref false
    let resolveType (animal : Animal) : ObjectDef =
        isResolvedByUnion.Value <- true
        match animal with
        | :? Cat -> upcast catType
        | _ -> upcast dogType
    let changedType = petType (if hasResolveType then ValueSome resolveType else ValueNone) [ catType; dogType ]
    let executor = Executor (createPetSchema (), [ overwrite (fun _ -> upcast changedType) ])
    let cat = NameValueLookup.ofList [ "__typename", upcast "Cat" ]
    let dog = NameValueLookup.ofList [ "__typename", upcast "Dog"; "sound", upcast "woof" ]

    do!
        executor
        |> ensurePublishes
            [ "pet", upcast dog; "pets", upcast [ box cat; box dog ] ]
            """{
              pet { __typename ... on Dog { sound } }
              pets { __typename ... on Dog { sound } }
            }"""

    // The types have checks of their own, so the values would be resolved without the function of the union as well
    Assert.Equal (hasResolveType, isResolvedByUnion.Value)
}

[<Fact>]
let ``Interface that a middleware overwrites resolves the types of the values`` () : Task = task {
    // Without a check of its own, the type is found only by the interface
    let dogType =
        Define.Object<Dog> (
            "Dog",
            [ Define.Field ("sound", StringType, fun _ (dog : Dog) -> (dog :> Animal).Sound) ],
            interfaces = [ AnimalType ]
        )
    let changedType =
        Define.Interface<Animal> ("Animal", [ Define.Field ("sound", StringType) ], resolveType = (fun _ -> upcast dogType))
    let executor =
        Executor (createAnimalSchema (), [ overwrite (fun _ -> upcast dogType); overwrite (fun _ -> upcast changedType) ])

    do!
        executor
        |> ensurePublishes [ "animal", upcast NameValueLookup.ofList [ "sound", upcast "woof" ] ] "{ animal { sound } }"
}

[<Fact>]
let ``Resolver learns which types of a union are selected when a middleware adds a type to it`` () : Task = task {
    let selected = ref ValueNone
    let petsField =
        Define.Field (
            "pets",
            ListOf (petType ValueNone [ animalType<Cat> "Cat" ]),
            fun ctx () ->
                match ctx.ExecutionInfo.Kind with
                | ResolveCollection element -> selected.Value <- element.ResolveAbstractionFilter ctx.Schema.TypeMap
                | kind -> fail $"Expected the plan of a list, but got %A{kind}"
                Seq.empty<Animal>
        )
    let changedType = petType ValueNone [ animalType<Cat> "Cat"; animalType<Dog> "Dog" ]
    let executor = Executor (createSchemaWith [ petsField ], [ overwrite (fun _ -> upcast changedType) ])

    do!
        executor
        |> ensurePublishes [ "pets", upcast List.empty<obj> ] "{ pets { ... on Cat { sound } } }"

    match selected.Value with
    | ValueSome (OfTypes types) -> Assert.Equal<System.Type> ([| typeof<Cat> |], types)
    | other -> fail $"Expected a filter by the type of the cats, but got %A{other}"
}

let private textType (description : string) =
    Define.Scalar<string> (
        name = "Text",
        coerceInput = (fun _ -> Ok "" : Result<string, string>),
        coerceOutput = (unbox<string> >> Some),
        description = description
    )

/// The introspection with another description of the type in the types of the fields and arguments
let private describeReferences (typeName : string) (introspection : IntrospectionSchema) =
    let rec describe (reference : IntrospectionTypeRef) =
        if reference.Name = ValueSome typeName then
            { reference with Description = ValueSome "Described by the application" }
        else
            { reference with OfType = reference.OfType |> ValueOption.map describe }
    let describeArgument (argument : IntrospectionInputVal) = { argument with Type = describe argument.Type }
    let describeField (field : IntrospectionField) =
        ValueSome { field with Type = describe field.Type; Args = field.Args |> Array.map describeArgument }
    introspection |> withFields describeField

// Not inside the test: a generic function there makes the task a dynamic state machine, which SDK 11 reports as FS3511
let private titleField (typeDef : #OutputDef<'Value>) (argument : InputFieldDef) (value : 'Value) =
    Define.Field ("title", typeDef, "The title", [ argument ], fun _ () -> value)

[<Fact>]
let ``Description that a custom schema gives the type of a field stays when a middleware makes the field nullable`` () : Task = task {
    let text = textType "A text"
    let fieldBefore = titleField text (Define.Input ("format", text)) "title"
    let fieldAfter = titleField (Nullable text) (Define.Input ("format", Nullable text)) (Some "title")
    let schema = createSchemaWith [ fieldBefore ] |> withIntrospection (describeReferences "Text")
    let executor =
        Executor (schema, [ overwrite (fun _ -> upcast Define.Object<unit> ("Query", [ fieldAfter ])) ])

    let described : string * obj =
        "type", upcast NameValueLookup.ofList [ "name", upcast "Text"; "description", upcast "Described by the application" ]
    let title = NameValueLookup.ofList [ described; "args", upcast [ box (NameValueLookup.ofList [ described ]) ] ]

    do!
        executor
        |> ensurePublishes
            [ "__type", upcast NameValueLookup.ofList [ "fields", upcast [ box title ] ] ]
            """{ __type (name : "Query") { fields { type { name description } args { type { name description } } } } }"""
}

[<Fact>]
let ``Type of a field that a custom schema makes nullable stays so when a middleware changes only its description`` () : Task = task {
    let makeNullable (field : IntrospectionField) =
        ValueSome { field with Type = field.Type.OfType |> ValueOption.defaultValue field.Type }
    let schema =
        createSchemaWith [ Define.Field ("title", textType "A text", fun _ () -> "title") ]
        |> withIntrospection (withFields makeNullable)
    let executor = Executor (schema, [ overwrite (fun _ -> upcast textType "Another text") ])
    let typeOf (typeName : obj) (description : obj) =
        box (NameValueLookup.ofList [ "type", upcast NameValueLookup.ofList [ "name", typeName; "description", description ] ])

    do!
        executor
        |> ensurePublishes
            [ "__type", upcast NameValueLookup.ofList [ "fields", upcast [ typeOf null null; typeOf "Text" "Another text" ] ] ]
            """{ __type (name : "Query") { fields { type { name description } } } }"""
}

[<Fact>]
let ``Custom schema publishes the description of a root type that a middleware changes`` () : Task = task {
    let queryType (description : string) = Define.Object<unit> ("Query", [ itemsField ], description)
    let mutationType (description : string) =
        Define.Object<unit> ("Mutation", [ Define.Field ("change", StringType, fun _ () -> "changed") ], description)
    let describeMutation (introspection : IntrospectionSchema) =
        let describe (reference : IntrospectionTypeRef) = { reference with Description = ValueSome "Described by the application" }
        { introspection with MutationType = introspection.MutationType |> ValueOption.map describe }
    let schema =
        Schema (queryType "Before", mutationType "Before") :> ISchema<unit>
        |> withIntrospection describeMutation
    let executor = Executor (schema, [ overwrite (fun _ -> upcast queryType "After") ])
    let described (description : string) : obj = upcast NameValueLookup.ofList [ "description", upcast description ]
    let roots =
        NameValueLookup.ofList [ "queryType", described "After"; "mutationType", described "Described by the application" ]

    do!
        executor
        |> ensurePublishes
            [ "__schema", upcast roots; "__type", described "After" ]
            """{
              __schema { queryType { description } mutationType { description } }
              __type (name : "Query") { description }
            }"""
}

[<Fact>]
let ``Custom schema publishes the description of the type of a directive argument that a middleware changes`` () =
    let booleanType =
        Define.Scalar<bool> (
            name = "Boolean",
            coerceInput = (fun _ -> Ok true : Result<bool, string>),
            coerceOutput = (unbox<bool> >> Some),
            description = "Another boolean"
        )
    let schema = createSchema () |> withIntrospection id
    let exported = ref ValueNone

    Executor (schema, [ overwrite (fun _ -> upcast booleanType); exportIntrospection exported ])
    |> ignore

    let introspection : IntrospectionSchema = exported.Value |> ValueOption.defaultWith (fun () -> failwith "Expected an introspection")
    let skip = introspection.Directives |> Array.find (fun directive -> directive.Name = "skip")
    let condition = skip.Args |> Array.exactlyOne
    Assert.Equal (ValueSome (ValueSome "Another boolean"), condition.Type.OfType |> ValueOption.map _.Description)

[<Theory>]
[<InlineData("Mutation")>]
[<InlineData("Subscription")>]
let ``Root type that a custom schema hides stays hidden when a middleware changes it`` (changedType : string) : Task = task {
    let mutationType (description : string) =
        Define.Object<unit> ("Mutation", [ Define.Field ("change", StringType, fun _ () -> "changed") ], description)
    let subscriptionType (description : string) =
        let changed =
            Define.SubscriptionField (
                "changed",
                Define.Object<unit> ("Root", [ itemsField ]),
                StringType,
                fun _ () (value : string) -> Some value
            )
        Define.SubscriptionObject<unit> ("Subscription", [ changed ], description)
    let hideRoots (introspection : IntrospectionSchema) =
        { introspection with MutationType = ValueNone; SubscriptionType = ValueNone }
    let schema =
        Schema (Define.Object<unit> ("Query", [ itemsField ]), mutationType "Before", subscriptionType "Before") :> ISchema<unit>
        |> withIntrospection hideRoots
    let changeRoot =
        overwrite (fun _ ->
            match changedType with
            | "Mutation" -> upcast mutationType "After"
            | _ -> upcast subscriptionType "After"
        )
    let executor = Executor (schema, [ changeRoot ])

    do!
        executor
        |> ensurePublishes
            [ "__schema", upcast NameValueLookup.ofList [ "mutationType", null; "subscriptionType", null ] ]
            "{ __schema { mutationType { name } subscriptionType { name } } }"
}

[<Fact>]
let ``Possible types that a custom schema hides stay hidden when a middleware adds a type`` () : Task = task {
    let hidePossibleTypes (introspection : IntrospectionSchema) =
        let hide (introspected : IntrospectionType) = { introspected with PossibleTypes = ValueNone }
        { introspection with Types = introspection.Types |> Array.map hide }
    let schema = createAnimalSchema () |> withIntrospection hidePossibleTypes
    let executor = Executor (schema, [ addDog ])

    do!
        executor
        |> ensurePublishes
            [ "__type", upcast NameValueLookup.ofList [ "possibleTypes", null ] ]
            """{ __type (name : "Animal") { possibleTypes { name } } }"""
}

[<Fact>]
let ``Definitions of one object type are equal in both directions`` () =
    let field = Define.Field ("changed", StringType, fun _ () -> "changed")
    let subscriptionField =
        Define.SubscriptionField ("changed", Define.Object<unit> ("Root", [ field ]), StringType, fun _ () (value : string) -> Some value)
    let object = Define.Object<unit> ("Subscription", [ field ])
    let subscription = Define.SubscriptionObject<unit> ("Subscription", [ subscriptionField ]) :> ObjectDef<unit>
    let definitions : obj[] = [|
        object
        object.WithFields [ field ]
        subscription
        subscription.WithFields [ field ]
    |]
    let others : obj[] = [|
        Define.Object<unit> ("Other", [ field ])
        Define.Object<Item> ("Subscription", [ Define.Field ("name", StringType, fun _ (item : Item) -> item.Name) ])
    |]

    for definition in definitions do
        for same in definitions do
            Assert.Equal<obj> (definition, same)
            Assert.Equal (definition.GetHashCode (), same.GetHashCode ())
        for other in others do
            Assert.NotEqual<obj> (definition, other)
            Assert.NotEqual<obj> (other, definition)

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
