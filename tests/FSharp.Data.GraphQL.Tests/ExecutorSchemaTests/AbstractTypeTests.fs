/// Interfaces and unions that a middleware changes, and the object types that it adds to them
module FSharp.Data.GraphQL.Tests.ExecutorSchemaTests.AbstractTypeTests

open System.Threading.Tasks
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Server
open FSharp.Data.GraphQL.Server.Middleware
open FSharp.Data.GraphQL.Types
open FSharp.Data.GraphQL.Types.Introspection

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
