module FSharp.Data.GraphQL.Tests.LiveQueryTests

open System
open System.Text.Json
open Xunit
open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Server
open FSharp.Data.GraphQL.Server.Middleware
open FSharp.Data.GraphQL.Types

type INamed =
    abstract Name : string

type Star = { Id : string; Name : string }

type Planet = {
    Id : string
    Name : string
    IsMoon : bool option
    Tags : string list
    Rings : string list option
    Star : Star option
} with

    interface INamed with
        member planet.Name = planet.Name

/// An object of another type than the schema declares for the planet, as an application can publish
type PlanetDto = { Id : string; Name : string }

/// The property of its identity differs from the default name of it in the case of the letters
type Asteroid = { id : string; Name : string }

/// Its indexers are properties named Item, which reflection cannot tell from each other by the name
type Shelf (id : string) =
    member _.Id = id

    member _.Item
        with get (index : int) = $"{id}{index}"

    member _.Item
        with get (name : string) = $"{id}{name}"

/// An implementation of the interface that no field of the schema declares, so a middleware adds its type
type Comet = {
    Id : string
    Name : string
} with

    interface INamed with
        member comet.Name = comet.Name

type Body =
    | PlanetBody of Planet
    | StarBody of Star

let sun : Star = { Id = "s"; Name = "Sun" }

let deathStar : Planet = {
    Id = "3"
    Name = "Death Star"
    IsMoon = Some false
    Tags = [ "steel" ]
    Rings = Some [ "none" ]
    Star = Some sun
}

/// The planet as it is published after a change of each of its fields
let moon = {
    deathStar with
        Name = "Moon"
        IsMoon = Some true
        Tags = [ "stone" ]
        Rings = Some [ "one" ]
        Star = Some { sun with Name = "Kepler" }
}

let NamedType = Define.Interface<INamed>(name = "Named", fields = [ Define.Field ("name", StringType) ])

let StarType =
    Define.Object<Star>(
        "Star",
        [
            Define.Field ("id", StringType, fun _ (star : Star) -> star.Id)
            Define.Field ("name", StringType, fun _ (star : Star) -> star.Name)
        ]
    )

let PlanetType =
    Define.Object<Planet>(
        name = "Planet",
        isTypeOf = (fun value -> value :? Planet),
        interfaces = [ NamedType ],
        fields = [
            Define.Field ("id", StringType, fun _ (planet : Planet) -> planet.Id)
            Define.Field ("name", StringType, fun _ (planet : Planet) -> planet.Name)
            Define.Field ("isMoon", Nullable BooleanType, fun _ (planet : Planet) -> planet.IsMoon)
            Define.Field ("tags", ListOf StringType, fun _ (planet : Planet) -> planet.Tags)
            Define.Field ("rings", Nullable (ListOf StringType), fun _ (planet : Planet) -> planet.Rings)
            Define.Field ("star", Nullable StarType, fun _ (planet : Planet) -> planet.Star)
            // No property of the record has the value of this field
            Define.Field ("title", StringType, fun _ (planet : Planet) -> $"Planet {planet.Name}")
        ]
    )

let AsteroidType =
    Define.Object<Asteroid>(
        "Asteroid",
        [
            Define.Field ("id", StringType, fun _ (asteroid : Asteroid) -> asteroid.id)
            Define.Field ("name", StringType, fun _ (asteroid : Asteroid) -> asteroid.Name)
        ]
    )

let ShelfType =
    Define.Object<Shelf>(
        "Shelf",
        [
            Define.Field ("id", StringType, fun _ (shelf : Shelf) -> shelf.Id)
            Define.Field ("Item", StringType, fun _ (shelf : Shelf) -> shelf[0])
            Define.Field ("item", StringType, fun _ (shelf : Shelf) -> shelf[0])
        ]
    )

let CometType =
    Define.Object<Comet>(
        name = "Comet",
        isTypeOf = (fun value -> value :? Comet),
        interfaces = [ NamedType ],
        fields = [
            Define.Field ("id", StringType, fun _ (comet : Comet) -> comet.Id)
            Define.Field ("name", StringType, fun _ (comet : Comet) -> comet.Name)
        ]
    )

let BodyType =
    Define.Union (
        "Body",
        [ PlanetType; StarType ],
        (function
        | PlanetBody planet -> box planet
        | StarBody star -> box star),
        (function
        | PlanetBody _ -> upcast PlanetType
        | StarBody _ -> upcast StarType)
    )

let QueryType =
    Define.Object<unit>(
        "Query",
        [
            Define.Field ("planet", PlanetType, fun _ () -> deathStar)
            Define.Field ("unexplored", PlanetType, fun _ () -> { deathStar with IsMoon = None; Star = None })
            Define.Field ("planets", ListOf PlanetType, fun _ () -> [ deathStar ])
            Define.Field ("named", NamedType, fun _ () -> deathStar :> INamed)
            Define.Field ("body", BodyType, fun _ () -> PlanetBody deathStar)
            Define.Field ("asteroid", AsteroidType, fun _ () -> { id = "c"; Name = "Ceres" })
            Define.Field ("shelf", ShelfType, fun _ () -> Shelf "a")
            Define.Field ("visitor", NamedType, fun _ () -> { Comet.Id = "h"; Name = "Halley" } :> INamed)
        ]
    )

let private planetSubscription (fieldName : string) (project : Planet -> obj) = {
    TypeName = "Planet"
    FieldName = fieldName
    Filter = (fun (x : Planet) (y : Planet) -> x.Id = y.Id)
    Project = project
}

/// Makes an executor whose provider has a subscription, registered by hand, for each field of the planet that a test changes
let private createExecutor () =
    let config = SchemaConfig.Default
    let provider = config.LiveFieldSubscriptionProvider

    [|
        planetSubscription "name" (_.Name >> box)
        planetSubscription "isMoon" (_.IsMoon >> box)
        planetSubscription "tags" (_.Tags >> box)
        planetSubscription "rings" (_.Rings >> box)
        planetSubscription "star" (_.Star >> box)
    |]
    |> Array.iter provider.Register

    struct (Executor (Schema (QueryType, config = config)), provider)

/// Makes an executor whose subscriptions are registered by the middleware
let private createMiddlewareExecutor () =
    let config = SchemaConfig.Default
    let executor = Executor (Schema (QueryType, config = config), [ Define.LiveQueryMiddleware () ])
    struct (executor, config.LiveFieldSubscriptionProvider)

/// Executes the live query, publishes the object for the field and returns the JSON of the path and of the value of the
/// update that the client receives. A string is therefore expected in the quotes that JSON writes it in
let private liveUpdate
    (struct (executor : Executor<unit>, provider : ILiveFieldSubscriptionProvider))
    (typeName : string)
    (fieldName : string)
    (published : obj)
    (query : string)
    =
    let result = executor.AsyncExecute (query, getMockInputContext) |> sync
    let mutable received = ValueNone

    ensureDeferred result
    <| fun _ errors deferred ->
        empty errors
        use observer = Observer.create deferred
        waitFor (fun () -> provider.HasSubscribers typeName fieldName) 10 "Timeout while waiting for the live subscription"
        provider.Publish typeName fieldName published
        observer.WaitForItem ()
        received <- observer.Received |> withoutCompleted |> Seq.vtryHead

    match received with
    | ValueSome (DeferredResult (data, path)) ->
        struct (JsonSerializer.Serialize (path, serializerOptions), JsonSerializer.Serialize (data, serializerOptions))
    | other -> failwith $"Expected an update of a live field, but got %A{other}"

[<Theory>]
[<InlineData("{ planet { name @live } }", "name", """["planet","name"]""", "\"Moon\"")>]
[<InlineData("{ planet { isMoon @live } }", "isMoon", """["planet","isMoon"]""", "true")>]
[<InlineData("{ planet { tags @live } }", "tags", """["planet","tags"]""", """["stone"]""")>]
[<InlineData("{ planet { rings @live } }", "rings", """["planet","rings"]""", """["one"]""")>]
[<InlineData("{ planet { star @live { name } } }", "star", """["planet","star"]""", """{"name":"Kepler"}""")>]
[<InlineData("{ planet { title: name @live } }", "name", """["planet","title"]""", "\"Moon\"")>]
[<InlineData("{ planets { name @live } }", "name", """["planets",0,"name"]""", "\"Moon\"")>]
[<InlineData("{ planet { ...F } } fragment F on Planet { name @live }", "name", """["planet","name"]""", "\"Moon\"")>]
[<InlineData("{ named { name @live } }", "name", """["named","name"]""", "\"Moon\"")>]
[<InlineData("{ named { ... on Planet { name @live } } }", "name", """["named","name"]""", "\"Moon\"")>]
[<InlineData("{ body { ... on Planet { name @live } } }", "name", """["body","name"]""", "\"Moon\"")>]
let ``A live field is updated with the new value of the published object``
    (query : string, fieldName : string, expectedPath : string, expectedJson : string)
    =
    let struct (path, json) = liveUpdate (createExecutor ()) "Planet" fieldName moon query

    Assert.Equal (expectedPath, path)
    Assert.Equal (expectedJson, json)

[<Fact>]
let ``A live nullable field is updated with null`` () =
    let published = { deathStar with IsMoon = None }

    let struct (_, json) =
        liveUpdate (createExecutor ()) "Planet" "isMoon" published "{ planet { isMoon @live } }"

    Assert.Equal ("null", json)

[<Theory>]
[<InlineData("{ unexplored { isMoon @live } }", "isMoon", """["unexplored","isMoon"]""", "true")>]
[<InlineData("{ unexplored { star @live { name } } }", "star", """["unexplored","star"]""", """{"name":"Kepler"}""")>]
let ``A live field that is null at first is updated with its value``
    (query : string, fieldName : string, expectedPath : string, expectedJson : string)
    =
    let struct (path, json) = liveUpdate (createExecutor ()) "Planet" fieldName moon query

    Assert.Equal (expectedPath, path)
    Assert.Equal (expectedJson, json)

[<Fact>]
let ``A live nullable field is updated with a value that is not wrapped in an option`` () =
    let struct (executor, provider) = createExecutor ()
    provider.Register (planetSubscription "isMoon" (fun planet -> box planet.IsMoon.Value))

    let struct (_, json) =
        liveUpdate (struct (executor, provider)) "Planet" "isMoon" moon "{ planet { isMoon @live } }"

    Assert.Equal ("true", json)

[<Fact>]
let ``LiveQueryMiddleware updates a live field from a published object of another type`` () =
    let published : PlanetDto = { Id = deathStar.Id; Name = "Moon" }

    let struct (_, json) =
        liveUpdate (createMiddlewareExecutor ()) "Planet" "name" published "{ planet { name @live } }"

    Assert.Equal ("\"Moon\"", json)

[<Theory>]
[<InlineData("{ planet { name @live } }", "Planet", "name", """["planet","name"]""", "\"Moon\"")>]
[<InlineData("{ planet { isMoon @live } }", "Planet", "isMoon", """["planet","isMoon"]""", "true")>]
[<InlineData("{ planet { star { name @live } } }", "Star", "name", """["planet","star","name"]""", "\"Kepler\"")>]
let ``LiveQueryMiddleware updates a live field with the property that is named after it``
    (query : string, typeName : string, fieldName : string, expectedPath : string, expectedJson : string)
    =
    let published : obj =
        if String.Equals (typeName, "Star", StringComparison.Ordinal) then
            box { sun with Name = "Kepler" }
        else
            box moon

    let struct (path, json) = liveUpdate (createMiddlewareExecutor ()) typeName fieldName published query

    Assert.Equal (expectedPath, path)
    Assert.Equal (expectedJson, json)

[<Fact>]
let ``LiveQueryMiddleware registers a type whose identity property differs in the case of the letters`` () =
    let published = { id = "c"; Name = "Vesta" }

    let struct (_, json) =
        liveUpdate (createMiddlewareExecutor ()) "Asteroid" "name" published "{ asteroid { name @live } }"

    Assert.Equal ("\"Vesta\"", json)

[<Fact>]
let ``A subscription registered after the executor replaces the one of LiveQueryMiddleware`` () =
    let struct (executor, provider) = createMiddlewareExecutor ()
    provider.Register (planetSubscription "name" (fun planet -> box $"The {planet.Name}"))

    let struct (_, json) =
        liveUpdate (struct (executor, provider)) "Planet" "name" moon "{ planet { name @live } }"

    Assert.Equal ("\"The Moon\"", json)

[<Fact>]
let ``LiveQueryMiddleware tells that a published field has no property`` () =
    let struct (executor, provider) = createMiddlewareExecutor ()

    let result =
        executor.AsyncExecute ("{ planet { title @live } }", getMockInputContext)
        |> sync

    ensureDeferred result
    <| fun _ errors deferred ->
        empty errors
        use _ = Observer.create deferred
        waitFor (fun () -> provider.HasSubscribers "Planet" "title") 10 "Timeout while waiting for the live subscription"

        let error = Assert.Throws<MissingMemberException>(fun () -> provider.Publish "Planet" "title" moon)

        Assert.Contains ("has no property for the live field 'Planet.title'", error.Message)

[<Theory>]
[<InlineData("Item")>]
[<InlineData("item")>]
let ``LiveQueryMiddleware does not take an indexer for the property of a field`` (fieldName : string) =
    let struct (executor, provider) = createMiddlewareExecutor ()

    let result =
        executor.AsyncExecute ($"{{ shelf {{ {fieldName} @live }} }}", getMockInputContext)
        |> sync

    ensureDeferred result
    <| fun _ errors deferred ->
        empty errors
        use _ = Observer.create deferred
        waitFor (fun () -> provider.HasSubscribers "Shelf" fieldName) 10 "Timeout while waiting for the live subscription"

        let error = Assert.Throws<MissingMemberException>(fun () -> provider.Publish "Shelf" fieldName (Shelf "a"))

        Assert.Contains ($"has no property for the live field 'Shelf.{fieldName}'", error.Message)

[<Fact>]
let ``LiveQueryMiddleware registers the fields of a type that a later middleware adds`` () =
    let config = SchemaConfig.Default

    let addCometType =
        Define.ExecutorMiddleware (
            compile =
                fun context next ->
                    context.TypeMap.AddType CometType
                    next context
        )

    let executor =
        Executor (Schema (QueryType, config = config), [ Define.LiveQueryMiddleware (); addCometType ])

    let published : Comet = { Id = "h"; Name = "Encke" }

    let struct (_, json) =
        liveUpdate
            (struct (executor, config.LiveFieldSubscriptionProvider))
            "Comet"
            "name"
            published
            "{ visitor { ... on Comet { name @live } } }"

    Assert.Equal ("\"Encke\"", json)
