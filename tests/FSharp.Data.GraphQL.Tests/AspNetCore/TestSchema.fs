namespace FSharp.Data.GraphQL.Tests.AspNetCore

open System
open System.Threading.Tasks

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Types

#nowarn "40"

type Episode =
    | NewHope = 1
    | Empire = 2
    | Jedi = 3

type Human = {
    Id : string
    Name : string option
    Friends : string list
    AppearsIn : Episode list
    HomePlanet : string option
}

type Droid = {
    Id : string
    Name : string option
    Friends : string list
    AppearsIn : Episode list
    PrimaryFunction : string option
}

type Planet = {
    Id : string
    Name : string option
    mutable IsMoon : bool option
} with

    member x.SetMoon b =
        x.IsMoon <- b
        x

type Root = { RequestId : string }

type Character =
    | Human of Human
    | Droid of Droid

/// An exception that declares a message for clients, through IGQLError, other than its own message
type DivergentGraphQLError (clientMessage : string, detail : string) =
    inherit Exception (detail)

    interface IGQLError with
        member _.Message = clientMessage

/// A GraphQLException that declares a message for clients, through IGQLError, other than its own message
type DivergentGraphQLException (clientMessage : string, detail : string) =
    inherit GraphQLException (detail)

    interface IGQLError with
        member _.Message = clientMessage

/// An exception that declares a message for clients and carries the unexpected exception that caused it
type CausedGraphQLError (clientMessage : string, cause : exn) =
    inherit Exception (cause.Message, cause)

    interface IGQLError with
        member _.Message = clientMessage

    interface IGQLExceptionError with
        member _.Exception = cause

/// An aggregate that declares a message for clients, which says more than the messages of the exceptions in it
type DeclaredAggregateException (clientMessage : string, [<ParamArray>] innerExceptions : exn array) =
    inherit AggregateException ("sensitive declared aggregate", innerExceptions)

    interface IGQLError with
        member _.Message = clientMessage

module TestSchema =

    /// The message of the unexpected exception the unexpectedFailure field fails with, which must never reach a client while errors are masked
    [<Literal>]
    let SecretDetail = "secret detail"

    /// The message of the GraphQL error the deliberateFailure field reports to the client on purpose
    [<Literal>]
    let DeliberateFailureMessage = "The hero keeps this one to themselves"

    /// The message for clients of the exception the divergentFailure field fails with, whose own message is SecretDetail
    [<Literal>]
    let DivergentClientMessage = "The hero declines to say"

    let humans = [
        {
            Id = "1000"
            Name = Some "Luke Skywalker"
            Friends = [ "1002"; "1003"; "2000"; "2001" ]
            AppearsIn = [ Episode.NewHope; Episode.Empire; Episode.Jedi ]
            HomePlanet = Some "Tatooine"
        }
        {
            Id = "1001"
            Name = Some "Darth Vader"
            Friends = [ "1004" ]
            AppearsIn = [ Episode.NewHope; Episode.Empire; Episode.Jedi ]
            HomePlanet = Some "Tatooine"
        }
        {
            Id = "1002"
            Name = Some "Han Solo"
            Friends = [ "1000"; "1003"; "2001" ]
            AppearsIn = [ Episode.NewHope; Episode.Empire; Episode.Jedi ]
            HomePlanet = None
        }
        {
            Id = "1003"
            Name = Some "Leia Organa"
            Friends = [ "1000"; "1002"; "2000"; "2001" ]
            AppearsIn = [ Episode.NewHope; Episode.Empire; Episode.Jedi ]
            HomePlanet = Some "Alderaan"
        }
        {
            Id = "1004"
            Name = Some "Wilhuff Tarkin"
            Friends = [ "1001" ]
            AppearsIn = [ Episode.NewHope ]
            HomePlanet = None
        }
    ]

    let droids = [
        {
            Id = "2000"
            Name = Some "C-3PO"
            Friends = [ "1000"; "1002"; "1003"; "2001" ]
            AppearsIn = [ Episode.NewHope; Episode.Empire; Episode.Jedi ]
            PrimaryFunction = Some "Protocol"
        }
        {
            Id = "2001"
            Name = Some "R2-D2"
            Friends = [ "1000"; "1002"; "1003" ]
            AppearsIn = [ Episode.NewHope; Episode.Empire; Episode.Jedi ]
            PrimaryFunction = Some "Astromech"
        }
    ]

    let planets = [
        { Id = "1"; Name = Some "Tatooine"; IsMoon = Some false }
        { Id = "2"; Name = Some "Endor"; IsMoon = Some true }
        { Id = "3"; Name = Some "Death Star"; IsMoon = Some false }
    ]

    let getHuman id = humans |> List.tryFind (fun h -> h.Id = id)

    let getDroid id = droids |> List.tryFind (fun d -> d.Id = id)

    let getPlanet id = planets |> List.tryFind (fun p -> p.Id = id)

    let characters = (humans |> List.map Human) @ (droids |> List.map Droid)

    let matchesId id =
        function
        | Human h -> h.Id = id
        | Droid d -> d.Id = id

    let getCharacter id = characters |> List.tryFind (matchesId id)

    let EpisodeType =
        Define.Enum (
            name = "Episode",
            description = "One of the films in the Star Wars Trilogy.",
            options = [
                Define.EnumValue ("NewHope", Episode.NewHope, "Released in 1977.")
                Define.EnumValue ("Empire", Episode.Empire, "Released in 1980.")
                Define.EnumValue ("Jedi", Episode.Jedi, "Released in 1983.")
            ]
        )

    let rec CharacterType =
        Define.Union (
            name = "Character",
            description = "A character in the Star Wars Trilogy.",
            options = [ HumanType; DroidType ],
            resolveValue =
                (fun o ->
                    match o with
                    | Human h -> box h
                    | Droid d -> upcast d),
            resolveType =
                (fun o ->
                    match o with
                    | Human _ -> upcast HumanType
                    | Droid _ -> upcast DroidType)
        )

    and HumanType : ObjectDef<Human> =
        DefineRec.Object<Human> (
            name = "Human",
            description = "A humanoid creature in the Star Wars universe.",
            isTypeOf = (fun o -> o :? Human),
            fieldsFn =
                fun () -> [
                    Define.Field ("id", StringType, "The id of the human.", (fun _ (h : Human) -> h.Id))
                    Define.Field ("name", Nullable StringType, "The name of the human.", (fun _ (h : Human) -> h.Name))
                    Define.Field (
                        "friends",
                        ListOf (Nullable CharacterType),
                        "The friends of the human, or an empty list if they have none.",
                        fun _ (h : Human) -> h.Friends |> List.map getCharacter |> List.toSeq
                    )
                    Define.Field ("appearsIn", ListOf EpisodeType, "Which movies they appear in.", (fun _ (h : Human) -> h.AppearsIn))
                    Define.Field ("homePlanet", Nullable StringType, "The home planet of the human, or null if unknown.", (fun _ h -> h.HomePlanet))
                    Define.Field (
                        "unexpectedFailure",
                        Nullable StringType,
                        "Fails with an unexpected exception, as a backend failure would.",
                        fun _ (_ : Human) -> raise (InvalidOperationException SecretDetail) : string option
                    )
                    Define.Field (
                        "deliberateFailure",
                        Nullable StringType,
                        "Fails with a GraphQL error raised for the client on purpose.",
                        fun _ (_ : Human) -> raise (GQLMessageException DeliberateFailureMessage) : string option
                    )
                    Define.Field (
                        "divergentFailure",
                        Nullable StringType,
                        "Fails with an exception whose message for clients differs from its own.",
                        fun _ (_ : Human) -> raise (DivergentGraphQLError (DivergentClientMessage, SecretDetail)) : string option
                    )
                    Define.Field (
                        "unexpectedNonNullFailure",
                        StringType,
                        "Fails with an unexpected exception, which a null cannot stand in for.",
                        fun _ (_ : Human) -> raise (InvalidOperationException SecretDetail) : string
                    )
                ]
        )

    and DroidType =
        DefineRec.Object<Droid> (
            name = "Droid",
            description = "A mechanical creature in the Star Wars universe.",
            isTypeOf = (fun o -> o :? Droid),
            fieldsFn =
                fun () -> [
                    Define.Field ("id", StringType, "The id of the droid.", (fun _ (d : Droid) -> d.Id))
                    Define.Field ("name", Nullable StringType, "The name of the Droid.", (fun _ (d : Droid) -> d.Name))
                    Define.Field (
                        "friends",
                        ListOf (Nullable CharacterType),
                        "The friends of the Droid, or an empty list if they have none.",
                        fun _ (d : Droid) -> d.Friends |> List.map getCharacter |> List.toSeq
                    )
                    Define.Field ("appearsIn", ListOf EpisodeType, "Which movies they appear in.", (fun _ d -> d.AppearsIn))
                    Define.Field ("primaryFunction", Nullable StringType, "The primary function of the droid.", (fun _ d -> d.PrimaryFunction))
                ]
        )

    and PlanetType =
        Define.Object<Planet> (
            name = "Planet",
            description = "A planet in the Star Wars universe.",
            isTypeOf = (fun o -> o :? Planet),
            fields = [
                    Define.Field ("id", StringType, "The id of the planet", (fun _ p -> p.Id))
                    Define.Field ("name", Nullable StringType, "The name of the planet.", (fun _ p -> p.Name))
                    Define.Field ("isMoon", Nullable BooleanType, "Is that a moon?", (fun _ p -> p.IsMoon))
                ]
        )

    and RootType =
        Define.Object<Root> (
            name = "Root",
            description = "The Root type to be passed to all our resolvers.",
            isTypeOf = (fun o -> o :? Root),
            fields = [
                    Define.Field ("requestId", StringType, "The ID of the client.", (fun _ (r : Root) -> r.RequestId))
                ]
        )

    let Query =
        Define.Object<Root> (
            name = "Query",
            fields = [
                Define.Field (
                    "hero",
                    Nullable HumanType,
                    "Gets human hero",
                    [ Define.Input ("id", StringType) ],
                    fun ctx _ -> getHuman (ctx.Arg ("id"))
                )
                Define.Field (
                    "droid",
                    Nullable DroidType,
                    "Gets droid",
                    [ Define.Input ("id", StringType) ],
                    fun ctx _ -> getDroid (ctx.Arg ("id"))
                )
                Define.Field (
                    "planet",
                    Nullable PlanetType,
                    "Gets planet",
                    [ Define.Input ("id", StringType) ],
                    fun ctx _ -> getPlanet (ctx.Arg ("id"))
                )
                Define.Field ("characters", ListOf CharacterType, "Gets characters", (fun _ _ -> characters))
            ]
        )

    let Subscription =
        Define.SubscriptionObject<Root> (
            name = "Subscription",
            fields = [
                Define.SubscriptionField (
                    "watchMoon",
                    RootType,
                    PlanetType,
                    "Watches to see if a planet is a moon.",
                    [ Define.Input ("id", StringType) ],
                    (fun ctx _ p -> if ctx.Arg ("id") = p.Id then Some p else None)
                )
            ]
        )

    let schemaConfig = SchemaConfig.Default

    let Mutation =
        Define.Object<Root> (
            name = "Mutation",
            fields = [
                Define.Field (
                    "setMoon",
                    Nullable PlanetType,
                    "Defines if a planet is actually a moon or not.",
                    [ Define.Input ("id", StringType); Define.Input ("isMoon", BooleanType) ],
                    fun ctx _ ->
                        getPlanet (ctx.Arg ("id"))
                        |> Option.map (fun x ->
                            x.SetMoon (Some (ctx.Arg ("isMoon"))) |> ignore
                            schemaConfig.SubscriptionProvider.Publish<Planet> "watchMoon" x
                            schemaConfig.LiveFieldSubscriptionProvider.Publish<Planet> "Planet" "isMoon" x
                            x)
                )
            ]
        )

    let schema : ISchema<Root> = upcast Schema (Query, Mutation, Subscription, schemaConfig)

    let executor = Executor (schema, [])

    /// An executor whose execution middleware throws an unexpected exception, so that every operation is rejected
    /// with a request error carrying that exception. Its schema has the query root only: compiling the schema
    /// above for a second executor would register its subscription field a second time in the same provider.
    let requestFailureExecutor =
        Executor (Schema<Root> Query, [ ExecutorMiddleware (execute = fun _ _ _ -> raise (InvalidOperationException SecretDetail)) ])

    /// A scalar that fails to read every value with an unexpected exception, as the parser of a backend would
    let FailingScalar =
        Define.Scalar<string> (
            name = "Failing",
            coerceInput =
                (fun _ ->
                    Error [
                        { new IGQLExceptionError with
                            member _.Message = SecretDetail
                            member _.Exception = InvalidOperationException SecretDetail }
                        :> IGQLError
                    ]),
            coerceOutput = (fun _ -> None)
        )

    /// An executor whose only field takes an argument of the failing scalar, so that every variable of that type is rejected with a
    /// request error that the unexpected exception of the scalar caused. Its schema has a query root of its own for the reason above.
    let scalarFailureExecutor =
        Executor (
            Schema<Root> (
                Define.Object<Root> (
                    "Query",
                    [ Define.Field ("echo", StringType, [ Define.Input ("value", FailingScalar) ], fun ctx _ -> ctx.Arg<string> "value") ]
                )
            )
        )

    /// The item that the failing collection refuses on purpose
    [<Literal>]
    let RefusedItem = "refused"

    /// A collection that fails to take any items with an unexpected exception, as one that looks them up in a backend would. It
    /// refuses one item on purpose, with an aggregate whose own text is not meant for clients
    type FailingCollection (items : string seq) =
        inherit ResizeArray<string> (items)
        do
            if items |> Seq.contains RefusedItem then
                raise (AggregateException (SecretDetail, GQLMessageException DeliberateFailureMessage))
            else
                raise (InvalidOperationException SecretDetail)

    /// An executor whose only field takes a list that is collected into the failing collection, so that every request with a value
    /// for it is rejected with an error of the input that the exception of the collection caused. Its schema has a query root of its
    /// own for the reason above.
    let collectionFailureExecutor =
        let valuesType : ListOfDef<string, FailingCollection> = ListOf StringType
        Executor (
            Schema<Root> (
                Define.Object<Root> (
                    "Query",
                    [
                        Define.Field (
                            "count",
                            IntType,
                            "The number of the values",
                            [ Define.Input ("values", valuesType) ],
                            fun ctx _ -> (ctx.Arg<FailingCollection> "values").Count
                        )
                    ]
                )
            )
        )

    /// Creates an executor whose field "slow" has its value only once the test sets it, while the field "fast" has one at once
    let createGatedExecutor () : struct (TaskCompletionSource<string> * Executor<Root>) =
        let slow = TaskCompletionSource<string> TaskCreationOptions.RunContinuationsAsynchronously
        let slowValue () = async {
            let! value = Async.AwaitTask slow.Task
            return Some value
        }
        let query =
            Define.Object<Root> (
                name = "Query",
                fields = [
                    Define.Field ("fast", StringType, (fun _ (_ : Root) -> "fast"))
                    Define.AsyncField ("slow", Nullable StringType, (fun _ (_ : Root) -> slowValue ()))
                ]
            )
        struct (slow, Executor (Schema query :> ISchema<Root>, []))

    /// Creates an executor whose subscription "events" gets its events from the source
    let createExecutorWithSource (source : IObservable<obj>) =
        let provider =
            { new ISubscriptionProvider with
                member _.AsyncRegister _ = async.Return ()
                member _.Add _ _ _ = source
                member _.AsyncPublish _ _ = async.Return ()
                member _.AsyncPublishTag _ _ _ = async.Return () }
        let requestId = Define.Field ("requestId", StringType, fun _ (root : Root) -> root.RequestId)
        let query = Define.Object<Root> ("Query", [ requestId ])
        let rootType = Define.Object<Root> ("Root", [ requestId ])
        let subscription =
            Define.SubscriptionObject<Root> (
                "Subscription",
                [ Define.SubscriptionField ("events", rootType, StringType, (fun _ _ (event : string) -> Some event)) ]
            )
        let config = { SchemaConfig.Default with SubscriptionProvider = provider }
        Executor (Schema<Root> (query, subscription = subscription, config = config))
