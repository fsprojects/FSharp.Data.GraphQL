/// The introspection of a custom schema: what it hides or says in its own way stays, and what a middleware changes is published
module FSharp.Data.GraphQL.Tests.ExecutorSchemaTests.CustomIntrospectionTests

open System.Threading.Tasks
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Types
open FSharp.Data.GraphQL.Types.Introspection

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
