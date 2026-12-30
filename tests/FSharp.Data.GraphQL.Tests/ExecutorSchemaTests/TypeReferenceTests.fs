/// The types of fields and arguments in the introspection of a custom schema: the named type and what wraps it are updated apart
module FSharp.Data.GraphQL.Tests.ExecutorSchemaTests.TypeReferenceTests

open System.Threading.Tasks
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Types
open FSharp.Data.GraphQL.Types.Introspection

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
