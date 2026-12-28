// The MIT License (MIT)
// Copyright (c) 2016 Bazinga Technologies Inc

module FSharp.Data.GraphQL.Tests.IntrospectionTests

open Xunit
open System
open System.Text.Json
open System.Text.Json.Serialization
open FSharp.Data.GraphQL.Server.AspNetCore
open FSharp.Data.GraphQL.Server.Middleware

#nowarn "25"

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Types
open FSharp.Data.GraphQL.Parser
open FSharp.Data.GraphQL.Shared
open FSharp.Data.GraphQL.Types.Introspection

type IntrospectionResult = {
    __schema: IntrospectionSchema
}

type IntrospectionData = {
    Data:  IntrospectionResult
}

type FilteredItem = { Name : string }

let inputFieldQuery = """{
  __type(name: "Query") {
    fields {
      name
      args {
        name
        type {
          kind
          name
        }
        defaultValue
      }
    }
  }
}
"""

[<Fact>]
let ``Input field must keep its non-null type when defaultValue is provided`` () =
    let root = Define.Object("Query", [
        Define.Field("onlyField", StringType, "The only field", [
            Define.Input("inInt", IntType, defaultValue = 1)
            Define.Input("inString", StringType, defaultValue = "this is a default value")
        ], fun _ _ -> "Only value")
    ])
    let schema = Schema(root)
    let result = sync <| Executor(schema).AsyncExecute(inputFieldQuery, getMockInputContext)
    let expected = NameValueLookup.ofList [
        "__type", upcast NameValueLookup.ofList [
            "fields", upcast [
                NameValueLookup.ofList [
                    "name", upcast "onlyField"
                    "args", upcast [
                        NameValueLookup.ofList [
                            "name", upcast "inInt"
                            "type", upcast NameValueLookup.ofList [
                                "kind", upcast "NON_NULL"
                                "name", null
                            ]
                            "defaultValue", upcast "1"
                        ]
                        NameValueLookup.ofList [
                            "name", upcast "inString"
                            "type", upcast NameValueLookup.ofList [
                                "kind", upcast "NON_NULL"
                                "name", null
                            ]
                            "defaultValue", upcast "\"this is a default value\""
                        ]
                    ]
                ]
            ]
        ]
    ]
    ensureDirect result <| fun data errors ->
        empty errors
        data |> equals (upcast expected)

[<Fact>]
let ``Input field must be marked as non-nullable when defaultValue is not provided`` () =
    let root = Define.Object("Query", [
        Define.Field("onlyField", StringType, "The only field", [
            Define.Input("in", StringType)
        ], fun _ _ -> "Only value")
    ])
    let schema = Schema(root)
    let result = sync <| Executor(schema).AsyncExecute(inputFieldQuery, getMockInputContext)
    let expected = NameValueLookup.ofList [
        "__type", upcast NameValueLookup.ofList [
            "fields", upcast [
                NameValueLookup.ofList [
                    "name", upcast "onlyField"
                    "args", upcast [
                        NameValueLookup.ofList [
                            "name", upcast "in"
                            "type", upcast NameValueLookup.ofList [
                                "kind", upcast "NON_NULL"
                                "name", null
                            ]
                            "defaultValue", null
                        ]
                    ]
                ]
            ]
        ]
    ]
    ensureDirect result <| fun data errors ->
        empty errors
        data |> equals (upcast expected)

[<Fact>]
let ``Input field must be marked as nullable when its type is nullable`` () =
    let root = Define.Object("Query", [
        Define.Field("onlyField", StringType, "The only field", [
            Define.Input("in", Nullable StringType)
        ], fun _ _ -> "Only value")
    ])
    let schema = Schema(root)
    let result = sync <| Executor(schema).AsyncExecute(inputFieldQuery, getMockInputContext)
    let expected = NameValueLookup.ofList [
        "__type", upcast NameValueLookup.ofList [
            "fields", upcast [
                NameValueLookup.ofList [
                    "name", upcast "onlyField"
                    "args", upcast [
                        NameValueLookup.ofList [
                            "name", upcast "in"
                            "type", upcast NameValueLookup.ofList [
                                "kind", upcast "SCALAR"
                                "name", upcast "String"
                            ]
                            "defaultValue", null
                        ]
                    ]
                ]
            ]
        ]
    ]
    ensureDirect result <| fun data errors ->
        empty errors
        data |> equals (upcast expected)

[<Fact>]
let ``Input field must be marked as nullable when its type is nullable and have default value provided`` () =
    let root = Define.Object("Query", [
        Define.Field("onlyField", StringType, "The only field", [
            Define.Input("in", Nullable StringType, defaultValue = Some "1")
        ], fun _ _ -> "Only value")
    ])
    let schema = Schema(root)
    let result = sync <| Executor(schema).AsyncExecute(inputFieldQuery, getMockInputContext)
    let expected = NameValueLookup.ofList [
        "__type", upcast NameValueLookup.ofList [
            "fields", upcast [
                NameValueLookup.ofList [
                    "name", upcast "onlyField"
                    "args", upcast [
                        NameValueLookup.ofList [
                            "name", upcast "in"
                            "type", upcast NameValueLookup.ofList [
                                "kind", upcast "SCALAR"
                                "name", upcast "String"
                            ]
                            "defaultValue", upcast "\"1\""
                        ]
                    ]
                ]
            ]
        ]
    ]
    ensureDirect result <| fun data errors ->
        empty errors
        data |> equals (upcast expected)

[<RequireQualifiedAccess>]
type DesiredAttendanceMode =
    | Local
    | Remote
    /// Not a value of the GraphQL enum
    | Hybrid

type InputAttendee = { UserId : string; AttendanceMode : DesiredAttendanceMode }

let private desiredAttendanceModeType =
    Define.Enum<DesiredAttendanceMode> (
        "DesiredAttendanceMode",
        [ Define.EnumValue ("LOCAL", DesiredAttendanceMode.Local); Define.EnumValue ("REMOTE", DesiredAttendanceMode.Remote) ]
    )

// The fields are declared out of alphabetical order, so a default value printed with sorted fields does not pass
let private inputAttendeeType =
    Define.InputObject<InputAttendee> (
        "InputAttendee",
        [
            Define.Input ("userId", StringType)
            Define.Input ("attendanceMode", desiredAttendanceModeType, defaultValue = DesiredAttendanceMode.Local)
        ]
    )

[<Fact>]
let ``Default values must be reported as GraphQL literals`` () =
    let root =
        Define.Object (
            "Query",
            [
                Define.Field (
                    "attend",
                    StringType,
                    "",
                    [
                        Define.Input ("attendee", inputAttendeeType, defaultValue = { UserId = "1"; AttendanceMode = DesiredAttendanceMode.Remote })
                        Define.Input ("modes", ListOf desiredAttendanceModeType, defaultValue = [ DesiredAttendanceMode.Local; DesiredAttendanceMode.Remote ])
                        Define.Input ("comment", StringType, defaultValue = "Say \"hi\"\n")
                    ],
                    fun _ _ -> ""
                )
            ]
        )
    // The JSON options of the default schema config serialize a union case as {"Case":"Local"}, which is not a GraphQL literal
    let schema = Schema (root)
    let query = """{
      query: __type(name: "Query") { fields { args { name defaultValue } } }
      attendee: __type(name: "InputAttendee") { inputFields { name defaultValue } }
    }"""
    let inputValue (name : string) (defaultValue : string) = NameValueLookup.ofList [ "name", upcast name; "defaultValue", upcast defaultValue ]
    let expected =
        NameValueLookup.ofList [
            "query",
            upcast NameValueLookup.ofList [
                "fields",
                upcast [
                    NameValueLookup.ofList [
                        "args",
                        upcast [
                            inputValue "attendee" "{userId: \"1\", attendanceMode: REMOTE}"
                            inputValue "modes" "[LOCAL, REMOTE]"
                            inputValue "comment" "\"Say \\\"hi\\\"\\n\""
                        ]
                    ]
                ]
            ]
            "attendee",
            upcast NameValueLookup.ofList [
                "inputFields", upcast [ inputValue "userId" null; inputValue "attendanceMode" "LOCAL" ]
            ]
        ]
    let result = sync <| Executor(schema).AsyncExecute (query, getMockInputContext)
    ensureDirect result <| fun data errors ->
        empty errors
        data |> equals (upcast expected)

type DefaultValueDotNetKind =
    | FooBar = 0
    | Baz = 1

// The GraphQL names differ from the CLR names on purpose: a default value must be rendered with the GraphQL name
let private defaultValueDotNetKindType =
    Define.Enum (
        "DefaultValueDotNetKind",
        [ Define.EnumValue ("FOO_BAR", DefaultValueDotNetKind.FooBar); Define.EnumValue ("BAZ", DefaultValueDotNetKind.Baz) ]
    )

/// Asserts the default value that introspection reports for the only argument of a field.
let private assertArgumentDefaultValue (expected : string) (argument : InputFieldDef) =
    let root =
        Define.Object ("Query", [ Define.Field ("onlyField", StringType, "The only field", [ argument ], (fun _ _ -> "Only value")) ])
    let query = """{ __type(name: "Query") { fields { args { defaultValue } } } }"""
    let argumentValue = NameValueLookup.ofList [ "defaultValue", upcast expected ]
    let expected =
        NameValueLookup.ofList [
            "__type", upcast NameValueLookup.ofList [ "fields", upcast [ NameValueLookup.ofList [ "args", upcast [ argumentValue ] ] ] ]
        ]
    let result = sync <| Executor(Schema (root)).AsyncExecute (query, getMockInputContext)
    ensureDirect result <| fun data errors ->
        empty errors
        data |> equals (upcast expected)

[<Fact>]
let ``Enum argument default value backed by an F# union is rendered as the GraphQL enum value name`` () =
    Define.Input ("in", desiredAttendanceModeType, defaultValue = DesiredAttendanceMode.Remote)
    |> assertArgumentDefaultValue "REMOTE"

[<Fact>]
let ``Enum argument default value backed by a .NET enum is rendered as the GraphQL enum value name`` () =
    Define.Input ("in", defaultValueDotNetKindType, defaultValue = DefaultValueDotNetKind.FooBar)
    |> assertArgumentDefaultValue "FOO_BAR"

[<Fact>]
let ``Nullable enum argument default value is rendered as the GraphQL enum value name`` () =
    Define.Input ("in", Nullable desiredAttendanceModeType, defaultValue = Some DesiredAttendanceMode.Remote)
    |> assertArgumentDefaultValue "REMOTE"

/// Asserts that introspection reports no default value for the only argument of a field, and the given nullable type for it.
let private assertPublishedAsNullable (kind : string) (typeName : string) (argument : InputFieldDef) =
    let root =
        Define.Object ("Query", [ Define.Field ("onlyField", StringType, "The only field", [ argument ], (fun _ _ -> "Only value")) ])
    let schema = Schema (root)
    let result = sync <| Executor(schema).AsyncExecute (inputFieldQuery, getMockInputContext)
    let expected =
        NameValueLookup.ofList [
            "__type",
            upcast NameValueLookup.ofList [
                "fields",
                upcast [
                    NameValueLookup.ofList [
                        "name", upcast "onlyField"
                        "args",
                        upcast [
                            NameValueLookup.ofList [
                                "name", upcast "in"
                                "type", upcast NameValueLookup.ofList [ "kind", upcast kind; "name", upcast typeName ]
                                "defaultValue", null
                            ]
                        ]
                    ]
                ]
            ]
        ]
    ensureDirect result <| fun data errors ->
        empty errors
        data |> equals (upcast expected)

[<Fact>]
let ``Default value without a GraphQL literal must not be reported, and its non-null input must be published as nullable`` () =
    Define.Input ("in", desiredAttendanceModeType, defaultValue = DesiredAttendanceMode.Hybrid)
    |> assertPublishedAsNullable "ENUM" "DesiredAttendanceMode"

[<Fact>]
let ``Default text with half of a surrogate pair must not be reported, and its non-null input must be published as nullable`` () =
    Define.Input ("in", StringType, defaultValue = string (char 0xD800))
    |> assertPublishedAsNullable "SCALAR" "String"

[<Fact>]
let ``Introspection schema must be serializable back and forth using json`` () =
    let root = Define.Object("Query", [ Define.Field("onlyField", StringType) ])
    let schema = Schema(root)
    let query = """query IntrospectionQuery {
      __schema {
        queryType {
          kind
          name
          description
          ofType {
            ...FullType
          }
        }
        mutationType {
          kind
          name
          description
          ofType {
            ...FullType
          }
        }
        subscriptionType {
          kind
          name
          description
          ofType {
            ...FullType
          }
        }
        types {
          ...FullType
        }
        directives {
          name
          description
          isRepeatable
          locations
          args {
            ...InputValue
          }
        }
      }
    }

    fragment FullType on __Type {
      kind
      name
      description
      fields(includeDeprecated: true) {
        name
        description
        args {
          ...InputValue
        }
        type {
          ...TypeRef
        }
        isDeprecated
        deprecationReason
      }
      inputFields {
        ...InputValue
      }
      interfaces {
        ...TypeRef
      }
      enumValues(includeDeprecated: true) {
        name
        description
        isDeprecated
        deprecationReason
      }
      possibleTypes {
        ...TypeRef
      }
    }

    fragment InputValue on __InputValue {
      name
      description
      type { ...TypeRef }
      defaultValue
    }

    fragment TypeRef on __Type {
      kind
      name
      description
      ofType {
        kind
        name
        description
        ofType {
          kind
          name
          description
          ofType {
            kind
            name
            description
          }
        }
      }
    }"""
    let result = Executor(schema).AsyncExecute(query, getMockInputContext) |> sync
    ensureDirect result <| fun data errors ->
        empty errors
        let additionalConverters = Seq.empty //seq { NameValueLookupConverter() :> JsonConverter }
        let json = JsonSerializer.Serialize(data, Json.getSerializerOptions additionalConverters)
        let skippableOptions =
            // Use .NET 6 built-in deserialization of F# types to prevent `Some null` deserialization to happen
            let skippableOptions = Json.defaultJsonFSharpOptions.WithTypes(JsonFSharpTypes.Minimal)
            let options = JsonSerializerOptions ()
            options |> Json.configureSerializerOptions skippableOptions additionalConverters
            options
        let deserialized = JsonSerializer.Deserialize<IntrospectionResult>(json, skippableOptions)
        let expected = (schema :> ISchema).Introspected
        deserialized.__schema |> equals expected

[<Fact>]
let ``Core type definitions are considered nullable`` () =
    let root = Define.Object("Query", [ Define.Field("onlyField", StringType) ])
    let schema = Schema(root)
    let query = """{ __type(name: "String") {
      kind
      name
      ofType {
        kind
        name
        ofType {
          kind
          name
          ofType {
            kind
            name
          }
        }
      }
    } }"""
    let result = sync <| Executor(schema).AsyncExecute(query, getMockInputContext)
    let expected =
      NameValueLookup.ofList [
        "__type", upcast NameValueLookup.ofList [
            "kind", upcast "SCALAR"
            "name", upcast "String"
            "ofType", null]]
    ensureDirect result <| fun data errors ->
        empty errors
        data |> equals (upcast expected)

[<Fact>]
let ``__type must return null for unknown type name`` () =
    // Spec: `__type(name: String!): __Type` (nullable), so unknown type names must resolve to null.
    // https://spec.graphql.org/draft/#sec-Schema-Introspection.Schema
    let root = Define.Object("Query", [ Define.Field("onlyField", StringType) ])
    let schema = Schema(root)
    let query = """{ __type(name: "DefinitelyMissingType") { name kind } }"""
    let result = sync <| Executor(schema).AsyncExecute(query, getMockInputContext)
    let expected = NameValueLookup.ofList [ "__type", null ]
    ensureDirect result <| fun data errors ->
        empty errors
        data |> equals (upcast expected)

[<Theory>]
[<InlineData("Color", "enumValues")>]
[<InlineData("Query", "fields")>]
let ``Deprecated enum values and fields are returned only with includeDeprecated`` (typeName : string, members : string) =
    // Spec: `fields(includeDeprecated: Boolean! = false)` and `enumValues(includeDeprecated: Boolean! = false)`
    // https://spec.graphql.org/September2025/#sec-The-__Type-Type
    let colorType =
        Define.Enum<int> (
            "Color",
            [ Define.EnumValue ("current", 1); Define.EnumValue ("old", 2, deprecationReason = "Use current") ]
        )
    let root =
        Define.Object (
            "Query",
            [ Define.Field ("current", colorType); Define.Field ("old", colorType, deprecationReason = "Use current") ]
        )
    let schema = Schema (root)
    let query = $"""{{
      byDefault: __type(name: "{typeName}") {{ {members} {{ name }} }}
      withDeprecated: __type(name: "{typeName}") {{ {members}(includeDeprecated: true) {{ name }} }}
      withoutDeprecated: __type(name: "{typeName}") {{ {members}(includeDeprecated: false) {{ name }} }}
    }}"""

    let result = sync <| Executor(schema).AsyncExecute (query, getMockInputContext)

    let membersNamed (names : string list) =
        box <| NameValueLookup.ofList [ members, upcast [ for name in names -> box <| NameValueLookup.ofList [ "name", upcast name ] ] ]
    let expected =
        NameValueLookup.ofList [
            "byDefault", membersNamed [ "current" ]
            "withDeprecated", membersNamed [ "current"; "old" ]
            "withoutDeprecated", membersNamed [ "current" ]
        ]
    ensureDirect result <| fun data errors ->
        empty errors
        data |> equals (upcast expected)

type User = { FirstName: string; LastName: string }
type UserInput = { Name: string }

[<Fact>]
let ``Introspection works with query and mutation sharing same generic param`` () =
    let user =
        Define.Object<User>("User",
            [ Define.AutoField("firstName", StringType)
              Define.AutoField("lastName", StringType) ])
    let userInput =
        Define.InputObject<UserInput>("UserInput",
            [ Define.Input("name", StringType) ])
    let query =
        Define.Object<User list>("Query",
            [ Define.Field("users", ListOf user, "Query object", [ Define.Input("input", userInput) ], fun _ u -> u) ])
    let mutation =
        Define.Object<User list>("Mutation",
            [ Define.Field("addUser", user, "Adds an user", [ Define.Input("input", userInput) ], fun _ u -> u |> List.head)])
    let schema = Schema(query, mutation)
    Executor(schema).AsyncExecute(IntrospectionQuery.Definition, getMockInputContext) |> sync |> ignore

[<Fact>]
let ``Default field type definitions are considered non-null`` () =
    let root = Define.Object("Query", [ Define.Field("onlyField", StringType) ])
    let schema = Schema(root)
    let query = """{ __type(name: "Query") {
      fields {
        name
        type {
          kind
          name
          ofType {
            kind
            name
            ofType {
              kind
              name
              ofType {
                kind
                name
              }
            }
          }
        }
      }
    } }"""
    let result = sync <| Executor(schema).AsyncExecute(query, getMockInputContext)
    let expected =
      NameValueLookup.ofList [
        "__type", upcast NameValueLookup.ofList [
            "fields", upcast [
                box <| NameValueLookup.ofList [
                    "name", upcast "onlyField"
                    "type", upcast NameValueLookup.ofList [
                        "kind", upcast "NON_NULL"
                        "name", null
                        "ofType", upcast NameValueLookup.ofList [
                            "kind", upcast "SCALAR"
                            "name", upcast "String"
                            "ofType", null]]]]]]
    ensureDirect result <| fun data errors ->
        empty errors
        data |> equals (upcast expected)

[<Fact>]
let ``Nullabe field type definitions are considered nullable`` () =
    let root = Define.Object("Query", [ Define.Field("onlyField", Nullable StringType) ])
    let schema = Schema(root)
    let query = """{ __type(name: "Query") {
      fields {
        name
        type {
          kind
          name
          ofType {
            kind
            name
            ofType {
              kind
              name
              ofType {
                kind
                name
              }
            }
          }
        }
      }
    } }"""
    let result = sync <| Executor(schema).AsyncExecute(query, getMockInputContext)
    let expected =
      NameValueLookup.ofList [
        "__type", upcast NameValueLookup.ofList [
            "fields", upcast [
                box <| NameValueLookup.ofList [
                    "name", upcast "onlyField"
                    "type", upcast NameValueLookup.ofList [
                        "kind", upcast "SCALAR"
                        "name", upcast "String"
                        "ofType", null]]]]]
    ensureDirect result <| fun data errors ->
        empty errors
        data |> equals (upcast expected)

[<Fact>]
let ``StructNullabe field type definitions are considered nullable`` () =
    let root = Define.Object("Query", [ Define.Field("onlyField", StructNullable StringType) ])
    let schema = Schema(root)
    let query = """{ __type(name: "Query") {
      fields {
        name
        type {
          kind
          name
          ofType {
            kind
            name
            ofType {
              kind
              name
              ofType {
                kind
                name
              }
            }
          }
        }
      }
    } }"""
    let result = sync <| Executor(schema).AsyncExecute(query, getMockInputContext)
    let expected =
      NameValueLookup.ofList [
        "__type", upcast NameValueLookup.ofList [
            "fields", upcast [
                box <| NameValueLookup.ofList [
                    "name", upcast "onlyField"
                    "type", upcast NameValueLookup.ofList [
                        "kind", upcast "SCALAR"
                        "name", upcast "String"
                        "ofType", null]]]]]
    ensureDirect result <| fun data errors ->
        empty errors
        data |> equals (upcast expected)

[<Fact>]
let ``Default field args type definitions are considered non-null`` () =
    let root = Define.Object("Query", [ Define.Field("onlyField", StringType, "", [ Define.Input("onlyArg", IntType) ], fun _ () -> null) ])
    let schema = Schema(root)
    let query = """{ __type(name: "Query") {
      fields {
        args {
          name
          type {
            kind
            name
            ofType {
              kind
              name
              ofType {
                kind
                name
                ofType {
                  kind
                  name
                }
              }
            }
          }
        }
      }
    } }"""
    let result = sync <| Executor(schema).AsyncExecute(query, getMockInputContext)
    let expected =
      NameValueLookup.ofList [
        "__type", upcast NameValueLookup.ofList [
            "fields", upcast [
                box <| NameValueLookup.ofList [
                    "args", upcast [
                        box <| NameValueLookup.ofList [
                            "name", upcast "onlyArg"
                            "type", upcast NameValueLookup.ofList [
                                "kind", upcast "NON_NULL"
                                "name", null
                                "ofType", upcast NameValueLookup.ofList [
                                    "kind", upcast "SCALAR"
                                    "name", upcast "Int"
                                    "ofType", null]]]]]]]]
    ensureDirect result <| fun data errors ->
        empty errors
        data |> equals (upcast expected)

[<Fact>]
let ``Nullable field args type definitions are considered nullable`` () =
    let root = Define.Object("Query", [ Define.Field("onlyField", StringType, "", [ Define.Input("onlyArg", Nullable IntType) ], fun _ () -> null) ])
    let schema = Schema(root)
    let query = """{ __type(name: "Query") {
      fields {
        args {
          name
          type {
            kind
            name
            ofType {
              kind
              name
              ofType {
                kind
                name
                ofType {
                  kind
                  name
                }
              }
            }
          }
        }
      }
    } }"""
    let result = sync <| Executor(schema).AsyncExecute(query, getMockInputContext)
    let expected =
      NameValueLookup.ofList [
        "__type", upcast NameValueLookup.ofList [
            "fields", upcast [
                box <| NameValueLookup.ofList [
                    "args", upcast [
                        box <| NameValueLookup.ofList [
                            "name", upcast "onlyArg"
                            "type", upcast NameValueLookup.ofList [
                                "kind", upcast "SCALAR"
                                "name", upcast "Int"
                                "ofType", null ]]]]]]]
    ensureDirect result <| fun data errors ->
        empty errors
        data |> equals (upcast expected)

[<Fact>]
let ``StructNullable field args type definitions are considered nullable`` () =
    let root = Define.Object("Query", [ Define.Field("onlyField", StringType, "", [ Define.Input("onlyArg", StructNullable IntType) ], fun _ () -> null) ])
    let schema = Schema(root)
    let query = """{ __type(name: "Query") {
      fields {
        args {
          name
          type {
            kind
            name
            ofType {
              kind
              name
              ofType {
                kind
                name
                ofType {
                  kind
                  name
                }
              }
            }
          }
        }
      }
    } }"""
    let result = sync <| Executor(schema).AsyncExecute(query, getMockInputContext)
    let expected =
      NameValueLookup.ofList [
        "__type", upcast NameValueLookup.ofList [
            "fields", upcast [
                box <| NameValueLookup.ofList [
                    "args", upcast [
                        box <| NameValueLookup.ofList [
                            "name", upcast "onlyArg"
                            "type", upcast NameValueLookup.ofList [
                                "kind", upcast "SCALAR"
                                "name", upcast "Int"
                                "ofType", null ]]]]]]]
    ensureDirect result <| fun data errors ->
        empty errors
        data |> equals (upcast expected)

[<Fact>]
let ``Introspection executes an introspection query`` () =
    let root = Define.Object("QueryRoot", [ Define.Field("onlyField", StringType) ])
    let schema = Schema(root)
    let (Patterns.Object raw) = root
    let result = sync <| Executor(schema).AsyncExecute(parse IntrospectionQuery.Definition, getMockInputContext, raw)
    let expected =
      NameValueLookup.ofList [
        "__schema", upcast NameValueLookup.ofList [
            "queryType", upcast NameValueLookup.ofList [
                    "name", upcast "QueryRoot"]
            "mutationType", null
            "subscriptionType", null
            "types", upcast [
                    box <| NameValueLookup.ofList [
                            "kind", upcast "SCALAR"
                            "name", upcast "Int"
                            "description", upcast "The `Int` scalar type represents non-fractional signed whole numeric values. Int can represent values between -(2^31) and 2^31 - 1."
                            "fields", null
                            "inputFields", null
                            "interfaces", null
                            "enumValues", null
                            "possibleTypes", null
                    ]
                    box <| NameValueLookup.ofList [
                            "kind", upcast "SCALAR"
                            "name", upcast "String"
                            "description", upcast "The `String` scalar type represents textual data, represented as UTF-8 character sequences. The `String` type is most often used by GraphQL to represent free-form human-readable text."
                            "fields", null
                            "inputFields", null
                            "interfaces", null
                            "enumValues", null
                            "possibleTypes", null
                    ]
                    box <| NameValueLookup.ofList [
                            "kind", upcast "SCALAR"
                            "name", upcast "Boolean"
                            "description", upcast "The `Boolean` scalar type represents `true` or `false`."
                            "fields", null
                            "inputFields", null
                            "interfaces", null
                            "enumValues", null
                            "possibleTypes", null
                    ]
                    box <| NameValueLookup.ofList [
                            "kind", upcast "SCALAR"
                            "name", upcast "Float"
                            "description", upcast "The `Float` scalar type represents signed double-precision fractional values as specified by [IEEE 754](http://en.wikipedia.org/wiki/IEEE_floating_point)."
                            "fields", null
                            "inputFields", null
                            "interfaces", null
                            "enumValues", null
                            "possibleTypes", null
                    ]
                    box <| NameValueLookup.ofList [
                            "kind", upcast "SCALAR"
                            "name", upcast "ID"
                            "description", upcast "The `ID` scalar type represents a unique identifier, often used to refetch an object or as key for a cache. The `ID` type appears in a JSON response as a String; however, it is not intended to be human-readable. When expected as an input type, any string (such as `\"4\"`) or integer (such as `4`) input value will be accepted as an ID."
                            "fields", null
                            "inputFields", null
                            "interfaces", null
                            "enumValues", null
                            "possibleTypes", null
                    ]
                    box <| NameValueLookup.ofList [
                            "kind", upcast "SCALAR"
                            "name", upcast "DateTimeOffset"
                            "description", upcast "The `DateTimeOffset` scalar type represents a Date value with Time component. The `DateTimeOffset` type appears in a JSON response as a String representation compatible with ISO-8601 format."
                            "fields", null
                            "inputFields", null
                            "interfaces", null
                            "enumValues", null
                            "possibleTypes", null
                    ]
                    box <| NameValueLookup.ofList [
                            "kind", upcast "SCALAR"
                            "name", upcast "DateOnly"
                            "description", upcast "The `DateOnly` scalar type represents a Date value without Time component. The `DateOnly` type appears in a JSON response as a `String` representation of full-date value as specified by [IETF 3339](https://www.ietf.org/rfc/rfc3339.txt)."
                            "fields", null
                            "inputFields", null
                            "interfaces", null
                            "enumValues", null
                            "possibleTypes", null
                    ]
                    box <| NameValueLookup.ofList [
                            "kind", upcast "SCALAR"
                            "name", upcast "TimeOnly"
                            "description", upcast "The `TimeOnly` scalar type represents a Time value without Date component. The `TimeOnly` type appears in a JSON response as a `String` representation of full-time value as specified by [IETF 3339](https://www.ietf.org/rfc/rfc3339.txt)."
                            "fields", null
                            "inputFields", null
                            "interfaces", null
                            "enumValues", null
                            "possibleTypes", null
                    ]
                    box <| NameValueLookup.ofList [
                            "kind", upcast "SCALAR"
                            "name", upcast "URI"
                            "description", upcast "The `URI` scalar type represents a string resource identifier compatible with URI standard. The `URI` type appears in a JSON response as a String."
                            "fields", null
                            "inputFields", null
                            "interfaces", null
                            "enumValues", null
                            "possibleTypes", null
                    ]
                    upcast NameValueLookup.ofList [
                         "kind", upcast "OBJECT"
                         "name", upcast "__Schema"
                         "description", upcast "A GraphQL Schema defines the capabilities of a GraphQL server. It exposes all available types and directives on the server, as well as the entry points for query, mutation, and subscription operations."
                         "fields", upcast [
                                 box <| NameValueLookup.ofList [
                                      "name", upcast "directives"
                                      "description", upcast "A list of all directives supported by this server."
                                      "args", upcast []
                                      "type", upcast NameValueLookup.ofList [
                                              "kind", upcast "NON_NULL"
                                              "name", null
                                              "ofType", upcast NameValueLookup.ofList [
                                                      "kind", upcast "LIST"
                                                      "name", null
                                                      "ofType", upcast NameValueLookup.ofList [
                                                              "kind", upcast "NON_NULL"
                                                              "name", null
                                                              "ofType", upcast NameValueLookup.ofList [
                                                                      "kind", upcast "OBJECT"
                                                                      "name", upcast "__Directive"
                                                                      "ofType", null
                                                              ]
                                                      ]
                                              ]
                                      ]
                                      "isDeprecated", upcast false
                                      "deprecationReason", null
                                 ]
                                 box <| NameValueLookup.ofList [
                                      "name", upcast "mutationType"
                                      "description", upcast "If this server supports mutation, the type that mutation operations will be rooted at."
                                      "args", upcast []
                                      "type", upcast NameValueLookup.ofList [
                                              "kind", upcast "OBJECT"
                                              "name", upcast "__Type"
                                              "ofType", null
                                      ]
                                      "isDeprecated", upcast false
                                      "deprecationReason", null
                                 ]
                                 box <| NameValueLookup.ofList [
                                      "name", upcast "queryType"
                                      "description", upcast "The type that query operations will be rooted at."
                                      "args", upcast []
                                      "type", upcast NameValueLookup.ofList [
                                              "kind", upcast "NON_NULL"
                                              "name", null
                                              "ofType", upcast NameValueLookup.ofList [
                                                      "kind", upcast "OBJECT"
                                                      "name", upcast "__Type"
                                                      "ofType", null
                                              ]
                                      ]
                                      "isDeprecated", upcast false
                                      "deprecationReason", null
                                 ]
                                 box <| NameValueLookup.ofList [
                                      "name", upcast "subscriptionType"
                                      "description", upcast "If this server support subscription, the type that subscription operations will be rooted at."
                                      "args", upcast []
                                      "type", upcast NameValueLookup.ofList [
                                              "kind", upcast "OBJECT"
                                              "name", upcast "__Type"
                                              "ofType", null
                                      ]
                                      "isDeprecated", upcast false
                                      "deprecationReason", null
                                 ]
                                 box <| NameValueLookup.ofList [
                                      "name", upcast "types"
                                      "description", upcast "A list of all types supported by this server."
                                      "args", upcast []
                                      "type", upcast NameValueLookup.ofList [
                                              "kind", upcast "NON_NULL"
                                              "name", null
                                              "ofType", upcast NameValueLookup.ofList [
                                                      "kind", upcast "LIST"
                                                      "name", null
                                                      "ofType", upcast NameValueLookup.ofList [
                                                              "kind", upcast "NON_NULL"
                                                              "name", null
                                                              "ofType", upcast NameValueLookup.ofList [
                                                                      "kind", upcast "OBJECT"
                                                                      "name", upcast "__Type"
                                                                      "ofType", null]]]]
                                      "isDeprecated", upcast false
                                      "deprecationReason", null];]
                         "inputFields", null
                         "interfaces", upcast []
                         "enumValues", null
                         "possibleTypes", null];
                    upcast NameValueLookup.ofList [
                         "kind", upcast "OBJECT"
                         "name", upcast "__Directive"
                         "description", upcast "A Directive provides a way to describe alternate runtime execution and type validation behavior in a GraphQL document. In some cases, you need to provide options to alter GraphQL’s execution behavior in ways field arguments will not suffice, such as conditionally including or skipping a field. Directives provide this by describing additional information to the executor."
                         "fields", upcast [
                                 box <| NameValueLookup.ofList [
                                      "name", upcast "args"
                                      "description", null
                                      "args", upcast []
                                      "type", upcast NameValueLookup.ofList [
                                              "kind", upcast "NON_NULL"
                                              "name", null
                                              "ofType", upcast NameValueLookup.ofList [
                                                      "kind", upcast "LIST"
                                                      "name", null
                                                      "ofType", upcast NameValueLookup.ofList [
                                                            "kind", upcast "NON_NULL"
                                                            "name", null
                                                            "ofType", upcast NameValueLookup.ofList [
                                                                "kind", upcast "OBJECT"
                                                                "name", upcast "__InputValue"
                                                                "ofType", null]]]]
                                      "isDeprecated", upcast false
                                      "deprecationReason", null];
                                 upcast NameValueLookup.ofList [
                                      "name", upcast "description"
                                      "description", null
                                      "args", upcast []
                                      "type", upcast NameValueLookup.ofList [
                                              "kind", upcast "SCALAR"
                                              "name", upcast "String"
                                              "ofType", null]
                                      "isDeprecated", upcast false
                                      "deprecationReason", null];
                                 upcast NameValueLookup.ofList [
                                      "name", upcast "isRepeatable"
                                      "description", null
                                      "args", upcast []
                                      "type", upcast NameValueLookup.ofList [
                                              "kind", upcast "NON_NULL"
                                              "name", null
                                              "ofType", upcast NameValueLookup.ofList [
                                                      "kind", upcast "SCALAR"
                                                      "name", upcast "Boolean"
                                                      "ofType", null]]
                                      "isDeprecated", upcast false
                                      "deprecationReason", null];
                                 upcast NameValueLookup.ofList [
                                      "name", upcast "locations"
                                      "description", null
                                      "args", upcast []
                                      "type", upcast NameValueLookup.ofList [
                                              "kind", upcast "NON_NULL"
                                              "name", null
                                              "ofType", upcast NameValueLookup.ofList [
                                                      "kind", upcast "LIST"
                                                      "name", null
                                                      "ofType", upcast NameValueLookup.ofList [
                                                              "kind", upcast "NON_NULL"
                                                              "name", null
                                                              "ofType", upcast NameValueLookup.ofList [
                                                                      "kind", upcast "ENUM"
                                                                      "name", upcast "__DirectiveLocation"
                                                                      "ofType", null]]]]
                                      "isDeprecated", upcast false
                                      "deprecationReason", null];
                                 upcast NameValueLookup.ofList [
                                      "name", upcast "name"
                                      "description", null
                                      "args", upcast []
                                      "type", upcast NameValueLookup.ofList [
                                              "kind", upcast "NON_NULL"
                                              "name", null
                                              "ofType", upcast NameValueLookup.ofList [
                                                      "kind", upcast "SCALAR"
                                                      "name", upcast "String"
                                                      "ofType", null]]
                                      "isDeprecated", upcast false
                                      "deprecationReason", null];
                                 upcast NameValueLookup.ofList [
                                      "name", upcast "onField"
                                      "description", null
                                      "args", upcast []
                                      "type", upcast NameValueLookup.ofList [
                                              "kind", upcast "NON_NULL"
                                              "name", null
                                              "ofType", upcast NameValueLookup.ofList [
                                                      "kind", upcast "SCALAR"
                                                      "name", upcast "Boolean"
                                                      "ofType", null]]
                                      "isDeprecated", upcast false
                                      "deprecationReason", null];
                                 upcast NameValueLookup.ofList [
                                      "name", upcast "onFragment"
                                      "description", null
                                      "args", upcast []
                                      "type", upcast NameValueLookup.ofList [
                                              "kind", upcast "NON_NULL"
                                              "name", null
                                              "ofType", upcast NameValueLookup.ofList [
                                                      "kind", upcast "SCALAR"
                                                      "name", upcast "Boolean"
                                                      "ofType", null]]
                                      "isDeprecated", upcast false
                                      "deprecationReason", null];
                                 upcast NameValueLookup.ofList [
                                      "name", upcast "onOperation"
                                      "description", null
                                      "args", upcast []
                                      "type", upcast NameValueLookup.ofList [
                                              "kind", upcast "NON_NULL"
                                              "name", null
                                              "ofType", upcast NameValueLookup.ofList [
                                                      "kind", upcast "SCALAR"
                                                      "name", upcast "Boolean"
                                                      "ofType", null]]
                                      "isDeprecated", upcast false
                                      "deprecationReason", null];]
                         "inputFields", null
                         "interfaces", upcast []
                         "enumValues", null
                         "possibleTypes", null];
                    upcast NameValueLookup.ofList [
                         "kind", upcast "OBJECT"
                         "name", upcast "__InputValue"
                         "description", upcast "Arguments provided to Fields or Directives and the input fields of an InputObject are represented as Input Values which describe their type and optionally a default value."
                         "fields", upcast [
                                 box <| NameValueLookup.ofList [
                                      "name", upcast "defaultValue"
                                      "description", null
                                      "args", upcast []
                                      "type", upcast NameValueLookup.ofList [
                                              "kind", upcast "SCALAR"
                                              "name", upcast "String"
                                              "ofType", null]
                                      "isDeprecated", upcast false
                                      "deprecationReason", null];
                                 upcast NameValueLookup.ofList [
                                      "name", upcast "description"
                                      "description", null
                                      "args", upcast []
                                      "type", upcast NameValueLookup.ofList [
                                              "kind", upcast "SCALAR"
                                              "name", upcast "String"
                                              "ofType", null]
                                      "isDeprecated", upcast false
                                      "deprecationReason", null];
                                 upcast NameValueLookup.ofList [
                                      "name", upcast "name"
                                      "description", null
                                      "args", upcast []
                                      "type", upcast NameValueLookup.ofList [
                                              "kind", upcast "NON_NULL"
                                              "name", null
                                              "ofType", upcast NameValueLookup.ofList [
                                                      "kind", upcast "SCALAR"
                                                      "name", upcast "String"
                                                      "ofType", null]]
                                      "isDeprecated", upcast false
                                      "deprecationReason", null];
                                 upcast NameValueLookup.ofList [
                                      "name", upcast "type"
                                      "description", null
                                      "args", upcast []
                                      "type", upcast NameValueLookup.ofList [
                                              "kind", upcast "NON_NULL"
                                              "name", null
                                              "ofType", upcast NameValueLookup.ofList [
                                                      "kind", upcast "OBJECT"
                                                      "name", upcast "__Type"
                                                      "ofType", null]]
                                      "isDeprecated", upcast false
                                      "deprecationReason", null];]
                         "inputFields", null
                         "interfaces", upcast []
                         "enumValues", null
                         "possibleTypes", null];
                    upcast NameValueLookup.ofList [
                         "kind", upcast "OBJECT"
                         "name", upcast "__Type"
                         "description", upcast "The fundamental unit of any GraphQL Schema is the type. There are many kinds of types in GraphQL as represented by the `__TypeKind` enum. Depending on the kind of a type, certain fields describe information about that type. Scalar types provide no information beyond a name and description, while Enum types provide their values. Object and Interface types provide the fields they describe. Abstract types, Union and Interface, provide the Object types possible at runtime. List and NonNull types compose other types."
                         "fields", upcast [
                                 box <| NameValueLookup.ofList [
                                      "name", upcast "description"
                                      "description", null
                                      "args", upcast []
                                      "type", upcast NameValueLookup.ofList [
                                              "kind", upcast "SCALAR"
                                              "name", upcast "String"
                                              "ofType", null]
                                      "isDeprecated", upcast false
                                      "deprecationReason", null];
                                 upcast NameValueLookup.ofList [
                                      "name", upcast "enumValues"
                                      "description", null
                                      "args", upcast [
                                              box <| NameValueLookup.ofList [
                                                   "name", upcast "includeDeprecated"
                                                   "description", null
                                                   "type", upcast NameValueLookup.ofList [
                                                     "kind", upcast "NON_NULL"
                                                     "name", null
                                                     "ofType", upcast NameValueLookup.ofList [
                                                         "kind", upcast "SCALAR"
                                                         "name", upcast "Boolean"
                                                         "ofType", null]]
                                                   "defaultValue", upcast "false"];]
                                      "type", upcast NameValueLookup.ofList [
                                              "kind", upcast "LIST"
                                              "name", null
                                              "ofType", upcast NameValueLookup.ofList [
                                                      "kind", upcast "NON_NULL"
                                                      "name", null
                                                      "ofType", upcast NameValueLookup.ofList [
                                                              "kind", upcast "OBJECT"
                                                              "name", upcast "__EnumValue"
                                                              "ofType", null]]]
                                      "isDeprecated", upcast false
                                      "deprecationReason", null];
                                 upcast NameValueLookup.ofList [
                                      "name", upcast "fields"
                                      "description", null
                                      "args", upcast [
                                              box <| NameValueLookup.ofList [
                                                   "name", upcast "includeDeprecated"
                                                   "description", null
                                                   "type", upcast NameValueLookup.ofList [
                                                     "kind", upcast "NON_NULL"
                                                     "name", null
                                                     "ofType", upcast NameValueLookup.ofList [
                                                         "kind", upcast "SCALAR"
                                                         "name", upcast "Boolean"
                                                         "ofType", null]]
                                                   "defaultValue", upcast "false"];]
                                      "type", upcast NameValueLookup.ofList [
                                              "kind", upcast "LIST"
                                              "name", null
                                              "ofType", upcast NameValueLookup.ofList [
                                                      "kind", upcast "NON_NULL"
                                                      "name", null
                                                      "ofType", upcast NameValueLookup.ofList [
                                                              "kind", upcast "OBJECT"
                                                              "name", upcast "__Field"
                                                              "ofType", null]]]
                                      "isDeprecated", upcast false
                                      "deprecationReason", null];
                                 upcast NameValueLookup.ofList [
                                      "name", upcast "inputFields"
                                      "description", null
                                      "args", upcast []
                                      "type", upcast NameValueLookup.ofList [
                                              "kind", upcast "LIST"
                                              "name", null
                                              "ofType", upcast NameValueLookup.ofList [
                                                      "kind", upcast "NON_NULL"
                                                      "name", null
                                                      "ofType", upcast NameValueLookup.ofList [
                                                              "kind", upcast "OBJECT"
                                                              "name", upcast "__InputValue"
                                                              "ofType", null]]]
                                      "isDeprecated", upcast false
                                      "deprecationReason", null];
                                 upcast NameValueLookup.ofList [
                                      "name", upcast "interfaces"
                                      "description", null
                                      "args", upcast []
                                      "type", upcast NameValueLookup.ofList [
                                              "kind", upcast "LIST"
                                              "name", null
                                              "ofType", upcast NameValueLookup.ofList [
                                                      "kind", upcast "NON_NULL"
                                                      "name", null
                                                      "ofType", upcast NameValueLookup.ofList [
                                                              "kind", upcast "OBJECT"
                                                              "name", upcast "__Type"
                                                              "ofType", null]]]
                                      "isDeprecated", upcast false
                                      "deprecationReason", null];
                                 upcast NameValueLookup.ofList [
                                      "name", upcast "kind"
                                      "description", null
                                      "args", upcast []
                                      "type", upcast NameValueLookup.ofList [
                                              "kind", upcast "NON_NULL"
                                              "name", null
                                              "ofType", upcast NameValueLookup.ofList [
                                                      "kind", upcast "ENUM"
                                                      "name", upcast "__TypeKind"
                                                      "ofType", null]]
                                      "isDeprecated", upcast false
                                      "deprecationReason", null];
                                 upcast NameValueLookup.ofList [
                                      "name", upcast "name"
                                      "description", null
                                      "args", upcast []
                                      "type", upcast NameValueLookup.ofList [
                                              "kind", upcast "SCALAR"
                                              "name", upcast "String"
                                              "ofType", null]
                                      "isDeprecated", upcast false
                                      "deprecationReason", null];
                                 upcast NameValueLookup.ofList [
                                      "name", upcast "ofType"
                                      "description", null
                                      "args", upcast []
                                      "type", upcast NameValueLookup.ofList [
                                              "kind", upcast "OBJECT"
                                              "name", upcast "__Type"
                                              "ofType", null]
                                      "isDeprecated", upcast false
                                      "deprecationReason", null];
                                 upcast NameValueLookup.ofList [
                                      "name", upcast "possibleTypes"
                                      "description", null
                                      "args", upcast []
                                      "type", upcast NameValueLookup.ofList [
                                              "kind", upcast "LIST"
                                              "name", null
                                              "ofType", upcast NameValueLookup.ofList [
                                                      "kind", upcast "NON_NULL"
                                                      "name", null
                                                      "ofType", upcast NameValueLookup.ofList [
                                                              "kind", upcast "OBJECT"
                                                              "name", upcast "__Type"
                                                              "ofType", null]]]
                                      "isDeprecated", upcast false
                                      "deprecationReason", null];]
                         "inputFields", null
                         "interfaces", upcast []
                         "enumValues", null
                         "possibleTypes", null];
                    upcast NameValueLookup.ofList [
                         "kind", upcast "OBJECT"
                         "name", upcast "__EnumValue"
                         "description", upcast "One possible value for a given Enum. Enum values are unique values, not a placeholder for a string or numeric value. However an Enum value is returned in a JSON response as a string."
                         "fields", upcast [
                                 box <| NameValueLookup.ofList [
                                      "name", upcast "deprecationReason"
                                      "description", null
                                      "args", upcast []
                                      "type", upcast NameValueLookup.ofList [
                                              "kind", upcast "SCALAR"
                                              "name", upcast "String"
                                              "ofType", null]
                                      "isDeprecated", upcast false
                                      "deprecationReason", null];
                                 upcast NameValueLookup.ofList [
                                      "name", upcast "description"
                                      "description", null
                                      "args", upcast []
                                      "type", upcast NameValueLookup.ofList [
                                              "kind", upcast "SCALAR"
                                              "name", upcast "String"
                                              "ofType", null]
                                      "isDeprecated", upcast false
                                      "deprecationReason", null];
                                 upcast NameValueLookup.ofList [
                                      "name", upcast "isDeprecated"
                                      "description", null
                                      "args", upcast []
                                      "type", upcast NameValueLookup.ofList [
                                              "kind", upcast "NON_NULL"
                                              "name", null
                                              "ofType", upcast NameValueLookup.ofList [
                                                      "kind", upcast "SCALAR"
                                                      "name", upcast "Boolean"
                                                      "ofType", null]]
                                      "isDeprecated", upcast false
                                      "deprecationReason", null];
                                 upcast NameValueLookup.ofList [
                                      "name", upcast "name"
                                      "description", null
                                      "args", upcast []
                                      "type", upcast NameValueLookup.ofList [
                                              "kind", upcast "NON_NULL"
                                              "name", null
                                              "ofType", upcast NameValueLookup.ofList [
                                                      "kind", upcast "SCALAR"
                                                      "name", upcast "String"
                                                      "ofType", null]]
                                      "isDeprecated", upcast false
                                      "deprecationReason", null];]
                         "inputFields", null
                         "interfaces", upcast []
                         "enumValues", null
                         "possibleTypes", null];
                    upcast NameValueLookup.ofList [
                         "kind", upcast "OBJECT"
                         "name", upcast "__Field"
                         "description", upcast "Object and Interface types are described by a list of Fields, each of which has a name, potentially a list of arguments, and a return type."
                         "fields", upcast [
                                 box <| NameValueLookup.ofList [
                                      "name", upcast "args"
                                      "description", null
                                      "args", upcast []
                                      "type", upcast NameValueLookup.ofList [
                                              "kind", upcast "NON_NULL"
                                              "name", null
                                              "ofType", upcast NameValueLookup.ofList [
                                                      "kind", upcast "LIST"
                                                      "name", null
                                                      "ofType", upcast NameValueLookup.ofList [
                                                              "kind", upcast "NON_NULL"
                                                              "name", null
                                                              "ofType", upcast NameValueLookup.ofList [
                                                                      "kind", upcast "OBJECT"
                                                                      "name", upcast "__InputValue"
                                                                      "ofType", upcast null]]]]
                                      "isDeprecated", upcast false
                                      "deprecationReason", null];
                                 upcast NameValueLookup.ofList [
                                      "name", upcast "deprecationReason"
                                      "description", null
                                      "args", upcast []
                                      "type", upcast NameValueLookup.ofList [
                                              "kind", upcast "SCALAR"
                                              "name", upcast "String"
                                              "ofType", null]
                                      "isDeprecated", upcast false
                                      "deprecationReason", null];
                                 upcast NameValueLookup.ofList [
                                      "name", upcast "description"
                                      "description", null
                                      "args", upcast []
                                      "type", upcast NameValueLookup.ofList [
                                              "kind", upcast "SCALAR"
                                              "name", upcast "String"
                                              "ofType", null]
                                      "isDeprecated", upcast false
                                      "deprecationReason", null];
                                 upcast NameValueLookup.ofList [
                                      "name", upcast "isDeprecated"
                                      "description", null
                                      "args", upcast []
                                      "type", upcast NameValueLookup.ofList [
                                              "kind", upcast "NON_NULL"
                                              "name", null
                                              "ofType", upcast NameValueLookup.ofList [
                                                      "kind", upcast "SCALAR"
                                                      "name", upcast "Boolean"
                                                      "ofType", null]]
                                      "isDeprecated", upcast false
                                      "deprecationReason", null];
                                 upcast NameValueLookup.ofList [
                                      "name", upcast "name"
                                      "description", null
                                      "args", upcast []
                                      "type", upcast NameValueLookup.ofList [
                                              "kind", upcast "NON_NULL"
                                              "name", null
                                              "ofType", upcast NameValueLookup.ofList [
                                                      "kind", upcast "SCALAR"
                                                      "name", upcast "String"
                                                      "ofType", null]]
                                      "isDeprecated", upcast false
                                      "deprecationReason", null];
                                 upcast NameValueLookup.ofList [
                                      "name", upcast "type"
                                      "description", null
                                      "args", upcast []
                                      "type", upcast NameValueLookup.ofList [
                                              "kind", upcast "NON_NULL"
                                              "name", null
                                              "ofType", upcast NameValueLookup.ofList [
                                                      "kind", upcast "OBJECT"
                                                      "name", upcast "__Type"
                                                      "ofType", null]]
                                      "isDeprecated", upcast false
                                      "deprecationReason", null];]
                         "inputFields", null
                         "interfaces", upcast []
                         "enumValues", null
                         "possibleTypes", null];
                    upcast NameValueLookup.ofList [
                         "kind", upcast "ENUM"
                         "name", upcast "__TypeKind"
                         "description", upcast "An enum describing what kind of type a given __Type is."
                         "fields", null
                         "inputFields", null
                         "interfaces", null
                         "enumValues", upcast [
                                 box <| NameValueLookup.ofList [
                                      "name", upcast "SCALAR"
                                      "description", upcast "Indicates this type is a scalar."
                                      "isDeprecated", upcast false
                                      "deprecationReason", null];
                                 upcast NameValueLookup.ofList [
                                      "name", upcast "OBJECT"
                                      "description", upcast "Indicates this type is an object. `fields` and `interfaces` are valid fields."
                                      "isDeprecated", upcast false
                                      "deprecationReason", null];
                                 upcast NameValueLookup.ofList [
                                      "name", upcast "INTERFACE"
                                      "description", upcast "Indicates this type is an interface. `fields` and `possibleTypes` are valid fields."
                                      "isDeprecated", upcast false
                                      "deprecationReason", null];
                                 upcast NameValueLookup.ofList [
                                      "name", upcast "UNION"
                                      "description", upcast "Indicates this type is a union. `possibleTypes` is a valid field."
                                      "isDeprecated", upcast false
                                      "deprecationReason", null];
                                 upcast NameValueLookup.ofList [
                                      "name", upcast "ENUM"
                                      "description", upcast "Indicates this type is an enum. `enumValues` is a valid field."
                                      "isDeprecated", upcast false
                                      "deprecationReason", null];
                                 upcast NameValueLookup.ofList [
                                      "name", upcast "INPUT_OBJECT"
                                      "description", upcast "Indicates this type is an input object. `inputFields` is a valid field."
                                      "isDeprecated", upcast false
                                      "deprecationReason", null];
                                 upcast NameValueLookup.ofList [
                                      "name", upcast "LIST"
                                      "description", upcast "Indicates this type is a list. `ofType` is a valid field."
                                      "isDeprecated", upcast false
                                      "deprecationReason", null];
                                 upcast NameValueLookup.ofList [
                                      "name", upcast "NON_NULL"
                                      "description", upcast "Indicates this type is a non-null. `ofType` is a valid field."
                                      "isDeprecated", upcast false
                                      "deprecationReason", null];]
                         "possibleTypes", null];
                    upcast NameValueLookup.ofList [
                         "kind", upcast "ENUM"
                         "name", upcast "__DirectiveLocation"
                         "description", upcast "A Directive can be adjacent to many parts of the GraphQL language, a __DirectiveLocation describes one such possible adjacencies."
                         "fields", null
                         "inputFields", null
                         "interfaces", null
                         "enumValues", upcast [
                                 box <| NameValueLookup.ofList [
                                      "name", upcast "QUERY"
                                      "description", upcast "Location adjacent to a query operation."
                                      "isDeprecated", upcast false
                                      "deprecationReason", null];
                                 upcast NameValueLookup.ofList [
                                      "name", upcast "MUTATION"
                                      "description", upcast "Location adjacent to a mutation operation."
                                      "isDeprecated", upcast false
                                      "deprecationReason", null];
                                 upcast NameValueLookup.ofList [
                                      "name", upcast "SUBSCRIPTION"
                                      "description", upcast "Location adjacent to a subscription operation."
                                      "isDeprecated", upcast false
                                      "deprecationReason", null];
                                 upcast NameValueLookup.ofList [
                                      "name", upcast "FIELD"
                                      "description", upcast "Location adjacent to a field."
                                      "isDeprecated", upcast false
                                      "deprecationReason", null];
                                 upcast NameValueLookup.ofList [
                                      "name", upcast "FRAGMENT_DEFINITION"
                                      "description", upcast "Location adjacent to a fragment definition."
                                      "isDeprecated", upcast false
                                      "deprecationReason", null];
                                 upcast NameValueLookup.ofList [
                                      "name", upcast "FRAGMENT_SPREAD"
                                      "description", upcast "Location adjacent to a fragment spread."
                                      "isDeprecated", upcast false
                                      "deprecationReason", null];
                                 upcast NameValueLookup.ofList [
                                      "name", upcast "INLINE_FRAGMENT"
                                      "description", upcast "Location adjacent to an inline fragment."
                                      "isDeprecated", upcast false
                                      "deprecationReason", null];
                                 upcast NameValueLookup.ofList [
                                      "name", upcast "SCHEMA"
                                      "description", upcast "Location adjacent to a schema IDL definition."
                                      "isDeprecated", upcast false
                                      "deprecationReason", null];
                                 upcast NameValueLookup.ofList [
                                      "name", upcast "SCALAR"
                                      "description", upcast "Location adjacent to a scalar IDL definition."
                                      "isDeprecated", upcast false
                                      "deprecationReason", null];
                                 upcast NameValueLookup.ofList [
                                      "name", upcast "OBJECT"
                                      "description", upcast "Location adjacent to an object IDL definition."
                                      "isDeprecated", upcast false
                                      "deprecationReason", null];
                                 upcast NameValueLookup.ofList [
                                      "name", upcast "FIELD_DEFINITION"
                                      "description", upcast "Location adjacent to a field IDL definition."
                                      "isDeprecated", upcast false
                                      "deprecationReason", null];
                                 upcast NameValueLookup.ofList [
                                      "name", upcast "ARGUMENT_DEFINITION"
                                      "description", upcast "Location adjacent to a field argument IDL definition."
                                      "isDeprecated", upcast false
                                      "deprecationReason", null];
                                 upcast NameValueLookup.ofList [
                                      "name", upcast "INTERFACE"
                                      "description", upcast "Location adjacent to an interface IDL definition."
                                      "isDeprecated", upcast false
                                      "deprecationReason", null];
                                 upcast NameValueLookup.ofList [
                                      "name", upcast "UNION"
                                      "description", upcast "Location adjacent to an union IDL definition."
                                      "isDeprecated", upcast false
                                      "deprecationReason", null];
                                 upcast NameValueLookup.ofList [
                                      "name", upcast "ENUM"
                                      "description", upcast "Location adjacent to an enum IDL definition."
                                      "isDeprecated", upcast false
                                      "deprecationReason", null];
                                 upcast NameValueLookup.ofList [
                                      "name", upcast "ENUM_VALUE"
                                      "description", upcast "Location adjacent to an enum value definition."
                                      "isDeprecated", upcast false
                                      "deprecationReason", null];
                                 upcast NameValueLookup.ofList [
                                      "name", upcast "INPUT_OBJECT"
                                      "description", upcast "Location adjacent to an input object IDL definition."
                                      "isDeprecated", upcast false
                                      "deprecationReason", null];
                                 upcast NameValueLookup.ofList [
                                      "name", upcast "INPUT_FIELD_DEFINITION"
                                      "description", upcast "Location adjacent to an input object field IDL definition."
                                      "isDeprecated", upcast false
                                      "deprecationReason", null];]
                         "possibleTypes", null];
                    upcast NameValueLookup.ofList [
                        "kind", upcast "OBJECT"
                        "name", upcast "QueryRoot"
                        "description", null
                        "fields", upcast [
                            box <| NameValueLookup.ofList [
                                "name", upcast "onlyField"
                                "description", null
                                "args", upcast []
                                "type", upcast NameValueLookup.ofList [
                                    "kind", upcast "NON_NULL"
                                    "name", null
                                    "ofType", upcast NameValueLookup.ofList [
                                        "kind", upcast "SCALAR"
                                        "name", upcast "String"
                                        "ofType", null]]
                                "isDeprecated", upcast false
                                "deprecationReason", null];]
                        "inputFields", null
                        "interfaces", upcast []
                        "enumValues", null
                        "possibleTypes", null];]
            "directives", upcast [
                    box <| NameValueLookup.ofList [
                         "name", upcast "include"
                         "description", upcast "Directs the executor to include this field or fragment only when the `if` argument is true."
                         "isRepeatable", upcast false
                         "locations", upcast [
                                 box <| "FIELD";
                                 upcast "FRAGMENT_SPREAD";
                                 upcast "INLINE_FRAGMENT";]
                         "args", upcast [
                                 box <| NameValueLookup.ofList [
                                      "name", upcast "if"
                                      "description", upcast "Included when true."
                                      "type", upcast NameValueLookup.ofList [
                                              "kind", upcast "NON_NULL"
                                              "name", null
                                              "ofType", upcast NameValueLookup.ofList [
                                                      "kind", upcast "SCALAR"
                                                      "name", upcast "Boolean"
                                                      "ofType", null]]
                                      "defaultValue", null];]];
                    upcast NameValueLookup.ofList [
                         "name", upcast "skip"
                         "description", upcast "Directs the executor to skip this field or fragment when the `if` argument is true."
                         "isRepeatable", upcast false
                         "locations", upcast [
                                 box <| "FIELD";
                                 upcast "FRAGMENT_SPREAD";
                                 upcast "INLINE_FRAGMENT";]
                         "args", upcast [
                                 box <| NameValueLookup.ofList [
                                      "name", upcast "if"
                                      "description", upcast "Skipped when true."
                                      "type", upcast NameValueLookup.ofList [
                                              "kind", upcast "NON_NULL"
                                              "name", null
                                              "ofType", upcast NameValueLookup.ofList [
                                                      "kind", upcast "SCALAR"
                                                      "name", upcast "Boolean"
                                                      "ofType", null]]
                                      "defaultValue", null];]];
                    upcast NameValueLookup.ofList [
                        "name", upcast "defer"
                        "description", upcast "Defers the resolution of this field or fragment"
                        "isRepeatable", upcast false
                        "locations", upcast [
                            box <| "FIELD";
                            upcast "FRAGMENT_SPREAD";
                            upcast "INLINE_FRAGMENT";]
                        "args", upcast [
                            box <| NameValueLookup.ofList [
                                "name", upcast "if"
                                "description", upcast "Deferred or streamed only when true."
                                "type", upcast NameValueLookup.ofList [
                                    "kind", upcast "NON_NULL"
                                    "name", null
                                    "ofType", upcast NameValueLookup.ofList [
                                        "kind", upcast "SCALAR"
                                        "name", upcast "Boolean"
                                        "ofType", null]]
                                "defaultValue", upcast "true"]
                            upcast NameValueLookup.ofList [
                                "name", upcast "label"
                                "description", upcast "An optional label identifying the deferred or streamed payload."
                                "type", upcast NameValueLookup.ofList [
                                    "kind", upcast "SCALAR"
                                    "name", upcast "String"
                                    "ofType", null]
                                "defaultValue", null]]]
                    upcast NameValueLookup.ofList [
                        "name", upcast "stream"
                        "description", upcast "Streams the resolution of this field or fragment"
                        "isRepeatable", upcast false
                        "locations", upcast [ box <| "FIELD"; ]
                        "args", upcast [
                            box <| NameValueLookup.ofList [
                                "name", upcast "if"
                                "description", upcast "Deferred or streamed only when true."
                                "type", upcast NameValueLookup.ofList [
                                    "kind", upcast "NON_NULL"
                                    "name", null
                                    "ofType", upcast NameValueLookup.ofList [
                                        "kind", upcast "SCALAR"
                                        "name", upcast "Boolean"
                                        "ofType", null]]
                                "defaultValue", upcast "true"]
                            upcast NameValueLookup.ofList [
                                "name", upcast "label"
                                "description", upcast "An optional label identifying the deferred or streamed payload."
                                "type", upcast NameValueLookup.ofList [
                                    "kind", upcast "SCALAR"
                                    "name", upcast "String"
                                    "ofType", null]
                                "defaultValue", null]
                            upcast NameValueLookup.ofList [
                                "name", upcast "initialCount"
                                "description", upcast "The number of list items delivered with the initial payload; the rest is streamed."
                                "type", upcast NameValueLookup.ofList [
                                    "kind", upcast "SCALAR"
                                    "name", upcast "Int"
                                    "ofType", null]
                                "defaultValue", upcast "0"]]]
                    upcast NameValueLookup.ofList [
                        "name", upcast "live"
                        "description", upcast "Subscribes for live updates of this field or fragment"
                        "isRepeatable", upcast false
                        "locations", upcast [
                            box <| "FIELD";
                            upcast "FRAGMENT_DEFINITION";
                            upcast "FRAGMENT_SPREAD";
                            upcast "INLINE_FRAGMENT";]
                        "args", upcast []]]]]
    ensureDirect result <| fun data errors ->
        empty errors
        data |> equals (upcast expected)

[<Fact>]
let ``Introspection tells which directives are repeatable`` () =
    let root = Define.Object("Query", [ Define.Field("onlyField", StringType, "The only field", [], fun _ _ -> "Only value") ])
    let tagDirective : DirectiveDef =
        { Name = "tag"; Description = ValueNone; IsRepeatable = true; Locations = DirectiveLocation.FIELD; Args = [||] }
    let config = { SchemaConfig.Default with Directives = tagDirective :: SchemaConfig.Default.Directives }
    let schema = Schema(root, config = config)

    let result = sync <| Executor(schema).AsyncExecute("{ __schema { directives { name isRepeatable } } }", getMockInputContext)

    let directive (name : string) (isRepeatable : bool) =
        box <| NameValueLookup.ofList [ "name", upcast name; "isRepeatable", upcast isRepeatable ]
    let expected =
        NameValueLookup.ofList [
            "__schema", upcast NameValueLookup.ofList [
                "directives", upcast [
                    directive "tag" true
                    directive "include" false
                    directive "skip" false
                    directive "defer" false
                    directive "stream" false
                    directive "live" false
                ]
            ]
        ]
    ensureDirect result <| fun data errors ->
        empty errors
        data |> equals (upcast expected)

[<Fact>]
let ``Defer and stream directives expose the spec arguments`` () =
    let root = Define.Object("Query", [ Define.Field("onlyField", StringType, "The only field", [], fun _ _ -> "Only value") ])
    let schema = Schema(root)
    let query = """{
      __schema {
        directives {
          name
          args {
            name
            defaultValue
            type {
              kind
              name
              ofType {
                kind
                name
              }
            }
          }
        }
      }
    }"""
    let scalar name = NameValueLookup.ofList [ "kind", upcast "SCALAR"; "name", upcast name; "ofType", null ]
    let nonNull name =
        NameValueLookup.ofList [
            "kind", upcast "NON_NULL"
            "name", null
            "ofType", upcast NameValueLookup.ofList [ "kind", upcast "SCALAR"; "name", upcast name ]
        ]
    let arg name (defaultValue : objnull) typeRef =
        NameValueLookup.ofList [ "name", upcast name; "defaultValue", defaultValue; "type", upcast typeRef ]
    let result = sync <| Executor(schema).AsyncExecute(query, getMockInputContext)
    ensureDirect result <| fun data errors ->
        empty errors
        let directives =
            ((data["__schema"] :?> System.Collections.Generic.IDictionary<string, obj>)["directives"] :?> System.Collections.IEnumerable)
            |> Seq.cast<System.Collections.Generic.IDictionary<string, obj>>
            |> Seq.map (fun directive -> string directive["name"], directive["args"])
            |> Map.ofSeq
        // An argument with a default value keeps its type, so `if` is `Boolean! = true` and `initialCount` is `Int = 0`
        NameValueLookup.ofList [ "args", directives["defer"] ]
        |> equals (NameValueLookup.ofList [ "args", upcast [ arg "if" (box "true") (nonNull "Boolean"); arg "label" null (scalar "String") ] ])
        NameValueLookup.ofList [ "args", directives["stream"] ]
        |> equals (
            NameValueLookup.ofList [
                "args",
                upcast [
                    arg "if" (box "true") (nonNull "Boolean")
                    arg "label" null (scalar "String")
                    arg "initialCount" (box "0") (scalar "Int")
                ]
            ]
        )

[<Fact>]
let ``Custom input types are published as scalars, as an input object must have fields`` () =
    let itemType = Define.Object<FilteredItem> ("FilteredItem", [ Define.Field ("name", StringType, fun _ (item : FilteredItem) -> item.Name) ])

    let queryType =
        Define.Object<unit> (
            "Query",
            [
                Define.Field ("items", ListOf itemType, fun _ () -> Seq.singleton { FilteredItem.Name = "first" })
                Define.Field ("size", IntType, "", [ Define.Input ("file", FileType) ], fun _ () -> 0)
            ]
        )

    let executor =
        Executor (Schema queryType, [ Define.ObjectListFilterMiddleware<unit, FilteredItem> () ])

    let query = """{
      file: __type(name: "File") { kind inputFields { name } }
      filter: __type(name: "ObjectListFilter") { kind inputFields { name } }
    }"""

    let scalar = NameValueLookup.ofList [ "kind", upcast "SCALAR"; "inputFields", null ]
    let expected = NameValueLookup.ofList [ "file", upcast scalar; "filter", upcast scalar ]
    let result = sync <| executor.AsyncExecute (query, getMockInputContext)

    ensureDirect result
    <| fun data errors ->
        empty errors
        data |> equals (upcast expected)
