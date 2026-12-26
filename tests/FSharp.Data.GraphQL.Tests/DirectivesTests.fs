// The MIT License (MIT)
// Copyright (c) 2016 Bazinga Technologies Inc

module FSharp.Data.GraphQL.Tests.DirectivesTests

open System
open System.Collections.Immutable
open System.Text.Json
open Xunit
open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Ast
open FSharp.Data.GraphQL.Types
open FSharp.Data.GraphQL.Parser
open FSharp.Data.GraphQL.Shared

type Data = { A: string; B: string }
let data = { A = "a"; B = "b" }

let schema =
    Schema(Define.Object("TestType", [ Define.AutoField("a", StringType); Define.AutoField("b", StringType) ])) :> Schema<Data>

let private execAndCompare query expected =
    let result = sync <| Executor(schema).AsyncExecute(parse query, getMockInputContext, data)
    ensureDirect result <| fun data errors ->
        empty errors
        data |> equals (upcast expected)

[<Fact>]
let ``Execute works without directives``() =
    execAndCompare "{ a, b }" (NameValueLookup.ofList [("a", "a" :> obj); ("b", upcast "b")])

// SCALARS

[<Fact>]
let ``Execute with include works on scalars: if true, includes scalar``() =
    execAndCompare "{ a, b @include(if: true) }" (NameValueLookup.ofList [("a", "a" :> obj); ("b", upcast "b")])

[<Fact>]
let ``Execute with include works on scalars: if false, excludes scalar``() =
    execAndCompare "{ a, b @include(if: false) }" (NameValueLookup.ofList [("a", "a" :> obj)])

[<Fact>]
let ``Execute with skip works on scalars: if false, includes scalar``() =
    execAndCompare "{ a, b @skip(if: false) }" (NameValueLookup.ofList [("a", "a" :> obj); ("b", upcast "b")])

[<Fact>]
let ``Execute with skip works on scalars: if true, excludes scalar``() =
    execAndCompare "{ a, b @skip(if: true) }" (NameValueLookup.ofList [("a", "a" :> obj)])

// FRAGMENT SPREADS

[<Fact>]
let ``Execute with include works on fragment spreads: if true, includes fragment spread``() =
    execAndCompare
        """query Q {
          a
          ...Frag @include(if: true)
        }
        fragment Frag on TestType {
          b
        }"""
        (NameValueLookup.ofList [("a", "a" :> obj); ("b", upcast "b")])

[<Fact>]
let ``Execute with include works on fragment spreads: if false, excludes fragment spread``() =
    execAndCompare
        """query Q {
          a
          ...Frag @include(if: false)
        }
        fragment Frag on TestType {
          b
        }"""
        (NameValueLookup.ofList [("a", "a" :> obj)])

[<Fact>]
let ``Execute with skip works on fragment spreads: if false, includes fragment spread``() =
    execAndCompare
        """query Q {
          a
          ...Frag @skip(if: false)
        }
        fragment Frag on TestType {
          b
        }"""
        (NameValueLookup.ofList [("a", "a" :> obj); ("b", upcast "b")])

[<Fact>]
let ``Execute with skip works on fragment spreads: if true, excludes fragment spread``() =
    execAndCompare
        """query Q {
          a
          ...Frag @skip(if: true)
        }
        fragment Frag on TestType {
          b
        }"""
        (NameValueLookup.ofList [("a", "a" :> obj)])

// INLINE FRAGMENTS

[<Fact>]
let ``Execute with include works on inline fragments: if true, includes inline fragment``() =
    execAndCompare
        """query Q {
          a
          ... on TestType @include(if: true) {
            b
          }
        }"""
        (NameValueLookup.ofList [("a", "a" :> obj); ("b", upcast "b")])

[<Fact>]
let ``Execute with include works on inline fragments: if false, excludes inline fragment``() =
    execAndCompare
        """query Q {
          a
          ... on TestType @include(if: false) {
            b
          }
        }"""
        (NameValueLookup.ofList [("a", "a" :> obj)])

[<Fact>]
let ``Execute with skip works on inline fragments: if false, includes inline fragment``() =
    execAndCompare
        """query Q {
          a
          ... on TestType @skip(if: false) {
            b
          }
        }"""
        (NameValueLookup.ofList [("a", "a" :> obj); ("b", upcast "b")])

[<Fact>]
let ``Execute with skip works on inline fragments: if true, excludes inline fragment``() =
    execAndCompare
        """query Q {
          a
          ... on TestType @skip(if: true) {
            b
          }
        }"""
        (NameValueLookup.ofList [("a", "a" :> obj)])

// TYPES THAT ONLY ARGUMENTS OF DIRECTIVES USE

type Filter = { Name : string }

type FilterSet = { Filters : Filter list }

let private filterType () = Define.InputObject<Filter> ("Filter", [ Define.Input ("name", StringType) ])

let private tagDirective (argument : InputFieldDef) : DirectiveDef =
    { Name = "tag"
      Description = ValueNone
      IsRepeatable = false
      Locations = DirectiveLocation.FIELD
      Args = [| argument |] }

let private schemaWithDirectiveDef (directive : DirectiveDef) (types : NamedDef list) (fields : FieldDef<Data> list) =
    let config =
        { SchemaConfig.Default with
            Directives = directive :: SchemaConfig.Default.Directives
            Types = types }
    Schema<Data> (Define.Object<Data> ("TestType", fields), config = config)

let private schemaWithDirective (argument : InputFieldDef) = schemaWithDirectiveDef (tagDirective argument)

let private fieldA = Define.Field ("a", StringType, fun _ (d : Data) -> d.A)

let private typeNames (schema : Schema<Data>) = (schema :> ISchema).Introspected.Types |> Array.map _.Name

let private execute (schema : Schema<Data>) (query : string) (expected : (string * obj) list) =
    let result = sync <| Executor(schema).AsyncExecute (parse query, getMockInputContext, data)
    ensureDirect result <| fun data errors ->
        empty errors
        data |> equals (upcast NameValueLookup.ofList expected)

let private coerce (argument : InputFieldDef) (literal : InputValue) =
    match argument.ExecuteInput getMockInputContext literal ImmutableDictionary.Empty with
    | Ok value -> value
    | Error errors -> failwithf "%A" errors

/// An argument of each kind of type, the name of the type, a literal of the argument and the value that it is coerced to
let private argumentOfKind (kind : string) =
    let filterLiteral = ObjectValue (Map.ofList [ "name", StringValue "x" ])
    match kind with
    | "input object" ->
        struct (Define.Input ("value", filterType ()), "Filter", "{ name: \"x\" }", filterLiteral, box { Name = "x" })
    | "list of input objects" ->
        struct (Define.Input ("value", ListOf (filterType ())),
                "Filter",
                "[{ name: \"x\" }]",
                ListValue [ filterLiteral ],
                box [ { Name = "x" } ])
    | "nested list of input objects" ->
        struct (Define.Input ("value", ListOf (ListOf (filterType ()))),
                "Filter",
                "[[{ name: \"x\" }]]",
                ListValue [ ListValue [ filterLiteral ] ],
                box [ [ { Name = "x" } ] ])
    | "enum" ->
        let color = Define.Enum<int> ("Color", [ Define.EnumValue ("RED", 1) ])
        struct (Define.Input ("value", color), "Color", "RED", EnumValue "RED", box 1)
    | "custom scalar" ->
        let code =
            Define.Scalar<string> (
                "Code",
                (function
                 | InlineConstant (StringValue value) -> (Ok value : Result<string, string>)
                 | _ -> Error "A code is a string"
                ),
                (fun (value : obj) -> Some (string value))
            )
        struct (Define.Input ("value", code), "Code", "\"x\"", StringValue "x", box "x")
    | other -> failwithf "Unknown kind of argument: %s" other

[<Theory>]
[<InlineData "input object">]
[<InlineData "list of input objects">]
[<InlineData "nested list of input objects">]
[<InlineData "enum">]
[<InlineData "custom scalar">]
let ``Schema has and compiles a type that only an argument of a directive uses`` (kind : string) =
    let struct (argument, typeName, literal, ast, expected) = argumentOfKind kind
    let schema = schemaWithDirective argument [] [ fieldA ]
    Assert.Contains (typeName, typeNames schema)
    execute schema $"{{ a @tag(value: %s{literal}) }}" [ "a", box "a" ]
    Assert.Equal (expected, coerce argument ast)

[<Fact>]
let ``Schema has and compiles an input object nested in the one of an argument of a directive`` () =
    let filterSetType =
        Define.InputObject<FilterSet> ("FilterSet", [ Define.Input ("filters", ListOf (filterType ())) ])
    let argument = Define.Input ("value", filterSetType)
    let schema = schemaWithDirective argument [] [ fieldA ]
    Assert.Contains ("FilterSet", typeNames schema)
    Assert.Contains ("Filter", typeNames schema)
    execute schema "{ a @tag(value: { filters: [{ name: \"x\" }] }) }" [ "a", box "a" ]
    let literal =
        ObjectValue (Map.ofList [ "filters", ListValue [ ObjectValue (Map.ofList [ "name", StringValue "x" ]) ] ])
    Assert.Equal (box { Filters = [ { Name = "x" } ] }, coerce argument literal)

[<Theory>]
[<InlineData true>]
[<InlineData false>]
let ``Schema compiles a type of an argument of a directive that a field or the config also has`` (listed : bool) =
    let filter = filterType ()
    let argument = Define.Input ("value", filter)
    let fieldB =
        Define.Field (
            "b",
            StringType,
            "",
            [ Define.Input ("filter", filter) ],
            fun ctx (_ : Data) -> (ctx.Arg<Filter> "filter").Name
        )
    let types : NamedDef list = if listed then [ filter ] else []
    let schema = schemaWithDirective argument types [ fieldA; fieldB ]
    Assert.Single (typeNames schema, (fun name -> name = "Filter")) |> ignore
    execute schema "{ a @tag(value: { name: \"x\" }), b(filter: { name: \"y\" }) }" [ "a", box "a"; "b", box "y" ]
    Assert.Equal (box { Name = "x" }, coerce argument (ObjectValue (Map.ofList [ "name", StringValue "x" ])))


[<Fact>]
let ``Schema compiles an input object that only nested lists of arguments of fields use`` () =
    let field =
        Define.Field (
            "b",
            StringType,
            "",
            [ Define.Input ("filters", ListOf (ListOf (filterType ()))) ],
            fun ctx (_ : Data) -> (ctx.Arg<Filter seq list> "filters" |> List.head |> Seq.head).Name
        )
    let schema = schemaWithDirective (Define.Input ("value", StringType)) [] [ field ]
    let executor = Executor (schema)
    for query, variables in
        [ "query ($filters: [[Filter!]!]!) { b(filters: $filters) }",
          ImmutableDictionary<string, JsonElement>.Empty.Add ("filters", JsonDocument.Parse("[[{ \"name\": \"x\" }]]").RootElement)
          "{ b(filters: [[{ name: \"x\" }]]) }", ImmutableDictionary<string, JsonElement>.Empty ] do
        let result = sync <| executor.AsyncExecute (parse query, getMockInputContext, data, variables = variables)
        ensureDirect result <| fun data errors ->
            empty errors
            data |> equals (upcast NameValueLookup.ofList [ "b", box "x" ])


type Holder = { Filters : Filter seq seq }

[<Fact>]
let ``Schema compiles an input object that the config lists before the one that has nested lists of it`` () =
    let filter = filterType ()
    let holderType = Define.InputObject<Holder> ("Holder", [ Define.Input ("filters", ListOf (ListOf filter)) ])
    let schema = schemaWithDirective (Define.Input ("value", holderType)) [ filter; holderType ] [ fieldA ]
    // An executor compiles the schema. Coercing a value compiles the lists that it goes through, so only a look before
    // that tells that the compilation of the schema reached the input object
    Executor (schema) |> ignore
    Assert.NotNull (box filter.ExecuteInput)
    execute schema "{ a @tag(value: { filters: [[{ name: \"x\" }]] }) }" [ "a", box "a" ]

// REPEATABLE DIRECTIVES

[<Fact>]
let ``Execute gives a resolver each use of a repeatable directive in the order of the document`` () =
    let directive = { tagDirective (Define.Input ("value", StringType)) with IsRepeatable = true }
    let tagsField =
        Define.Field (
            "a",
            StringType,
            fun ctx (_ : Data) ->
                ctx.ExecutionInfo.Ast.Directives
                |> Seq.map (fun directive ->
                    match directive.Arguments with
                    | [ { Value = StringValue value } ] -> $"%s{directive.Name}=%s{value}"
                    | arguments -> failwith $"Unexpected arguments of directive '%s{directive.Name}': %A{arguments}"
                )
                |> String.concat ", "
        )
    let schema = schemaWithDirectiveDef directive [] [ tagsField ]
    execute schema "{ a @tag(value: \"x\") @tag(value: \"y\") }" [ "a", box "tag=x, tag=y" ]
