module FSharp.Data.GraphQL.Tests.MiddlewareTests

open System
open System.Linq
open System.Collections.Concurrent
open System.Collections.Generic
open System.Collections.Immutable
open System.Text.Json
open Xunit
open FSharp
open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Types
open FSharp.Data.GraphQL.Server.Middleware
open FSharp.Data.GraphQL.Parser
open FSharp.Data.GraphQL.Ast

#nowarn "40"

type Root = { clientId : int }

type GuidId = ValueObjectId of Guid

let private parseGuidId (value : string) =
    match Guid.TryParse value with
    | true, guid -> Ok (ValueObjectId guid)
    | false, _ ->
        Error [
            {
                new IGQLError with
                    member _.Message = $"Cannot coerce '{value}' to GuidID"
            }
        ]

let private guidIdToString (ValueObjectId guidId) = guidId.ToString "D"

let ValueObjectType =
    Define.WrappedScalar (
        name = "ValueObject",
        coerceInput =
            (function
            | InputParameterValue.Variable value when value.ValueKind = JsonValueKind.String -> parseGuidId (value.GetString ())
            | InputParameterValue.InlineConstant (StringValue value) -> parseGuidId value
            | _ ->
                Error [
                    {
                        new IGQLError with
                            member _.Message = "ValueObject must be provided as string"
                    }
                ]),
        coerceOutput =
            (function
            | :? GuidId as guid -> guidIdToString guid |> Some
            | _ -> None)
    )

type Subject =
    | A of A
    | B of B

and A = {
    Id : int
    Value : string
    GuidValue : Guid
    ValueObject : GuidId
    Subjects : int list
}

and B = {
    Id : int
    Value : string
    GuidValue : Guid
    ValueObject : GuidId
    Subjects : int list
}

type Complex = {
    Id : int
    Name : string
    Discriminator : string
    Communities : int list
    Buildings : int list
}
and Building = { Id : int; Name : string; Discriminator : string }
and Community = { Id : int; Name : string; Discriminator : string }

type Property =
    | Complex of Complex
    | Building of Building
    | Community of Community

let private getFilterMiddlewares (reportToMetadata : bool voption) =
    match reportToMetadata with
    | ValueSome reportToMetadata -> [
        Define.ObjectListFilterMiddleware<A, Subject option>(reportToMetadata)
        Define.ObjectListFilterMiddleware<B, Subject option>(reportToMetadata)
      ]
    | ValueNone -> [
        Define.ObjectListFilterMiddleware<A, Subject option>()
        Define.ObjectListFilterMiddleware<B, Subject option>()
      ]

let getExecutor (expectedFilter : ObjectListFilter voption) (reportToMetadata : bool voption) =
    let a1 : A = {
        Id = 1
        Value = "A1"
        GuidValue = Guid.Parse "11111111-1111-1111-1111-111111111111"
        ValueObject = ValueObjectId (Guid.Parse "11111111-1111-1111-1111-111111111111")
        Subjects = [ 2; 6 ]
    }
    let a2 : A = {
        Id = 2
        Value = "A2"
        GuidValue = Guid.Parse "22222222-2222-2222-2222-222222222222"
        ValueObject = ValueObjectId (Guid.Parse "22222222-2222-2222-2222-222222222222")
        Subjects = [ 1; 3; 5 ]
    }
    let a3 : A = {
        Id = 3
        Value = "A3"
        GuidValue = Guid.Parse "33333333-3333-3333-3333-333333333333"
        ValueObject = ValueObjectId (Guid.Parse "33333333-3333-3333-3333-333333333333")
        Subjects = [ 1; 2; 4 ]
    }
    let b1 = {
        Id = 4
        Value = "1000"
        GuidValue = Guid.Parse "44444444-4444-4444-4444-444444444444"
        ValueObject = ValueObjectId (Guid.Parse "44444444-4444-4444-4444-444444444444")
        Subjects = [ 1; 5 ]
    }
    let b2 = {
        Id = 5
        Value = "2000"
        GuidValue = Guid.Parse "55555555-5555-5555-5555-555555555555"
        ValueObject = ValueObjectId (Guid.Parse "55555555-5555-5555-5555-555555555555")
        Subjects = [ 3; 4; 6 ]
    }
    let b3 = {
        Id = 6
        Value = "3000"
        GuidValue = Guid.Parse "66666666-6666-6666-6666-666666666666"
        ValueObject = ValueObjectId (Guid.Parse "66666666-6666-6666-6666-666666666666")
        Subjects = [ 1; 3; 5 ]
    }
    let al = [ a1; a2; a3 ]
    let bl = [ b1; b2; b3 ]
    let p1 =
        Complex {
            Id = 1
            Name = "Complex 1"
            Discriminator = "Complex"
            Communities = [ 5 ]
            Buildings = [ 3 ]
        }
    let p2 =
        Complex {
            Id = 2
            Name = "Complex 2"
            Discriminator = "Complex"
            Communities = [ 6 ]
            Buildings = [ 4 ]
        }
    let p3 = Building { Id = 3; Name = "Building 1"; Discriminator = "Building" }
    let p4 = Building { Id = 4; Name = "Building 2"; Discriminator = "Building" }
    let p5 = Community { Id = 5; Name = "Community 1"; Discriminator = "Community" }
    let p6 = Community { Id = 6; Name = "Community 2"; Discriminator = "Community" }
    let pl = [ p1; p2; p3; p4; p5; p6 ]
    let getA id = al |> List.tryFind (fun a -> a.Id = id)
    let getB id = bl |> List.tryFind (fun b -> b.Id = id)
    let subjects = (al |> List.map A) @ (bl |> List.map B)
    let getSubject id =
        let matchesId id =
            function
            | A a -> a.Id = id
            | B b -> b.Id = id
        subjects |> List.tryFind (matchesId id)
    let rec SubjectType =
        Define.Union (
            name = "Subject",
            options = [ AType; BType ],
            resolveValue =
                (fun u ->
                    match u with
                    | A a -> box a
                    | B b -> box b),
            resolveType =
                (fun u ->
                    match u with
                    | A _ -> upcast AType
                    | B _ -> upcast BType)
        )
    and AType =
        DefineRec.Object<A>(
            name = "A",
            isTypeOf = (fun o -> o :? A),
            fieldsFn =
                fun () -> [
                    Define.Field ("id", IntType, resolve = (fun _ a -> a.Id))
                    Define.Field ("value", StringType, resolve = (fun _ a -> a.Value))
                    Define.Field ("guidValue", GuidType, resolve = (fun _ a -> a.GuidValue))
                    Define.Field ("valueObject", ValueObjectType, resolve = (fun _ a -> a.ValueObject))
                    Define
                        .Field(
                            "subjects",
                            Nullable (ListOf (Nullable SubjectType)),
                            resolve =
                                fun ctx (a : A) ->
                                    expectedFilter
                                    |> ValueOption.iter (fun _ -> equals expectedFilter ctx.Filter)
                                    a.Subjects |> List.map getSubject |> List.toSeq |> Some
                        )
                        .WithQueryWeight(1.0)
                ]
        )
    and BType =
        DefineRec.Object<B>(
            name = "B",
            isTypeOf = (fun o -> o :? B),
            fieldsFn =
                fun () -> [
                    Define.Field ("id", IntType, resolve = (fun _ b -> b.Id))
                    Define.Field ("value", StringType, resolve = (fun _ b -> b.Value))
                    Define.Field ("guidValue", GuidType, resolve = (fun _ b -> b.GuidValue))
                    Define.Field ("valueObject", ValueObjectType, resolve = (fun _ b -> b.ValueObject))
                    Define
                        .Field(
                            "subjects",
                            Nullable (ListOf (Nullable SubjectType)),
                            resolve =
                                fun ctx (b : B) ->
                                    expectedFilter
                                    |> ValueOption.iter (fun _ -> equals expectedFilter ctx.Filter)
                                    b.Subjects |> List.map getSubject |> List.toSeq |> Some
                        )
                        .WithQueryWeight(1.0)
                ]
        )
    and ComplexType =
        DefineRec.Object<Complex>(
            name = "Complex",
            isTypeOf = (fun o -> o :? Complex),
            fieldsFn =
                fun () -> [
                    Define.Field ("id", IntType, resolve = (fun _ c -> c.Id))
                    Define.Field ("name", StringType, resolve = (fun _ c -> c.Name))
                    Define.Field ("discriminator", StringType, resolve = (fun _ c -> c.Discriminator))
                    Define.Field ("communities", ListOf IntType, resolve = (fun _ c -> c.Communities))
                    Define.Field ("buildings", ListOf IntType, resolve = (fun _ c -> c.Buildings))
                ]
        )
    and BuildingType =
        Define.Object<Building>(
            name = "Building",
            isTypeOf = (fun o -> o :? Building),
            fields = [
                Define.Field ("id", IntType, resolve = (fun _ b -> b.Id))
                Define.Field ("name", StringType, resolve = (fun _ b -> b.Name))
                Define.Field ("discriminator", StringType, resolve = (fun _ b -> b.Discriminator))
            ]
        )
    and CommunityType =
        Define.Object<Community>(
            name = "Community",
            isTypeOf = (fun o -> o :? Community),
            fields = [
                Define.Field ("id", IntType, resolve = (fun _ c -> c.Id))
                Define.Field ("name", StringType, resolve = (fun _ c -> c.Name))
                Define.Field ("discriminator", StringType, resolve = (fun _ c -> c.Discriminator))
            ]
        )
    and PropertyType =
        Define.Union<_, _>(
            name = "Property",
            options = [ ComplexType; BuildingType; CommunityType ],
            resolveValue =
                (function
                | Complex c -> box c
                | Building b -> box b
                | Community c -> box c),
            resolveType =
                (function
                | Complex _ -> upcast ComplexType
                | Building _ -> upcast BuildingType
                | Community _ -> upcast CommunityType)
        )
    let Query =
        Define.Object<Root>(
            name = "Query",
            fields = [
                Define.Field ("A", Nullable AType, "A Field", [ Define.Input ("id", IntType) ], resolve = (fun ctx _ -> getA (ctx.Arg ("id"))))
                Define.Field ("B", Nullable BType, "B Field", [ Define.Input ("id", IntType) ], resolve = (fun ctx _ -> getB (ctx.Arg ("id"))))
                // A list field with an argument named like the one that the filter middleware defines, but of another type
                Define.Field ("Names", Nullable (ListOf StringType), "Names Field", [ Define.Input ("filter", Nullable StringType) ], resolve = (fun _ _ -> Some [ "A"; "B" ]))
                Define.Field (
                    "Properties",
                    ListOf PropertyType,
                    description = "Properties Field",
                    resolve =
                        (fun ctx _ ->
                            // The main task here is to check if the filter is empty
                            // when all union cases are specified or no union case is specified
                            Assert.True (ctx.Filter.IsNone)
                            Assert.True (ctx.ExecutionInfo.ResolveAbstractionFilter(ctx.Schema.TypeMap).IsNone)
                            pl)
                )
            ]
        )
    let schema = Schema (Query)
    let middleware = [ Define.QueryWeightMiddleware (2.0, true); yield! getFilterMiddlewares reportToMetadata ]
    Executor (schema, middleware)

let executor = getExecutor ValueNone (ValueSome true)
let executorWithDefaultFilterMetadataSetting = getExecutor ValueNone ValueNone

let execute (query : Document) = executor.AsyncExecute (query, getMockInputContext) |> sync

let executeWithDefaultFilterMetadataSetting (query : Document) =
    executorWithDefaultFilterMetadataSetting.AsyncExecute (query, getMockInputContext)
    |> sync

let executeWithVariables (query : Document, variables : ImmutableDictionary<string, JsonElement>) =
    executor.AsyncExecute (ast = query, getInputContext = getMockInputContext, variables = variables)
    |> sync

let executeAndVerifyFilter (query : Document, variables : ImmutableDictionary<string, JsonElement>, filterToVerify : ObjectListFilter) =
    let ex = getExecutor (ValueSome filterToVerify) (ValueSome true)
    ex.AsyncExecute (ast = query, getInputContext = getMockInputContext, variables = variables)
    |> sync

let expectedThresholdErrors : GQLProblemDetails list = [
    GQLProblemDetails.Create ("Query complexity exceeds maximum threshold. Please reduce query complexity and try again.")
]


[<Fact>]
let ``Simple query: Must pass when below threshold`` () =
    let query =
        parse
            """query testQuery {
                A (id : 1) {
                    id
                    value
                    subjects { ...Value }
                }
        }

        fragment Value on Subject {
                ...on A {
                    id
                    value
                }
                ...on B {
                    id
                    value
                }
        }"""
    let expected =
        NameValueLookup.ofList [
            "A",
            upcast
                NameValueLookup.ofList [
                    "id", upcast 1
                    "value", upcast "A1"
                    "subjects",
                    upcast
                        [
                            NameValueLookup.ofList [ "id", upcast 2; "value", upcast "A2" ]
                            NameValueLookup.ofList [ "id", upcast 6; "value", upcast "3000" ]
                        ]
                ]
        ]
    let result = execute query

    ensureDirect result
    <| fun data errors ->
        empty errors
        data |> equals (upcast expected)
    result.Metadata.TryFind<float>("queryWeightThreshold")
    |> equals (ValueSome 2.0)
    result.Metadata.TryFind<float>("queryWeight")
    |> equals (ValueSome 1.0)

[<Fact>]
let ``Simple query: Must not pass when above threshold`` () =
    let query =
        parse
            """query testQuery {
                    A (id : 1) {
                        id
                        value
                        subjects { ...All }
                    }
        }

        fragment Value on Subject {
                    ...on A {
                        id
                        value
                    }
                    ...on B {
                        id
                        value
                    }
        }

        fragment Inner on Subject {
                    ...on A {
                        id
                        value
                        subjects { ...Value }
                    }
                    ...on B {
                        id
                        value
                        subjects { ...Value }
                    }
        }

        fragment AllA on A {
                    id
                    value
                    subjects { ...Inner }
        }

        fragment AllB on B {
                    id
                    value
                    subjects { ...Inner }
        }

        fragment All on Subject {
                    ...on A { ...AllA }
                    ...on B { ...AllB }
        }"""
    let result = execute query

    ensureRequestError result
    <| fun errors -> errors |> equals expectedThresholdErrors
    result.Metadata.TryFind<float>("queryWeightThreshold")
    |> equals (ValueSome 2.0)
    result.Metadata.TryFind<float>("queryWeight")
    |> equals (ValueSome 3.0)

[<Fact>]
let ``Deferred queries : Must pass when below threshold`` () =
    let query =
        parse
            """query testQuery {
                A (id : 1) {
                    id
                    value
                    subjects @defer { ...Value }
                }
        }

        fragment Value on Subject {
                ...on A {
                    id
                    value
                }
                ...on B {
                    id
                    value
                }
        }"""
    let expected =
        NameValueLookup.ofList [
            "A", upcast NameValueLookup.ofList [ "id", upcast 1; "value", upcast "A1"; "subjects", upcast null ]
        ]
    let expectedDeferred =
        DeferredResult (
            [|
                NameValueLookup.ofList [ "id", upcast 2; "value", upcast "A2" ]
                NameValueLookup.ofList [ "id", upcast 6; "value", upcast "3000" ]
            |],
            [ "A"; "subjects" ]
        )
    let result = execute query

    ensureDeferred result
    <| fun data errors deferred ->
        empty errors
        data |> equals (upcast expected)
        use sub = Observer.create deferred
        sub.WaitCompleted ()
        (sub.Received |> withoutCompleted) |> single |> equals expectedDeferred
    result.Metadata.TryFind<float> ("queryWeightThreshold") |> equals (ValueSome 2.0)
    result.Metadata.TryFind<float> ("queryWeight") |> equals (ValueSome 2.0)

[<Fact>]
let ``Streamed queries : Must pass when below threshold`` () =
    let query =
        parse
            """query testQuery {
                A (id : 1) {
                    id
                    value
                    subjects @stream { ...Value }
                }
        }

        fragment Value on Subject {
                ...on A {
                    id
                    value
                }
                ...on B {
                    id
                    value
                }
        }"""
    let expected =
        NameValueLookup.ofList [
            "A", upcast NameValueLookup.ofList [ "id", upcast 1; "value", upcast "A1"; "subjects", upcast [] ]
        ]
    let expectedDeferred1 =
        DeferredResult ([| NameValueLookup.ofList [ "id", upcast 2; "value", upcast "A2" ] |], [ "A"; "subjects"; 0 ])
    let expectedDeferred2 =
        DeferredResult ([| NameValueLookup.ofList [ "id", upcast 6; "value", upcast "3000" ] |], [ "A"; "subjects"; 1 ])
    let result = execute query

    ensureDeferred result
    <| fun data errors deferred ->
        empty errors
        data |> equals (upcast expected)
        use sub = Observer.create deferred
        sub.WaitCompleted (2)
        (sub.Received |> withoutCompleted)
        |> Seq.cast<GQLDeferredResponseContent>
        |> contains expectedDeferred1
        |> contains expectedDeferred2
        |> ignore
    result.Metadata.TryFind<float>("queryWeightThreshold")
    |> equals (ValueSome 2.0)
    result.Metadata.TryFind<float>("queryWeight")
    |> equals (ValueSome 2.0)

[<Fact>]
let ``Deferred and Streamed queries : Must not pass when above threshold`` () =
    let query =
        sprintf
            """query testQuery {
                A (id : 1) {
                    id
                    value
                    subjects @%s { ...All }
                }
        }

        fragment Value on Subject {
                ...on A {
                    id
                    value
                }
                ...on B {
                    id
                    value
                }
        }

        fragment Inner on Subject {
                ...on A {
                    id
                    value
                    subjects { ...Value }
                }
                ...on B {
                    id
                    value
                    subjects { ...Value }
                }
        }

        fragment AllA on A {
                id
                value
                subjects { ...Inner }
        }

        fragment AllB on B {
                id
                value
                subjects { ...Inner }
        }

        fragment All on Subject {
                ...on A { ...AllA }
                ...on B { ...AllB }
        }"""
    asts query
    |> Seq.map execute
    |> Seq.iter (fun result ->
        ensureRequestError result
        <| fun errors -> errors |> equals expectedThresholdErrors
        result.Metadata.TryFind<float>("queryWeightThreshold")
        |> equals (ValueSome 2.0)
        result.Metadata.TryFind<float>("queryWeight")
        |> equals (ValueSome 3.0))

[<Fact>]
let ``Inline fragment query : Must pass when below threshold`` () =
    let query =
        parse
            """query testQuery {
            A (id : 1) {
                id
                value
                subjects {
                    ... on A {
                        id
                        value
                    }
                    ... on B {
                        id
                    }
                }
            }
        }"""
    let expected =
        NameValueLookup.ofList [
            "A",
            upcast
                NameValueLookup.ofList [
                    "id", upcast 1
                    "value", upcast "A1"
                    "subjects",
                    upcast
                        [
                            NameValueLookup.ofList [ "id", upcast 2; "value", upcast "A2" ]
                            NameValueLookup.ofList [ "id", upcast 6 ]
                        ]
                ]
        ]
    let result = execute query

    ensureDirect result
    <| fun data errors ->
        empty errors
        data |> equals (upcast expected)
    result.Metadata.TryFind<float>("queryWeightThreshold")
    |> equals (ValueSome 2.0)
    result.Metadata.TryFind<float>("queryWeight")
    |> equals (ValueSome 1.0)

[<Fact>]
let ``Inline fragment query : Must not pass when above threshold`` () =
    let query =
        parse
            """query testQuery {
                A (id : 1) {
                    id
                    value
                    subjects {
                        ... on A {
                            id
                            value
                        }
                        ... on B {
                            id
                            subjects { ...Inner }
                        }
                    }
                }
        }

        fragment Value on Subject {
                ...on A {
                    id
                    value
                }
                ...on B {
                    id
                    value
                }
        }

        fragment Inner on Subject {
                ...on A {
                    id
                    value
                    subjects { ... Value }
                }
                ... on B {
                    id
                    value
                    subjects { ...Value }
                }
        }"""
    let result = execute query

    ensureRequestError result
    <| fun errors -> errors |> equals expectedThresholdErrors
    result.Metadata.TryFind<float>("queryWeightThreshold")
    |> equals (ValueSome 2.0)
    result.Metadata.TryFind<float>("queryWeight")
    |> equals (ValueSome 3.0)

[<Fact>]
let ``Object list filter: inline coercion failure is request error`` () =
    let query =
        parse
            """query testQuery {
                A (id : 1) {
                    subjects (filter : 123) { ...Value }
                }
        }

        fragment Value on Subject {
                ...on A {
                    id
                    value
                }
                ...on B {
                    id
                    value
                }
        }"""

    let result = executeWithDefaultFilterMetadataSetting query

    ensureRequestError result
    <| fun errors -> Assert.Single errors |> ignore

[<Fact>]
let ``Object list filter: must return filter information in Metadata`` () =
    let query =
        parse
            """query testQuery {
                A (id : 1) {
                    id
                    value
                    s : subjects (filter : { value_starts_with: "A", id : 2 }) { ...Value }
                }
        }

        fragment Value on Subject {
                ...on A {
                    id
                    value
                }
                ...on B {
                    id
                    value
                }
        }"""
    let expected =
        NameValueLookup.ofList [
            "A",
            upcast
                NameValueLookup.ofList [
                    "id", upcast 1
                    "value", upcast "A1"
                    "s",
                    upcast
                        [
                            NameValueLookup.ofList [ "id", upcast 2; "value", upcast "A2" ]
                            NameValueLookup.ofList [ "id", upcast 6; "value", upcast "3000" ]
                        ]
                ]
        ]
    let expectedFilter : KeyValuePair<obj list, _> =
        kvp
            ([ "A"; "s" ])
            (And (
                Equals ({ FieldName = "id"; Value = 2L }, null),
                StartsWith ({ FieldName = "value"; Value = "A" }, StringComparer.CurrentCultureIgnoreCase)
            ))
    let result = execute query

    ensureDirect result
    <| fun data errors ->
        empty errors
        data |> equals (upcast expected)
    result.Metadata.TryFind<float>("queryWeightThreshold")
    |> equals (ValueSome 2.0)
    result.Metadata.TryFind<float>("queryWeight")
    |> equals (ValueSome 1.0)
    result.Metadata.TryFind<ObjectListFilters>("filters")
    |> wantValueSome
    |> seqEquals [ expectedFilter ]

[<Fact>]
let ``Object list filter: Must return AND filter information in Metadata`` () =
    let query =
        parse
            """query testQuery {
                A (id : 1) {
                    id
                    value
                    subjects (filter : { and : [{ value_starts_with: "3"}, {id : 6 }]}) { ...Value }
                }
        }

        fragment Value on Subject {
                ...on A {
                    id
                    value
                }
                ...on B {
                    id
                    value
                }
        }"""
    let expected =
        NameValueLookup.ofList [
            "A",
            upcast
                NameValueLookup.ofList [
                    "id", upcast 1
                    "value", upcast "A1"
                    "subjects",
                    upcast
                        [
                            NameValueLookup.ofList [ "id", upcast 2; "value", upcast "A2" ]
                            NameValueLookup.ofList [ "id", upcast 6; "value", upcast "3000" ]
                        ]
                ]
        ]
    let expectedFilter : KeyValuePair<obj list, _> =
        kvp
            ([ "A"; "subjects" ])
            (And (
                StartsWith ({ FieldName = "value"; Value = "3" }, StringComparer.CurrentCultureIgnoreCase),
                Equals ({ FieldName = "id"; Value = 6L }, null)
            ))
    let result = execute query

    ensureDirect result
    <| fun data errors ->
        empty errors
        data |> equals (upcast expected)
    result.Metadata.TryFind<ObjectListFilters>("filters")
    |> wantValueSome
    |> seqEquals [ expectedFilter ]

[<Fact>]
let ``Object list filter: Must return OR filter information in Metadata`` () =
    let query =
        parse
            """query testQuery {
                A (id : 1) {
                    id
                    value
                    subjects (filter : { or : [{value_starts_with: "3"}, {id : 6}] }) { ...Value }
                }
        }

        fragment Value on Subject {
                ...on A {
                    id
                    value
                }
                ...on B {
                    id
                    value
                }
        }"""
    let expected =
        NameValueLookup.ofList [
            "A",
            upcast
                NameValueLookup.ofList [
                    "id", upcast 1
                    "value", upcast "A1"
                    "subjects",
                    upcast
                        [
                            NameValueLookup.ofList [ "id", upcast 2; "value", upcast "A2" ]
                            NameValueLookup.ofList [ "id", upcast 6; "value", upcast "3000" ]
                        ]
                ]
        ]
    let expectedFilter : KeyValuePair<obj list, _> =
        kvp
            ([ "A"; "subjects" ])
            (Or (
                StartsWith ({ FieldName = "value"; Value = "3" }, StringComparer.CurrentCultureIgnoreCase),
                Equals ({ FieldName = "id"; Value = 6L }, null)
            ))
    let result = execute query

    ensureDirect result
    <| fun data errors ->
        empty errors
        data |> equals (upcast expected)
    result.Metadata.TryFind<ObjectListFilters>("filters")
    |> wantValueSome
    |> seqEquals [ expectedFilter ]

[<Fact>]
let ``Object list filter: Must return IN filter information in Metadata`` () =
    let query =
        parse
            """query testQuery {
                A (id : 1) {
                    id
                    value
                    subjects (filter : { value_in : ["3000", "A2"] }) { ...Value }
                }
        }

        fragment Value on Subject {
                ...on A {
                    id
                    value
                }
                ...on B {
                    id
                    value
                }
        }"""
    let expected =
        NameValueLookup.ofList [
            "A",
            upcast
                NameValueLookup.ofList [
                    "id", upcast 1
                    "value", upcast "A1"
                    "subjects",
                    upcast
                        [
                            NameValueLookup.ofList [ "id", upcast 2; "value", upcast "A2" ]
                            NameValueLookup.ofList [ "id", upcast 6; "value", upcast "3000" ]
                        ]
                ]
        ]
    let expectedFilter : KeyValuePair<obj list, _> =
        kvp ([ "A"; "subjects" ]) (In { FieldName = "value"; Value = [ "3000"; "A2" ] })
    let result = execute query

    ensureDirect result
    <| fun data errors ->
        empty errors
        data |> equals (upcast expected)
    result.Metadata.TryFind<ObjectListFilters>("filters")
    |> wantValueSome
    |> seqEquals [ expectedFilter ]

[<Fact>]
let ``Object list filter: Must return Contains filter information in Metadata`` () =
    let query =
        parse
            """query testQuery {
                A (id : 1) {
                    id
                    value
                    subjects (filter : { value_contains : "3"}) { ...Value }
                }
        }

        fragment Value on Subject {
                ...on A {
                    id
                    value
                }
                ...on B {
                    id
                    value
                }
        }"""
    let expected =
        NameValueLookup.ofList [
            "A",
            upcast
                NameValueLookup.ofList [
                    "id", upcast 1
                    "value", upcast "A1"
                    "subjects",
                    upcast
                        [
                            NameValueLookup.ofList [ "id", upcast 2; "value", upcast "A2" ]
                            NameValueLookup.ofList [ "id", upcast 6; "value", upcast "3000" ]
                        ]
                ]
        ]
    let expectedFilter : KeyValuePair<obj list, _> =
        kvp ([ "A"; "subjects" ]) (Contains ({ FieldName = "value"; Value = "3" }, StringComparer.CurrentCultureIgnoreCase))
    let result = execute query

    ensureDirect result
    <| fun data errors ->
        empty errors
        data |> equals (upcast expected)
    result.Metadata.TryFind<ObjectListFilters>("filters")
    |> wantValueSome
    |> seqEquals [ expectedFilter ]

[<Fact>]
let ``Object list filter: Must return NOT filter information in Metadata`` () =
    let query =
        parse
            """query testQuery {
                A (id : 1) {
                    id
                    value
                    subjects (filter : { not : {value_starts_with: "3"} }) { ...Value }
                }
        }

        fragment Value on Subject {
                ...on A {
                    id
                    value
                }
                ...on B {
                    id
                    value
                }
        }"""
    let expected =
        NameValueLookup.ofList [
            "A",
            upcast
                NameValueLookup.ofList [
                    "id", upcast 1
                    "value", upcast "A1"
                    "subjects",
                    upcast
                        [
                            NameValueLookup.ofList [ "id", upcast 2; "value", upcast "A2" ]
                            NameValueLookup.ofList [ "id", upcast 6; "value", upcast "3000" ]
                        ]
                ]
        ]
    let expectedFilter : KeyValuePair<obj list, _> =
        kvp ([ "A"; "subjects" ]) (Not (StartsWith ({ FieldName = "value"; Value = "3" }, StringComparer.CurrentCultureIgnoreCase)))
    let result = execute query

    ensureDirect result
    <| fun data errors ->
        empty errors
        data |> equals (upcast expected)
    result.Metadata.TryFind<ObjectListFilters>("filters")
    |> wantValueSome
    |> seqEquals [ expectedFilter ]

[<Fact>]
let ``Object list filter: Must return filter information in Metadata when supplied as variable and parse all filter operators`` () =
    let query =
        parse
            """query testQuery($filter: ObjectListFilter!) {
                A (id : 1) {
                    id
                    value
                    subjects (filter : $filter) { ...Value }
                }
        }

        fragment Value on Subject {
                ...on A {
                    id
                    value
                }
                ...on B {
                    id
                    value
                }
        }"""
    let expected =
        NameValueLookup.ofList [
            "A",
            upcast
                NameValueLookup.ofList [
                    "id", upcast 1
                    "value", upcast "A1"
                    "subjects",
                    upcast
                        [
                            NameValueLookup.ofList [ "id", upcast 2; "value", upcast "A2" ]
                            NameValueLookup.ofList [ "id", upcast 6; "value", upcast "3000" ]
                        ]
                ]
        ]
    do
        let notStartsFilter =
            """{ "not": { "value_starts_with": "3" } }"""
            |> JsonDocument.Parse
            |> _.RootElement
        let variables = ImmutableDictionary<string, JsonElement>.Empty.Add("filter", notStartsFilter)
        let filter =
            Not (StartsWith ({ FieldName = "value"; Value = "3" }, StringComparer.CurrentCultureIgnoreCase))
        let expectedFilter : KeyValuePair<obj list, _> = kvp ([ "A"; "subjects" ]) (filter)
        let result = executeAndVerifyFilter (query, variables, filter)

        ensureDirect result
        <| fun data errors ->
            empty errors
            data |> equals (upcast expected)
        result.Metadata.TryFind<ObjectListFilters>("filters")
        |> wantValueSome
        |> seqEquals [ expectedFilter ]

    do
        let notEndsFilter =
            """{ "not": { "value_ends_with": "2" } }"""
            |> JsonDocument.Parse
            |> _.RootElement
        let variables = ImmutableDictionary<string, JsonElement>.Empty.Add("filter", notEndsFilter)
        let filter =
            Not (EndsWith ({ FieldName = "value"; Value = "2" }, StringComparer.CurrentCultureIgnoreCase))
        let expectedFilter : KeyValuePair<obj list, _> = kvp ([ "A"; "subjects" ]) (filter)
        let result = executeAndVerifyFilter (query, variables, filter)

        ensureDirect result
        <| fun data errors ->
            empty errors
            data |> equals (upcast expected)
        result.Metadata.TryFind<ObjectListFilters>("filters")
        |> wantValueSome
        |> seqEquals [ expectedFilter ]

    do
        let notStartsFilter =
            """{ "not": { "value_sw": "3" } }"""
            |> JsonDocument.Parse
            |> _.RootElement
        let variables = ImmutableDictionary<string, JsonElement>.Empty.Add("filter", notStartsFilter)
        let filter =
            Not (StartsWith ({ FieldName = "value"; Value = "3" }, StringComparer.CurrentCultureIgnoreCase))
        let expectedFilter : KeyValuePair<obj list, _> = kvp ([ "A"; "subjects" ]) (filter)
        let result = executeAndVerifyFilter (query, variables, filter)

        ensureDirect result
        <| fun data errors ->
            empty errors
            data |> equals (upcast expected)
        result.Metadata.TryFind<ObjectListFilters>("filters")
        |> wantValueSome
        |> seqEquals [ expectedFilter ]

    do
        let notEndsFilter =
            """{ "not": { "value_ew": "2" } }"""
            |> JsonDocument.Parse
            |> _.RootElement
        let variables = ImmutableDictionary<string, JsonElement>.Empty.Add("filter", notEndsFilter)
        let filter =
            Not (EndsWith ({ FieldName = "value"; Value = "2" }, StringComparer.CurrentCultureIgnoreCase))
        let expectedFilter : KeyValuePair<obj list, _> = kvp ([ "A"; "subjects" ]) (filter)
        let result = executeAndVerifyFilter (query, variables, filter)

        ensureDirect result
        <| fun data errors ->
            empty errors
            data |> equals (upcast expected)
        result.Metadata.TryFind<ObjectListFilters>("filters")
        |> wantValueSome
        |> seqEquals [ expectedFilter ]

    do
        let notGreaterThanOrEqualFilter =
            """{ "not": { "id_greater_than_or_equal": 2 } }"""
            |> JsonDocument.Parse
            |> _.RootElement
        let variables =
            ImmutableDictionary<string, JsonElement>.Empty.Add("filter", notGreaterThanOrEqualFilter)
        let filter = Not (GreaterThanOrEqual { FieldName = "id"; Value = 2.0 })
        let expectedFilter : KeyValuePair<obj list, _> = kvp ([ "A"; "subjects" ]) (filter)
        let result = executeAndVerifyFilter (query, variables, filter)

        ensureDirect result
        <| fun data errors ->
            empty errors
            data |> equals (upcast expected)
        result.Metadata.TryFind<ObjectListFilters>("filters")
        |> wantValueSome
        |> seqEquals [ expectedFilter ]

    do
        let notLessThanOrEqualFilter =
            """{ "not": { "id_less_than_or_equal": 4 } }"""
            |> JsonDocument.Parse
            |> _.RootElement
        let variables = ImmutableDictionary<string, JsonElement>.Empty.Add("filter", notLessThanOrEqualFilter)
        let filter = Not (LessThanOrEqual { FieldName = "id"; Value = 4.0 })
        let expectedFilter : KeyValuePair<obj list, _> = kvp ([ "A"; "subjects" ]) (filter)
        let result = executeAndVerifyFilter (query, variables, filter)

        ensureDirect result
        <| fun data errors ->
            empty errors
            data |> equals (upcast expected)
        result.Metadata.TryFind<ObjectListFilters>("filters")
        |> wantValueSome
        |> seqEquals [ expectedFilter ]

    do
        let notGreaterThanFilter =
            """{ "not": { "id_greater_than": 2 } }"""
            |> JsonDocument.Parse
            |> _.RootElement
        let variables = ImmutableDictionary<string, JsonElement>.Empty.Add("filter", notGreaterThanFilter)
        let filter = Not (GreaterThan { FieldName = "id"; Value = 2.0 })
        let expectedFilter : KeyValuePair<obj list, _> = kvp ([ "A"; "subjects" ]) (filter)
        let result = executeAndVerifyFilter (query, variables, filter)

        ensureDirect result
        <| fun data errors ->
            empty errors
            data |> equals (upcast expected)
        result.Metadata.TryFind<ObjectListFilters>("filters")
        |> wantValueSome
        |> seqEquals [ expectedFilter ]

    do
        let notLessThanFilter =
            """{ "not": { "id_less_than": 4 } }"""
            |> JsonDocument.Parse
            |> _.RootElement
        let variables = ImmutableDictionary<string, JsonElement>.Empty.Add("filter", notLessThanFilter)
        let filter = Not (LessThan { FieldName = "id"; Value = 4.0 })
        let expectedFilter : KeyValuePair<obj list, _> = kvp ([ "A"; "subjects" ]) (filter)
        let result = executeAndVerifyFilter (query, variables, filter)

        ensureDirect result
        <| fun data errors ->
            empty errors
            data |> equals (upcast expected)
        result.Metadata.TryFind<ObjectListFilters>("filters")
        |> wantValueSome
        |> seqEquals [ expectedFilter ]

    do
        let notGreaterThanOrEqualFilter =
            """{ "not": { "id_gte": 2 } }"""
            |> JsonDocument.Parse
            |> _.RootElement
        let variables =
            ImmutableDictionary<string, JsonElement>.Empty.Add("filter", notGreaterThanOrEqualFilter)
        let filter = Not (GreaterThanOrEqual { FieldName = "id"; Value = 2.0 })
        let expectedFilter : KeyValuePair<obj list, _> = kvp ([ "A"; "subjects" ]) (filter)
        let result = executeAndVerifyFilter (query, variables, filter)

        ensureDirect result
        <| fun data errors ->
            empty errors
            data |> equals (upcast expected)
        result.Metadata.TryFind<ObjectListFilters>("filters")
        |> wantValueSome
        |> seqEquals [ expectedFilter ]

    do
        let notLessThanOrEqualFilter =
            """{ "not": { "id_lte": 4 } }"""
            |> JsonDocument.Parse
            |> _.RootElement
        let variables = ImmutableDictionary<string, JsonElement>.Empty.Add("filter", notLessThanOrEqualFilter)
        let filter = Not (LessThanOrEqual { FieldName = "id"; Value = 4.0 })
        let expectedFilter : KeyValuePair<obj list, _> = kvp ([ "A"; "subjects" ]) (filter)
        let result = executeAndVerifyFilter (query, variables, filter)

        ensureDirect result
        <| fun data errors ->
            empty errors
            data |> equals (upcast expected)
        result.Metadata.TryFind<ObjectListFilters>("filters")
        |> wantValueSome
        |> seqEquals [ expectedFilter ]

    do
        let notGreaterThanFilter =
            """{ "not": { "id_gt": 2 } }"""
            |> JsonDocument.Parse
            |> _.RootElement
        let variables = ImmutableDictionary<string, JsonElement>.Empty.Add("filter", notGreaterThanFilter)
        let filter = Not (GreaterThan { FieldName = "id"; Value = 2.0 })
        let expectedFilter : KeyValuePair<obj list, _> = kvp ([ "A"; "subjects" ]) (filter)
        let result = executeAndVerifyFilter (query, variables, filter)

        ensureDirect result
        <| fun data errors ->
            empty errors
            data |> equals (upcast expected)
        result.Metadata.TryFind<ObjectListFilters>("filters")
        |> wantValueSome
        |> seqEquals [ expectedFilter ]

    do
        let notLessThanFilter =
            """{ "not": { "id_lt": 4 } }"""
            |> JsonDocument.Parse
            |> _.RootElement
        let variables = ImmutableDictionary<string, JsonElement>.Empty.Add("filter", notLessThanFilter)
        let filter = Not (LessThan { FieldName = "id"; Value = 4.0 })
        let expectedFilter : KeyValuePair<obj list, _> = kvp ([ "A"; "subjects" ]) (filter)
        let result = executeAndVerifyFilter (query, variables, filter)

        ensureDirect result
        <| fun data errors ->
            empty errors
            data |> equals (upcast expected)
        result.Metadata.TryFind<ObjectListFilters>("filters")
        |> wantValueSome
        |> seqEquals [ expectedFilter ]

    do
        let notContainsFilter =
            """{ "not": { "value_contains": "A" } }"""
            |> JsonDocument.Parse
            |> _.RootElement
        let variables = ImmutableDictionary<string, JsonElement>.Empty.Add("filter", notContainsFilter)
        let filter =
            Not (Contains ({ FieldName = "value"; Value = "A" }, StringComparer.CurrentCultureIgnoreCase))
        let expectedFilter : KeyValuePair<obj list, _> = kvp ([ "A"; "subjects" ]) (filter)
        let result = executeAndVerifyFilter (query, variables, filter)

        ensureDirect result
        <| fun data errors ->
            empty errors
            data |> equals (upcast expected)
        result.Metadata.TryFind<ObjectListFilters>("filters")
        |> wantValueSome
        |> seqEquals [ expectedFilter ]

    do
        let notEqualsFilter =
            """{ "not": { "value": "A2" } }"""
            |> JsonDocument.Parse
            |> _.RootElement
        let variables = ImmutableDictionary<string, JsonElement>.Empty.Add("filter", notEqualsFilter)
        let filter = Not (Equals ({ FieldName = "value"; Value = "A2" }, null))
        let expectedFilter : KeyValuePair<obj list, _> = kvp ([ "A"; "subjects" ]) (filter)
        let result = executeAndVerifyFilter (query, variables, filter)

        ensureDirect result
        <| fun data errors ->
            empty errors
            data |> equals (upcast expected)
        result.Metadata.TryFind<ObjectListFilters>("filters")
        |> wantValueSome
        |> seqEquals [ expectedFilter ]

[<Fact>]
let ``Object list filter: Must parse filter that references variables`` () =
    let query =
        parse
            """query testQuery($filter: String) {
                A (id : 1) {
                    id
                    value
                    subjects (filter : { value_starts_with : $filter }) { ...Value }
                }
        }

        fragment Value on Subject {
                ...on A {
                    id
                    value
                }
                ...on B {
                    id
                    value
                }
        }"""
    let expected =
        NameValueLookup.ofList [
            "A",
            upcast
                NameValueLookup.ofList [
                    "id", upcast 1
                    "value", upcast "A1"
                    "subjects",
                    upcast
                        [
                            NameValueLookup.ofList [ "id", upcast 2; "value", upcast "A2" ]
                            NameValueLookup.ofList [ "id", upcast 6; "value", upcast "3000" ]
                        ]
                ]
        ]
    do
        let filterValue = "\"3\"" |> JsonDocument.Parse |> _.RootElement
        let variables = ImmutableDictionary<string, JsonElement>.Empty.Add("filter", filterValue)
        let filter =
            (StartsWith ({ FieldName = "value"; Value = "3" }, StringComparer.CurrentCultureIgnoreCase))
        let expectedFilter : KeyValuePair<obj list, _> = kvp ([ "A"; "subjects" ]) (filter)
        let result = executeAndVerifyFilter (query, variables, filter)

        ensureDirect result
        <| fun data errors ->
            empty errors
            data |> equals (upcast expected)
        result.Metadata.TryFind<ObjectListFilters>("filters")
        |> wantValueSome
        |> seqEquals [ expectedFilter ]

[<Fact>]
let ``Object list filter: Must parse inline filter variable backed by Guid scalar`` () =
    let query =
        parse
            """query testQuery($filter: Guid!) {
                A (id : 1) {
                    id
                    value
                    subjects (filter : { guidValue : $filter }) { ...Value }
                }
        }

        fragment Value on Subject {
                ...on A {
                    id
                    value
                }
                ...on B {
                    id
                    value
                }
        }"""
    let expected =
        NameValueLookup.ofList [
            "A",
            upcast
                NameValueLookup.ofList [
                    "id", upcast 1
                    "value", upcast "A1"
                    "subjects",
                    upcast
                        [
                            NameValueLookup.ofList [ "id", upcast 2; "value", upcast "A2" ]
                            NameValueLookup.ofList [ "id", upcast 6; "value", upcast "3000" ]
                        ]
                ]
        ]

    let guidText = "22222222-2222-2222-2222-222222222222"
    let filterValue = $"\"{guidText}\"" |> JsonDocument.Parse |> _.RootElement
    let variables = ImmutableDictionary<string, JsonElement>.Empty.Add("filter", filterValue)
    let filter = Equals ({ FieldName = "guidvalue"; Value = guidText }, null)
    let expectedFilter : KeyValuePair<obj list, _> = kvp ([ "A"; "subjects" ]) filter
    let result = executeAndVerifyFilter (query, variables, filter)

    ensureDirect result
    <| fun data errors ->
        empty errors
        data |> equals (upcast expected)
    result.Metadata.TryFind<ObjectListFilters>("filters")
    |> wantValueSome
    |> seqEquals [ expectedFilter ]

[<Fact>]
let ``Object list filter: Must parse inline filter variable backed by wrapped value object`` () =
    let query =
        parse
            """query testQuery($valueObject: ValueObject!) {
                A (id : 1) {
                    id
                    value
                    subjects (filter : { valueObject : $valueObject }) { ...Value }
                }
        }

        fragment Value on Subject {
                ...on A {
                    id
                    value
                }
                ...on B {
                    id
                    value
                }
        }"""

    let valueObjectText = "22222222-2222-2222-2222-222222222222"
    let valueObjectVariable =
        $"\"{valueObjectText}\""
        |> JsonDocument.Parse
        |> _.RootElement
    let variables = ImmutableDictionary<string, JsonElement>.Empty.Add("valueObject", valueObjectVariable)
    let result = executeWithVariables (query, variables)

    ensureDirect result <| fun _ errors -> empty errors

[<Fact>]
let ``Object list filter: Must return empty filter when all discriminated union types are specified`` () =
    let query =
        parse
            """query testQuery() { Properties { ...Value } }

        fragment Value on Property {
                ...on Complex {
                    id
                    name
                    discriminator
                }
                ...on Building {
                    id
                    name
                    discriminator
                }
                ...on Community {
                    id
                    name
                    discriminator
                }
        }"""
    let result = execute query
    ensureDirect result <| fun _ errors -> empty errors

[<Fact>]
let ``Object list filter: Must return empty filter when no discriminated union types are specified`` () =
    let query = parse """query testQuery() { Properties { __typename } }"""
    let result = execute query
    ensureDirect result <| fun _ errors -> empty errors

type private Leaf = { Name : string }
type private Tree = { Leaves : seq<Leaf> }

/// Executes a query on a schema whose list field takes the filter argument of the middleware, and returns the filters that the
/// resolver of the field has found by the field context
let private executeLeaves (query : string) (variables : string) : IReadOnlyCollection<ObjectListFilter voption> =
    use document = JsonDocument.Parse variables
    let variables = document.RootElement.Deserialize<ImmutableDictionary<string, JsonElement>>(serializerOptions)
    let filters = ResizeArray<ObjectListFilter voption> ()
    let leafType = Define.Object<Leaf>("Leaf", [ Define.Field ("name", StringType, fun _ leaf -> leaf.Name) ])
    let treeType =
        Define.Object<Tree>(
            "Tree",
            [
                Define.Field (
                    "leaves",
                    ListOf leafType,
                    fun ctx tree ->
                        filters.Add ctx.Filter
                        tree.Leaves
                )
            ]
        )
    let queryType =
        Define.Object<unit>("Query", [ Define.Field ("tree", treeType, fun _ _ -> { Leaves = Seq.singleton { Name = "leaf" } }) ])
    let executor = Executor (Schema queryType, [ Define.ObjectListFilterMiddleware<Tree, Leaf> () ])
    let result = executor.AsyncExecute (parse query, getMockInputContext, variables = variables) |> sync
    ensureDirect result <| fun _ errors -> empty errors
    filters

[<Theory>]
[<InlineData("{ tree { leaves { name } } }", "{}")>]
[<InlineData("{ tree { leaves(filter: null) { name } } }", "{}")>]
[<InlineData("query Leaves($filter: ObjectListFilter) { tree { leaves(filter: $filter) { name } } }", "{}")>]
[<InlineData("query Leaves($filter: ObjectListFilter) { tree { leaves(filter: $filter) { name } } }", """{ "filter": null }""")>]
// The only condition of these filters has a variable without a value, so nothing is left to filter by
[<InlineData("query Leaves($name: String) { tree { leaves(filter: { name: $name }) { name } } }", "{}")>]
[<InlineData("query Leaves($name: String) { tree { leaves(filter: { name: $name }) { name } } }", """{ "name": null }""")>]
[<InlineData("query Leaves($name: String) { tree { leaves(filter: { not: { name: $name } }) { name } } }", "{}")>]
let ``Object list filter: Must return empty filter when there is nothing to filter by`` (query : string, variables : string) =
    Assert.Single (executeLeaves query variables) |> equals ValueNone

[<Fact>]
let ``Object list filter: Must return the filters of every list field in Metadata`` () =
    let query =
        parse
            """query testQuery {
                A (id : 1) {
                    first : subjects (filter : { id : 2 }) { ...Value }
                    second : subjects (filter : { id : 6 }) { ...Value }
                }
        }

        fragment Value on Subject {
                ...on A {
                    id
                }
                ...on B {
                    id
                }
        }"""
    let result = execute query
    ensureDirect result <| fun _ errors -> empty errors
    let filters =
        result.Metadata.TryFind<ObjectListFilters>("filters")
        |> wantValueSome
    filters.Count |> equals 2
    filters[[ box "A"; box "first" ]]
    |> equals (Equals ({ FieldName = "id"; Value = 2L }, null))
    filters[[ box "A"; box "second" ]]
    |> equals (Equals ({ FieldName = "id"; Value = 6L }, null))

[<Fact>]
let ``Object list filter: Must return the filters of list fields in deferred fragments in Metadata`` () =
    // A deferred fragment at the root and one under a field: the plan has no field of the document for either
    let query =
        parse
            """query testQuery {
                ... @defer {
                    A (id : 1) {
                        first : subjects (filter : { id : 2 }) { ...Value }
                    }
                }
                B (id : 4) {
                    ... @defer {
                        second : subjects (filter : { id : 6 }) { ...Value }
                    }
                }
        }

        fragment Value on Subject {
                ...on A {
                    id
                }
                ...on B {
                    id
                }
        }"""
    let result = execute query
    ensureDeferred result <| fun _ errors _ -> empty errors
    let filters =
        result.Metadata.TryFind<ObjectListFilters>("filters")
        |> wantValueSome
    filters.Count |> equals 2
    filters[[ box "A"; box "first" ]]
    |> equals (Equals ({ FieldName = "id"; Value = 2L }, null))
    filters[[ box "B"; box "second" ]]
    |> equals (Equals ({ FieldName = "id"; Value = 6L }, null))

[<Fact>]
let ``Object list filter: Must return the filters of deferred and streamed fields in Metadata`` () =
    // The query weight middleware counts a deferred or streamed field twice, so each query selects one list
    let filtersOf (selection : string) =
        let query =
            parse (
                "query testQuery { "
                + selection
                + " } fragment Value on Subject { ...on A { id } ...on B { id } }"
            )
        let result = execute query
        ensureDeferred result <| fun _ errors _ -> empty errors
        reportedFilters result
    // A streamed list field under a deferred field
    filtersOf "A (id : 1) @defer { first : subjects (filter : { id : 2 }) @stream { ...Value } }"
    |> equals [ struct ([ "A"; "first" ], Equals ({ FieldName = "id"; Value = 2L }, null)) ]
    // A deferred list field
    filtersOf "B (id : 4) { second : subjects (filter : { id : 6 }) @defer { ...Value } }"
    |> equals [ struct ([ "B"; "second" ], Equals ({ FieldName = "id"; Value = 6L }, null)) ]

[<Fact>]
let ``Query weight: Fractional weights are added up by the plan, so a request at the threshold up to the rounding passes`` () =
    // A field weighted 0.1 selects fields weighted 0.2 and 0.3, and the fields of the root have no weight, so it is
    // selected under a field of the root. Added one after another in selection order the weights make 0.6000000000000001,
    // but the plan adds the weights of the selected fields to each other first, 0.2 + 0.3, and the result to the weight
    // of the field itself, which makes 0.6
    let childType =
        Define.Object<obj>(
            "Child",
            [
                Define.Field("second", StringType, (fun _ _ -> "2")).WithQueryWeight(0.2)
                Define.Field("third", StringType, (fun _ _ -> "3")).WithQueryWeight(0.3)
            ]
        )
    let parentType =
        Define.Object<obj>("Parent", [ Define.Field("first", childType, (fun _ _ -> obj ())).WithQueryWeight(0.1) ])
    let queryType = Define.Object<obj>("Query", [ Define.Field("parent", parentType, (fun _ _ -> obj ())) ])
    let executeWithThreshold (threshold : float) =
        let executor = Executor (Schema queryType, [ Define.QueryWeightMiddleware (threshold, true) ])
        executor.AsyncExecute ("{ parent { first { second third } } }", getMockInputContext)
        |> sync
    let accepted = executeWithThreshold 0.6
    ensureDirect accepted <| fun _ errors -> empty errors
    accepted.Metadata.TryFind<float>("queryWeight")
    |> equals (ValueSome 0.6)
    // A threshold below the weight still rejects the request
    let rejected = executeWithThreshold 0.59
    ensureRequestError rejected <| fun errors -> errors |> equals expectedThresholdErrors

/// The text of a number that tells it from the numbers next to it, unlike the text of the %A format
let roundTrip (value : float) = value.ToString ("R", Globalization.CultureInfo.InvariantCulture)

[<Fact>]
let ``Query weight: A rejected request reports the sum at the first field where the check exceeds the threshold`` () =
    // The check adds the weights of the fields of a selection set to each other first, so it finds 0.2 + (0.3 + 0.1) =
    // 0.6000000000000001 at the field weighted 0.1, above the threshold of 0.6, whereas added one after another in
    // selection order, (0.2 + 0.3) + 0.1, the weights make 0.6 there. The weight reported for the request is the sum the
    // check found at the field, not the 5.6 of the heavy field that is selected after it
    Assert.Equal ("0.6000000000000001", roundTrip (0.2 + (0.3 + 0.1)))
    Assert.Equal ("0.6", roundTrip (0.2 + 0.3 + 0.1))
    let reportedWeight (secondField : OutputDef<obj> -> FieldDef<obj>) =
        let deepestType =
            Define.Object<obj>("Deepest", [ Define.Field("leaf", StringType, (fun _ _ -> "l")).WithQueryWeight(0.1) ])
        let parentType =
            Define.Object<obj>(
                "Parent",
                [
                    Define.Field("first", StringType, (fun _ _ -> "f")).WithQueryWeight(0.2)
                    secondField deepestType
                    Define.Field("heavy", StringType, (fun _ _ -> "h")).WithQueryWeight(5.0)
                ]
            )
        let queryType = Define.Object<obj>("Query", [ Define.Field("parent", parentType, (fun _ _ -> obj ())) ])
        let executor = Executor (Schema queryType, [ Define.QueryWeightMiddleware (0.6, true) ])
        let result =
            executor.AsyncExecute ("{ parent { first second { leaf } heavy } }", getMockInputContext)
            |> sync
        ensureRequestError result <| fun errors -> errors |> equals expectedThresholdErrors
        result.Metadata.TryFind<float>("queryWeight")
        |> ValueOption.map roundTrip
    // The second field is an object field, then a list field
    reportedWeight (fun deepestType -> Define.Field("second", deepestType, (fun _ _ -> obj ())).WithQueryWeight(0.3))
    |> equals (ValueSome "0.6000000000000001")
    reportedWeight (fun deepestType ->
        Define
            .Field("second", ListOf deepestType, (fun _ _ -> Seq.singleton (obj ())))
            .WithQueryWeight(0.3)
    )
    |> equals (ValueSome "0.6000000000000001")

/// A selection of a query of the randomized query weight tests: the response name of the field, the field and its selection set
type WeightedSelection = { Alias : string; Field : string; Selection : WeightedSelection list }

/// The weights of the fields of the type of the randomized query weight tests: decimal fractions, which are not exact in
/// binary, so that a sum of them depends on the order in which its terms are added
let randomWeights = dict [
    // The fields of the root of an operation have no weight
    "root", 0.0
    // Object fields
    "n0", 0.1
    "n1", 0.2
    "n2", 0.3
    "n3", 0.7
    // List fields
    "l0", 0.4
    "l1", 0.6
    // Fields of a scalar type
    "s0", 0.1
    "s1", 0.2
    "s2", 0.3
    "s3", 0.7
]

/// The weight of a selection: the weights of the selections of its selection set are added to each other first, and the
/// result to the weight of its field, which is how the check adds the weights up
let rec weightOfSelection (selection : WeightedSelection) =
    randomWeights[selection.Field]
    + (selection.Selection
       |> List.fold (fun sum child -> sum + weightOfSelection child) 0.0)

/// The sums that the check compares to the threshold, one for every field of the selections, in the order of the document:
/// the weight of the field added to the sum of the fields selected before it, then added to the weight of the field that
/// holds it and to the sum of the fields selected before that one, and so on to the root, innermost fields first
let sumsOfSelections (selections : WeightedSelection list) =
    // The enclosing fields hold the sum selected before them and their weight, the innermost one first
    let rec sumsOfSet (enclosing : (float * float) list) (before : float) (selections : WeightedSelection list) =
        match selections with
        | [] -> []
        | selection :: following ->
            let weight = randomWeights[selection.Field]
            let sum =
                enclosing
                |> List.fold (fun inner (beforeEnclosing, enclosingWeight) -> beforeEnclosing + (enclosingWeight + inner)) (before + weight)
            [
                yield sum
                yield! sumsOfSet ((before, weight) :: enclosing) 0.0 selection.Selection
                yield! sumsOfSet enclosing (before + weightOfSelection selection) following
            ]
    sumsOfSet [] 0.0 selections

let rec printSelections (selections : WeightedSelection list) = String.Join (" ", selections |> Seq.map printSelection)

and printSelection (selection : WeightedSelection) =
    match selection.Selection with
    | [] -> $"{selection.Alias} : {selection.Field}"
    | children -> $"{selection.Alias} : {selection.Field} {{ {printSelections children} }}"

let rec generateSelections (random : Random) (depth : int) (prefix : string) =
    [
        for position in 0 .. random.Next (1, 5) - 1 do
            let alias = $"{prefix}{position}"
            let kind = random.Next 10
            if depth = 4 || kind < 4 then
                { Alias = alias; Field = $"s{random.Next 4}"; Selection = [] }
            elif kind < 8 then
                { Alias = alias; Field = $"n{random.Next 4}"; Selection = generateSelections random (depth + 1) $"{alias}_" }
            else
                { Alias = alias; Field = $"l{random.Next 2}"; Selection = generateSelections random (depth + 1) $"{alias}_" }
    ]

/// An executor of a schema with a type that has object fields, list fields and fields of a scalar type, all of them weighted
let weightedExecutor () =
    let rec nodeType : ObjectDef<obj> =
        DefineRec.Object<obj>(
            "Node",
            fieldsFn =
                fun () -> [
                    for index in 0..3 do
                        Define
                            .Field($"n{index}", nodeType, (fun _ _ -> obj ()))
                            .WithQueryWeight(randomWeights[$"n{index}"])
                    for index in 0..1 do
                        Define
                            .Field($"l{index}", ListOf nodeType, (fun _ _ -> Seq.singleton (obj ())))
                            .WithQueryWeight(randomWeights[$"l{index}"])
                    for index in 0..3 do
                        Define
                            .Field($"s{index}", StringType, (fun _ _ -> "s"))
                            .WithQueryWeight(randomWeights[$"s{index}"])
                ]
        )
    let queryType = Define.Object<obj>("Query", [ Define.Field("root", nodeType, (fun _ _ -> obj ())) ])
    Executor (Schema queryType)

/// The result of the query weight middleware for the plan, without an executor, whose building for every threshold would
/// take most of the time of the test: a plan that the middleware accepts is passed on and gets no data
let applyQueryWeightMiddleware (plan : ExecutionPlan) (threshold : float) =
    let middleware =
        (Define.QueryWeightMiddleware (threshold, true)).ExecuteOperationAsync
        |> wantValueSome
    let context : ExecutionContext = {
        Schema = Unchecked.defaultof<ISchema>
        RootValue = null
        ExecutionPlan = plan
        GetInputContext = getMockInputContext
        Variables = ImmutableDictionary<string, obj>.Empty
        Errors = ConcurrentDictionary<ResolveFieldContext, ConcurrentBag<IGQLError>> ()
        FieldExecuteMap = FieldExecuteMap (fun _ -> Unchecked.defaultof<ExecuteField>)
        Metadata = Metadata.Empty
    }
    let accept (context : ExecutionContext) =
        AsyncVal.wrap (GQLExecutionResult.Direct (plan.DocumentId, null, [], context.Metadata))
    middleware getMockInputContext context accept |> AsyncVal.get

[<Fact>]
let ``Query weight: Randomized queries are rejected and weighed like the sums that the check adds up`` () =
    let executor = weightedExecutor ()
    // The seed is fixed, so the queries are the same on every run
    let random = Random 20_261_217
    for _ in 1..300 do
        let selections = [
            // Several fields of the operation, as the sum of the weights of the fields before a field is that of the plan
            for root in 0 .. random.Next (0, 4) -> {
                Alias = $"r{root}"
                Field = "root"
                Selection = generateSelections random 1 $"r{root}_"
            }
        ]
        let query = $"{{ {printSelections selections} }}"
        let plan =
            match executor.CreateExecutionPlan query with
            | Ok plan -> plan
            | Error (struct (_, errors)) ->
                failwith $"Expected an execution plan, but the query was rejected:%s{Environment.NewLine}%s{query}%s{Environment.NewLine}%A{errors}"
        let sums = sumsOfSelections selections
        let total = selections |> List.fold (fun sum selection -> sum + weightOfSelection selection) 0.0
        // Thresholds at a sum, and next to it on either side, where the sum added in another order is on the other side
        let thresholds = [|
            for _ in 1..3 do
                let sum = sums[random.Next sums.Length]
                sum
                Math.BitDecrement sum
                Math.BitIncrement sum
        |]
        for threshold in Seq.distinct thresholds do
            // A rejected request reports the first sum above the threshold, and an accepted one the sum of all weights
            let exceeding = sums |> List.tryFind (fun sum -> not (sum <= threshold))
            let describe (rejected : bool) (weight : float voption) = struct {|
                Query = query
                Threshold = roundTrip threshold
                Rejected = rejected
                QueryWeight = weight |> ValueOption.map roundTrip
            |}
            let expected = describe exceeding.IsSome (ValueSome (exceeding |> Option.defaultValue total))
            let result = applyQueryWeightMiddleware plan threshold
            let rejected =
                match result with
                | RequestError errors when errors = expectedThresholdErrors -> true
                | Direct _ -> false
                | _ ->
                    fail $"Expected the request to be accepted or rejected for its weight, but got%s{Environment.NewLine}%A{result.Content}"
                    false
            equals expected (describe rejected (result.Metadata.TryFind<float>("queryWeight")))

/// The plan of a query with two fields of the same type: the first selects a field of the weight, and the second selects a
/// field that can not be measured, as its definition is missing, so that reading its weight fails
let private planWithUnmeasurableSecondField (heavyWeight : float) =
    let childType =
        Define.Object<obj>(
            "Child",
            [
                Define.Field("heavy", StringType, (fun _ _ -> "h")).WithQueryWeight(heavyWeight)
                Define.Field("light", StringType, (fun _ _ -> "l")).WithQueryWeight(0.5)
            ]
        )
    let queryType = Define.Object<obj>("Query", [ Define.Field("child", childType, (fun _ _ -> obj ())) ])
    let executor = Executor (Schema queryType)
    let plan =
        match executor.CreateExecutionPlan "{ first: child { heavy } second: child { light } }" with
        | Ok plan -> plan
        | Error (struct (_, errors)) -> failwith $"Expected an execution plan, but the query was rejected:%s{Environment.NewLine}%A{errors}"
    match plan.Fields with
    | [ first; second ] ->
        match second.Kind with
        | SelectFields [ light ] ->
            let unmeasurable = { light with Definition = Unchecked.defaultof<_> }
            { plan with Fields = [ first; { second with Kind = SelectFields [ unmeasurable ] } ] }
        | kind -> failwith $"Expected the second field to select a field, but it is %A{kind}"
    | fields -> failwith $"Expected two fields, but got %i{fields.Length}"

[<Fact>]
let ``Query weight: A rejected request is not measured past the first field of the operation that exceeds the threshold`` () =
    // The weight below the first field of the operation takes the sum over the threshold, so the request is rejected with
    // that weight, whatever the fields after it weigh: the weight of the field below the second field can not even be read
    let plan = planWithUnmeasurableSecondField 5.0
    let result = applyQueryWeightMiddleware plan 1.0
    match result with
    | RequestError errors -> errors |> equals expectedThresholdErrors
    | _ -> fail $"Expected the request to be rejected for its weight, but got%s{Environment.NewLine}%A{result.Content}"
    result.Metadata.TryFind<float>("queryWeight")
    |> equals (ValueSome 5.0)

[<Fact>]
let ``Query weight: A weight that is not a number takes the sum over the threshold, so the fields after it are not measured`` () =
    // A number that is not one is not within the threshold, so the request is rejected where the weight is found, as it is
    // for a weight that is higher than the threshold
    let plan = planWithUnmeasurableSecondField nan
    let result = applyQueryWeightMiddleware plan 1.0
    match result with
    | RequestError errors -> errors |> equals expectedThresholdErrors
    | _ -> fail $"Expected the request to be rejected for its weight, but got%s{Environment.NewLine}%A{result.Content}"
    result.Metadata.TryFind<float>("queryWeight")
    |> ValueOption.map roundTrip
    |> equals (ValueSome "NaN")

[<Fact>]
let ``Query weight: An infinite weight of a leaf field is within an infinite threshold`` () =
    // A leaf has no sum below it: standing for it with minus infinity would make its infinite weight add up to NaN
    let childType =
        Define.Object<obj>("Child", [ Define.Field("leaf", StringType, (fun _ _ -> "l")).WithQueryWeight(infinity) ])
    let queryType = Define.Object<obj>("Query", [ Define.Field("child", childType, (fun _ _ -> obj ())) ])
    let executor = Executor (Schema queryType, [ Define.QueryWeightMiddleware (infinity, true) ])
    let result = executor.AsyncExecute ("{ child { leaf } }", getMockInputContext) |> sync
    ensureDirect result <| fun _ errors -> empty errors
    result.Metadata.TryFind<float>("queryWeight")
    |> equals (ValueSome infinity)

[<Fact>]
let ``Object list filter: Must not read a filter argument of another type as an object list filter`` () =
    // The middleware defines the filter argument for the list fields of A and B only, and the list field Names has an
    // argument of its own, which is a string and is named filter too
    let filtersOf (query : string) (variables : ImmutableDictionary<string, JsonElement>) =
        let result = executeWithVariables (parse query, variables)
        match result with
        | Direct (_, errors)
        | Deferred (_, errors, _) -> empty errors
        | _ -> fail $"Expected the data of the query, but got%s{Environment.NewLine}%A{result.Content}"
        reportedFilters result
    let noVariables = ImmutableDictionary<string, JsonElement>.Empty
    let text = noVariables.Add ("f", JsonDocument.Parse("\"x\"").RootElement)
    filtersOf "{ Names (filter : \"x\") }" noVariables |> equals []
    filtersOf "query ($f : String) { Names (filter : $f) }" text |> equals []
    // The fields whose plans the middleware looks into
    filtersOf "{ Names (filter : \"x\") @stream }" noVariables |> equals []
    filtersOf "{ Names (filter : \"x\") @defer }" noVariables |> equals []
    filtersOf "{ ... @defer { Names (filter : \"x\") } }" noVariables |> equals []
    // The filter of a list field of A is still reported
    filtersOf "{ A (id : 1) { subjects (filter : { id : 2 }) { __typename } } Names (filter : \"x\") }" noVariables
    |> equals [ struct ([ "A"; "subjects" ], Equals ({ FieldName = "id"; Value = 2L }, null)) ]

/// <summary>
/// An executor with the object list filter middleware, whose field <c>city.ids</c> takes a nullable filter of another type of
/// object list filters than the one of the middleware, with the given default. The type takes an ID as a literal, which the
/// type of the middleware does not, and rejects every other literal, a null one included.
/// </summary>
let private createIdFilterExecutorWith (filterArgumentOf : InputCustomDefinition<ObjectListFilter> -> InputFieldDef) =
    let idFilterType = {
        ObjectListFilterType with
            Name = "IdFilter"
            // Validation lets through the kinds of literals that a type declares only
            AcceptedLiterals = InputLiteralKinds.Int
            CoerceInput =
                fun inputContext input variables ->
                    match input with
                    | InlineConstant (IntValue id) -> Ok (Equals ({ FieldName = "id"; Value = id }, null))
                    // A variable holds the filter that its value was coerced to, or null
                    | InlineConstant (VariableName _) -> ObjectListFilterType.CoerceInput inputContext input variables
                    | _ -> IGQLError.createResultErrorList $"Expected an ID, but got %A{input}"
    }
    let buildingType =
        Define.Object<Building>("Building", [ Define.Field ("id", IntType, (fun _ (building : Building) -> building.Id)) ])
    let filterArgument = filterArgumentOf idFilterType
    let cityType =
        Define.Object<Root>("City", [ Define.Field ("ids", ListOf IntType, [ filterArgument ], (fun _ _ -> Seq.empty)) ])
    let queryType =
        Define.Object<Root>(
            "Query",
            [
                Define.Field ("buildings", ListOf buildingType, (fun _ _ -> Seq.empty))
                Define.Field ("city", cityType, (fun _ root -> root))
            ]
        )
    Executor (Schema queryType, [ Define.ObjectListFilterMiddleware<Root, Building>(true) ])

/// The executor of createIdFilterExecutorWith whose nullable filter argument has the given default
let private createIdFilterExecutor (defaultFilter : ObjectListFilter voption) =
    // The default of a nullable argument is an option, as the executor holds it
    createIdFilterExecutorWith (fun idFilterType ->
        Define.Input ("filter", Nullable idFilterType, ?defaultValue = (defaultFilter |> ValueOption.map Some))
    )

/// The filters that the middleware reports for a query that the executor runs without errors
let private reportedFiltersOf (executor : Executor<Root>) (query : string) =
    let result = executor.AsyncExecute (query, getMockInputContext, { clientId = 1 }) |> sync
    ensureDirect result <| fun _ errors -> empty errors
    reportedFilters result

[<Fact>]
let ``Object list filter: Must coerce a literal filter by the type of the argument`` () =
    // Another type of object list filters may take literals that the type of the middleware rejects, such as an ID
    reportedFiltersOf (createIdFilterExecutor ValueNone) "{ city { ids(filter: 2) } }"
    |> equals [ struct ([ "city"; "ids" ], Equals ({ FieldName = "id"; Value = 2L }, null)) ]

[<Fact>]
let ``Object list filter: Must not give a null literal to the type of a nullable argument`` () =
    // The executor takes a null literal for the absence of a filter without asking the type of the argument, which rejects it
    reportedFiltersOf (createIdFilterExecutor ValueNone) "{ city { ids(filter: null) } }"
    |> equals []

[<Fact>]
let ``Object list filter: Must report the default of the argument where the executor applies it`` () =
    let defaultFilter = Equals ({ FieldName = "id"; Value = 7L }, null)
    let filtersOf = reportedFiltersOf (createIdFilterExecutor (ValueSome defaultFilter))
    let defaultFilters = [ struct ([ "city"; "ids" ], defaultFilter) ]

    // The default replaces an argument that is omitted, one with a variable that the request omits included
    filtersOf "{ city { ids } }" |> equals defaultFilters
    filtersOf "query ($filter: IdFilter) { city { ids(filter: $filter) } }" |> equals defaultFilters

    // A null is a value, which turns the default off, so there is no filter
    filtersOf "{ city { ids(filter: null) } }" |> equals []

    // A filter that the request gives is the one that is applied
    filtersOf "{ city { ids(filter: 2) } }"
    |> equals [ struct ([ "city"; "ids" ], Equals ({ FieldName = "id"; Value = 2L }, null)) ]

[<Fact>]
let ``Object list filter: Must report the default of a struct nullable argument where the executor applies it`` () =
    let defaultFilter = Equals ({ FieldName = "id"; Value = 7L }, null)
    let filtersOfDefault (defaultValue : ObjectListFilter voption) =
        reportedFiltersOf
            (createIdFilterExecutorWith (fun idFilterType -> Define.Input ("filter", StructNullable idFilterType, defaultValue)))
            "{ city { ids } }"

    filtersOfDefault (ValueSome defaultFilter)
    |> equals [ struct ([ "city"; "ids" ], defaultFilter) ]
    // A default of no filter filters nothing
    filtersOfDefault ValueNone |> equals []

[<Fact>]
let ``Object list filter: Must return the filter of a subscription field in Metadata`` () =
    // The executor has no arguments on record for the fields of a subscription: they are in the definition of the field
    let buildingType =
        Define.Object<Building>("Building", [ Define.Field ("id", IntType, (fun _ (building : Building) -> building.Id)) ])
    let queryType =
        Define.Object<Root>("Query", [ Define.Field ("buildings", ListOf buildingType, (fun _ _ -> Seq.empty)) ])
    let subscriptionType =
        Define.SubscriptionObject<Root> (
            "Subscription",
            [
                Define.SubscriptionField (
                    "buildings",
                    queryType,
                    ListOf buildingType,
                    "The buildings that are added",
                    [ Define.Input ("filter", Nullable ObjectListFilterType) ],
                    (fun _ _ (buildings : Building seq) -> Some buildings)
                )
            ]
        )
    let schema = Schema (queryType, subscription = subscriptionType)
    let executor = Executor (schema, [ Define.ObjectListFilterMiddleware<Building, Building>(true) ])
    let query = "subscription ($filter: ObjectListFilter) { buildings(filter: $filter) { id } }"
    let variables = ImmutableDictionary<string, JsonElement>.Empty.Add ("filter", JsonDocument.Parse("{ \"id\": 2 }").RootElement)
    let result =
        executor.AsyncExecute (query, getMockInputContext, { clientId = 1 }, variables)
        |> sync
    match result with
    | Stream _ -> ()
    | _ -> fail $"Expected the events of the subscription, but got%s{Environment.NewLine}%A{result.Content}"
    reportedFilters result
    |> equals [ struct ([ "buildings" ], Equals ({ FieldName = "id"; Value = 2.0 }, null)) ]

[<Fact>]
let ``Object list filter: Must not return the filters of excluded fields in Metadata`` () =
    let filtersOf (query : string) =
        let result = execute (parse query)
        match result with
        | Direct (_, errors)
        | Deferred (_, errors, _) -> empty errors
        | _ -> fail $"Expected the data of the query, but got%s{Environment.NewLine}%A{result.Content}"
        reportedFilters result
    let filteredList = "subjects(filter : { id : 2 }) @defer { __typename }"

    // Nothing under an excluded field is executed, so nothing there is filtered
    filtersOf $"{{ B (id : 4) {{ id }} A (id : 1) @skip(if : true) {{ %s{filteredList} }} }}"
    |> equals []
    filtersOf "{ B (id : 4) { id subjects(filter : { id : 2 }) @include(if : false) { __typename } } }"
    |> equals []

    // The same field filters the list where it is not excluded
    filtersOf $"{{ B (id : 4) {{ id }} A (id : 1) @skip(if : false) {{ %s{filteredList} }} }}"
    |> equals [ struct ([ "A"; "subjects" ], Equals ({ FieldName = "id"; Value = 2L }, null)) ]

[<Fact>]
let ``Object list filter: Must not return the filters of excluded deferred fragments in Metadata`` () =
    let query =
        parse
            """query testQuery {
                B (id : 4) {
                    ... @defer @include(if: false) @skip(if: false) {
                        first : subjects (filter : { id : 2 }) { ...Value }
                    }
                    ... @defer {
                        third : subjects (filter : { id : 6 }) { ...Value }
                    }
                }
        }

        fragment Value on Subject {
                ...on A {
                    id
                }
                ...on B {
                    id
                }
        }"""
    let result = execute query
    ensureDeferred result <| fun _ errors _ -> empty errors
    reportedFilters result
    |> equals [ struct ([ "B"; "third" ], Equals ({ FieldName = "id"; Value = 6L }, null)) ]
