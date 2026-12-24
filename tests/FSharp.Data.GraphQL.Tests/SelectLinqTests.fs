// The MIT License (MIT)
// Copyright (c) 2016 Bazinga Technologies Inc
[<Xunit.TraitAttribute (Tests.TraitType.Category, Tests.TraitName.Linq)>]
module FSharp.Data.GraphQL.Tests.LinqTests

open Xunit
open System
open System.Collections.Immutable
open System.Linq
open System.Text.Json
open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Linq
open FSharp.Data.GraphQL.Types

type Contact =
    { Email : string }

type Person =
    { ID : int
      FirstName : string
      LastName : string
      Contact : Contact
      Friends : Contact list }

let Contact = Define.Object("Contact", [ Define.Field("email", StringType, fun _ x -> x.Email) ])

let Person =
    Define.Object<Person>("Person",
                          [ Define.Field("id", IDType, fun _ x -> string x.ID)
                            Define.AutoField("firstName", StringType)
                            Define.Field("lastName", StringType, fun _ x -> x.LastName)
                            Define.Field("fullName", StringType, fun _ x -> x.FirstName + " " + x.LastName)
                            Define.Field("contact", Contact, fun _ x -> x.Contact)
                            Define.Field("email", StringType, fun _ x -> x.Contact.Email)
                            Define.Field("friends", ListOf Contact, fun _ x -> x.Friends) ])

let data =
    [ { ID = 4
        FirstName = "Ben"
        LastName = "Adams"
        Contact = { Email = "b.adams@gmail.com" }
        Friends =
            [ { Email = "j.abrams@gmail.com" }
              { Email = "l.trif@gmail.com" } ] }
      { ID = 2
        FirstName = "Jonathan"
        LastName = "Abrams"
        Contact = { Email = "j.abrams@gmail.com" }
        Friends = [] }
      { ID = 7
        FirstName = "Jeneffer"
        LastName = "Trif"
        Contact = { Email = "j.trif@gmail.com" }
        Friends = [ { Email = "j.abrams@gmail.com" } ] } ]


let internal undefined<'t> = Unchecked.defaultof<'t>

let resolveRoot ctx () =
    let info = ctx.ExecutionInfo
    let queryable = data.AsQueryable()
    let result = queryable.Apply(info, getMockInputContext) |> Seq.toList
    result

let linqArgs =
    [ Define.Input("id", Nullable IDType)
      Define.Input("skip", Nullable IntType)
      Define.Input("take", Nullable IntType)
      Define.Input("orderBy", Nullable StringType)
      Define.Input("orderByDesc", Nullable StringType)
      Define.Input("first", Nullable IntType)
      Define.Input("last", Nullable IntType)
      Define.Input("before", Nullable StringType)
      Define.Input("after", Nullable StringType) ]

let schema =
    Schema (
        Define.Object (
            "RootQuery",
            [
                Define.Field (
                    "people",
                    ListOf Person,
                    "",
                    linqArgs,
                    fun ctx () ->
                        let info = ctx.ExecutionInfo
                        let queryable = data.AsQueryable ()
                        let result = queryable.Apply (info, getMockInputContext, ctx.Variables) |> Seq.toList
                        result
                )
                Define.Field (
                    "somePeople",
                    ListOf Person,
                    "",
                    [
                        Define.Input ("take", Nullable IntType, defaultValue = Some 1)
                        Define.Input ("ids", Nullable (ListOf IDType))
                    ],
                    fun ctx () -> data.AsQueryable().Apply (ctx.ExecutionInfo, getMockInputContext, ctx.Variables)
                )
            ]
        )
    )

let schemaProcessor = Executor(schema)

[<Fact>]
let ``LINQ interpreter works with auto-fields``() =
    let plan = schemaProcessor.CreateExecutionPlanOrFail """
    query Example {
        people {
            firstName
        }
    }
    """
    let info = plan.["people"]
    let people = data.AsQueryable().Apply(info, getMockInputContext) |> Seq.toList
    List.length people |> equals 3
    let result = List.head people
    result.FirstName |> equals "Ben"
    result.LastName |> equals undefined
    result.Contact |> equals undefined
    result.Friends |> equals undefined

[<Fact>]
let ``LINQ interpreter works with fields with defined resolvers``() =
    let plan = schemaProcessor.CreateExecutionPlanOrFail """
    query Example {
        people {
            lastName
        }
    }
    """
    let info = plan.["people"]
    let people = data.AsQueryable().Apply(info, getMockInputContext) |> Seq.toList
    List.length people |> equals 3
    let result = List.head people
    result.FirstName |> equals undefined
    result.LastName |> equals "Adams"
    result.Contact |> equals undefined
    result.Friends |> equals undefined

[<Fact>]
let ``LINQ interpreter works with fields referring to nested property resolver``() =
    let plan = schemaProcessor.CreateExecutionPlanOrFail """
    query Example {
        people {
            contact { email }
        }
    }
    """
    let info = plan.["people"]
    let people = data.AsQueryable().Apply(info, getMockInputContext) |> Seq.toList
    List.length people |> equals 3
    let result = List.head people
    result.FirstName |> equals undefined
    result.LastName |> equals undefined
    result.Contact |> equals { Email = "b.adams@gmail.com" }
    result.Friends |> equals undefined

[<Fact>]
let ``LINQ interpreter works with nested collections``() =
    let plan = schemaProcessor.CreateExecutionPlanOrFail """
    query Example {
        people {
            friends { email }
        }
    }
    """
    let info = plan.["people"]
    let people = data.AsQueryable().Apply(info, getMockInputContext) |> Seq.toList
    List.length people |> equals 3
    let result = List.head people
    result.FirstName |> equals undefined
    result.LastName |> equals undefined
    result.Contact |> equals undefined
    result.Friends |> equals [ { Email = "j.abrams@gmail.com" }
                               { Email = "l.trif@gmail.com" } ]

[<Fact>]
let ``LINQ interpreter works with nested property getters in resolve function``() =
    let plan = schemaProcessor.CreateExecutionPlanOrFail """
    query Example {
        people {
            email
        }
    }
    """
    let info = plan.["people"]
    let people = data.AsQueryable().Apply(info, getMockInputContext) |> Seq.toList
    List.length people |> equals 3
    let result = List.head people
    result.FirstName |> equals undefined
    result.LastName |> equals undefined
    // this should be resolved, because email resolver is: fun _ x -> x.Contact.Email
    result.Contact |> equals { Email = "b.adams@gmail.com" }
    result.Friends |> equals undefined

[<Fact>]
let ``LINQ interpreter resolves multiple properties from complex resolvers``() =
    let plan = schemaProcessor.CreateExecutionPlanOrFail """
    query Example {
        people {
            fullName
        }
    }
    """
    let info = plan.["people"]
    let people = data.AsQueryable().Apply(info, getMockInputContext) |> Seq.toList
    List.length people |> equals 3
    let result = List.head people
    // both FirstName and LastName should be resolved, because
    // they are accessed from within fullName function resolver
    result.FirstName |> equals "Ben"
    result.LastName |> equals "Adams"
    result.Contact |> equals undefined
    result.Friends |> equals undefined

[<Fact>]
let ``LINQ interpreter works with id arg``() =
    let plan = schemaProcessor.CreateExecutionPlanOrFail """
    query Example {
        people(id: 2) {
            id
            firstName
        }
    }
    """
    let info = plan.["people"]
    let people = data.AsQueryable().Apply(info, getMockInputContext) |> Seq.toList
    List.length people |> equals 1
    let result = List.head people
    result.ID |> equals 2
    result.FirstName |> equals "Jonathan"
    result.LastName |> equals undefined
    result.Contact |> equals undefined
    result.Friends |> equals undefined

[<Fact>]
let ``LINQ interpreter works with skip arg``() =
    let plan = schemaProcessor.CreateExecutionPlanOrFail """
    query Example {
        people(skip: 2) {
            id
            firstName
        }
    }
    """
    let info = plan.["people"]
    let people = data.AsQueryable().Apply(info, getMockInputContext) |> Seq.toList
    List.length people |> equals 1
    let result = List.head people
    result.ID |> equals 7
    result.FirstName |> equals "Jeneffer"
    result.LastName |> equals undefined
    result.Contact |> equals undefined
    result.Friends |> equals undefined

[<Fact>]
let ``LINQ interpreter works with take arg``() =
    let plan = schemaProcessor.CreateExecutionPlanOrFail """
    query Example {
        people(take: 2) {
            id
            firstName
        }
    }
    """
    let info = plan.["people"]
    let people = data.AsQueryable().Apply(info, getMockInputContext) |> Seq.toList
    List.length people |> equals 2
    let result = people |> List.map (fun p -> (p.ID, p.FirstName))
    result |> equals [ (4, "Ben")
                       (2, "Jonathan") ]

[<Fact>]
let ``LINQ interpreter works with orderBy arg``() =
    let plan = schemaProcessor.CreateExecutionPlanOrFail """
    query Example {
        people(orderBy: "firstName") {
            id
            firstName
        }
    }
    """
    let info = plan.["people"]
    let people = data.AsQueryable().Apply(info, getMockInputContext) |> Seq.toList
    List.length people |> equals 3
    let result = people |> List.map (fun p -> (p.ID, p.FirstName))
    result |> equals [ (4, "Ben")
                       (7, "Jeneffer")
                       (2, "Jonathan") ]

[<Fact>]
let ``LINQ interpreter works with orderByDesc arg``() =
    let plan = schemaProcessor.CreateExecutionPlanOrFail """
    query Example {
        people(orderByDesc: "firstName") {
            id
            firstName
        }
    }
    """
    let info = plan.["people"]
    let people = data.AsQueryable().Apply(info, getMockInputContext) |> Seq.toList
    List.length people |> equals 3
    let result = people |> List.map (fun p -> (p.ID, p.FirstName))
    result |> equals [ (2, "Jonathan")
                       (7, "Jeneffer")
                       (4, "Ben") ]


[<Theory>]
[<InlineData("people", "{ people(id: null) { id } }", "4,2,7")>]
[<InlineData("people", "{ people(skip: null) { id } }", "4,2,7")>]
[<InlineData("people", "{ people(take: null) { id } }", "4,2,7")>]
[<InlineData("people", "{ people(orderBy: null, orderByDesc: null) { id } }", "4,2,7")>]
[<InlineData("somePeople", "{ somePeople { id } }", "4")>]
[<InlineData("somePeople", "{ somePeople(take: null) { id } }", "4,2,7")>]
let ``LINQ interpreter applies nothing for a null arg`` (field : string, query : string, expected : string) =
    let plan = schemaProcessor.CreateExecutionPlanOrFail query
    let people = data.AsQueryable().Apply (plan.[field], getMockInputContext)
    String.Join (",", people |> Seq.map _.ID)
    |> equals expected

[<Theory>]
[<InlineData("somePeople", "query($take: Int) { somePeople(take: $take) { id } }", """{ "take": 2 }""", "4,2")>]
[<InlineData("somePeople", "query($take: Int) { somePeople(take: $take) { id } }", """{ "take": null }""", "4,2,7")>]
[<InlineData("somePeople", "query($take: Int) { somePeople(take: $take) { id } }", "{}", "4")>]
[<InlineData("people", "query($take: Int) { people(take: $take) { id } }", """{ "take": 2 }""", "4,2")>]
[<InlineData("people", "query($take: Int) { people(take: $take) { id } }", """{ "take": null }""", "4,2,7")>]
[<InlineData("people", "query($take: Int) { people(take: $take) { id } }", "{}", "4,2,7")>]
let ``LINQ interpreter tells a null variable arg from an omitted one``
    (field : string, query : string, variables : string, expected : string)
    =
    use document = JsonDocument.Parse variables
    let variables = document.RootElement.Deserialize<ImmutableDictionary<string, JsonElement>> serializerOptions

    // The request goes through the resolver of the field, which has to give Apply the variables
    let result = sync <| schemaProcessor.AsyncExecute (query, getMockInputContext, variables = variables)

    let people = expected.Split ',' |> Array.map (fun personId -> NameValueLookup.ofList [ "id", personId ])

    ensureDirect result <| fun data errors ->
        empty errors
        data |> equals (NameValueLookup.ofList [ field, people ])

[<Fact>]
let ``LINQ interpreter gives a null arg to an applicator of the caller`` () =
    let plan = schemaProcessor.CreateExecutionPlanOrFail "{ people(take: null) { id } }"
    let values = ResizeArray<obj> ()
    let record : ArgApplication =
        fun expression callable ->
            values.Add callable.Argument.Value
            expression

    data.AsQueryable().Apply (plan.["people"], getMockInputContext, applicators = Map.ofArray [| "take", record |])
    |> Seq.length
    |> equals 3
    Assert.Single values |> Assert.Null

[<Theory>]
[<InlineData("people", "query($take: Int) { people(take: $take) { id } }", "take")>]
[<InlineData("somePeople", "query($id: ID!) { somePeople(ids: [$id]) { id } }", "ids")>]
let ``LINQ interpreter needs the variables of the request for an arg that refers to a variable``
    (field : string, query : string, argument : string)
    =
    let plan = schemaProcessor.CreateExecutionPlanOrFail query

    let error =
        Assert.Throws<ArgumentException> (fun () -> data.AsQueryable().Apply (plan.[field], getMockInputContext) |> ignore)

    Assert.Contains ($"'%s{argument}'", error.Message, StringComparison.Ordinal)

[<Fact>]
let ``LINQ interpreter applies to a resolver that returns the query itself`` () =
    let result = sync <| schemaProcessor.AsyncExecute ("{ somePeople { id } }", getMockInputContext)
    // The take argument of the field defaults to 1
    let taken = [| NameValueLookup.ofList [ "id", "4" ] |]

    ensureDirect result <| fun data errors ->
        empty errors
        data |> equals (NameValueLookup.ofList [ "somePeople", taken ])
