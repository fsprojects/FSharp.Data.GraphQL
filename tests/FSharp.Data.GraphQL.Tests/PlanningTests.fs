// The MIT License (MIT)
// Copyright (c) 2016 Bazinga Technologies Inc
module FSharp.Data.GraphQL.Tests.PlanningTests

#nowarn "25"
#nowarn "40"

open System
open System.Collections.Immutable
open System.Text.Json
open System.Threading.Tasks
open Xunit
open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Ast
open FSharp.Data.GraphQL.Types
open FSharp.Data.GraphQL.Parser
open FSharp.Data.GraphQL.Planning
open FSharp.Data.GraphQL.Execution
open FSharp.Data.GraphQL.Validation

type Person =
    { firstName : string
      lastName : string
      age : int }

type Animal =
    { name : string
      species : string }

type Named =
    | Animal of Animal
    | Person of Person

let people =
    [ { firstName = "John"
        lastName = "Doe"
        age = 21 } ]

let animals =
    [ { name = "Max"
        species = "Dog" } ]

let rec Person =
    DefineRec.Object(
        name = "Person",
        fieldsFn = (fun () ->
            [ Define.Field("firstName", StringType, fun _ person -> person.firstName)
              Define.Field("lastName", StringType, fun _ person -> person.lastName)
              Define.Field("age", IntType, fun _ person -> person.age)
              Define.Field("name", StringType, fun _ person -> person.firstName + " " + person.lastName)
              Define.Field("friends", ListOf Person, fun _ _ -> []) ]), interfaces = [ INamed ])

and Animal =
    Define.Object(name = "Animal",
                  fields = [ Define.Field("name", StringType, fun _ animal -> animal.name)
                             Define.Field("species", StringType, fun _ animal -> animal.species) ], interfaces = [ INamed ])

and INamed = Define.Interface<obj>("INamed", [ Define.Field("name", StringType) ])

and UNamed =
    Define.Union(
        "UNamed", [ Person; Animal ],
        function
        | Animal a -> box a
        | Person p -> upcast p)

[<Fact>]
let ``Planning must retain correct types for leafs``() =
    let schema = Schema(Person)
    let schemaProcessor = Executor(schema)
    let query = """{
        firstName
        lastName
        age
    }"""
    let plan = schemaProcessor.CreateExecutionPlanOrFail(query)
    plan.RootDef |> equals (upcast Person)
    equals 3 plan.Fields.Length
    plan.Fields
    |> List.map (fun info -> (info.Identifier, info.ParentDef, info.ReturnDef))
    |> equals [ ("firstName", upcast Person, upcast StringType)
                ("lastName", upcast Person, upcast StringType)
                ("age", upcast Person, upcast IntType) ]

[<Fact>]
let ``Planning must work with fragments``() =
    let schema = Schema(Person)
    let schemaProcessor = Executor(schema)
    let query = """query Example {
        ...named
        age
    }
    fragment named on Person {
        firstName
        lastName
    }"""
    let plan = schemaProcessor.CreateExecutionPlanOrFail(query)
    plan.RootDef |> equals (upcast Person)
    equals 3 plan.Fields.Length
    plan.Fields
    |> List.map (fun info -> (info.Identifier, info.ParentDef, info.ReturnDef))
    |> equals [ ("firstName", upcast Person, upcast StringType)
                ("lastName", upcast Person, upcast StringType)
                ("age", upcast Person, upcast IntType) ]

[<Fact>]
let ``Planning must work with parallel fragments``() =
    let schema = Schema(Person)
    let schemaProcessor = Executor(schema)
    let query = """query Example {
        ...fnamed
        ...lnamed
        age
    }
    fragment fnamed on Person {
        firstName
    }
    fragment lnamed on Person {
        lastName
    }
    """
    let plan = schemaProcessor.CreateExecutionPlanOrFail(query)
    plan.RootDef |> equals (upcast Person)
    equals 3 plan.Fields.Length
    plan.Fields
    |> List.map (fun info -> (info.Identifier, info.ParentDef, info.ReturnDef))
    |> equals [ ("firstName", upcast Person, upcast StringType)
                ("lastName", upcast Person, upcast StringType)
                ("age", upcast Person, upcast IntType) ]

[<Fact>]
let ``Planning must retain correct types for lists``() =
    let Query = Define.Object("Query", [ Define.Field("people", ListOf Person, fun _ () -> people) ])
    let schema = Schema(Query)
    let schemaProcessor = Executor(schema)
    let query = """{
        people {
            firstName
            lastName
            friends {
                firstName
                lastName
            }
        }
    }"""
    let PersonList : OutputDef<Person list> = ListOf Person
    let plan = schemaProcessor.CreateExecutionPlanOrFail(query)
    equals 1 plan.Fields.Length
    let listInfo = plan.Fields.Head
    listInfo.Identifier |> equals "people"
    listInfo.ReturnDef |> equals (upcast PersonList)
    let (ResolveCollection(info)) = listInfo.Kind
    info.ParentDef |> equals (upcast PersonList)
    info.ReturnDef |> equals (upcast Person)
    let (SelectFields(innerFields)) = info.Kind
    equals 3 innerFields.Length
    innerFields
    |> List.map (fun i -> (i.Identifier, i.ParentDef, i.ReturnDef))
    |> equals [ ("firstName", upcast Person, upcast StringType)
                ("lastName", upcast Person, upcast StringType)
                ("friends", upcast Person, upcast PersonList) ]
    let (ResolveCollection(friendInfo)) = (innerFields |> List.find (fun i -> i.Identifier = "friends")).Kind
    friendInfo.ParentDef |> equals (upcast PersonList)
    friendInfo.ReturnDef |> equals (upcast Person)

[<Fact>]
let ``Planning must merge the selections of a field selected more than once``() =
    let Query = Define.Object("Query", [ Define.Field("people", ListOf Person, fun _ () -> people) ])
    let schema = Schema(Query)
    let schemaProcessor = Executor(schema)
    // The field is selected three times under one response name, with other fields between the selections
    let query = """{
        people { firstName }
        people { age friends { firstName } }
        people { lastName friends { lastName } }
    }"""
    let plan = schemaProcessor.CreateExecutionPlanOrFail(query)
    plan.Fields |> List.map _.Identifier |> equals [ "people" ]
    let (ResolveCollection(personInfo)) = plan.Fields.Head.Kind
    let (SelectFields(personFields)) = personInfo.Kind
    personFields
    |> List.map _.Identifier
    |> equals [ "firstName"; "age"; "friends"; "lastName" ]
    // The selections under the field selected twice are merged as well
    let (ResolveCollection(friendInfo)) = (personFields |> List.find (fun i -> i.Identifier = "friends")).Kind
    let (SelectFields(friendFields)) = friendInfo.Kind
    friendFields
    |> List.map _.Identifier
    |> equals [ "firstName"; "lastName" ]

let private peopleExecutor =
    Executor(Schema(Define.Object("Query", [ Define.Field("people", ListOf Person, fun _ () -> people) ])))

let private namesSchemaConfig = { SchemaConfig.Default with Types = [ Person; Animal ] }

/// An executor of a schema whose `names` field is a list of an interface that people and animals implement
let private interfaceNamesExecutor =
    Executor(Schema(Define.Object("Query", [ Define.Field("names", ListOf INamed, fun _ () -> []) ]), config = namesSchemaConfig))

/// An executor of a schema whose `names` field is a list of a union of people and animals
let private unionNamesExecutor =
    Executor(Schema(Define.Object("Query", [ Define.Field("names", ListOf UNamed, fun _ () -> []) ]), config = namesSchemaConfig))

/// The plan of the only field a query selects at its root
let private planRootField (executor : Executor<unit>) (query : string) =
    let plan = executor.CreateExecutionPlanOrFail(query)
    single plan.Fields

/// The fields planned under a field, however the field is wrapped
let rec private fieldsUnder (field : ExecutionInfo) =
    match field.Kind with
    | ResolveCollection inner
    | ResolveDeferred inner
    | ResolveLive inner
    | ResolveStreamed (inner, _) -> fieldsUnder inner
    | SelectFields fields -> fields
    | kind -> failwith $"Expected the field '%s{field.Identifier}' to select fields, but it was planned as %A{kind}"

/// The fields planned under a list of an abstract type for one of the object types it can be
let private fieldsUnderOfType (typeName : string) (field : ExecutionInfo) =
    let (ResolveCollection(info)) = field.Kind
    let (ResolveAbstraction(typeFields)) = info.Kind
    typeFields |> Map.find typeName

/// The fields as the identifiers, a deferred fragment with its id and label and, in brackets, the fields it delivers
let rec private describeFields (fields : ExecutionInfo list) : string[] =
    fields
    |> Seq.map (fun field ->
        match field.Kind with
        | ResolveDeferredFragment (label, fragmentId, _, fragmentFields) ->
            let label = label |> ValueOption.map (fun label -> $", label '%s{label}'") |> ValueOption.defaultValue ""
            let delivered = String.Join (", ", describeFields fragmentFields)
            $"%s{field.Identifier} (id %i{fragmentId}%s{label}) [%s{delivered}]"
        | _ -> field.Identifier
    )
    |> Seq.toArray

/// How a field is planned: the way it is wrapped, then the fields selected under it
let private describeField (field : ExecutionInfo) =
    let wrapper =
        match field.Kind with
        | ResolveDeferred _ -> "deferred"
        | ResolveLive _ -> "live"
        | ResolveStreamed _ -> "streamed"
        | _ -> "plain"
    let selected = String.Join (", ", describeFields (fieldsUnder field))
    $"%s{wrapper} [%s{selected}]"

/// The variables of a request that skip or do not skip the first and the second selection of a field
let private skipVariables (skipFirst : bool) (skipSecond : bool) =
    ImmutableDictionary<string, obj>.Empty.Add("skipFirst", box skipFirst).Add("skipSecond", box skipSecond)

/// The fields that a request with the variables executes at the root of the operation, which are the fields of its plan with
/// the variables applied: the selections that a condition excludes are gone and those of a field are merged
let private executedFields (plan : ExecutionPlan) (variables : ImmutableDictionary<string, obj>) =
    match applyVariables DocumentLimitsDefaults.MaxPlannedFields variables plan.Fields with
    | Ok fields -> fields
    | Error errors -> failwith $"Expected to apply the variables to the plan, but got the errors %A{errors}"

[<Fact>]
let ``Applying the variables must leave a field selected more than once to the selections that are included``() =
    // The selections of a field that have other conditions stay apart in the plan, and the variables of a request decide
    // which of them are executed
    let describeWhenSkipping query skipFirst skipSecond =
        let plan = peopleExecutor.CreateExecutionPlanOrFail(query)
        executedFields plan (skipVariables skipFirst skipSecond) |> List.map describeField |> Seq.toArray
    let describeSkipping = describeWhenSkipping """query ($skipFirst : Boolean!, $skipSecond : Boolean!) {
            people @skip(if: $skipFirst) { firstName }
            people @skip(if: $skipSecond) { lastName }
        }"""
    // The field is left out of the response only when both of its selections are skipped, and has the fields of those that are not
    describeSkipping false false |> equals [| "plain [firstName, lastName]" |]
    describeSkipping true false |> equals [| "plain [lastName]" |]
    describeSkipping false true |> equals [| "plain [firstName]" |]
    describeSkipping true true |> equals [||]
    // A field selected by both selections is there as far as any of them includes it
    let describeSharedSkipping = describeWhenSkipping """query ($skipFirst : Boolean!, $skipSecond : Boolean!) {
            people { firstName @skip(if: $skipFirst) }
            people { firstName @skip(if: $skipSecond) }
        }"""
    describeSharedSkipping false false |> equals [| "plain [firstName]" |]
    describeSharedSkipping true false |> equals [| "plain [firstName]" |]
    describeSharedSkipping false true |> equals [| "plain [firstName]" |]
    describeSharedSkipping true true |> equals [| "plain []" |]

[<Theory>]
[<InlineData "{ people { firstName @skip(if: true) firstName } }">]
[<InlineData "{ people { firstName firstName @skip(if: true) } }">]
[<InlineData "{ people { firstName @include(if: false) firstName } }">]
let ``Applying the variables must leave a leaf field that one of its selections includes`` (query : string) =
    let plan = peopleExecutor.CreateExecutionPlanOrFail query
    executedFields plan ImmutableDictionary.Empty
    |> List.map describeField
    |> Seq.toArray
    |> equals [| "plain [firstName]" |]

[<Theory>]
// The selections of a field under other conditions are kept apart, so only the streamed one is executed
[<InlineData("{ people @skip(if: true) { firstName } ... { people @stream { lastName } } }", "streamed [lastName]")>]
// The same goes for a plain selection after a skipped streamed one
[<InlineData("{ people @skip(if: true) @stream { firstName } ... { people { lastName } } }", "plain [lastName]")>]
// The field is delivered with its object as soon as one of the included selections asks for that
[<InlineData("{ people @skip(if: true) { firstName } ... { people @stream { lastName } } ... { people { lastName } } }", "plain [lastName]")>]
let ``Applying the variables must execute only the selections of a field that are included`` (query : string, expected : string) =
    let plan = peopleExecutor.CreateExecutionPlanOrFail query
    executedFields plan ImmutableDictionary.Empty
    |> List.map describeField
    |> Seq.toArray
    |> equals [| expected |]

[<Theory>]
[<InlineData true>]
[<InlineData false>]
let ``Applying the variables must handle a field selected very many times under conditions without overflowing the stack``
    (skipFirst : bool)
    =
    // The conditions of the selections are evaluated one after another: a call nested in the one before for each of them would
    // overflow the stack, which ends the process. A call for each of six thousand selections overflows 256 KiB
    let selections = String.replicate 6_000 "people @skip(if: $skipFirst) { firstName } "
    let plan = peopleExecutor.CreateExecutionPlanOrFail $"query ($skipFirst : Boolean!) {{ %s{selections} }}"
    let variables = skipVariables skipFirst false
    let executed =
        runOnThread (256 * 1024) (TimeSpan.FromSeconds 10.0) (fun () ->
            executedFields plan variables |> Seq.map describeField |> Seq.toArray
        )
    executed |> equals (if skipFirst then [||] else [| "plain [firstName]" |])

[<Fact>]
let ``Applying the variables must leave a field selected in a skipped fragment and again outside of it to the selection outside``() =
    let plan =
        peopleExecutor.CreateExecutionPlanOrFail """query ($skipFirst : Boolean!) {
            ... @skip(if: $skipFirst) { people { firstName } }
            people { lastName }
        }"""

    let describeSkipping skipFirst = executedFields plan (skipVariables skipFirst false) |> List.map describeField |> Seq.toArray
    // The selection outside of the fragment is never skipped
    describeSkipping false |> equals [| "plain [firstName, lastName]" |]
    describeSkipping true |> equals [| "plain [lastName]" |]

[<Fact>]
let ``Applying the variables must not defer a field that another selection of the same field selects directly``() =
    // The plan holds the field in the fragment as well, and the variables of a request decide which fragments are deferred
    let describeExecuted query (find : ExecutionInfo -> ExecutionInfo) =
        let plan = peopleExecutor.CreateExecutionPlanOrFail(query)
        executedFields plan ImmutableDictionary.Empty |> single |> find |> fieldsUnder |> describeFields

    let describePeople query = describeExecuted query id
    // The field is delivered with the object and left out of the fragment, whichever selection comes first
    describePeople "{ people { firstName } people { ... @defer { firstName lastName } } }"
    |> equals [| "firstName"; "@defer#0 (id 0) [lastName]" |]
    describePeople "{ people { ... @defer { firstName lastName } } people { firstName } }"
    |> equals [| "firstName"; "@defer#0 (id 0) [lastName]" |]
    // A fragment left without fields delivers nothing
    describePeople "{ people { firstName lastName } people { ... @defer { firstName lastName } } }"
    |> equals [| "firstName"; "lastName" |]
    // The same goes for the fields under a field selected more than once, at any depth
    let describeFriends query =
        describeExecuted query (fun people -> fieldsUnder people |> List.find (fun field -> field.Identifier = "friends"))
    describeFriends "{ people { friends { firstName } } people { friends { ... @defer { firstName lastName } } } }"
    |> equals [| "firstName"; "@defer#0 (id 0) [lastName]" |]

[<Fact>]
let ``Planning must merge the selections of a deferred, live or streamed field selected more than once``() =
    let describeFriends query =
        planRootField peopleExecutor query
        |> fieldsUnder
        |> List.find (fun field -> field.Identifier = "friends")
        |> describeField
    // Every selection of the field defers or streams it alike, so the merged field does, with everything they select
    describeFriends "{ people { friends @stream { firstName } } people { friends @stream { lastName } } }"
    |> equals "streamed [firstName, lastName]"
    describeFriends "{ people { friends @defer { firstName } } people { friends @defer { lastName } } }"
    |> equals "deferred [firstName, lastName]"
    // A selection that asks for the field to be live makes all of it live
    describeFriends "{ people { friends @live { firstName } } people { friends @live { lastName } } }"
    |> equals "live [firstName, lastName]"
    describeFriends "{ people { friends { firstName } } people { friends @live { lastName } } }"
    |> equals "live [firstName, lastName]"
    // A selection that does not defer or stream the field asks for it with its object, which then holds all of it, and so does
    // a selection that defers or streams it another way
    describeFriends "{ people { friends { firstName } } people { friends @stream { lastName } } }"
    |> equals "plain [firstName, lastName]"
    describeFriends "{ people { friends @stream { firstName } } people { friends { lastName } } }"
    |> equals "plain [firstName, lastName]"
    describeFriends "{ people { friends @stream { firstName } } people { friends @defer { lastName } } }"
    |> equals "plain [firstName, lastName]"
    describeFriends "{ people { friends { firstName } } people { friends { lastName } } }"
    |> equals "plain [firstName, lastName]"
    // also one that streams it between two that do not
    describeFriends "{ people { friends { firstName } } people { friends @stream { lastName } } people { friends { age } } }"
    |> equals "plain [firstName, lastName, age]"

[<Fact>]
let ``Planning must merge the selections of a streamed field of an abstract type selected more than once``() =
    let describeFriends executor query =
        planRootField executor query
        |> fieldsUnderOfType "Person"
        |> List.find (fun field -> field.Identifier = "friends")
        |> describeField
    // The selections under the same type condition are merged by the abstraction, whichever abstract type it is
    describeFriends interfaceNamesExecutor "{ names { ... on Person { friends @stream { firstName } } ... on Person { friends @stream { lastName } } } }"
    |> equals "streamed [firstName, lastName]"
    describeFriends unionNamesExecutor "{ names { ... on Person { friends @stream { firstName } friends @stream { lastName } } } }"
    |> equals "streamed [firstName, lastName]"

[<Fact>]
let ``Planning must keep the deferred fragments of every selection of a field selected more than once``() =
    let describePeople query = planRootField peopleExecutor query |> fieldsUnder |> describeFields
    // The fragments of the selections are numbered after each other, as every one of them has an id of its own
    describePeople """{
        people { ... @defer(label: "first") { firstName } }
        people { ... @defer(label: "last") { lastName } }
    }"""
    |> equals [| "@defer#0 (id 0, label 'first') [firstName]"; "@defer#1 (id 1, label 'last') [lastName]" |]
    describePeople """{
        people { ... @defer(label: "first") { firstName } }
        people { ... @defer(label: "last") { lastName } }
        people { ... @defer(label: "age") { age } }
    }"""
    |> equals [| "@defer#0 (id 0, label 'first') [firstName]"
                 "@defer#1 (id 1, label 'last') [lastName]"
                 "@defer#2 (id 2, label 'age') [age]" |]
    // also when a fragment is nested in a deferred fragment, as the ids follow the order of the document
    describePeople """{
        people { ... @defer(label: "outer") { ... @defer(label: "inner") { firstName } } }
        people { ... @defer(label: "last") { lastName } }
    }"""
    |> equals [| "@defer#0 (id 0, label 'outer') [@defer#1 (id 1, label 'inner') [firstName]]"
                 "@defer#2 (id 2, label 'last') [lastName]" |]
    // and when the selection is merged with the selection of a fragment spread
    describePeople """query {
        people { ... @defer(label: "first") { firstName } }
        ...Last
    }
    fragment Last on Query {
        people { ... @defer(label: "last") { lastName } }
    }"""
    |> equals [| "@defer#0 (id 0, label 'first') [firstName]"; "@defer#1 (id 1, label 'last') [lastName]" |]

[<Fact>]
let ``Planning must keep the deferred fragments of every selection of a field of an abstract type selected more than once``() =
    let namesField =
        planRootField interfaceNamesExecutor """{
            names { ... @defer(label: "first") { name } }
            names { ... @defer(label: "last") { name } }
        }"""
    // Each object type the field can be has both fragments
    for typeName in [| "Person"; "Animal" |] do
        namesField
        |> fieldsUnderOfType typeName
        |> describeFields
        |> equals [| "@defer#0 (id 0, label 'first') [name]"; "@defer#1 (id 1, label 'last') [name]" |]

[<Fact>]
let ``Planning must work with interfaces``() =
    let Query = Define.Object("Query", [ Define.Field("names", ListOf INamed, fun _ () -> []) ])
    let schema = Schema(query = Query, config = { SchemaConfig.Default with Types = [ Person; Animal ] })
    let schemaProcessor = Executor(schema)
    let query = """query Example {
        names {
            name
            ... on Animal {
                species
            }
            ...ageFragment
        }
    }
    fragment ageFragment on Person {
        age
    }"""
    let plan = schemaProcessor.CreateExecutionPlanOrFail(query)
    equals 1 plan.Fields.Length
    let INamedList : OutputDef<obj list> = ListOf INamed
    let listInfo = plan.Fields.Head
    listInfo.Identifier |> equals "names"
    listInfo.ReturnDef |> equals (upcast INamedList)
    let (ResolveCollection(info)) = listInfo.Kind
    info.ParentDef |> equals (upcast INamedList)
    info.ReturnDef |> equals (upcast INamed)
    let (ResolveAbstraction(innerFields)) = info.Kind
    innerFields
    |> Map.map (fun typeName fields -> fields |> List.map (fun i -> (i.Identifier, i.ParentDef, i.ReturnDef)))
    |> equals (Map.ofList [ "Person",
                            [ ("name", upcast INamed, upcast StringType)
                              ("age", upcast INamed, upcast IntType) ]
                            "Animal",
                            [ ("name", upcast INamed, upcast StringType)
                              ("species", upcast INamed, upcast StringType) ] ])

[<Fact>]
let ``Planning must work with unions``() =
    let Query = Define.Object("Query", [ Define.Field("names", ListOf UNamed, fun _ () -> []) ])
    let schema = Schema(Query)
    let schemaProcessor = Executor(schema)
    let query = """query Example {
        names {
            ... on Animal {
                name
                species
            }
            ... on Person {
                name
                age
            }
        }
    }"""
    let plan = schemaProcessor.CreateExecutionPlanOrFail(query)
    equals 1 plan.Fields.Length
    let listInfo = plan.Fields.Head
    let UNamedList : OutputDef<Named list> = ListOf UNamed
    listInfo.Identifier |> equals "names"
    listInfo.ReturnDef |> equals (upcast UNamedList)
    let (ResolveCollection(info)) = listInfo.Kind
    info.ParentDef |> equals (upcast UNamedList)
    info.ReturnDef |> equals (upcast UNamed)
    let (ResolveAbstraction(innerFields)) = info.Kind
    innerFields
    |> Map.map (fun typeName fields -> fields |> List.map (fun i -> (i.Identifier, i.ParentDef, i.ReturnDef)))
    |> equals (Map.ofList [ "Animal",
                            [ ("name", upcast UNamed, upcast StringType)
                              ("species", upcast UNamed, upcast StringType) ]
                            "Person",
                            [ ("name", upcast UNamed, upcast StringType)
                              ("age", upcast UNamed, upcast IntType) ] ])

/// An executor that plans every document without validating it. The validation rejects a fragment that can never match, so
/// such a document gets to the planner only this way, or through a validation cache that lets it pass.
let private executorWithoutValidation schema =
    let acceptAll = { new IValidationResultCache with member _.GetOrAdd _ _ = Success }
    Executor(schema, Seq.empty, validationCache = ValueSome acceptAll)

[<Fact>]
let ``Planning must handle inline fragment with non-matching type condition in unions``() =
    // ═══════════════════════════════════════════════════════════════════════════
    // REGRESSION TEST for Planning_ResolveDeferred_Bug
    // ═══════════════════════════════════════════════════════════════════════════
    //
    // GraphQL SCENARIO:
    // =================
    // In GraphQL, inline fragments with type conditions are used to query fields
    // specific to certain types in a union or interface:
    //
    //   query {
    //     items {              # Union of [Animal, Person]
    //       ... on Animal { }  # ✓ Valid – Animal is in union
    //       ... on Person { }  # ✓ Valid – Person is in union
    //       ... on Robot { }   # ✗ Robot is not in union, so the validation rejects the document
    //     }
    //   }
    //
    // THE PROBLEM:
    // ============
    // When an inline fragment's type condition does NOT match any type in the union,
    // the validation rejects the document, see https://spec.graphql.org/September2025/#sec-Fragment-Spread-Is-Possible.
    // The planner must not depend on that: for it the fragment simply never matches.
    //
    // Example: Querying for Robot fields on a Person|Animal union
    // Expected: Empty result for Robot (no runtime error during planning)
    // Bug: Runtime error "Expected an Abstraction!" during query planning phase
    //
    // WHY IT MATTERS:
    // ===============
    // This commonly happens in real-world scenarios:
    // - Generic queries across multiple schema types
    // - Schema evolution (type removed from union, old queries still reference it)
    // - Client doesn't know exact union composition
    //
    // The planner must NOT fail on such a document – it should gracefully
    // produce an empty result set for non-matching fragments.
    // ═══════════════════════════════════════════════════════════════════════════

    // Create a third type that is NOT part of UNamed union
    let Robot =
        Define.Object(
            name = "Robot",
            fields =
                [ Define.Field("modelNumber", StringType, fun _ (robot: string) -> robot)
                  Define.Field("name", StringType, fun _ _ -> "Robot") ])

    let Query = Define.Object("Query", [ Define.Field("names", ListOf UNamed, fun _ () -> []) ])
    let schema = Schema(query = Query, config = { SchemaConfig.Default with Types = [ Person; Animal; Robot ] })
    let schemaProcessor = executorWithoutValidation schema

    // GraphQL Query:
    // UNamed union = Person | Animal (Robot is NOT in this union)
    // The "... on Robot" fragment below will never match any objects
    let query = """query Example {
        names {
            ... on Animal {
                name
                species
            }
            ... on Person {
                name
                age
            }
            ... on Robot {
                modelNumber
            }
        }
    }"""

    // TEST ASSERTION:
    // The planning must succeed – a non-matching fragment only selects nothing.
    // Bug would cause: "Expected an Abstraction!" runtime error during planning
    let plan = schemaProcessor.CreateExecutionPlanOrFail(query)

    // Verify the execution plan structure
    equals 1 plan.Fields.Length
    let listInfo = plan.Fields.Head
    let UNamedList : OutputDef<Named list> = ListOf UNamed
    listInfo.Identifier |> equals "names"
    listInfo.ReturnDef |> equals (upcast UNamedList)
    let (ResolveCollection(info)) = listInfo.Kind
    info.ParentDef |> equals (upcast UNamedList)
    info.ReturnDef |> equals (upcast UNamed)

    // Must successfully extract abstraction info
    // Bug would fail here with wrong execution info kind
    let (ResolveAbstraction(innerFields)) = info.Kind

    // Result: Only Animal and Person fields (Robot is filtered out)
    // This is correct GraphQL behavior – non-matching fragments produce no fields
    innerFields
    |> Map.map (fun typeName fields -> fields |> List.map (fun i -> (i.Identifier, i.ParentDef, i.ReturnDef)))
    |> equals (Map.ofList [ "Animal",
                            [ ("name", upcast UNamed, upcast StringType)
                              ("species", upcast UNamed, upcast StringType) ]
                            "Person",
                            [ ("name", upcast UNamed, upcast StringType)
                              ("age", upcast UNamed, upcast IntType) ] ])

[<Fact>]
let ``Planning must handle nested inline fragments with non-matching type conditions``() =
    // REGRESSION TEST for Planning_ResolveDeferred_Bug (nested scenario)
    //
    // GraphQL SCENARIO:
    // =================
    // Same issue as above, but with nested structure:
    //
    //   query {
    //     container {
    //       nested {            # Union of [Animal, Person]
    //         ... on Robot { }  # ✗ Never matches, the validation rejects it
    //       }
    //     }
    //   }
    //
    // Tests that deeply nested queries with non-matching fragments work correctly.
    // This is common in production with complex schema hierarchies.

    // Define Robot type (not part of UNamed union)
    let RobotType =
        Define.Object(
            name = "Robot",
            fields =
                [ Define.Field("modelNumber", StringType, fun _ (robot: string) -> robot)
                  Define.Field("name", StringType, fun _ _ -> "Robot") ])

    // Container type with nested union list – creates deeper nesting
    let ContainerType =
        Define.Object<unit>(
            name = "Container",
            fields = [ Define.Field("nested", ListOf UNamed, fun _ () -> []) ])

    let Query =
        Define.Object(
            "Query",
            [ Define.Field("container", ContainerType, fun _ () -> ()) ])

    let schema = Schema(query = Query, config = { SchemaConfig.Default with Types = [ Person; Animal; RobotType ] })
    let schemaProcessor = executorWithoutValidation schema

    // Nested query with non-matching fragment
    let query = """query Example {
        container {
            nested {
                ... on Animal {
                    name
                    species
                }
                ... on Person {
                    name
                    age
                }
                ... on Robot {
                    modelNumber
                }
            }
        }
    }"""

    // The planning must succeed – a nested non-matching fragment only selects nothing
    let plan = schemaProcessor.CreateExecutionPlanOrFail(query)

    // Verify the plan structure is correct
    equals 1 plan.Fields.Length
    plan.Fields.Head.Identifier |> equals "container"

[<Fact>]
let ``Planning must return ResolveAbstraction even when all fragments are non-matching``() =
    // REGRESSION TEST for Planning_ResolveDeferred_Bug (extreme case)
    //
    // GraphQL SCENARIO – EDGE CASE:
    // ==============================
    // What if ALL inline fragments in a query don't match the union?
    //
    //   query {
    //     items {              # Union of [Animal, Person]
    //       ... on Robot { }   # Doesn't match
    //     }
    //   }
    //
    // THE PROBLEM:
    // ============
    // With only non-matching fragments, the planner has zero fields to plan.
    // This is the MOST EXTREME case of the bug.
    //
    // Expected behavior of the planner: a plan that returns an empty result set.
    // Bug behavior: Runtime crash during planning with "Expected an Abstraction!"
    //
    // WHY THIS HAPPENS:
    // =================
    // In real-world scenarios:
    // - Client queries for types that were removed from union
    // - Conditional fragments based on client-side logic
    // - Generic queries against multiple schema versions
    //
    // The validation rejects such a query, but the planner MUST work – for it the query just matches nothing.

    // Robot is NOT in UNamed union
    let RobotType =
        Define.Object(
            name = "Robot",
            fields = [ Define.Field("modelNumber", StringType, fun _ (robot: string) -> robot) ])

    let Query = Define.Object("Query", [ Define.Field("names", ListOf UNamed, fun _ () -> []) ])
    let schema = Schema(query = Query, config = { SchemaConfig.Default with Types = [ Person; Animal; RobotType ] })
    let schemaProcessor = executorWithoutValidation schema

    // GraphQL Query – ONLY non-matching fragment!
    // UNamed union = Person | Animal (NOT Robot)
    // This query will match zero objects at runtime
    let query = """query Example {
        names {
            ... on Robot {
                modelNumber
            }
        }
    }"""

    // TEST ASSERTION:
    // The planning must succeed – an empty selection is not an error for it.
    // Bug would cause: Runtime crash "Expected an Abstraction!" during planning
    let plan = schemaProcessor.CreateExecutionPlanOrFail(query)

    // Verify the plan was created successfully
    equals 1 plan.Fields.Length
    let listInfo = plan.Fields.Head
    let (ResolveCollection(info)) = listInfo.Kind

    // Must successfully extract abstraction info
    let (ResolveAbstraction(innerFields)) = info.Kind

    // Result: Empty map – no matching types.
    // This is CORRECT for the planner – the query just matches nothing
    innerFields |> Map.isEmpty |> equals true

[<Fact>]
let ``Executor rejects fields that planning cannot merge instead of throwing`` () =
    // Validation does not look into the selection set of a field that is selected once, so these reach planning. A field
    // with a selection set and one without cannot be merged, in either order, whether they are selected side by side or
    // through a fragment
    let queries = [|
        "{ people { x: firstName x: friends { firstName } } }"
        "{ people { x: firstName ... on Person { x: friends { firstName } } } }"
        "{ people { x: friends { firstName } x: firstName } }"
        "{ people { x: friends { firstName } ... on Person { x: firstName } } }"
    |]
    let message =
        "Field name or alias 'x' is used for fields that cannot be merged, such as a field with a selection set and one without. Use different aliases for them."
    for query in queries do
        let result = peopleExecutor.AsyncExecute (query, getMockInputContext) |> sync
        ensureRequestError result <| fun errors ->
            let error = Assert.Single errors
            equals message error.Message

[<Fact>]
let ``Executor rejects fields that cannot be merged once the variables include both of them`` () : Task = task {
    // Selections under other conditions are kept apart by planning, and merged when the variables include both of them
    let query =
        """query ($skipFirst : Boolean!, $skipSecond : Boolean!) {
            people { x: firstName @skip(if: $skipFirst) x: friends @skip(if: $skipSecond) { firstName } }
        }"""

    let execute (skipFirst : bool) (skipSecond : bool) =
        let variables =
            ImmutableDictionary<string, JsonElement>.Empty
                .Add("skipFirst", JsonSerializer.SerializeToElement skipFirst)
                .Add ("skipSecond", JsonSerializer.SerializeToElement skipSecond)
        peopleExecutor.AsyncExecute (query, getMockInputContext, variables = variables)

    let! result = execute true false
    ensureDirect result <| fun _ errors -> Assert.Empty errors

    let! result = execute false false
    ensureRequestError result <| fun errors ->
        let error = Assert.Single errors
        equals
            "Field name or alias 'x' is used for fields that cannot be merged, such as a field with a selection set and one without. Use different aliases for them."
            error.Message
}
