// The MIT License (MIT)
// Copyright (c) 2016 Bazinga Technologies Inc
module FSharp.Data.GraphQL.Tests.AstValidationTests

open System
open Xunit
open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Validation
open FSharp.Data.GraphQL.Validation.Ast
open FSharp.Data.GraphQL.Validation.ValidationResult
open FSharp.Data.GraphQL.Types
open ErrorHelpers

module internal GQLProblemDetails =

    let CreateValidation message = GQLProblemDetails.CreateWithKind (message, Validation)
    let CreateValidationFor path message = GQLProblemDetails.CreateWithKind (message, Validation, path)

type Command =
    | SIT = 1
    | HEEL = 2
    | JUMP = 3
    | CLEAN_UP_HOUSE = 4

type IPet =
    abstract Name : string

type ISentient =
    abstract Name : string

type Human = {
    Name : string
} with

    interface ISentient with
        member x.Name = x.Name

type Alien = {
    Name : string
} with

    interface ISentient with
        member x.Name = x.Name

type Dog = {
    Name : string
    BarkVolume : int
    Nickname : string
    KnownCommands : Command list
    IsHouseTrainedAtOtherHomes : bool
    IsHouseTrainedAtOwnHome : bool
} with

    member x.DoesKnowCommand (cmd : Command) = x.KnownCommands |> List.contains cmd
    member x.IsHouseTrained (atOtherHomes : bool) =
        if atOtherHomes then
            x.IsHouseTrainedAtOtherHomes
        else
            x.IsHouseTrainedAtOwnHome
    interface IPet with
        member x.Name = x.Name

type ComplexInput = { Name : string option; Owner : string option }

type Cat = {
    Name : string
    MeowVolume : int
    Nickname : string
    KnownCommands : Command list
} with

    member x.DoesKnowCommand (cmd : Command) = x.KnownCommands |> List.contains cmd
    interface IPet with
        member x.Name = x.Name

type CatOrDog =
    | Cat of Cat
    | Dog of Dog

type HumanOrAlien =
    | Human of Human
    | Alien of Alien

type DogOrHuman =
    | Dog of Dog
    | Human of Human

type Root = {
    CatOrDog : CatOrDog
    HumanOrAlien : HumanOrAlien
    DogOrHuman : DogOrHuman
    Pet : IPet
    Sentient : ISentient
    Human : Human
} with

    member _.FindDog (_ : ComplexInput) : Dog option = None
    member _.BooleanList (_ : bool list option) : bool option = None

let Command =
    Define.Enum<Command> (
        name = "Command",
        options = [
            Define.EnumValue ("SIT", Command.SIT)
            Define.EnumValue ("HEEL", Command.HEEL)
            Define.EnumValue ("JUMP", Command.JUMP)
        ]
    )

let Pet = Define.Interface<IPet> ("Pet", [ Define.Field ("name", StringType) ])

let Sentient = Define.Interface<ISentient> ("Sentient", [ Define.Field ("name", StringType) ])

let ComplexInput =
    Define.InputObject<ComplexInput> (
        name = "ComplexInput",
        fields = [ Define.Input ("name", Nullable StringType); Define.Input ("owner", Nullable StringType) ]
    )

let Dog =
    Define.Object<Dog> (
        name = "Dog",
        fields = [
            Define.AutoField ("name", StringType)
            Define.AutoField ("barkVolume", IntType)
            Define.AutoField ("nickname", StringType)
            Define.Field (
                "doesKnowCommand",
                BooleanType,
                [ Define.Input ("dogCommand", Command) ],
                fun ctx (dog : Dog) -> dog.DoesKnowCommand (ctx.Arg ("dogCommand"))
            )
            Define.Field (
                "isHouseTrained",
                BooleanType,
                [ Define.Input ("atOtherHomes", BooleanType) ],
                fun ctx (dog : Dog) -> dog.IsHouseTrained (ctx.Arg ("atOtherHomes"))
            )
        ],
        interfaces = [ Pet ]
    )

let Cat =
    Define.Object<Cat> (
        name = "Cat",
        fields = [
            Define.AutoField ("name", StringType)
            Define.AutoField ("meowVolume", IntType)
            Define.AutoField ("nickname", StringType)
            Define.Field (
                "doesKnowCommand",
                BooleanType,
                [ Define.Input ("catCommand", Command) ],
                fun ctx (dog : Cat) -> dog.DoesKnowCommand (ctx.Arg ("catCommand"))
            )
        ],
        interfaces = [ Pet ]
    )

let CatOrDog =
    Define.Union (
        name = "CatOrDog",
        options = [ Cat; Dog ],
        resolveValue =
            (function
            | CatOrDog.Cat c -> box c
            | CatOrDog.Dog d -> upcast d),
        resolveType =
            (function
            | CatOrDog.Cat _ -> upcast Cat
            | CatOrDog.Dog _ -> upcast Dog)
    )

let Human =
    Define.Object<Human> (name = "Human", fields = [ Define.AutoField ("name", StringType) ], interfaces = [ Sentient ])

let Alien =
    Define.Object<Alien> (name = "Alien", fields = [ Define.AutoField ("name", StringType) ], interfaces = [ Sentient ])

let HumanOrAlien =
    Define.Union (
        name = "HumanOrAlien",
        options = [ Human; Alien ],
        resolveValue = (function HumanOrAlien.Human h -> box h | HumanOrAlien.Alien a -> upcast a),
        resolveType = (function HumanOrAlien.Human _ -> upcast Human | HumanOrAlien.Alien _ -> upcast Alien)
    )

let DogOrHuman =
    Define.Union (
        name = "DogOrHuman",
        options = [ Dog; Human ],
        resolveValue = (function DogOrHuman.Human h -> box h | DogOrHuman.Dog d -> upcast d),
        resolveType = (function DogOrHuman.Human _ -> upcast Human | DogOrHuman.Dog _ -> upcast Dog)
    )

let Arguments =
    Define.Object<obj> (
        name = "Arguments",
        fields = [
            Define.Field (
                "multipleReqs",
                IntType,
                [ Define.Input ("x", IntType); Define.Input ("y", IntType) ],
                fun ctx _ -> ctx.Arg ("x") + ctx.Arg ("y")
            )
            Define.Field (
                "booleanArgField",
                Nullable BooleanType,
                [ Define.Input ("booleanArg", Nullable BooleanType) ],
                fun ctx _ -> ctx.Arg ("booleanArg")
            )
            Define.Field (
                "floatArgField",
                Nullable FloatType,
                [ Define.Input ("floatArg", Nullable FloatType) ],
                (fun ctx _ -> ctx.Arg ("floatArg"))
            )
            Define.Field (
                "intArgField",
                Nullable IntType,
                [ Define.Input ("intArg", Nullable IntType) ],
                (fun ctx _ -> ctx.Arg ("intArg"))
            )
            Define.Field (
                "longArgField",
                Nullable LongType,
                [ Define.Input ("longArg", Nullable LongType) ],
                (fun ctx _ -> ctx.Arg ("longArg"))
            )
            Define.Field (
                "nonNullBooleanListField",
                ListOf BooleanType,
                [ Define.Input ("nonNullBooleanListArg", ListOf BooleanType) ],
                fun ctx _ -> ctx.Arg ("nonNullBooleanListArg")
            )
            Define.Field (
                "nonNullBooleanArgField",
                BooleanType,
                [ Define.Input ("nonNullBooleanArg", BooleanType) ],
                fun ctx _ -> ctx.Arg ("nonNullBooleanArg")
            )
            Define.Field (
                "booleanListArgField",
                Nullable (ListOf (Nullable BooleanType)),
                [ Define.Input ("booleanListArg", ListOf (Nullable BooleanType)) ],
                fun ctx _ -> ctx.Arg ("booleanListArg") |> Some
            )
            Define.Field (
                "optionalNonNullBooleanArgField",
                BooleanType,
                [ Define.Input ("optionalBooleanArg", BooleanType, false) ],
                fun ctx _ -> ctx.Arg ("optionalBooleanArg")
            )
        ]
    )

let Query =
    Define.Object<Root> (
        name = "Root",
        fields = [
            Define.AutoField ("catOrDog", CatOrDog)
            Define.AutoField ("humanOrAlien", HumanOrAlien)
            Define.AutoField ("dogOrHuman", DogOrHuman)
            Define.AutoField ("pet", Pet)
            Define.AutoField ("human", Human)
            Define.Field ("arguments", Arguments)
            Define.Field (
                "findDog",
                Nullable Dog,
                [ Define.Input ("complex", ComplexInput) ],
                fun ctx (r : Root) -> r.FindDog (ctx.Arg ("complex"))
            )
            Define.Field (
                "booleanList",
                Nullable BooleanType,
                [ Define.Input ("booleanListArg", Nullable (ListOf BooleanType)) ],
                fun ctx (r : Root) -> r.BooleanList (ctx.Arg ("booleanListArg"))
            )
        ]
    )

let Mutation =
    Define.Object<Root> (
        name = "Mutation",
        fields = [
            Define.Field ("convert", StringType, [ Define.Input ("value", IntType) ], (fun ctx _ -> ctx.Arg<int>("value").ToString ()))
        ]
    )

let Subscription =
    Define.SubscriptionObject<Root> (
        name = "Subscription",
        fields = [ Define.SubscriptionField ("ping", Query, StringType, filter = (fun _ _ _ -> Some "pong")) ]
    )

let directives =
    [
        { Name = "queryOnly" ; Description = ValueNone ; IsRepeatable = false ; Locations = DirectiveLocation.QUERY ; Args = [||] }
        { Name = "mutationOnly" ; Description = ValueNone ; IsRepeatable = false ; Locations = DirectiveLocation.MUTATION ; Args = [||] }
        { Name = "subscriptionOnly" ; Description = ValueNone ; IsRepeatable = false ; Locations = DirectiveLocation.SUBSCRIPTION ; Args = [||] }
        { Name = "fragSpreadOnly" ; Description = ValueNone ; IsRepeatable = false ; Locations = DirectiveLocation.FRAGMENT_SPREAD ; Args = [||] }
        { Name = "inlineFragOnly" ; Description = ValueNone ; IsRepeatable = false ; Locations = DirectiveLocation.INLINE_FRAGMENT ; Args = [||] }
        { Name = "fieldOnly" ; Description = ValueNone ; IsRepeatable = false ; Locations = DirectiveLocation.FIELD ; Args = [||] }
        {
            Name = "queryArgs"
            Description = ValueNone
            IsRepeatable = false
            Locations = DirectiveLocation.QUERY
            Args = [|
                Define.Input ("flag", BooleanType)
                Define.Input ("flags", Nullable (ListOf BooleanType))
                Define.Input ("id", Nullable GuidType)
            |]
        }
    ]
    |> List.append SchemaConfig.Default.Directives

// `Guid` is taken by a directive only, and the types of the arguments of directives are not added to a schema by themselves
let schemaConfig = { SchemaConfig.Default with Directives = directives ; Types = [ GuidType ] }

let schema : ISchema = upcast Schema (Query, Mutation, Subscription, schemaConfig)

let schemaInfo = Validation.Ast.SchemaInfo.FromSchema schema

let getContext =
    Parser.parse
    >> Validation.Ast.getValidationContext schemaInfo

[<Fact>]
let ``Validation should grant that each operation name is unique in the document`` () =
    let query =
        """query dogOperation {
  dog {
    name
  }
}

mutation dogOperation {
  mutateDog {
    id
  }
}"""
    let actual = getContext query |> validateOperationNameUniqueness
    let expected =
        ValidationError [
            GQLProblemDetails.CreateValidation "Operation 'dogOperation' has 2 definitions. Each operation name must be unique."
        ]
    actual |> equals expected

[<Fact>]
let ``Validation should grant that, if the document has anonymous operations, all of its operations should be a set of one`` () =
    let query =
        """{
  dog {
    name
  }
}

query getName {
  dog {
    owner {
      name
    }
  }
}"""
    let actual = getContext query |> validateLoneAnonymousOperation
    let expected =
        ValidationError [
            GQLProblemDetails.CreateValidation
                "An anonymous operation must be the only operation in a document. This document has at least one anonymous operation and more than one operation."
        ]
    actual |> equals expected

[<Fact>]
let ``Validation should grant that subscription operations contains only one root field`` () =
    let query1 =
        """subscription sub1 {
  newMessage {
    body
    sender
  }
  disallowedSecondRootField
}"""
    let query2 =
        """subscription sub2 {
  ...multipleSubscriptions
}

fragment multipleSubscriptions on Subscription {
  newMessage {
    body
    sender
  }
  disallowedSecondRootField
}"""
    let query3 =
        """subscription sub3 {
  newMessage {
    body
    sender
  }
  __typename
}"""
    let expected =
        ValidationError [
            GQLProblemDetails.CreateValidation
                "Subscription operations should have only one root field. Operation 'sub1' has 2 fields (disallowedSecondRootField, newMessage)."
            GQLProblemDetails.CreateValidation
                "Subscription operations should have only one root field. Operation 'sub2' has 2 fields (disallowedSecondRootField, newMessage)."
            GQLProblemDetails.CreateValidation
                "Subscription operations should have only one root field. Operation 'sub3' has 2 fields (__typename, newMessage)."
        ]
    let actual =
        [ query1; query2; query3 ]
        |> ValidationResult.collect (
            getContext
            >> Validation.Ast.validateSubscriptionSingleRootField
        )
    actual |> equals expected

[<Fact>]
let ``Validation should grant that subscription root fields are counted by response name`` () =
    // CollectFields groups the selections by response name, so these all select one root field
    let queries = [|
        "subscription { ping ping }"
        "subscription { ping ...F } fragment F on Subscription { ping }"
        "subscription { ping ... on Subscription { ping } }"
        "subscription { pong: ping ...F ... { pong: ping } } fragment F on Subscription { pong: ping }"
    |]
    for query in queries do
        Parser.parse query
        |> Validation.Ast.validateDocument schema.Introspected
        |> equals Success
    // An alias gives the same field another response name, which makes it another root field
    let actual =
        getContext "subscription { ping ping pong: ping ...F } fragment F on Subscription { pong: ping }"
        |> Validation.Ast.validateSubscriptionSingleRootField
    let expected =
        ValidationError [
            GQLProblemDetails.CreateValidation "Subscription operations should have only one root field. Operation has 2 fields (pong, ping)."
        ]
    actual |> equals expected

[<Fact>]
let ``Validation should grant that selections contains only fields of their scoped types`` () =
    let query1 =
        """fragment fieldNotDefined on Dog {
  meowVolume
}

fragment aliasedLyingFieldTargetNotDefined on Dog {
  barkVolume: kawVolume
}"""
    let query2 =
        """fragment definedOnImplementorsButNotInterface on Pet {
  nickname
}"""
    let query3 =
        """fragment directFieldSelectionOnUnion on CatOrDog {
  name
  barkVolume
}"""
    let expected =
        ValidationError [
            (GQLProblemDetails.CreateValidationFor [ "fieldNotDefined"; "meowVolume" ])
                "Field 'meowVolume' is not defined in schema type 'Dog'."
            (GQLProblemDetails.CreateValidationFor [ "aliasedLyingFieldTargetNotDefined"; "barkVolume" ])
                "Field 'kawVolume' is not defined in schema type 'Dog'."
            (GQLProblemDetails.CreateValidationFor [ "definedOnImplementorsButNotInterface"; "nickname" ])
                "Field 'nickname' is not defined in schema type 'Pet'."
            (GQLProblemDetails.CreateValidationFor [ "directFieldSelectionOnUnion"; "name" ])
                "Field 'name' is not defined in schema type 'CatOrDog'."
            (GQLProblemDetails.CreateValidationFor [ "directFieldSelectionOnUnion"; "barkVolume" ])
                "Field 'barkVolume' is not defined in schema type 'CatOrDog'."
        ]
    let actual =
        [ query1; query2; query3 ]
        |> ValidationResult.collect (getContext >> Validation.Ast.validateSelectionFieldTypes)
    actual |> equals expected

[<Fact>]
let ``Validation should grant that fields in any selection set can be merged`` () =
    let query1 =
        """fragment conflictingBecauseAlias on Dog {
  name: nickname
  name
}"""
    let query2 =
        """fragment conflictingArgsOnValues on Dog {
  doesKnowCommand(dogCommand: SIT)
  doesKnowCommand(dogCommand: HEEL)
}

fragment conflictingArgsValueAndVar on Dog {
  doesKnowCommand(dogCommand: SIT)
  doesKnowCommand(dogCommand: $dogCommand)
}

fragment conflictingArgsWithVars on Dog {
  doesKnowCommand(dogCommand: $varOne)
  doesKnowCommand(dogCommand: $varTwo)
}

fragment differingArgs on Dog {
  doesKnowCommand(dogCommand: SIT)
  doesKnowCommand
}"""
    let query3 =
        """fragment conflictingDifferingResponses on Pet {
  ... on Dog {
    someValue: nickname
  }
  ... on Cat {
    someValue: meowVolume
  }
}"""
    let expectedFailureResult =
        ValidationError [
            (GQLProblemDetails.CreateValidationFor [ "conflictingBecauseAlias"; "name" ])
                "Field name or alias 'name' is referring to fields 'nickname' and 'name', but they are different fields in the scope of the parent type."
            (GQLProblemDetails.CreateValidationFor [ "conflictingArgsOnValues"; "doesKnowCommand" ])
                "Field name or alias 'doesKnowCommand' refers to field 'doesKnowCommand' two times, but each reference has different argument sets."
            (GQLProblemDetails.CreateValidationFor [ "conflictingArgsValueAndVar"; "doesKnowCommand" ])
                "Field name or alias 'doesKnowCommand' refers to field 'doesKnowCommand' two times, but each reference has different argument sets."
            (GQLProblemDetails.CreateValidationFor [ "conflictingArgsWithVars"; "doesKnowCommand" ])
                "Field name or alias 'doesKnowCommand' refers to field 'doesKnowCommand' two times, but each reference has different argument sets."
            (GQLProblemDetails.CreateValidationFor [ "differingArgs"; "doesKnowCommand" ])
                "Field name or alias 'doesKnowCommand' refers to field 'doesKnowCommand' two times, but each reference has different argument sets."
            (GQLProblemDetails.CreateValidationFor [ "conflictingDifferingResponses"; "someValue" ])
                "Field name or alias 'someValue' appears two times, but they do not have the same return types in the scope of the parent type."
        ]
    let shouldFail =
        [ query1; query2; query3 ]
        |> ValidationResult.collect (getContext >> Validation.Ast.validateFieldSelectionMerging)
    shouldFail |> equals expectedFailureResult
    let query4 =
        """fragment mergeIdenticalFields on Dog {
  name
  name
}

fragment mergeIdenticalAliasesAndFields on Dog {
  otherName: name
  otherName: name
}"""
    let query5 =
        """fragment mergeIdenticalFieldsWithIdenticalArgs on Dog {
  doesKnowCommand(dogCommand: SIT)
  doesKnowCommand(dogCommand: SIT)
}

fragment mergeIdenticalFieldsWithIdenticalValues on Dog {
  doesKnowCommand(dogCommand: $dogCommand)
  doesKnowCommand(dogCommand: $dogCommand)
}"""
    let query6 =
        """fragment safeDifferingFields on Pet {
  ... on Dog {
    volume: barkVolume
  }
  ... on Cat {
    volume: meowVolume
  }
}

fragment safeDifferingArgs on Pet {
  ... on Dog {
    doesKnowCommand(dogCommand: SIT)
  }
  ... on Cat {
    doesKnowCommand(catCommand: JUMP)
  }
}"""
    let shouldPass =
        [ query4; query5; query6 ]
        |> ValidationResult.collect (getContext >> Validation.Ast.validateFieldSelectionMerging)
    shouldPass |> equals Success

/// In each fragment the first and the last field conflict, while the field between them can be merged with both,
/// so comparing neighbours alone misses the conflict
[<Fact>]
let ``Validation should grant that every pair of fields with the same response name can be merged`` () =
    let query1 =
        """fragment conflictingAcrossAnotherType on Pet {
  ... on Dog {
    x: nickname
  }
  ... on Cat {
    x: nickname
  }
  ... on Dog {
    x: name
  }
}"""

    let query2 =
        """fragment conflictingWithAnInterfaceField on Pet {
  ... on Dog {
    name: nickname
  }
  ... on Cat {
    name
  }
  name
}"""

    let query3 =
        """fragment conflictingUnderAnotherField on Root {
  findDog {
    x: barkVolume
  }
  findDog {
    name
  }
  findDog {
    x: name
  }
}"""

    let expected =
        ValidationError [
            (GQLProblemDetails.CreateValidationFor [ "conflictingAcrossAnotherType"; "x" ])
                "Field name or alias 'x' is referring to fields 'nickname' and 'name', but they are different fields in the scope of the parent type."
            (GQLProblemDetails.CreateValidationFor [ "conflictingWithAnInterfaceField"; "name" ])
                "Field name or alias 'name' is referring to fields 'nickname' and 'name', but they are different fields in the scope of the parent type."
            (GQLProblemDetails.CreateValidationFor [ "conflictingUnderAnotherField"; "findDog"; "x" ])
                "Field name or alias 'x' appears two times, but they do not have the same return types in the scope of the parent type."
            (GQLProblemDetails.CreateValidationFor [ "conflictingUnderAnotherField"; "findDog"; "x" ])
                "Field name or alias 'x' is referring to fields 'barkVolume' and 'name', but they are different fields in the scope of the parent type."
        ]

    let actual =
        [ query1; query2; query3 ]
        |> ValidationResult.collect (getContext >> Validation.Ast.validateFieldSelectionMerging)

    actual |> equals expected

    // Fields of different object types only have to have the same shape, however they are interleaved
    getContext
        """fragment safeInterleavedTypes on Pet {
  ... on Dog {
    x: nickname
  }
  ... on Cat {
    x: name
  }
  ... on Dog {
    x: nickname
  }
}"""
    |> Validation.Ast.validateFieldSelectionMerging
    |> equals Success

    // The order of arguments carries no meaning
    getContext "fragment reorderedArguments on Arguments { multipleReqs(x: 1, y: 2) multipleReqs(y: 2, x: 1) }"
    |> Validation.Ast.validateFieldSelectionMerging
    |> equals Success

[<Fact>]
let ``Validation should grant that leaf fields have sub fields when necessary, and do not have if they are scalar or enums`` () =
    let query1 =
        """fragment scalarSelectionsNotAllowedOnInt on Dog {
  barkVolume {
    sinceWhen
  }
}"""
    let query2 =
        """query directQueryOnObjectWithoutSubFields {
  human
}

query directQueryOnInterfaceWithoutSubFields {
  pet
}

query directQueryOnUnionWithoutSubFields {
  catOrDog
}"""
    let expectedFailureResult =
        ValidationError [
            (GQLProblemDetails.CreateValidationFor [ "scalarSelectionsNotAllowedOnInt"; "barkVolume" ])
                "Field 'barkVolume' of 'Dog' type is of type kind SCALAR, and therefore should not contain inner fields in its selection."
            (GQLProblemDetails.CreateValidationFor [ "directQueryOnObjectWithoutSubFields"; "human" ])
                "Field 'human' of 'Root' type is of type kind OBJECT, and therefore should have inner fields in its selection."
            (GQLProblemDetails.CreateValidationFor [ "directQueryOnInterfaceWithoutSubFields"; "pet" ])
                "Field 'pet' of 'Root' type is of type kind INTERFACE, and therefore should have inner fields in its selection."
            (GQLProblemDetails.CreateValidationFor [ "directQueryOnUnionWithoutSubFields"; "catOrDog" ])
                "Field 'catOrDog' of 'Root' type is of type kind UNION, and therefore should have inner fields in its selection."
        ]
    let shouldFail =
        [ query1; query2 ]
        |> ValidationResult.collect (getContext >> Validation.Ast.validateLeafFieldSelections)
    shouldFail |> equals expectedFailureResult
    let query4 =
        """fragment scalarSelection on Dog {
  barkVolume
}"""
    let shouldPass =
        getContext query4
        |> Validation.Ast.validateLeafFieldSelections
    shouldPass |> equals Success

[<Fact>]
let ``Validation should grant that arguments passed to fields exists in their definition`` () =
    let query1 =
        """fragment invalidArgName on Dog {
  doesKnowCommand(command: CLEAN_UP_HOUSE)
}"""
    let query2 =
        """fragment invalidArgName on Dog {
  isHouseTrained(atOtherHomes: true) @include(unless: false) @skip (jaca: false)
}"""
    let expectedFailureResult =
        ValidationError [
            (GQLProblemDetails.CreateValidationFor [ "invalidArgName"; "doesKnowCommand" ])
                "Field 'doesKnowCommand' of type 'Dog' does not have an input named 'command' in its definition."
            (GQLProblemDetails.CreateValidationFor [ "invalidArgName"; "isHouseTrained" ])
                "Directive 'include' of field 'isHouseTrained' of type 'Dog' does not have an argument named 'unless' in its definition."
            (GQLProblemDetails.CreateValidationFor [ "invalidArgName"; "isHouseTrained" ])
                "Directive 'skip' of field 'isHouseTrained' of type 'Dog' does not have an argument named 'jaca' in its definition."
        ]
    let shouldFail =
        [ query1; query2 ]
        |> ValidationResult.collect (getContext >> Validation.Ast.validateArgumentNames)
    shouldFail |> equals expectedFailureResult
    let query3 =
        """fragment argOnRequiredArg on Dog {
  doesKnowCommand(dogCommand: SIT)
}

fragment argOnOptional on Dog {
  isHouseTrained(atOtherHomes: true) @include(if: true)
}"""
    let shouldPass = getContext query3 |> Validation.Ast.validateArgumentNames
    shouldPass |> equals Success

[<Fact>]
let ``Validation should grant that arguments passed to fields and directives are unique between themselves`` () =
    let query1 =
        """fragment duplicatedArgs on Dog {
  doesKnowCommand(dogCommand: SIT, dogCommand: CLEAN_UP_HOUSE)
}"""
    let query2 =
        """fragment invalidArgName on Dog {
        isHousetrained(atOtherHomes: true) @include(if : true, if: false)
}"""
    // Only the name that repeats is reported, not the one that stands between its two uses
    let query3 =
        """fragment partlyDuplicatedArgs on Dog {
  isHousetrained(atOtherHomes: true, other: true, atOtherHomes: false)
}"""
    let expectedFailureResult =
        ValidationError [
            (GQLProblemDetails.CreateValidationFor [ "duplicatedArgs"; "doesKnowCommand" ])
                "There are 2 arguments with name 'dogCommand' defined in alias or field 'doesKnowCommand'. Field arguments must be unique."
            (GQLProblemDetails.CreateValidationFor [ "invalidArgName"; "isHousetrained" ])
                "There are 2 arguments with name 'if' defined in directive 'include'. Field arguments must be unique."
            (GQLProblemDetails.CreateValidationFor [ "partlyDuplicatedArgs"; "isHousetrained" ])
                "There are 2 arguments with name 'atOtherHomes' defined in alias or field 'isHousetrained'. Field arguments must be unique."
        ]
    let shouldFail =
        [ query1; query2; query3 ]
        |> List.map (getContext >> validateArgumentUniqueness)
        |> List.reduce (@@)
    shouldFail |> equals expectedFailureResult

[<Fact>]
let ``Validation should grant that required arguments with no default values are passed`` () =
    let query1 =
        """fragment missingRequiredArg on Arguments {
  nonNullBooleanArgField
}"""
    let query2 =
        """fragment missingRequiredArg on Arguments {
  nonNullBooleanArgField(nonNullBooleanArg: null)
}"""
    let expectedFailureResult =
        ValidationError [
            (GQLProblemDetails.CreateValidationFor [ "missingRequiredArg"; "nonNullBooleanArgField" ])
                "Argument 'nonNullBooleanArg' of field 'nonNullBooleanArgField' of type 'Arguments' is required and does not have a default value."
            (GQLProblemDetails.CreateValidationFor [ "missingRequiredArg"; "nonNullBooleanArgField" ])
                "Argument 'nonNullBooleanArg' of field 'nonNullBooleanArgField' of type 'Arguments' is required and does not have a default value."
        ]
    let shouldFail =
        [ query1; query2 ]
        |> ValidationResult.collect (getContext >> Validation.Ast.validateRequiredArguments)
    shouldFail |> equals expectedFailureResult
    let query3 =
        """fragment goodBooleanArg on Arguments {
  booleanArgField(booleanArg: true)
}

fragment goodNonNullArg on Arguments {
  nonNullBooleanArgField(nonNullBooleanArg: true)
}"""
    let query4 =
        """fragment goodBooleanArgDefault on Arguments {
  booleanArgField
}"""
    let shouldPass =
        [ query3; query4 ]
        |> ValidationResult.collect (getContext >> Validation.Ast.validateRequiredArguments)
    shouldPass |> equals Success

[<Fact>]
let ``Validation should grant that fragment definitions have unique names`` () =
    let query1 =
        """{
  dog {
    ...fragmentOne
  }
}

fragment fragmentOne on Dog {
  name
}

fragment fragmentOne on Dog {
  owner {
    name
  }
}"""
    let shouldFail =
        getContext query1
        |> Validation.Ast.validateFragmentNameUniqueness
    shouldFail
    |> equals (
        ValidationError [
            GQLProblemDetails.CreateValidation
                "There are 2 fragments with name 'fragmentOne' in the document. Fragment definitions must have unique names."
        ]
    )
    let query2 =
        """fragment correctType on Dog {
  name
}

fragment inlineFragment on Dog {
  ... on Dog {
    name
  }
}

fragment inlineFragment2 on Dog {
  ... @include(if: true) {
    name
  }
}"""
    let shouldPass =
        getContext query2
        |> Validation.Ast.validateFragmentNameUniqueness
    shouldPass |> equals Success

[<Fact>]
let ``Validation should grant that type conditions of fragments refers to existing types in the schema`` () =
    let query =
        """fragment notOnExistingType on NotInSchema {
  name
}

fragment inlineNotExistingType on Dog {
  ... on NotInSchema {
    name
  }
}"""
    let expectedFailureResult =
        ValidationError [
            (GQLProblemDetails.CreateValidation)
                "Fragment 'notOnExistingType' has type condition 'NotInSchema', but that type does not exist in the schema."
            (GQLProblemDetails.CreateValidationFor [ "inlineNotExistingType" ])
                "Inline fragment has type condition 'NotInSchema', but that type does not exist in the schema."
        ]
    let shouldFail = getContext query |> validateFragmentTypeExistence
    shouldFail |> equals expectedFailureResult

[<Fact>]
let ``Validation should grant that type fragments are only used in composite types`` () =
    let query =
        """fragment fragOnScalar on Int {
  something
}

fragment inlineFragOnScalar on Dog {
  ... on Boolean {
    somethingElse
  }
}"""
    let expectedFailureResult =
        ValidationError [
            (GQLProblemDetails.CreateValidationFor [ "fragOnScalar"; "something" ])
                "Fragment 'fragOnScalar' has type kind SCALAR, but fragments can only be defined in UNION, OBJECT or INTERFACE types."
            (GQLProblemDetails.CreateValidationFor [ "inlineFragOnScalar"; "somethingElse" ])
                "Inline fragment has type kind SCALAR, but fragments can only be defined in UNION, OBJECT or INTERFACE types."
        ]
    let shouldFail = getContext query |> validateFragmentsOnCompositeTypes
    shouldFail |> equals expectedFailureResult

[<Fact>]
let ``Validation should grant that fragment definitions are used in at least one operation`` () =
    let query =
        """fragment nameFragment on Dog {
  name
}

{
  dog {
    name
  }
}"""
    let shouldFail =
        getContext query
        |> Validation.Ast.validateFragmentsMustBeUsed
    shouldFail
    |> equals (
        ValidationError [
            GQLProblemDetails.CreateValidation
                "Fragment 'nameFragment' is not used in any operation in the document. Fragments must be used in at least one operation."
        ]
    )

[<Fact>]
let ``Validation should grant that fragment spreads exists in document`` () =
    let query =
        """{
  dog {
    ...undefinedFragment
  }
}"""
    let shouldFail =
        getContext query
        |> Validation.Ast.validateFragmentSpreadTargetDefined
    shouldFail
    |> equals (
        ValidationError [
            (GQLProblemDetails.CreateValidationFor [ "dog" ])
                "Fragment spread 'undefinedFragment' refers to a non-existent fragment definition in the document."
        ]
    )

[<Fact>]
let ``Validation should grant that fragment definitions dont refer themselves`` () =
    let query1 =
        """{
  dog {
    ...nameFragment
  }
}

fragment nameFragment on Dog {
  name
  ...barkVolumeFragment
}

fragment barkVolumeFragment on Dog {
barkVolume
...nameFragment
}"""
    let query2 =
        """{
  dog {
    ...dogFragment
  }
}

fragment dogFragment on Dog {
  name
  owner {
    ...ownerFragment
  }
}

fragment ownerFragment on Dog {
  name
  pets {
    ...dogFragment
  }
}"""
    let expectedFailureResult =
        ValidationError [
            GQLProblemDetails.CreateValidation "Fragment 'nameFragment' is making a cyclic reference."
            GQLProblemDetails.CreateValidation "Fragment 'barkVolumeFragment' is making a cyclic reference."
            GQLProblemDetails.CreateValidation "Fragment 'dogFragment' is making a cyclic reference."
            GQLProblemDetails.CreateValidation "Fragment 'ownerFragment' is making a cyclic reference."
        ]
    let shouldFail =
        [ query1; query2 ]
        |> ValidationResult.collect (
            getContext
            >> Validation.Ast.validateFragmentsMustNotFormCycles
        )
    shouldFail |> equals expectedFailureResult

[<Fact>]
let ``Validation should grant that each fragment spread is possible`` () =
    let query1 =
        """fragment catInDogFragmentInvalid on Dog {
  ... on Cat {
    meowVolume
  }
}"""
    let query2 =
        """fragment sentientFragment on Sentient {
  ... on Dog {
    barkVolume
  }
}

fragment humanOrAlienFragment on HumanOrAlien {
  ... on Cat {
    meowVolume
  }
}"""
    let query3 =
        """fragment nonIntersectingInterfaces on Pet {
  ...sentientFragment
}

fragment sentientFragment on Sentient {
  name
}"""
    let query4 =
        """fragment sentientFragment on Sentient {
  ... on Dog {
    barkVolume
  }
}

fragment humanOrAlienFragment on HumanOrAlien {
  ... on Cat {
    meowVolume
  }
}"""
    let expectedFailureResult =
        ValidationError [
            (GQLProblemDetails.CreateValidationFor [ "catInDogFragmentInvalid"; "meowVolume" ])
                "Fragment type condition 'Cat' is not applicable to the parent type of the field 'Dog'."
            (GQLProblemDetails.CreateValidationFor [ "sentientFragment"; "barkVolume" ])
                "Fragment type condition 'Dog' is not applicable to the parent type of the field 'Sentient'."
            (GQLProblemDetails.CreateValidationFor [ "humanOrAlienFragment"; "meowVolume" ])
                "Fragment type condition 'Cat' is not applicable to the parent type of the field 'HumanOrAlien'."
            (GQLProblemDetails.CreateValidationFor [ "nonIntersectingInterfaces"; "name" ])
                "Fragment type condition 'Sentient' is not applicable to the parent type of the field 'Pet'."
            (GQLProblemDetails.CreateValidationFor [ "sentientFragment"; "barkVolume" ])
                "Fragment type condition 'Dog' is not applicable to the parent type of the field 'Sentient'."
            (GQLProblemDetails.CreateValidationFor [ "humanOrAlienFragment"; "meowVolume" ])
                "Fragment type condition 'Cat' is not applicable to the parent type of the field 'HumanOrAlien'."
        ]
    let shouldFail =
        [ query1; query2; query3; query4 ]
        |> ValidationResult.collect (
            getContext
            >> Validation.Ast.validateFragmentSpreadIsPossible
        )
    shouldFail |> equals expectedFailureResult
    let query5 =
        """fragment dogFragment on Dog {
  ... on Dog {
    barkVolume
  }
}"""
    let query6 =
        """fragment petNameFragment on Pet {
  name
}

fragment interfaceWithinObjectFragment on Dog {
  ...petNameFragment
}"""
    let query7 =
        """fragment catOrDogNameFragment on CatOrDog {
  ... on Cat {
    meowVolume
  }
}

fragment unionWithObjectFragment on Dog {
  ...catOrDogNameFragment
}"""
    let query8 =
        """fragment petFragment on Pet {
  name
  ... on Dog {
    barkVolume
  }
}

fragment catOrDogFragment on CatOrDog {
  ... on Cat {
    meowVolume
  }
}"""
    let query9 =
        """fragment unionWithInterface on Pet {
  ...dogOrHumanFragment
}

fragment dogOrHumanFragment on DogOrHuman {
  ... on Dog {
    barkVolume
  }
}"""
    let shouldPass =
        [ query5; query6; query7; query8; query9 ]
        |> ValidationResult.collect (
            getContext
            >> Validation.Ast.validateFragmentSpreadIsPossible
        )
    shouldPass |> equals Success

[<Fact>]
let ``Validation should grant that each fragment spread below the root is possible`` () =
    // Impossible spreads
    let inlineFragment = "{ human { name ... on Dog { barkVolume } } }"
    let inlineFragmentOnInterface = "{ pet { ... on Human { name } } }"
    let namedFragment =
        """{ human { ...dogFragment } }
fragment dogFragment on Dog { barkVolume }"""
    let insideFragmentDefinition = "fragment rootFragment on Root { human { ... on Dog { barkVolume } } }"
    let expectedFailureResult =
        ValidationError [
            (GQLProblemDetails.CreateValidationFor [ "human"; "barkVolume" ])
                "Fragment type condition 'Dog' is not applicable to the parent type of the field 'Human'."
            (GQLProblemDetails.CreateValidationFor [ "pet"; "name" ])
                "Fragment type condition 'Human' is not applicable to the parent type of the field 'Pet'."
            (GQLProblemDetails.CreateValidationFor [ "human"; "barkVolume" ])
                "Fragment type condition 'Dog' is not applicable to the parent type of the field 'Human'."
            (GQLProblemDetails.CreateValidationFor [ "rootFragment"; "human"; "barkVolume" ])
                "Fragment type condition 'Dog' is not applicable to the parent type of the field 'Human'."
        ]
    let shouldFail =
        [| inlineFragment; inlineFragmentOnInterface; namedFragment; insideFragmentDefinition |]
        |> ValidationResult.collect (
            getContext
            >> Validation.Ast.validateFragmentSpreadIsPossible
        )
    shouldFail |> equals expectedFailureResult

    // Possible spreads
    let query = "{ pet { ... on Dog { barkVolume } } catOrDog { ... on Cat { meowVolume } ... on Pet { name } } }"
    let shouldPass = getContext query |> Validation.Ast.validateFragmentSpreadIsPossible
    shouldPass |> equals Success

[<Fact>]
let ``Validation should check a fragment spread against the type of each selection set that spreads the fragment`` () =
    // The field of the fragment is one object wherever the fragment is spread, so a check remembered for the field must not
    // answer for another parent type
    let possibleFirst = "{ pet { ...barks } human { ...barks } } fragment barks on Dog { barkVolume }"
    let impossibleFirst = "{ human { ...barks } pet { ...barks } } fragment barks on Dog { barkVolume }"
    let expectedFailureResult =
        ValidationError [
            (GQLProblemDetails.CreateValidationFor [ "human"; "barkVolume" ])
                "Fragment type condition 'Dog' is not applicable to the parent type of the field 'Human'."
        ]
    for query in [| possibleFirst; impossibleFirst |] do
        getContext query
        |> Validation.Ast.validateFragmentSpreadIsPossible
        |> equals expectedFailureResult

[<Fact>]
let ``Validation should grant that each input have a valid value`` () =
    let query1 =
        """fragment stringIntoInt on Arguments {
  intArgField(intArg: "123")
}

query badComplexValue {
  findDog(complex: { name: 123 })
}

fragment nullRequiredBooleanArg on Arguments {
  nonNullBooleanArgField(nonNullBooleanArg: null)
}"""
    let query2 =
        """{
  findDog(complex: { favoriteCookieFlavor: "Bacon" })
}"""
    let expectedFailureResult =
        ValidationError [
            (GQLProblemDetails.CreateValidationFor [ "stringIntoInt"; "intArgField" ])
                "Argument field or value named 'intArg' can not be coerced. It does not match a valid literal representation for the type."
            (GQLProblemDetails.CreateValidationFor [ "nullRequiredBooleanArg"; "nonNullBooleanArgField" ])
                "Argument 'nonNullBooleanArg' value can not be coerced. It's type is non-nullable but the argument has a null value."
            (GQLProblemDetails.CreateValidationFor [ "badComplexValue"; "findDog" ])
                "Argument field or value named 'name' can not be coerced. It does not match a valid literal representation for the type."
            (GQLProblemDetails.CreateValidationFor [ "findDog" ])
                "Can not coerce argument 'complex'. The field 'favoriteCookieFlavor' is not a valid field in the argument definition."
        ]
    let shouldFail =
        [ query1; query2 ]
        |> ValidationResult.collect (getContext >> Validation.Ast.validateInputValues)
    shouldFail |> equals expectedFailureResult
    let query2 =
        """fragment goodBooleanArg on Arguments {
  booleanArgField(booleanArg: true)
}

fragment coercedIntIntoFloatArg on Arguments {
  # Note: The input coercion rules for Float allow Int literals.
  floatArgField(floatArg: 123)
}

fragment coercedIntIntoLongArg on Arguments {
  longArgField(longArg: 123)
}

query goodComplexDefaultValue($search: ComplexInput = { name: "Fido" }) {
  findDog(complex: $search)
}"""
    let query3 =
        """fragment stringIntoInt on Arguments {
  intArgField(intArg: null)
}"""
    let query4 =
        """fragment validEmptyList on Arguments {
  booleanListArgField(booleanListArg: [])
}
fragment validList on Arguments {
  booleanListArgField(booleanListArg: [false, null, true])
}"""
    let shouldPass =
        [ query2; query3; query4 ]
        |> ValidationResult.collect (getContext >> Validation.Ast.validateInputValues)
    shouldPass |> equals Success

[<Fact>]
let ``Validation should grant that each input below the root has a valid value`` () =
    // Invalid values
    let nestedField = """{ arguments { intArgField(intArg: "123") } }"""
    let fieldBelowFieldWithArguments = """{ findDog(complex: { name: "Fido" }) { doesKnowCommand(dogCommand: 1) } }"""
    let insideFragmentDefinition =
        "fragment rootFragment on Root { arguments { nonNullBooleanArgField(nonNullBooleanArg: null) } }"
    // The default value belongs to the variable of the operation, so it is known below the root of the operation as well
    let variableOfOperation = "query q($flag: Boolean = 1) { arguments { booleanArgField(booleanArg: $flag) } }"
    let expectedFailureResult =
        ValidationError [
            (GQLProblemDetails.CreateValidationFor [ "arguments"; "intArgField" ])
                "Argument field or value named 'intArg' can not be coerced. It does not match a valid literal representation for the type."
            (GQLProblemDetails.CreateValidationFor [ "findDog"; "doesKnowCommand" ])
                "Argument field or value named 'dogCommand' can not be coerced. It does not match a valid literal representation for the type."
            (GQLProblemDetails.CreateValidationFor [ "rootFragment"; "arguments"; "nonNullBooleanArgField" ])
                "Argument 'nonNullBooleanArg' value can not be coerced. It's type is non-nullable but the argument has a null value."
            (GQLProblemDetails.CreateValidationFor [ "q"; "arguments"; "booleanArgField" ])
                "Argument field or value named 'booleanArg' can not be coerced. It does not match a valid literal representation for the type."
        ]
    let shouldFail =
        [| nestedField; fieldBelowFieldWithArguments; insideFragmentDefinition; variableOfOperation |]
        |> ValidationResult.collect (getContext >> Validation.Ast.validateInputValues)
    shouldFail |> equals expectedFailureResult

    // Valid values
    let query =
        """query q($flag: Boolean = true) {
  arguments { booleanArgField(booleanArg: $flag) floatArgField(floatArg: 1) booleanListArgField(booleanListArg: [ true, null ]) }
  findDog(complex: { name: "Fido" }) { doesKnowCommand(dogCommand: SIT) }
}"""
    let shouldPass = getContext query |> Validation.Ast.validateInputValues
    shouldPass |> equals Success

[<Fact>]
let ``Validation should grant that default values of variables are constants`` () =
    let ownVariable = "query q($flag: Boolean = $flag) { arguments { booleanArgField(booleanArg: $flag) } }"
    let eachOther =
        "query q($a: Boolean = $b, $b: Boolean = $a) { arguments { first: booleanArgField(booleanArg: $a) second: booleanArgField(booleanArg: $b) } }"
    let insideList = "query ($flags: [Boolean] = [ true, $flags ]) { arguments { booleanListArgField(booleanListArg: $flags) } }"
    let insideObject = "query q($search: ComplexInput = { name: $search }) { findDog(complex: $search) { name } }"
    let expectedFailureResult =
        ValidationError [
            GQLProblemDetails.CreateValidation
                "A variable '$flag' in operation 'q' has a default value that refers to a variable. A default value must be a constant."
            GQLProblemDetails.CreateValidation
                "A variable '$a' in operation 'q' has a default value that refers to a variable. A default value must be a constant."
            GQLProblemDetails.CreateValidation
                "A variable '$b' in operation 'q' has a default value that refers to a variable. A default value must be a constant."
            GQLProblemDetails.CreateValidation
                "A variable '$flags' has a default value that refers to a variable. A default value must be a constant."
            GQLProblemDetails.CreateValidation
                "A variable '$search' in operation 'q' has a default value that refers to a variable. A default value must be a constant."
        ]
    let queries = [| ownVariable; eachOther; insideList; insideObject |]
    queries
    |> ValidationResult.collect (getContext >> Validation.Ast.validateVariableDefaultsAreConstant)
    |> equals expectedFailureResult
    // The rule reports such a default once, and checking the values of arguments ends without following it
    queries
    |> ValidationResult.collect (getContext >> Validation.Ast.validateInputValues)
    |> equals Success

    let constants =
        """query q($flag: Boolean = true, $flags: [Boolean] = [ true, null ], $search: ComplexInput = { name: "Fido" }) {
  arguments { booleanArgField(booleanArg: $flag) booleanListArgField(booleanListArg: $flags) }
  findDog(complex: $search) { name }
}"""
    getContext constants
    |> Validation.Ast.validateVariableDefaultsAreConstant
    |> equals Success

/// A scalar that keeps its default of accepting literals of any kind
let private AnyLiteralScalar =
    Define.Scalar<string> (name = "AnyLiteral", coerceInput = (fun input -> Ok (string input) : Result<string, string>), coerceOutput = (string >> Some))

/// A scalar that is written as a number in a document
let private DecimalScalar =
    Define.Scalar<decimal> (
        name = "Decimal",
        coerceInput = (fun _ -> Ok 0m : Result<decimal, string>),
        coerceOutput = (unbox<decimal> >> Some),
        acceptedLiterals = (InputLiteralKinds.Int ||| InputLiteralKinds.Float)
    )

/// The schema of a field with an argument of each kind of type that the literals are checked for
let private literalsSchema : ISchema =
    let literalsType =
        Define.Object<obj> (
            name = "Literals",
            fields = [
                Define.Field (
                    "field",
                    Nullable StringType,
                    [
                        Define.Input ("any", Nullable AnyLiteralScalar)
                        Define.Input ("command", Nullable Command)
                        Define.Input ("commands", Nullable (ListOf Command))
                        Define.Input ("decimal", Nullable DecimalScalar)
                        Define.Input ("decimals", Nullable (ListOf DecimalScalar))
                        Define.Input ("file", Nullable FileType)
                        Define.Input ("float", Nullable FloatType)
                        Define.Input ("guid", Nullable GuidType)
                        Define.Input ("id", Nullable IDType)
                        Define.Input ("int", Nullable IntType)
                        Define.Input ("ints", Nullable (ListOf (Nullable IntType)))
                        Define.Input ("intLists", Nullable (ListOf (Nullable (ListOf (Nullable IntType)))))
                        Define.Input ("long", Nullable LongType)
                        Define.Input ("string", Nullable StringType)
                    ],
                    fun _ _ -> None
                )
            ]
        )
    upcast Schema (Define.Object<obj> (name = "Query", fields = [ Define.Field ("nested", literalsType, fun _ -> id) ]))

let private literalsServerInfo = SchemaInfo.FromSchema literalsSchema

/// What a client knows about the schema of its server
let private literalsClientInfo = SchemaInfo.FromIntrospectionSchema literalsSchema.Introspected

let private validateLiteral schemaInfo (argument : string) =
    Parser.parse $"{{ nested {{ field(%s{argument}) }} }}"
    |> getValidationContext schemaInfo
    |> validateInputValues

let private literalError argumentName =
    ValidationError [
        (GQLProblemDetails.CreateValidationFor [ "nested"; "field" ])
            $"Argument field or value named '%s{argumentName}' can not be coerced. It does not match a valid literal representation for the type."
    ]

// See the examples of https://spec.graphql.org/September2025/#sec-List.Input-Coercion
[<Theory>]
[<InlineData "ints: [1, 2, 3]">]
[<InlineData "ints: 1">]
[<InlineData "ints: null">]
[<InlineData "intLists: [[1], [2, 3]]">]
[<InlineData "intLists: [1, 2, 3]">]
[<InlineData "intLists: [1, null, 3]">]
[<InlineData "intLists: 1">]
[<InlineData "intLists: null">]
[<InlineData "decimals: 1.5">]
let ``Validation should accept a value that the input coercion of lists accepts`` (argument : string) =
    validateLiteral literalsServerInfo argument |> equals Success

[<Theory>]
[<InlineData ("ints: \"b\"", "ints")>]
[<InlineData ("ints: [1, \"b\"]", "ints")>]
[<InlineData ("intLists: [[1], [\"b\"]]", "intLists")>]
[<InlineData ("intLists: \"b\"", "intLists")>]
[<InlineData ("decimals: \"1.5\"", "decimals")>]
let ``Validation should reject a value with an item that the item type of the list does not accept`` (argument : string, argumentName : string) =
    validateLiteral literalsServerInfo argument
    |> equals (literalError argumentName)

[<Fact>]
let ``Validation should reject a single null item of a list of non-null items`` () =
    validateLiteral literalsServerInfo "decimals: [1.5, null]"
    |> equals (
        ValidationError [
            (GQLProblemDetails.CreateValidationFor [ "nested"; "field" ])
                "Argument 'decimals' value can not be coerced. It's type is non-nullable but the argument has a null value."
        ]
    )

[<Theory>]
[<InlineData ("command: NOPE", "command")>]
[<InlineData ("command: sit", "command")>]
// A member of the .NET enum that the enum type does not have
[<InlineData ("command: CLEAN_UP_HOUSE", "command")>]
[<InlineData ("commands: [SIT, NOPE]", "commands")>]
[<InlineData ("commands: Sit", "commands")>]
let ``Validation should reject a literal that is not a value of the enum type`` (argument : string, argumentName : string) =
    validateLiteral literalsServerInfo argument
    |> equals (literalError argumentName)
    validateLiteral literalsClientInfo argument
    |> equals (literalError argumentName)

[<Theory>]
[<InlineData "command: SIT">]
[<InlineData "command: null">]
[<InlineData "commands: [SIT, HEEL]">]
[<InlineData "commands: JUMP">]
let ``Validation should accept a value of the enum type`` (argument : string) =
    validateLiteral literalsServerInfo argument |> equals Success
    validateLiteral literalsClientInfo argument |> equals Success

[<Fact>]
let ``Validation should reject a default value of a variable that is not a value of its enum type`` () =
    getContext """query Q($command: Command = NOPE) { findDog(complex: { name: "Fido" }) { doesKnowCommand(dogCommand: $command) } }"""
    |> validateInputValues
    |> equals (
        ValidationError [
            (GQLProblemDetails.CreateValidationFor [ "Q"; "findDog"; "doesKnowCommand" ])
                "Argument field or value named 'dogCommand' can not be coerced. It does not match a valid literal representation for the type."
        ]
    )

[<Theory>]
[<InlineData "decimal: 1">]
[<InlineData "decimal: 1.5">]
[<InlineData "decimal: null">]
[<InlineData "float: 1">]
[<InlineData "float: 1.5">]
[<InlineData "guid: \"0b5a3a1e-6a5a-4c5e-9c5e-0d1f0f0a0b0c\"">]
[<InlineData "id: 1">]
[<InlineData "id: \"1\"">]
[<InlineData "long: 1">]
[<InlineData "file: \"fileKey\"">]
[<InlineData "any: 1">]
[<InlineData "any: 1.5">]
[<InlineData "any: \"text\"">]
[<InlineData "any: true">]
[<InlineData "any: NORTH">]
[<InlineData "any: [1, \"text\"]">]
[<InlineData "any: { x: { y: 1 } }">]
let ``Validation should accept the literals that a scalar declares`` (argument : string) =
    validateLiteral literalsServerInfo argument |> equals Success

[<Theory>]
[<InlineData ("decimal: \"1.5\"", "decimal")>]
[<InlineData ("decimal: true", "decimal")>]
[<InlineData ("decimal: [1.5]", "decimal")>]
[<InlineData ("decimal: { x: 1 }", "decimal")>]
[<InlineData ("float: \"1.5\"", "float")>]
[<InlineData ("guid: 1", "guid")>]
[<InlineData ("id: 1.5", "id")>]
[<InlineData ("int: 1.5", "int")>]
[<InlineData ("long: \"1\"", "long")>]
[<InlineData ("string: 1", "string")>]
[<InlineData ("string: NORTH", "string")>]
[<InlineData ("file: { name: \"fileKey\" }", "file")>]
let ``Validation should reject the literals that a scalar does not declare`` (argument : string, argumentName : string) =
    validateLiteral literalsServerInfo argument
    |> equals (literalError argumentName)

[<Theory>]
[<InlineData "decimal: \"1.5\"">]
[<InlineData "guid: 1">]
[<InlineData "file: { name: \"fileKey\" }">]
let ``Validation by the introspection should accept any literal of a type whose literals only its server knows`` (argument : string) =
    validateLiteral literalsClientInfo argument |> equals Success

[<Theory>]
[<InlineData ("float: \"1.5\"", "float")>]
[<InlineData ("id: 1.5", "id")>]
[<InlineData ("int: \"1\"", "int")>]
[<InlineData ("string: 1", "string")>]
let ``Validation by the introspection should reject the literals that the specified scalars do not accept`` (argument : string, argumentName : string) =
    validateLiteral literalsClientInfo argument
    |> equals (literalError argumentName)

[<Theory>]
[<InlineData "int: 2147483648">]
[<InlineData "int: -2147483649">]
let ``Validation should reject an Int literal outside of the 32-bit range`` (argument : string) =
    validateLiteral literalsServerInfo argument |> equals (literalError "int")
    validateLiteral literalsClientInfo argument |> equals (literalError "int")

[<Theory>]
[<InlineData "int: 2147483647">]
[<InlineData "int: -2147483648">]
[<InlineData "long: 2147483648">]
[<InlineData "float: 2147483648">]
[<InlineData "id: 2147483648">]
let ``Validation should accept a number that is in the range of its scalar`` (argument : string) =
    validateLiteral literalsServerInfo argument |> equals Success
    validateLiteral literalsClientInfo argument |> equals Success

[<Fact>]
let ``Executors that share a validation cache should not take the results of schemas with other accepted literals`` () =
    let schemaWith acceptedLiterals =
        let decimalType =
            Define.Scalar<decimal> (
                name = "Decimal",
                coerceInput = (fun _ -> Ok 0m : Result<decimal, string>),
                coerceOutput = (unbox<decimal> >> Some),
                acceptedLiterals = acceptedLiterals
            )
        Schema (
            Define.Object<unit> (
                "Query",
                [ Define.Field ("count", Nullable IntType, "", [ Define.Input ("price", decimalType) ], fun _ _ -> None) ]
            )
        )
    let numberSchema = schemaWith (InputLiteralKinds.Int ||| InputLiteralKinds.Float)
    let stringSchema = schemaWith InputLiteralKinds.String
    let cache : IValidationResultCache = upcast MemoryValidationResultCache ()
    let numberExecutor = Executor (numberSchema, [], ValueSome cache)
    let stringExecutor = Executor (stringSchema, [], ValueSome cache)
    let query = "{ count(price: \"1.5\") }"
    let expectedError =
        (GQLProblemDetails.CreateValidationFor [ "count" ])
            "Argument field or value named 'price' can not be coerced. It does not match a valid literal representation for the type."

    // The introspection of both schemas is the same, so it can not tell them apart
    (stringSchema :> ISchema).Introspected
    |> equals (numberSchema :> ISchema).Introspected

    ensureRequestError (sync <| numberExecutor.AsyncExecute (query, getMockInputContext))
    <| fun errors -> errors |> equals [ expectedError ]
    ensureDirect (sync <| stringExecutor.AsyncExecute (query, getMockInputContext))
    <| fun _ errors -> empty errors

/// What a client knows about a server that publishes an input field with a default value as non-null, as the specification has
/// it, where this library publishes such a field as nullable
let private publishedByAnotherServer (inputTypeName : string) (schema : ISchema) =
    let introspection = schema.Introspected
    let publishAsNonNull (field : Introspection.IntrospectionInputVal) =
        match field.Type.Kind with
        | Introspection.TypeKind.NON_NULL -> field
        | _ -> { field with Type = Introspection.IntrospectionTypeRef.NonNull field.Type }
    SchemaInfo.FromIntrospectionSchema {
        introspection with
            Types =
                introspection.Types
                |> Array.map (fun itype ->
                    if itype.Name = inputTypeName then
                        { itype with InputFields = itype.InputFields |> ValueOption.map (Array.map publishAsNonNull) }
                    else
                        itype
                )
    }

[<Fact>]
let ``Validation should let a nullable variable into a non-null input field that has a default value`` () =
    let filterType = Define.InputObject<obj> ("Filter", [ Define.Input ("defaulted", IntType, 5) ])
    let queryType =
        Define.Object<obj> (
            "Query",
            [ Define.Field ("count", Nullable IntType, "", [ Define.Input ("filter", filterType) ], fun _ _ -> None) ]
        )

    Parser.parse "query Q($v: Int) { count(filter: { defaulted: $v }) }"
    |> getValidationContext (publishedByAnotherServer "Filter" (Schema queryType))
    |> validateVariableUsagesAllowed
    |> equals Success

[<Fact>]
let ``Validation by the introspection should require only the non-null input fields without a default value`` () =
    let filterType =
        Define.InputObject<obj> ("Filter", [ Define.Input ("required", IntType); Define.Input ("defaulted", IntType, 5) ])
    let queryType =
        Define.Object<obj> (
            "Query",
            [ Define.Field ("count", Nullable IntType, "", [ Define.Input ("filter", filterType) ], fun _ _ -> None) ]
        )
    let otherServerInfo = publishedByAnotherServer "Filter" (Schema queryType)
    let validate query =
        Parser.parse query
        |> getValidationContext otherServerInfo
        |> validateInputValues

    validate "{ count(filter: { required: 1 }) }" |> equals Success
    validate "{ count(filter: { defaulted: 1 }) }"
    |> equals (
        ValidationError [
            (GQLProblemDetails.CreateValidationFor [ "count" ])
                "Can not coerce argument 'filter'. Argument definition 'Filter' have a required field 'required', but that field does not exist in the literal value for the argument."
        ]
    )

/// A schema with directives in every place of a document, one of them with an argument of each kind of type and another one
/// that is repeatable
let private directivesSchema : ISchema =
    let allPlaces =
        DirectiveLocation.QUERY
        ||| DirectiveLocation.FIELD
        ||| DirectiveLocation.FRAGMENT_DEFINITION
        ||| DirectiveLocation.FRAGMENT_SPREAD
        ||| DirectiveLocation.INLINE_FRAGMENT
    let argsDirective = {
        Name = "args"
        Description = ValueNone
        IsRepeatable = false
        Locations = allPlaces
        Args = [|
            Define.Input ("required", IntType)
            Define.Input ("count", Nullable DecimalScalar)
            Define.Input ("command", Nullable Command)
            Define.Input ("list", Nullable (ListOf IntType))
            Define.Input ("filter", Nullable ComplexInput)
        |]
    }
    let tagDirective = {
        Name = "tag"
        Description = ValueNone
        IsRepeatable = true
        Locations = allPlaces
        Args = [| Define.Input ("name", Nullable StringType) |]
    }
    let nestedType = Define.Object<obj> ("Nested", [ Define.Field ("hello", Nullable StringType, fun _ _ -> None) ])
    let queryType =
        Define.Object<obj> (
            "Query",
            [
                Define.Field ("hello", Nullable StringType, fun _ _ -> Some "world")
                Define.Field ("list", ListOf StringType, fun _ _ -> Seq.empty)
                Define.Field ("nested", Nullable nestedType, fun _ _ -> None)
                Define.Field ("count", Nullable IntType, "", [ Define.Input ("if", Nullable IntType) ], fun _ _ -> None)
                Define.Field (
                    "search",
                    Nullable StringType,
                    "",
                    [
                        Define.Input ("flag", BooleanType)
                        Define.Input ("list", Nullable (ListOf IntType))
                        Define.Input ("filter", Nullable ComplexInput)
                    ],
                    fun _ _ -> None
                )
            ]
        )
    let config = {
        SchemaConfig.Default with
            Directives = argsDirective :: tagDirective :: SchemaConfig.Default.Directives
            // A type that only an argument of a directive uses is not collected from the fields
            Types = [ DecimalScalar; Command; ComplexInput ]
    }
    upcast Schema (queryType, config = config)

let private validateDirectives query =
    Parser.parse query |> validateDocumentAgainstSchema directivesSchema

let private errorAt (path : string) message =
    (GQLProblemDetails.CreateValidationFor [ for segment in path.Split '/' -> box segment ]) message

let private literalErrorMessage argumentName =
    $"Argument field or value named '%s{argumentName}' can not be coerced. It does not match a valid literal representation for the type."

[<Theory>]
[<InlineData ("query Q { hello @include(if: \"x\") }", "Q/hello", "if")>]
[<InlineData ("query Q { nested { hello @skip(if: 1) } }", "Q/nested/hello", "if")>]
[<InlineData ("query Q { ... @include(if: \"x\") { hello } }", "Q", "if")>]
[<InlineData ("query Q { nested { ...F @include(if: \"x\") } } fragment F on Nested { hello }", "Q/nested", "if")>]
[<InlineData ("query Q { ...F } fragment F on Query { ... @include(if: \"x\") { hello } }", "F", "if")>]
[<InlineData ("query Q { ...F } fragment F on Query @args(required: 1, command: \"SIT\") { hello }", "F", "command")>]
[<InlineData ("query Q @args(required: \"1\") { hello }", "Q", "required")>]
[<InlineData ("query Q { hello @args(required: 1, count: \"1\") }", "Q/hello", "count")>]
[<InlineData ("query Q { ... @args(required: 1, list: [1, \"2\"]) { hello } }", "Q", "list")>]
[<InlineData ("query Q { list @stream(initialCount: \"1\") }", "Q/list", "initialCount")>]
[<InlineData ("query Q($v: Boolean = 1) { hello @include(if: $v) }", "Q/hello", "if")>]
[<InlineData ("query Q($v: Boolean = 1) { ... @include(if: $v) { hello } }", "Q", "if")>]
[<InlineData ("query Q { __schema { queryType { name @skip(if: 1) } } }", "Q/__schema/queryType/name", "if")>]
let ``Validation should reject a literal that an argument of a directive does not accept`` (query : string, path : string, argumentName : string) =
    validateDirectives query
    |> equals (ValidationError [ errorAt path (literalErrorMessage argumentName) ])

[<Theory>]
[<InlineData ("query Q { ... @include { hello } }",
              "Q",
              "Argument 'if' of directive 'include' on an inline fragment is required and does not have a default value.")>]
[<InlineData ("query Q { ...F @include } fragment F on Query { hello }",
              "Q",
              "Argument 'if' of directive 'include' on fragment spread 'F' is required and does not have a default value.")>]
[<InlineData ("query Q { ...F } fragment F on Query @args { hello }",
              "F",
              "Argument 'required' of directive 'args' on fragment 'F' is required and does not have a default value.")>]
[<InlineData ("query Q @args { hello }",
              "Q",
              "Argument 'required' of directive 'args' on operation 'Q' is required and does not have a default value.")>]
[<InlineData ("query Q { ...F @include(nope: 1, if: true) } fragment F on Query { hello }",
              "Q",
              "Directive 'include' on fragment spread 'F' does not have an argument named 'nope' in its definition.")>]
[<InlineData ("query Q { ... @include(if: true, if: false) { hello } }",
              "Q",
              "There are 2 arguments with name 'if' defined in directive 'include'. Field arguments must be unique.")>]
[<InlineData ("query Q { ... @args(required: 1, filter: { nope: \"x\" }) { hello } }",
              "Q",
              "Can not coerce argument 'filter'. The field 'nope' is not a valid field in the argument definition.")>]
let ``Validation should reject wrong arguments of a directive that is not on a field`` (query : string, path : string, message : string) =
    validateDirectives query
    |> equals (ValidationError [ errorAt path message ])

[<Theory>]
[<InlineData ("query Q { hello @include(if: null) }", "Q/hello", "on field")>]
[<InlineData ("query Q { ... @include(if: null) { hello } }", "Q", "on an inline fragment")>]
let ``Validation should reject null for a required argument of a directive`` (query : string, path : string, target : string) =
    let target =
        match target with
        | "on field" -> "of field 'hello' of type 'Query'"
        | target -> target
    validateDirectives query
    |> equals (
        ValidationError [
            errorAt path $"Argument 'if' of directive 'include' %s{target} is required and does not have a default value."
            errorAt path "Argument 'if' value can not be coerced. It's type is non-nullable but the argument has a null value."
        ]
    )

[<Theory>]
[<InlineData ("query Q($v: Int!) { hello @include(if: $v) }", "Q/hello")>]
[<InlineData ("query Q($v: Int!) { ... @include(if: $v) { hello } }", "Q")>]
[<InlineData ("query Q($v: Int!) { ...F @include(if: $v) } fragment F on Query { hello }", "Q")>]
[<InlineData ("query Q($v: Int!) { ...F } fragment F on Query { ...G } fragment G on Query { ... @include(if: $v) { hello } }", "Q")>]
[<InlineData ("query Q($v: Boolean = null) { hello @include(if: $v) }", "Q/hello")>]
[<InlineData ("query Q($v: Boolean = null) { ... @include(if: $v) { hello } }", "Q")>]
[<InlineData ("query Q($v: Boolean = null) { search(flag: $v) }", "Q/search")>]
[<InlineData ("query Q($v: String!) { hello @args(required: 1, list: [$v]) }", "Q/hello")>]
[<InlineData ("query Q($v: String!) { ... @args(required: 1, list: [1, $v]) { hello } }", "Q")>]
[<InlineData ("query Q($v: Int) { search(flag: true, list: [$v]) }", "Q/search")>]
[<InlineData ("query Q($v: Int!) { hello @args(required: 1, filter: { name: $v }) }", "Q/hello")>]
[<InlineData ("query Q($v: Int!) { search(flag: true, filter: { name: $v }) }", "Q/search")>]
[<InlineData ("query Q($v: Int!) { __schema { queryType { name @include(if: $v) } } }", "Q/__schema/queryType/name")>]
[<InlineData ("query Q($v: Int!) { __typename @include(if: $v) }", "Q/__typename")>]
let ``Validation should check the type of a variable where it is used`` (query : string, path : string) =
    validateDirectives query
    |> equals (
        ValidationError [
            errorAt
                path
                "A variable '$v' can not be used in its reference. The type of the variable definition is not compatible with the type of its reference."
        ]
    )

[<Theory>]
[<InlineData "query Q @args(required: 1, count: 1.5, command: SIT, list: 1, filter: { name: \"Fido\" }) { hello }">]
[<InlineData "query Q { ...F @include(if: true) } fragment F on Query @args(required: 1) { ... @skip(if: false) { hello } }">]
[<InlineData "query Q($v: Boolean!) { count @include(if: $v) }">]
[<InlineData "query Q($v: Boolean) { ... @defer(if: $v) { hello } }">]
[<InlineData "query Q($v: Boolean = false) { search(flag: $v) }">]
[<InlineData "query Q($v: Int!) { hello @args(required: 1, list: [1, $v]) }">]
[<InlineData "query Q($v: Int = 1) { search(flag: true, list: [$v]) }">]
[<InlineData "query Q($v: [Int!]) { hello @args(required: 1, list: $v) }">]
[<InlineData "query Q($v: String) { hello @args(required: 1, filter: { name: $v, owner: $v }) }">]
let ``Validation should accept valid arguments of directives and fields`` (query : string) =
    validateDirectives query |> equals Success

[<Fact>]
let ``Executor should not skip a field for a number given to a boolean argument of a directive`` () =
    // The default directives only: the executor does not compile an input type that only an argument of a directive uses
    let queryType =
        Define.Object<obj> ("Query", [ Define.Field ("hello", Nullable StringType, fun _ _ -> Some "world") ])
    let executor = Executor (Schema (queryType))
    ensureRequestError (sync <| executor.AsyncExecute ("query Q { hello @skip(if: 1) }", getMockInputContext))
    <| fun errors -> errors |> equals [ errorAt "Q/hello" (literalErrorMessage "if") ]

[<Fact>]
let ``Validation should treat a non-null input with a default value as optional but not as nullable`` () =
    let filterType =
        Define.InputObject<obj> ("Filter", [ Define.Input ("required", IntType); Define.Input ("defaulted", IntType, 5) ])
    let queryType =
        Define.Object<obj> (
            "Query",
            [
                Define.Field (
                    "count",
                    Nullable IntType,
                    "",
                    [ Define.Input ("filter", Nullable filterType); Define.Input ("limit", IntType, 10) ],
                    fun _ _ -> None
                )
            ]
        )
    let introspection = (Schema queryType :> ISchema).Introspected
    let validate query = Parser.parse query |> validateDocument introspection

    validate "{ count }" |> equals Success
    validate "{ count(filter: { required: 1 }, limit: 1) }" |> equals Success
    // The default value of the position makes a variable of the nullable type valid,
    // see https://spec.graphql.org/September2025/#sec-All-Variable-Usages-Are-Allowed
    validate "query q($limit: Int) { count(limit: $limit) }" |> equals Success

    validate "{ count(filter: { defaulted: 1 }) }"
    |> equals (
        ValidationError [
            (GQLProblemDetails.CreateValidationFor [ "count" ])
                "Can not coerce argument 'filter'. Argument definition 'Filter' have a required field 'required', but that field does not exist in the literal value for the argument."
        ]
    )
    validate "{ count(filter: { required: 1, defaulted: null }) }"
    |> equals (
        ValidationError [
            (GQLProblemDetails.CreateValidationFor [ "count" ])
                "Argument 'defaulted' value can not be coerced. It's type is non-nullable but the argument has a null value."
        ]
    )
    validate "{ count(limit: null) }"
    |> equals (
        ValidationError [
            (GQLProblemDetails.CreateValidationFor [ "count" ])
                "Argument 'limit' value can not be coerced. It's type is non-nullable but the argument has a null value."
        ]
    )

[<Fact>]
let ``Validation should grant that directives are supported by the schema`` () =
    let query1 =
        """query dogOperation {
dog @unknownDirective {
  name
}
}"""
    let shouldFail =
        getContext query1
        |> Validation.Ast.validateDirectivesDefined
    shouldFail
    |> equals (
        ValidationError [
            GQLProblemDetails.CreateValidationFor [ "dogOperation"; "dog" ] "Directive 'unknownDirective' is not defined in the schema."
        ]
    )
    let query2 =
        """query dogOperation {
dog @include(if: true) {
  name
}
}"""
    let shouldPass =
        getContext query2
        |> Validation.Ast.validateDirectivesDefined
    shouldPass |> equals Success

[<Theory>]
[<InlineData("query Q($a: Boolean) @queryOnly(a: $a) { booleanList }",
             "Directive 'queryOnly' on operation 'Q' does not have an argument named 'a' in its definition.")>]
[<InlineData("query Q @queryArgs { booleanList }",
             "Argument 'flag' of directive 'queryArgs' on operation 'Q' is required and does not have a default value.")>]
[<InlineData("query Q @queryArgs(flag: true, flags: [\"x\"]) { booleanList }",
             "Argument field or value named 'flags' can not be coerced. It does not match a valid literal representation for the type.")>]
[<InlineData("query Q($a: Int) @queryArgs(flag: $a) { booleanList }",
             "A variable '$a' can not be used in its reference. The type of the variable definition is not compatible with the type of its reference.")>]
[<InlineData("query Q($a: Boolean = null) @queryArgs(flag: $a) { booleanList }",
             "A variable '$a' can not be used in its reference. The type of the variable definition is not compatible with the type of its reference.")>]
[<InlineData("query Q($a: Int) @queryArgs(flag: true, flags: [$a]) { booleanList }",
             "A variable '$a' can not be used in its reference. The type of the variable definition is not compatible with the type of its reference.")>]
[<InlineData("query Q($a: Boolean = \"x\") @queryArgs(flag: $a) { booleanList }",
             "Argument field or value named 'flag' can not be coerced. It does not match a valid literal representation for the type.")>]
[<InlineData("query Q @queryArgs(flag: true, flag: false) { booleanList }",
             "There are 2 arguments with name 'flag' defined in directive 'queryArgs'. Field arguments must be unique.")>]
// A variable that a literal of a custom scalar holds is still a reference, which the default of the variable is checked for
[<InlineData("query Q($a: Int = \"x\") @queryArgs(flag: true, id: { parts: [$a] }) { booleanList }",
             "Argument field or value named 'id' can not be coerced. It does not match a valid literal representation for the type.")>]
let ``Validation checks the arguments of the directives of operations`` (query : string) (message : string) =
    Parser.parse query
    |> Validation.Ast.validateDocument schema.Introspected
    |> equals (ValidationError [ (GQLProblemDetails.CreateValidationFor [ "Q" ]) message ])

[<Theory>]
[<InlineData "query Q @queryArgs(flag: true, flags: true) { booleanList }">]
[<InlineData "query Q($a: Boolean!) @queryArgs(flag: $a, flags: [$a, false]) { booleanList }">]
[<InlineData "query Q { booleanList(booleanListArg: true) }">]
let ``Validation accepts variables and single values in lists where they can be used`` (query : string) =
    Parser.parse query
    |> Validation.Ast.validateDocument schema.Introspected
    |> equals Success

[<Theory>]
[<InlineData "query Q @queryArgs(flag: true, id: 1.5) { booleanList }">]
[<InlineData "query Q @queryArgs(flag: true, id: RED) { booleanList }">]
[<InlineData "query Q @queryArgs(flag: true, id: [{ part: true }]) { booleanList }">]
let ``Validation accepts any literal of a custom scalar in a directive of an operation`` (query : string) =
    // Validation by the introspection does not know which literals a custom scalar takes, only its server does, so it lets any of
    // them through
    Parser.parse query
    |> Validation.Ast.validateDocument schema.Introspected
    |> equals Success

[<Fact>]
let ``Validation does not require an input field that is not null but has a default value`` () =
    // The introspection of another server publishes such a field as non-null, while the one of this server publishes it as nullable
    let introspected = schema.Introspected
    let types =
        introspected.Types
        |> Array.map (fun itype ->
            match itype.Name with
            | "ComplexInput" ->
                let inputFields =
                    itype.InputFields
                    |> ValueOption.map (
                        Array.map (fun field ->
                            match field.Name with
                            | "name" ->
                                { field with
                                    Type = Introspection.IntrospectionTypeRef.NonNull field.Type
                                    DefaultValue = ValueSome "\"Fido\""
                                }
                            | _ -> field
                        )
                    )
                { itype with InputFields = inputFields }
            | _ -> itype
        )

    Parser.parse "{ findDog(complex: {}) { name } }"
    |> Validation.Ast.validateDocument { introspected with Types = types }
    |> equals Success

[<Fact>]
let ``Validation does not let a variable with a default of null be used where null is not allowed`` () =
    Parser.parse "query Q($a: Boolean = null) { arguments { nonNullBooleanArgField(nonNullBooleanArg: $a) } }"
    |> Validation.Ast.validateDocument schema.Introspected
    |> equals (
        ValidationError [
            (GQLProblemDetails.CreateValidationFor [ "Q"; "arguments"; "nonNullBooleanArgField" ])
                "A variable '$a' can not be used in its reference. The type of the variable definition is not compatible with the type of its reference."
        ]
    )

[<Fact>]
let ``Validation should grant that directives are in valid locations`` () =
    let query1 =
        """query myQuery @skip(if: $foo) {
  field @queryOnly
}"""
    let query2 =
        """mutation myMutation @skip(if: $foo) {
  convert(value: 2)
}"""
    let query3 =
        """subscription mySubscription @skip(if: $foo) {
  ping
}"""
    let query4 =
        """fragment HouseTrainedFragment on Root @skip(if: $foo) {
  dog {
    isHousetrained(atOtherHomes: $atOtherHomes)
  }
}"""
    let query5 =
        """fragment safeDifferingFields on Pet {
  ... on Dog @queryOnly {
    volume: barkVolume
  }
  ... on Cat @mutationOnly {
    volume: meowVolume
  }
}"""
    let expectedFailureResult =
        ValidationError[
            (GQLProblemDetails.CreateValidationFor [ "myQuery" ])
                "Query operation 'myQuery' has a directive 'skip', but this directive location is not supported by the schema definition."
            (GQLProblemDetails.CreateValidationFor [ "myQuery"; "field" ])
                "Field or alias 'field' has a directive 'queryOnly', but this directive location is not supported by the schema definition."
            (GQLProblemDetails.CreateValidationFor [ "myMutation" ])
                "Mutation operation 'myMutation' has a directive 'skip', but this directive location is not supported by the schema definition."
            (GQLProblemDetails.CreateValidationFor [ "mySubscription" ])
                "Subscription operation 'mySubscription' has a directive 'skip', but this directive location is not supported by the schema definition."
            (GQLProblemDetails.CreateValidationFor [ "safeDifferingFields" ])
                "An inline fragment has a directive 'queryOnly', but this directive location is not supported by the schema definition."
            (GQLProblemDetails.CreateValidationFor [ "safeDifferingFields" ])
                "An inline fragment has a directive 'mutationOnly', but this directive location is not supported by the schema definition."
        ]
    let shouldFail =
        [ query1; query2; query3; query4; query5 ]
        |> List.map (
            getContext
            >> Validation.Ast.validateDirectivesAreInValidLocations
        )
        |> List.reduce (@@)
    shouldFail |> equals expectedFailureResult

[<Fact>]
let ``Validation should grant that directives are unique in their locations`` () =
    let query1 =
        """query q($foo: Boolean = true, $bar: Boolean = false) {
  field @skip(if: $foo) @skip(if: $bar)
}"""
    let expectedFailureResult =
        ValidationError [
            (GQLProblemDetails.CreateValidationFor [ "q"; "field" ])
                "Directive 'skip' appears 2 times in the location it is used. Directives must be unique in their locations."
        ]
    let shouldFail =
        query1
        |> getContext
        |> Validation.Ast.validateUniqueDirectivesPerLocation
    shouldFail |> equals expectedFailureResult
    let query2 =
        """query q($foo: Boolean = true, $bar: Boolean = false) {
  field @skip(if: $foo) {
    subfieldA
  }
  field @skip(if: $bar) {
    subfieldB
  }
}"""
    let shouldPass =
        getContext query2
        |> Validation.Ast.validateUniqueDirectivesPerLocation
    shouldPass |> equals Success

[<Theory>]
[<InlineData "query Q @tag(name: \"a\") @tag(name: \"b\") { hello }">]
[<InlineData "query Q { hello @tag(name: \"a\") @tag(name: \"b\") }">]
[<InlineData "query Q { hello @tag(name: \"a\") @tag(name: \"a\") }">]
[<InlineData "query Q { ... @tag(name: \"a\") @tag(name: \"b\") { hello } }">]
[<InlineData "query Q { ...F @tag(name: \"a\") @tag(name: \"b\") } fragment F on Query { hello }">]
[<InlineData "query Q { ...F } fragment F on Query @tag(name: \"a\") @tag(name: \"b\") { hello }">]
let ``Validation should let a repeatable directive repeat in a location`` (query : string) =
    validateDirectives query |> equals Success

    // The client provider knows the schema by its introspection only
    Parser.parse query
    |> validateDocument directivesSchema.Introspected
    |> equals Success

[<Theory>]
[<InlineData ("query Q @tag @args(required: 1) @tag @args(required: 1) { hello }", "Q")>]
[<InlineData ("query Q { hello @tag @args(required: 1) @tag @args(required: 1) }", "Q/hello")>]
[<InlineData ("query Q { ... @tag @args(required: 1) @tag @args(required: 1) { hello } }", "Q")>]
[<InlineData ("query Q { ...F @tag @args(required: 1) @tag @args(required: 1) } fragment F on Query { hello }", "Q")>]
[<InlineData ("query Q { ...F } fragment F on Query @tag @args(required: 1) @tag @args(required: 1) { hello }", "F")>]
let ``Validation should reject the repetition of a directive that is not repeatable beside a repeatable one`` (query : string, path : string) =
    validateDirectives query
    |> equals (
        ValidationError [
            errorAt path "Directive 'args' appears 2 times in the location it is used. Directives must be unique in their locations."
        ]
    )

[<Fact>]
let ``Validation should grant that variables are unique in their operations`` () =
    let query1 =
        """query houseTrainedQuery($atOtherHomes: Boolean, $atOtherHomes: Boolean) {
  dog {
    isHousetrained(atOtherHomes: $atOtherHomes)
  }
}"""
    let shouldFail =
        getContext query1
        |> Validation.Ast.validateVariableUniqueness
    shouldFail
    |> equals (
        ValidationError [
            GQLProblemDetails.CreateValidation
                "A variable '$atOtherHomes' in operation 'houseTrainedQuery' is declared 2 times. Variables must be unique in their operations."
        ]
    )
    let query2 =
        """query A($atOtherHomes: Boolean) {
  ...HouseTrainedFragment
}

query B($atOtherHomes: Boolean) {
  ...HouseTrainedFragment
}

fragment HouseTrainedFragment on Root {
  dog {
    isHousetrained(atOtherHomes: $atOtherHomes)
  }
}"""
    let shouldPass =
        getContext query2
        |> Validation.Ast.validateUniqueDirectivesPerLocation
    shouldPass |> equals Success

[<Fact>]
let ``Validation should grant that variables are input types`` () =
    let query1 =
        """query takesCat($cat: Cat) {
  name
}

query takesDogBang($dog: Dog!) {
  name
}

query takesListOfPet($pets: [Pet]) {
  name
}

query takesCatOrDog($catOrDog: CatOrDog) {
  name
}"""
    let expectedFailureResult =
        ValidationError [
            GQLProblemDetails.CreateValidation
                "A variable '$cat' in operation 'takesCat' has a type that is not an input type defined by the schema (Cat)."
            GQLProblemDetails.CreateValidation
                "A variable '$dog' in operation 'takesDogBang' has a type that is not an input type defined by the schema (Dog!)."
            GQLProblemDetails.CreateValidation
                "A variable '$pets' in operation 'takesListOfPet' has a type that is not an input type defined by the schema ([Pet])."
            GQLProblemDetails.CreateValidation
                "A variable '$catOrDog' in operation 'takesCatOrDog' has a type that is not an input type defined by the schema (CatOrDog)."
        ]
    let shouldFail =
        getContext query1
        |> Validation.Ast.validateVariablesAsInputTypes
    shouldFail |> equals expectedFailureResult
    let query2 =
        """query takesBoolean($atOtherHomes: Boolean) {
  dog {
    isHousetrained(atOtherHomes: $atOtherHomes)
  }
}

query takesComplexInput($complexInput: ComplexInput) {
  findDog(complex: $complexInput) {
    name
  }
}

query TakesListOfBooleanBang($booleans: [Boolean!]) {
  booleanList(booleanListArg: $booleans)
}"""
    let shouldPass =
        getContext query2
        |> Validation.Ast.validateVariablesAsInputTypes
    shouldPass |> equals Success

[<Fact>]
let ``Validation should grant that all referenced variables are defined variables`` () =
    let query1 =
        """query variableIsNotDefined {
  dog {
    isHousetrained(atOtherHomes: $atOtherHomes)
  }
}"""
    let shouldFail =
        getContext query1
        |> Validation.Ast.validateVariablesUsesDefined
    shouldFail
    |> equals (
        ValidationError [
            GQLProblemDetails.CreateValidationFor
                [ "variableIsNotDefined"; "dog"; "isHousetrained" ]
                "A variable '$atOtherHomes' is referenced in argument 'atOtherHomes' of field with alias or name 'isHousetrained', but that variable is not defined in the operation."
        ]
    )
    let query2 =
        """query variableIsDefined($atOtherHomes: Boolean) {
  dog {
    isHousetrained(atOtherHomes: $atOtherHomes)
  }
}"""
    let shouldPass =
        getContext query2
        |> Validation.Ast.validateVariablesUsesDefined
    shouldPass |> equals Success

[<Theory>]
[<InlineData ("{ booleanList(booleanListArg: [true, $missing]) }", "booleanListArg", "booleanList")>]
[<InlineData ("{ findDog(complex: { name: $missing }) { name } }", "complex", "findDog")>]
[<InlineData ("{ findDog(complex: { owner: [[{ name: $missing }]] }) { name } }", "complex", "findDog")>]
let ``Validation should grant that the variables inside lists and input objects are defined variables``
    (query : string, argumentName : string, fieldName : string)
    =
    getContext query
    |> Validation.Ast.validateVariablesUsesDefined
    |> equals (
        ValidationError [
            GQLProblemDetails.CreateValidationFor
                [ fieldName ]
                $"A variable '$missing' is referenced in argument '%s{argumentName}' of field with alias or name '%s{fieldName}', but that variable is not defined in the operation."
        ]
    )

[<Fact>]
let ``Validation should grant that the variables inside the arguments of directives are defined variables`` () =
    getContext "query Q { dog @include(if: [$missing]) { name } }"
    |> Validation.Ast.validateVariablesUsesDefined
    |> equals (
        ValidationError [
            (GQLProblemDetails.CreateValidationFor [ "Q"; "dog" ])
                "A variable 'missing' is referenced in an argument 'if' of directive 'include' of field with alias or name 'dog', but that variable is not defined in the operation."
        ]
    )

[<Fact>]
let ``Validation should accept the defined variables inside lists and input objects`` () =
    getContext "query Q($flag: Boolean, $name: String) { booleanList(booleanListArg: [$flag]) findDog(complex: { name: $name }) { name } }"
    |> Validation.Ast.validateVariablesUsesDefined
    |> equals Success

// An inline fragment at the root of an anonymous operation has no field before it and no name of the operation either
[<Theory>]
[<InlineData ("{ ... @include(if: $missing) { dog { name } } }", "")>]
[<InlineData ("{ ... @include(if: [$missing]) { dog { name } } }", "")>]
[<InlineData ("query Q { ... @include(if: { x: $missing }) { dog { name } } }", "Q")>]
let ``Validation should grant that the variables of a directive of an inline fragment are defined variables``
    (query : string, operationName : string)
    =
    let path : obj list = [ if operationName <> "" then box operationName ]
    getContext query
    |> Validation.Ast.validateVariablesUsesDefined
    |> equals (
        ValidationError [
            (GQLProblemDetails.CreateValidationFor path)
                "A variable 'missing' is referenced in an argument 'if' of directive 'include' of an inline fragment, but that variable is not defined in the operation."
        ]
    )

[<Fact>]
let ``Validation should grant that all variables referenced in a fragment are defined variables of the operation that spreads it`` () =
    let notDefined path (variable : string) (argument : string) (field : string) =
        GQLProblemDetails.CreateValidationFor
            path
            $"A variable '$%s{variable}' is referenced in argument '%s{argument}' of field with alias or name '%s{field}', but that variable is not defined in the operation."

    let validate query =
        getContext query
        |> Validation.Ast.validateVariablesUsesDefined

    // The arguments of the fields of the fragment are looked through as those of the operation, below the field that spreads it as well
    validate
        """query {
  dog {
    ...isHousetrainedFragment
  }
}

fragment isHousetrainedFragment on Dog {
  isHousetrained(atOtherHomes: $atOtherHomes)
}"""
    |> equals (ValidationError [ notDefined [ "dog"; "isHousetrained" ] "atOtherHomes" "atOtherHomes" "isHousetrained" ])
    // The values of the arguments are looked through to any depth
    validate
        """query {
  ...rootFragment
}

fragment rootFragment on Root {
  booleanList(booleanListArg: [true, $flag])
  findDog(complex: { name: $name })
}"""
    |> equals (
        ValidationError [
            notDefined [ "booleanList" ] "flag" "booleanListArg" "booleanList"
            notDefined [ "findDog" ] "name" "complex" "findDog"
        ]
    )
    // The fragments that a fragment spreads are looked into to any depth
    validate
        """query {
  ...first
}

fragment first on Root {
  ...second
}

fragment second on Root {
  ...third
}

fragment third on Root {
  findDog(complex: { name: $name })
}"""
    |> equals (ValidationError [ notDefined [ "findDog" ] "name" "complex" "findDog" ])
    validate
        """query variablesAreDefined($atOtherHomes: Boolean, $flag: Boolean, $name: String) {
  dog {
    ...isHousetrainedFragment
  }
  ...rootFragment
}

fragment isHousetrainedFragment on Dog {
  isHousetrained(atOtherHomes: $atOtherHomes)
}

fragment rootFragment on Root {
  booleanList(booleanListArg: [true, $flag])
  findDog(complex: { name: $name })
}"""
    |> equals Success

[<Fact>]
let ``Validation should grant that all variables referenced in the directives of fragments are defined variables`` () =
    let notDefined (directive : string) (owner : string) =
        $"A variable 'flag' is referenced in an argument 'if' of directive '%s{directive}' of %s{owner}, but that variable is not defined in the operation."

    let validate query =
        getContext query
        |> Validation.Ast.validateVariablesUsesDefined

    // The directives of a field of the fragment have the path of the field in the operation that spreads the fragment
    validate
        """query {
  dog {
    ...F
  }
}

fragment F on Dog {
  name @include(if: $flag)
}"""
    |> equals (
        ValidationError [
            GQLProblemDetails.CreateValidationFor [ "dog"; "name" ] (notDefined "include" "field with alias or name 'name'")
        ]
    )
    // The directives of the spread have the path of the place that spreads the fragment
    validate
        """query {
  dog {
    ...F @skip(if: $flag)
  }
}

fragment F on Dog {
  name
}"""
    |> equals (ValidationError [ GQLProblemDetails.CreateValidationFor [ "dog" ] (notDefined "skip" "fragment spread 'F'") ])
    // A spread that the operation starts with has no field before it, and no name of an anonymous operation either
    validate
        """query {
  ...F @include(if: $flag)
}

fragment F on Root {
  dog {
    name
  }
}"""
    |> equals (ValidationError [ GQLProblemDetails.CreateValidationFor [] (notDefined "include" "fragment spread 'F'") ])
    // The directives of the definition of the fragment are those of every spread, so they are told with the path of the spread
    validate
        """query Named {
  ...F
}

fragment F on Root @include(if: $flag) {
  dog {
    name
  }
}"""
    |> equals (ValidationError [ GQLProblemDetails.CreateValidationFor [ "Named" ] (notDefined "include" "fragment 'F'") ])
    validate
        """query Named($flag: Boolean) {
  dog {
    ...F @skip(if: $flag)
  }
  ...G
}

fragment F on Dog {
  name @include(if: $flag)
}

fragment G on Root @include(if: $flag) {
  dog {
    name
  }
}"""
    |> equals Success

[<Fact>]
let ``Validation should grant that all variables referenced in a fragment are defined by every operation that spreads it`` () =
    // The operations are checked one by one, and the one that does not define the variable is the one that the error is about
    getContext
        """query Defines($flag: Boolean) {
  ...F
}

query Misses {
  ...F
}

fragment F on Root {
  dog @include(if: $flag) {
    name
  }
}"""
    |> Validation.Ast.validateVariablesUsesDefined
    |> equals (
        ValidationError [
            GQLProblemDetails.CreateValidationFor
                [ "Misses"; "dog" ]
                "A variable 'flag' is referenced in an argument 'if' of directive 'include' of field with alias or name 'dog', but that variable is not defined in the operation."
        ]
    )

[<Fact>]
let ``Validation should look into a fragment once for each operation that spreads it`` () =
    let notDefined path (variable : string) (argument : string) (field : string) =
        GQLProblemDetails.CreateValidationFor
            path
            $"A variable '$%s{variable}' is referenced in argument '%s{argument}' of field with alias or name '%s{field}', but that variable is not defined in the operation."

    let validate query =
        getContext query
        |> Validation.Ast.validateVariablesUsesDefined

    // The variable is the same wherever the fragment is spread, so the error is told once, not for each of the spreads
    validate
        """query {
  first: dog {
    ...isHousetrainedFragment
  }
  second: dog {
    ...isHousetrainedFragment
  }
}

fragment isHousetrainedFragment on Dog {
  isHousetrained(atOtherHomes: $atOtherHomes)
}"""
    |> equals (ValidationError [ notDefined [ "first"; "isHousetrained" ] "atOtherHomes" "atOtherHomes" "isHousetrained" ])
    // Fragments that spread one another in a cycle are reported by the rule of the cycles, and this rule ends with them
    validate
        """query {
  ...first
}

fragment first on Root {
  ...second
  findDog(complex: { name: $name })
}

fragment second on Root {
  ...first
}"""
    |> equals (ValidationError [ notDefined [ "findDog" ] "name" "complex" "findDog" ])
    validate
        """query {
  ...itself
}

fragment itself on Root {
  ...itself
  findDog(complex: { name: $name })
}"""
    |> equals (ValidationError [ notDefined [ "findDog" ] "name" "complex" "findDog" ])

[<Fact>]
let ``Validation should report the variable that is not defined together with the cycle of the fragments that use it`` () =
    let query =
        """query {
  ...first
}

fragment first on Root {
  ...second
  findDog(complex: { name: $name })
}

fragment second on Root {
  ...first
}"""
    let notDefined =
        "A variable '$name' is referenced in argument 'complex' of field with alias or name 'findDog', but that variable is not defined in the operation."
    match Parser.parse query |> Validation.Ast.validateDocument schema.Introspected with
    | Success -> fail "Expected the validation errors of the cycle and of the variable, but the document was accepted"
    | ValidationError errors ->
        errors
        |> contains (GQLProblemDetails.CreateValidation "Fragment 'first' is making a cyclic reference.")
        |> contains (GQLProblemDetails.CreateValidation "Fragment 'second' is making a cyclic reference.")
        // Once, though the cycle leads back to the fragment that uses the variable
        |> Seq.where (fun error -> error.Message = notDefined)
        |> single
        |> ignore

[<Fact>]
let ``Validation should not look for variables in the fragments that no operation spreads`` () =
    let validate query =
        getContext query
        |> Validation.Ast.validateVariablesUsesDefined

    // The variables of a fragment are defined by the operations that spread it, and where there is none, there is nothing to define them
    validate
        """query {
  dog {
    name
  }
}

fragment unused on Dog {
  isHousetrained(atOtherHomes: $atOtherHomes)
}"""
    |> equals Success
    // A fragment that the document does not have is reported by the rule of the spreads
    validate
        """query {
  ...missing @include(if: true)
}"""
    |> equals Success

[<Fact>]
let ``Validation should grant that all defined variables are used in the operation they were defined`` () =
    let query1 =
        """query variableUnused($atOtherHomes: Boolean) {
  dog {
    isHousetrained
  }
}"""
    let query2 =
        """query variableNotUsedWithinFragment($atOtherHomes: Boolean) {
  dog {
    ...isHousetrainedWithoutVariableFragment
  }
}

fragment isHousetrainedWithoutVariableFragment on Dog {
  isHousetrained
}"""
    let query3 =
        """query queryWithUsedVar($atOtherHomes: Boolean) {
  dog {
    ...isHousetrainedFragment
  }
}

query queryWithExtraVar($atOtherHomes: Boolean, $extra: Int) {
  dog {
    ...isHousetrainedFragment
  }
}

fragment isHousetrainedFragment on Dog {
  isHousetrained(atOtherHomes: $atOtherHomes)
}"""
    let query4 =
        """query unusedCyclic($extra: Int) {
  dog {
      ...isHousetrainedFragment
  }
}

fragment isHousetrainedFragment on Dog {
  ...isHouseTrainedCyclic
}

fragment isHouseTrainedCyclic on Dog {
  ...isHousetrainedFragment
}"""
    let expectedFailureResult =
        ValidationError [
            GQLProblemDetails.CreateValidation "A variable '$atOtherHomes' is not used in operation 'variableUnused'. Every variable must be used."
            GQLProblemDetails.CreateValidation "A variable '$atOtherHomes' is not used in operation 'variableNotUsedWithinFragment'. Every variable must be used."
            GQLProblemDetails.CreateValidation "A variable '$extra' is not used in operation 'queryWithExtraVar'. Every variable must be used."
            GQLProblemDetails.CreateValidation "A variable '$extra' is not used in operation 'unusedCyclic'. Every variable must be used."
        ]

    [ query1; query2; query3; query4 ]
    |> ValidationResult.collect (getContext >> Validation.Ast.validateAllVariablesUsed)
    |> equals expectedFailureResult

    let query4 =
        """query variableUsedInFragment($atOtherHomes: Boolean) {
  dog {
    ...isHousetrainedFragment
  }
}

fragment isHousetrainedFragment on Dog {
  isHousetrained(atOtherHomes: $atOtherHomes)
}"""
    let query5 =
        """
query nestedVariables($name: String) {
    findDog(complex : { name : $name, owner : "Bob" }) {
        name
    }
}
"""

    [ query4; query5 ]
    |> ValidationResult.collect (getContext >> Validation.Ast.validateAllVariablesUsed)
    |> equals Success

[<Fact>]
let ``Validation should look for variable being used in list values in arguments`` () =
    let query1 =
        """query houseTrainedQuery($atOtherHomes: Boolean) {
  dog(input: { metafields: [ { namespace: "gss", key: $atOtherHomes } ] }) {
    isHousetrained(atOtherHomes: true)
  }
}"""
    let shouldPass = getContext query1 |> Validation.Ast.validateAllVariablesUsed
    shouldPass |> equals Success

[<Fact>]
let ``Validation should grant that all variables can be used`` () =
    let query1 =
        """query intCannotGoIntoBoolean($intArg: Int) {
        arguments {
          booleanArgField(booleanArg: $intArg)
        }
}

query booleanListCannotGoIntoBoolean($booleanListArg: [Boolean]) {
        arguments {
          booleanArgField(booleanArg: $booleanListArg)
        }
}

query booleanArgQuery($booleanArg: Boolean) {
        arguments {
          nonNullBooleanArgField(nonNullBooleanArg: $booleanArg)
        }
}

query listToNonNullList($booleanList: [Boolean]) {
        arguments {
          nonNullBooleanListField(nonNullBooleanListArg: $booleanList)
        }
}"""
    let expectedFailureResult =
        ValidationError [
            (GQLProblemDetails.CreateValidationFor [ "intCannotGoIntoBoolean"; "arguments"; "booleanArgField" ])
                "A variable '$intArg' can not be used in its reference. The type of the variable definition is not compatible with the type of its reference."
            (GQLProblemDetails.CreateValidationFor [ "booleanListCannotGoIntoBoolean"; "arguments"; "booleanArgField" ])
                "A variable '$booleanListArg' can not be used in its reference. The type of the variable definition is not compatible with the type of its reference."
            (GQLProblemDetails.CreateValidationFor [ "booleanArgQuery"; "arguments"; "nonNullBooleanArgField" ])
                "A variable '$booleanArg' can not be used in its reference. The type of the variable definition is not compatible with the type of its reference."
            (GQLProblemDetails.CreateValidationFor [ "listToNonNullList"; "arguments"; "nonNullBooleanListField" ])
                "A variable '$booleanList' can not be used in its reference. The type of the variable definition is not compatible with the type of its reference."
        ]
    let shouldFail =
        getContext query1
        |> Validation.Ast.validateVariableUsagesAllowed
    shouldFail |> equals expectedFailureResult
    let query2 =
        """query nonNullListToList($nonNullBooleanList: [Boolean]!) {
  arguments {
    booleanListArgField(booleanListArg: $nonNullBooleanList)
  }
}

query booleanArgQueryWithDefault($booleanArg: Boolean) {
  arguments {
    optionalNonNullBooleanArgField(optionalBooleanArg: $booleanArg)
  }
}

query booleanArgQueryWithDefault($booleanArg: Boolean = true) {
  arguments {
    nonNullBooleanArgField(nonNullBooleanArg: $booleanArg)
  }
}"""
    let shouldPass = getContext query2 |> Validation.Ast.validateVariableUsagesAllowed
    shouldPass |> equals Success

/// A default of null leaves the variable null, so it is no more a reason to allow the variable than having no default value
[<Fact>]
let ``Validation should not take a default value of null for one that lets a nullable variable go where null is not allowed`` () =
    let query =
        """query nullDefault($booleanArg: Boolean = null) {
  arguments {
    nonNullBooleanArgField(nonNullBooleanArg: $booleanArg)
  }
}"""

    let expectedFailureResult =
        ValidationError [
            (GQLProblemDetails.CreateValidationFor [ "nullDefault"; "arguments"; "nonNullBooleanArgField" ])
                "A variable '$booleanArg' can not be used in its reference. The type of the variable definition is not compatible with the type of its reference."
        ]

    let shouldFail = getContext query |> Validation.Ast.validateVariableUsagesAllowed

    shouldFail |> equals expectedFailureResult

[<Fact>]
let ``Validation be able to run all validations in a cyclyc reference document`` () =
    let query1 =
        """{
  dog {
    ...nameFragment
  }
}

fragment nameFragment on Dog {
  name
  ...barkVolumeFragment
}

fragment barkVolumeFragment on Dog {
  barkVolume
  ...nameFragment
}"""
    let query2 =
        """{
  dog {
    ...dogFragment
  }
}

fragment dogFragment on Dog {
  name
  owner {
    ...ownerFragment
  }
}

fragment ownerFragment on Dog {
  name
  pets {
    ...dogFragment
  }
}"""
    let expectedFailureResult =
        ValidationError [
            GQLProblemDetails.CreateValidation "Fragment 'nameFragment' is making a cyclic reference."
            GQLProblemDetails.CreateValidation "Fragment 'barkVolumeFragment' is making a cyclic reference."
            GQLProblemDetails.CreateValidationFor [ "dog" ] "Field 'dog' is not defined in schema type 'Root'."
            GQLProblemDetails.CreateValidation "Fragment 'dogFragment' is making a cyclic reference."
            GQLProblemDetails.CreateValidation "Fragment 'ownerFragment' is making a cyclic reference."
            GQLProblemDetails.CreateValidationFor [ "dogFragment"; "owner" ] "Field 'owner' is not defined in schema type 'Dog'."
            GQLProblemDetails.CreateValidationFor [ "ownerFragment"; "pets" ] "Field 'pets' is not defined in schema type 'Dog'."
            GQLProblemDetails.CreateValidationFor [ "dog" ] "Field 'dog' is not defined in schema type 'Root'."
        ]
    let shouldFail =
        [ query1; query2 ]
        |> ValidationResult.collect (
            Parser.parse
            >> Validation.Ast.validateDocument schema.Introspected
        )
    shouldFail |> equals expectedFailureResult

// Incremental delivery spec v0.2 validation rules

let private validateWholeDocument (query : string) =
    Parser.parse query
    |> Validation.Ast.validateDocument schema.Introspected

let private expectValidationError (expected : GQLProblemDetails) (result : ValidationResult<GQLProblemDetails>) =
    match result with
    | ValidationError errors -> errors |> contains expected |> ignore
    | Success -> fail $"Expected the validation error '%s{expected.Message}' but the document was accepted"

[<Fact>]
let ``Validation should grant that stream is only applied to list fields`` () =
    let query =
        """{
  human {
    name @stream
  }
}"""
    validateWholeDocument query
    |> expectValidationError (
        GQLProblemDetails.CreateValidationFor
            [ box "human"; box "name" ]
            "Directive 'stream' on field 'name' of type 'Human' must be applied to a list field."
    )

[<Fact>]
let ``Validation should grant that defer and stream are not used in subscription operations`` () =
    let query =
        """subscription {
  ping @defer
}"""
    validateWholeDocument query
    |> expectValidationError (
        GQLProblemDetails.CreateValidationFor
            [ box "ping" ]
            "Directive 'defer' is not allowed in a subscription operation. Disable it with `if: false` instead."
    )

[<Fact>]
let ``Validation should grant that defer and stream are not used on mutation root fields`` () =
    let query =
        """mutation {
  convert(value: 1) @defer
}"""
    validateWholeDocument query
    |> expectValidationError (
        GQLProblemDetails.CreateValidationFor
            [ box "convert" ]
            "Directive 'defer' cannot be applied to a root field of the mutation type 'Mutation'."
    )

[<Fact>]
let ``Validation should grant that defer is not used on fragments selecting mutation root fields`` () =
    let query =
        """mutation {
  ... @defer {
    first: convert(value: 1)
  }
  ...Conversion @defer
}

fragment Conversion on Mutation {
  second: convert(value: 2)
}"""
    let expected =
        GQLProblemDetails.CreateValidationFor
            []
            "Directive 'defer' cannot be applied to a fragment selecting root fields of the mutation type 'Mutation'."
    match validateWholeDocument query with
    | ValidationError errors ->
        let deferErrors = errors |> List.filter ((=) expected)
        // Both the inline fragment and the fragment spread are rejected
        Assert.Equal (2, deferErrors.Length)
    | Success -> fail $"Expected the validation error '%s{expected.Message}' but the document was accepted"

[<Fact>]
let ``Validation should grant that defer and stream labels are unique in the document`` () =
    let query =
        """{
  human {
    name @defer(label: "x")
  }
  pet {
    name @defer(label: "x")
  }
}"""
    validateWholeDocument query
    |> expectValidationError (
        GQLProblemDetails.CreateValidationFor
            [ box "pet"; box "name" ]
            "Label 'x' of directive 'defer' is used more than once. Defer and stream labels must be unique in an operation."
    )

[<Fact>]
let ``Validation should allow the same defer label in different operations`` () =
    let query =
        """query first {
  human {
    name @defer(label: "x")
  }
}

query second {
  pet {
    name @defer(label: "x")
  }
}"""
    getContext query
    |> Validation.Ast.validateDeferStreamDirectiveLabels
    |> equals Success

[<Fact>]
let ``Validation should count the labels of the fragments an operation spreads`` () =
    let query =
        """query {
  human {
    name @defer(label: "x")
  }
  ...Pet
}

fragment Pet on Root {
  pet {
    name @defer(label: "x")
  }
}"""
    getContext query
    |> Validation.Ast.validateDeferStreamDirectiveLabels
    |> equals (
        ValidationError [
            GQLProblemDetails.CreateValidationFor
                [ box "pet"; box "name" ]
                "Label 'x' of directive 'defer' is used more than once. Defer and stream labels must be unique in an operation."
        ]
    )

[<Fact>]
let ``Validation should grant that defer and stream labels are string literals`` () =
    let query =
        """query ($l: String) {
  human {
    name @defer(label: $l)
  }
}"""
    validateWholeDocument query
    |> expectValidationError (
        GQLProblemDetails.CreateValidationFor
            [ box "human"; box "name" ]
            "Argument 'label' of directive 'defer' must be a string literal, not a variable."
    )

[<Fact>]
let ``Validation should compare the fields selected under repeated fields that are not next to each other`` () =
    let query =
        """query {
  findDog { x: name }
  findDog { nickname }
  findDog { x: barkVolume }
}"""
    match validateWholeDocument query with
    | Success -> Assert.Fail "Expected the two fields with the response name x to conflict"
    | ValidationError errors ->
        Assert.Contains (errors, fun error -> error.Message.StartsWith ("Field name or alias 'x' is referring to fields", StringComparison.Ordinal))

[<Theory>]
[<InlineData("subscription { __typename }")>]
[<InlineData("subscription { __typename __typename }")>]
[<InlineData("subscription { name: __typename }")>]
[<InlineData("subscription { ...F } fragment F on Subscription { __typename }")>]
let ``Validation should reject an introspection field at the root of a subscription`` (query : string) =
    getContext query
    |> Validation.Ast.validateSubscriptionSingleRootField
    |> equals (
        ValidationError [
            GQLProblemDetails.CreateValidation "A subscription operation cannot select the introspection field '__typename' at its root."
        ]
    )

[<Theory>]
[<InlineData ("{ __schema { nope } }", "__schema/nope", "Field 'nope' is not defined in schema type '__Schema'.")>]
[<InlineData ("{ __type(name: \"Dog\") { nope } }", "__type/nope", "Field 'nope' is not defined in schema type '__Type'.")>]
[<InlineData ("{ __schema { queryType { name(nope: 1) } } }",
              "__schema/queryType/name",
              "Field 'name' of type '__Type' does not have an input named 'nope' in its definition.")>]
[<InlineData ("{ __schema }",
              "__schema",
              "Field '__schema' of 'Root' type is of type kind OBJECT, and therefore should have inner fields in its selection.")>]
[<InlineData ("{ __type { name } }",
              "__type",
              "Argument 'name' of field '__type' of type 'Root' is required and does not have a default value.")>]
[<InlineData ("{ __type(name: 1) { name } }",
              "__type",
              "Argument field or value named 'name' can not be coerced. It does not match a valid literal representation for the type.")>]
[<InlineData ("query Q($v: String) { __type(name: $v) { name } }",
              "Q/__type",
              "A variable '$v' can not be used in its reference. The type of the variable definition is not compatible with the type of its reference.")>]
// Only the query type has these fields
[<InlineData ("{ human { __schema { types { name } } } }", "human/__schema", "Field '__schema' is not defined in schema type 'Human'.")>]
[<InlineData ("{ human { __type(name: \"Dog\") { name } } }", "human/__type", "Field '__type' is not defined in schema type 'Human'.")>]
let ``Validation should check the introspection fields and what is selected below them`` (query : string, path : string, message : string) =
    validateWholeDocument query
    |> equals (
        ValidationError [ (GQLProblemDetails.CreateValidationFor [ for segment in path.Split '/' -> box segment ]) message ]
    )

[<Theory>]
[<InlineData "{ __schema { queryType { fields(includeDeprecated: true) { name args { type { ofType { name } } } } } } }">]
[<InlineData "query Q($v: String!) { __type(name: $v) { name } }">]
[<InlineData "{ __typename __type(name: \"Dog\") { __typename name } human { __typename } }">]
[<InlineData "{ ... on Root { __schema { types { name } } } }">]
[<InlineData "{ ...F } fragment F on Root { __type(name: \"Dog\") { name } }">]
[<InlineData (FSharp.Data.GraphQL.IntrospectionQuery.Definition)>]
let ``Validation should accept the introspection queries`` (query : string) =
    validateWholeDocument query |> equals Success


/// Adds a directive of fields whose argument is called as the one of <c>__type</c> and has another type
let private validateWithNamedDirective (query : string) =
    let introspected = schema.Introspected
    let includeDirective = introspected.Directives |> Array.find (fun directive -> directive.Name = "include")
    let nameArgument = { includeDirective.Args[0] with Name = "name" }
    let namedDirective = { includeDirective with Name = "named" ; Args = [| nameArgument |] }
    Parser.parse query
    |> Validation.Ast.validateDocument { introspected with Directives = Array.append introspected.Directives [| namedDirective |] }

[<Theory>]
[<InlineData "query Q($n: Boolean!) { __type(name: \"Dog\") @named(name: $n) { name } }">]
[<InlineData "query Q($n: Boolean!) { human @named(name: $n) { name } }">]
[<InlineData "query Q($n: Boolean!) { __typename @named(name: $n) }">]
let ``Validation should compare a variable of a directive with the argument of the directive`` (query : string) =
    validateWithNamedDirective query |> equals Success

[<Theory>]
[<InlineData ("query Q($n: String!) { __type(name: \"Dog\") @named(name: $n) { name } }", "Q/__type")>]
[<InlineData ("query Q($n: String!) { __type(name: \"Dog\") @include(if: $n) { name } }", "Q/__type")>]
[<InlineData ("query Q($n: String!) { __typename @include(if: $n) }", "Q/__typename")>]
let ``Validation should reject a variable that the argument of a directive does not accept`` (query : string, path : string) =
    validateWithNamedDirective query
    |> equals (
        ValidationError [
            (GQLProblemDetails.CreateValidationFor [ for segment in path.Split '/' -> box segment ])
                "A variable '$n' can not be used in its reference. The type of the variable definition is not compatible with the type of its reference."
        ]
    )
