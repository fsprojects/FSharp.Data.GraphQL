/// <summary>
/// The default value of an argument or of an input object field is for a value that is not there. An explicit
/// <see langword="null"/> is a value, and so is the <see langword="null"/> of a variable, while a variable that the request omits is
/// no value.
/// </summary>
module FSharp.Data.GraphQL.Tests.InputCollectionTests.NullAndOmittedTests

open System
open System.Text.Json.Serialization
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Types

/// Its nullable field has a default, as well as its mandatory one
type Limits = { Count : option<int>; Limit : int }

let private limitsType =
    Define.InputObject<Limits>(
        "Limits",
        [
            Define.Input ("count", Nullable IntType, defaultValue = Some 10)
            Define.Input ("limit", IntType, defaultValue = 20)
        ]
    )

/// Its mandatory field is an input object that has a default
type Nesting = { Limits : Limits }

let private nestingType =
    Define.InputObject<Nesting>("Nesting", [ Define.Input ("limits", limitsType, defaultValue = { Count = Some 1; Limit = 2 }) ])

/// The values of its mandatory field are options themselves, though the field takes no null
type Holder = { Number : option<int> }

let private holderType = Define.InputObject<Holder>("Holder", [ Define.Input ("number", maybeNumberType) ])

/// One definition for an argument and for a field of an input object
let private sharedLimit = Define.Input ("limit", IntType, defaultValue = 5)

type Shared = { Limit : int }

let private sharedType = Define.InputObject<Shared>("Shared", [ sharedLimit ])

/// Its skippable fields tell a missing value from a given one, and the second one tells a null as well
type Patch = { Count : int Skippable; Limit : option<int> Skippable }

let private patchType =
    Define.InputObject<Patch>(
        "Patch",
        [ Define.SkippableInput ("count", IntType); Define.SkippableInput ("limit", Nullable IntType) ]
    )

/// Describes the value of a nullable argument, which is a number when a literal or a variable gives it, and an option of a number
/// when it is the default
let private describeLimit (limit : voption<obj>) =
    match limit with
    | ValueSome (:? int as limit) -> $"limit = %i{limit}"
    | ValueSome (:? option<int> as limit) when limit.IsSome -> $"limit = %i{limit.Value}"
    | _ -> "no limit"

let private describeOption (limit : option<int>) =
    match limit with
    | Some limit -> $"limit = %i{limit}"
    | None -> "no limit"

let private describeValueOption (limit : voption<int>) =
    match limit with
    | ValueSome limit -> $"limit = %i{limit}"
    | ValueNone -> "no limit"

/// Describes the arguments that the resolver gets. An argument that the query gives a null is one of them, unlike one that it
/// leaves out
let private describeEntries (args : Map<string, obj>) =
    let describe name (value : obj) =
        match value with
        | null -> $"%s{name} = null"
        | value -> $"%s{name} = %A{value}"

    // Folded from the last entry to the first, so that the list is in the order of the names
    Map.foldBack (fun name value texts -> describe name value :: texts) args []
    |> String.concat ", "

// Lazy so that a type that cannot be converted fails the tests instead of the initialization of the module
let private schema =
    lazy
        createSchema [
            Define.Field (
                "nullable",
                StringType,
                "",
                [ Define.Input ("limit", Nullable IntType, defaultValue = Some 10) ],
                fun ctx _ -> describeLimit (ctx.TryArg<obj> "limit")
            )
            Define.Field (
                "mandatory",
                StringType,
                "",
                [ Define.Input ("limit", IntType, defaultValue = 10) ],
                fun ctx _ ->
                    let limit = ctx.Arg<int> "limit"
                    $"limit = %i{limit}"
            )
            Define.Field (
                "variables",
                StringType,
                "",
                [ Define.Input ("limit", Nullable IntType); Define.Input ("other", Nullable IntType) ],
                fun ctx _ -> String.Join (",", ctx.Variables.Keys |> Seq.sort)
            )
            Define.Field (
                "limits",
                StringType,
                "",
                [ Define.Input ("input", limitsType) ],
                fun ctx _ ->
                    let input = ctx.Arg<Limits> "input"
                    $"count = %A{input.Count}, limit = %i{input.Limit}"
            )
            // The resolvers of the fields below get the argument as the option that its definition declares, and for a null it is none
            Define.Field (
                "option",
                StringType,
                "",
                [ Define.Input ("limit", Nullable IntType, defaultValue = Some 10) ],
                fun ctx _ -> describeOption (ctx.Arg<option<int>> "limit")
            )
            Define.Field (
                "optionWithoutDefault",
                StringType,
                "",
                [ Define.Input ("limit", Nullable IntType) ],
                fun ctx _ -> describeOption (ctx.Arg<option<int>> "limit")
            )
            Define.Field (
                "valueOption",
                StringType,
                "",
                [ Define.Input ("limit", StructNullable IntType, defaultValue = ValueSome 10) ],
                fun ctx _ -> describeValueOption (ctx.Arg<voption<int>> "limit")
            )
            Define.Field (
                "valueOptionWithoutDefault",
                StringType,
                "",
                [ Define.Input ("limit", StructNullable IntType) ],
                fun ctx _ -> describeValueOption (ctx.Arg<voption<int>> "limit")
            )
            // A resolver that looks for the value, as the readers of an optional argument do, finds none for a null and for a missing one
            Define.Field (
                "found",
                StringType,
                "",
                [ Define.Input ("limit", Nullable IntType) ],
                fun ctx _ ->
                    match ctx.TryArg<int> "limit" with
                    | ValueSome limit -> $"limit = %i{limit}"
                    | ValueNone -> "no limit"
            )
            Define.Field (
                "entries",
                StringType,
                "",
                [ Define.Input ("limit", Nullable IntType); Define.Input ("other", Nullable IntType, defaultValue = Some 7) ],
                fun ctx _ -> describeEntries ctx.Args
            )
            // The default of the argument is a null, which is as much a default as any other value
            Define.Field (
                "nullDefault",
                StringType,
                "",
                [ Define.Input ("limit", Nullable IntType, defaultValue = None) ],
                fun ctx _ -> describeOption (ctx.Arg<option<int>> "limit")
            )
            // The mandatory arguments below have defaults, which a null does not turn into
            Define.Field (
                "mandatoryList",
                StringType,
                "",
                [ Define.Input ("limits", ListOf (Nullable IntType), defaultValue = [ Some 1 ]) ],
                fun ctx _ -> String.Join (",", ctx.Arg<option<int> list> "limits")
            )
            Define.Field (
                "mandatoryObject",
                StringType,
                "",
                [ Define.Input ("input", limitsType, defaultValue = { Count = Some 1; Limit = 2 }) ],
                fun ctx _ ->
                    let input = ctx.Arg<Limits> "input"
                    $"limit = %i{input.Limit}"
            )
            Define.Field (
                "nesting",
                StringType,
                "",
                [ Define.Input ("input", nestingType) ],
                fun ctx _ ->
                    let input = ctx.Arg<Nesting> "input"
                    $"limit = %i{input.Limits.Limit}"
            )
            Define.Field (
                "optionScalar",
                StringType,
                "",
                [ Define.Input ("value", maybeNumberType, defaultValue = Some 3) ],
                fun ctx _ -> describeOption (ctx.Arg<option<int>> "value")
            )
            Define.Field (
                "optionScalarList",
                StringType,
                "",
                [ Define.Input ("values", ListOf maybeNumberType) ],
                fun ctx _ -> describeOptions (ctx.Arg<option<int> list> "values")
            )
            Define.Field (
                "holder",
                StringType,
                "",
                [ Define.Input ("value", holderType) ],
                fun ctx _ -> describeOption (ctx.Arg<Holder> "value").Number
            )
            Define.Field (
                "shared",
                StringType,
                "",
                [ sharedLimit ],
                fun ctx _ ->
                    let limit = ctx.Arg<int> "limit"
                    $"limit = %i{limit}"
            )
            // Puts the input object that shares the definition of the argument into the schema
            Define.Field (
                "sharedObject",
                StringType,
                "",
                [ Define.Input ("input", sharedType) ],
                fun ctx _ ->
                    let input = ctx.Arg<Shared> "input"
                    $"limit = %i{input.Limit}"
            )
            Define.Field (
                "patch",
                StringType,
                "",
                [ Define.Input ("input", patchType) ],
                fun ctx _ ->
                    let input = ctx.Arg<Patch> "input"
                    $"count = %A{input.Count}, limit = %A{input.Limit}"
            )
        ]

let private ensureResult (field : string) (expected : string) (query : string) (variables : string) =
    executeOn schema.Value query variables
    |> ensureData (NameValueLookup.ofList [ field, expected ])

let private ensureNullable = ensureResult "nullable"

/// Runs a request without validating its document, for the documents that give null, or a nullable variable, where null is not
/// accepted. Validation rejects them, and the coercion does not rely on that
let private executeWithoutValidation (query : string) (variables : string) = executeUnvalidatedOn schema.Value query variables

[<Theory>]
[<InlineData("{ nullable }", "limit = 10")>]
[<InlineData("{ nullable(limit: 5) }", "limit = 5")>]
let ``Omitted nullable argument must get its default`` (query : string, expected : string) = ensureNullable expected query "{}"

[<Fact>]
let ``Null of nullable argument must not get its default`` () = ensureNullable "no limit" "{ nullable(limit: null) }" "{}"

[<Theory>]
[<InlineData("{}", "limit = 10")>]
[<InlineData("""{ "limit": 5 }""", "limit = 5")>]
let ``Omitted variable must leave nullable argument to its default`` (variables : string, expected : string) =
    ensureNullable expected "query Limited($limit: Int) { nullable(limit: $limit) }" variables

[<Fact>]
let ``Null variable must not give nullable argument its default`` () =
    let query = "query Limited($limit: Int) { nullable(limit: $limit) }"
    ensureNullable "no limit" query """{ "limit": null }"""

[<Theory>]
[<InlineData("{}", "limit = 3")>]
[<InlineData("""{ "limit": null }""", "no limit")>]
let ``Omitted variable that has a default must give its default to nullable argument and null must not``
    (variables : string, expected : string)
    =
    ensureNullable expected "query Limited($limit: Int = 3) { nullable(limit: $limit) }" variables

[<Theory>]
[<InlineData("{}", "limit = 10")>]
[<InlineData("""{ "limit": 5 }""", "limit = 5")>]
let ``Omitted variable must leave mandatory argument to its default`` (variables : string, expected : string) =
    ensureResult "mandatory" expected "query Limited($limit: Int) { mandatory(limit: $limit) }" variables

[<Fact>]
let ``Null variable must be rejected as mandatory argument that has a default`` () =
    let query = "query Limited($limit: Int) { mandatory(limit: $limit) }"

    ensureRequestError (executeOn schema.Value query """{ "limit": null }""")
    <| fun errors ->
        Assert.Single errors
        |> ensureInputCoercionError
            (ErrorSource.Argument "limit")
            "Non-nullable argument 'limit' expected value of type 'Int!', but got 'null'."
            "Int!"

[<Theory>]
[<InlineData("{}", "count = Some 10, limit = 20")>]
[<InlineData("""{ "count": 4, "limit": 5 }""", "count = Some 4, limit = 5")>]
let ``Omitted variable must leave fields of literal input object to their defaults`` (variables : string, expected : string) =
    let query =
        "query Limited($count: Int, $limit: Int) { limits(input: { count: $count, limit: $limit }) }"
    ensureResult "limits" expected query variables

[<Theory>]
[<InlineData("{}", "count = Skip, limit = Skip")>]
// A field of a type that is not an option has no value for a null
[<InlineData("""{ "count": null, "limit": null }""", "count = Skip, limit = Include None")>]
[<InlineData("""{ "count": 4, "limit": 5 }""", "count = Include 4, limit = Include (Some 5)")>]
let ``Omitted variable must skip skippable field of literal input object, and null must skip only one whose type is not an option``
    (variables : string, expected : string)
    =
    let query = "query Patched($count: Int, $limit: Int) { patch(input: { count: $count, limit: $limit }) }"
    ensureResult "patch" expected query variables

[<Fact>]
let ``Null variable must not give nullable field of literal input object its default`` () =
    let query = "query Limited($count: Int) { limits(input: { count: $count }) }"
    ensureResult "limits" "count = None, limit = 20" query """{ "count": null }"""

[<Fact>]
let ``Null variable must be rejected as mandatory field of literal input object that has a default`` () =
    let query = "query Limited($limit: Int) { limits(input: { limit: $limit }) }"

    ensureRequestError (executeOn schema.Value query """{ "limit": null }""")
    <| fun errors ->
        Assert.Single errors
        |> ensureCoercionErrorAt
            (ErrorSource.Argument "input")
            [ "limit" ]
            "Non-nullable field 'limit' expected value of type 'Int!', but got 'null'."

[<Theory>]
[<InlineData("{ limits(input: { }) }", "count = Some 10, limit = 20")>]
[<InlineData("{ limits(input: { count: null }) }", "count = None, limit = 20")>]
let ``Null and omitted fields of literal input object must be told apart`` (query : string, expected : string) =
    ensureResult "limits" expected query "{}"

[<Theory>]
[<InlineData("{}", "")>]
[<InlineData("""{ "limit": null }""", "limit")>]
[<InlineData("""{ "limit": 1, "other": null }""", "limit,other")>]
let ``Omitted variable must have no entry among the variables and null must have one`` (variables : string, expected : string) =
    let query = "query Limited($limit: Int, $other: Int) { variables(limit: $limit, other: $other) }"
    ensureResult "variables" expected query variables

[<Theory>]
[<InlineData("option")>]
[<InlineData("optionWithoutDefault")>]
[<InlineData("valueOption")>]
[<InlineData("valueOptionWithoutDefault")>]
let ``Null of nullable argument must be an entry that the resolver gets as none`` (field : string) =
    ensureResult field "no limit" $"{{ %s{field}(limit: null) }}" "{}"

[<Theory>]
[<InlineData("option")>]
[<InlineData("optionWithoutDefault")>]
[<InlineData("valueOption")>]
[<InlineData("valueOptionWithoutDefault")>]
let ``Null variable must be an entry of nullable argument that the resolver gets as none`` (field : string) =
    let query = $"query Limited($limit: Int) {{ %s{field}(limit: $limit) }}"
    ensureResult field "no limit" query """{ "limit": null }"""

[<Theory>]
[<InlineData("option", "{ option }")>]
[<InlineData("option", "query Limited($limit: Int) { option(limit: $limit) }")>]
[<InlineData("valueOption", "{ valueOption }")>]
[<InlineData("valueOption", "query Limited($limit: Int) { valueOption(limit: $limit) }")>]
let ``Omitted argument and omitted variable must give the default to the resolver as the option of its definition``
    (field : string, query : string)
    =
    ensureResult field "limit = 10" query "{}"

[<Theory>]
[<InlineData("{ found }", "{}", "no limit")>]
[<InlineData("{ found(limit: null) }", "{}", "no limit")>]
[<InlineData("{ found(limit: 5) }", "{}", "limit = 5")>]
[<InlineData("query Limited($limit: Int) { found(limit: $limit) }", "{}", "no limit")>]
[<InlineData("query Limited($limit: Int) { found(limit: $limit) }", """{ "limit": null }""", "no limit")>]
[<InlineData("query Limited($limit: Int) { found(limit: $limit) }", """{ "limit": 5 }""", "limit = 5")>]
let ``Null of nullable argument must be no value for a resolver that looks for the value``
    (query : string, variables : string, expected : string)
    =
    ensureResult "found" expected query variables

[<Theory>]
[<InlineData("{ entries }", "{}", "other = Some 7")>]
[<InlineData("{ entries(limit: null) }", "{}", "limit = null, other = Some 7")>]
[<InlineData("{ entries(limit: 3) }", "{}", "limit = 3, other = Some 7")>]
[<InlineData("{ entries(other: null) }", "{}", "other = null")>]
[<InlineData("query Limited($limit: Int) { entries(limit: $limit) }", "{}", "other = Some 7")>]
[<InlineData("query Limited($limit: Int) { entries(limit: $limit) }", """{ "limit": null }""", "limit = null, other = Some 7")>]
[<InlineData("query Limited($limit: Int) { entries(limit: $limit) }", """{ "limit": 3 }""", "limit = 3, other = Some 7")>]
[<InlineData("query Others($other: Int) { entries(other: $other) }", "{}", "other = Some 7")>]
[<InlineData("query Others($other: Int) { entries(other: $other) }", """{ "other": null }""", "other = null")>]
[<InlineData("query Limited($limit: Int = 4) { entries(limit: $limit) }", "{}", "limit = 4, other = Some 7")>]
[<InlineData("query Limited($limit: Int = 4) { entries(limit: $limit) }", """{ "limit": null }""", "limit = null, other = Some 7")>]
let ``Arguments must have an entry for a null and none for an argument that is left out`` (query : string, variables : string, expected : string) =
    ensureResult "entries" expected query variables

[<Theory>]
[<InlineData("{ nullDefault }")>]
[<InlineData("query Limited($limit: Int) { nullDefault(limit: $limit) }")>]
let ``Omitted argument and omitted variable must give a null default to the resolver`` (query : string) =
    ensureResult "nullDefault" "no limit" query "{}"

[<Theory>]
[<InlineData("mandatoryList", "limits", "[Int]!")>]
[<InlineData("mandatoryObject", "input", "Limits!")>]
let ``Null must be rejected as mandatory argument that has a default`` (field : string, argument : string, ``type`` : string) =
    ensureRequestError (executeWithoutValidation $"{{ %s{field}(%s{argument}: null) }}" "{}")
    <| fun errors ->
        Assert.Single errors
        |> ensureInputCoercionError
            (ErrorSource.Argument argument)
            $"Non-nullable argument '%s{argument}' expected value of type '%s{``type``}', but got 'null'."
            ``type``

[<Fact>]
let ``Null must be rejected as mandatory field of literal input object that has a default`` () =
    ensureRequestError (executeWithoutValidation "{ nesting(input: { limits: null }) }" "{}")
    <| fun errors ->
        Assert.Single errors
        |> ensureCoercionErrorAt
            (ErrorSource.Argument "input")
            [ "limits" ]
            "Non-nullable field 'limits' expected value of type 'Limits!', but got 'null'."

[<Fact>]
let ``Null variable must be rejected as mandatory argument of a scalar that is an option itself`` () =
    let query = "query Number($value: MaybeNumber) { optionScalar(value: $value) }"
    ensureResult "optionScalar" "limit = 3" query "{}"

    ensureRequestError (executeOn schema.Value query """{ "value": null }""")
    <| fun errors ->
        Assert.Single errors
        |> ensureInputCoercionError
            (ErrorSource.Argument "value")
            "Non-nullable argument 'value' expected value of type 'MaybeNumber!', but got 'null'."
            "MaybeNumber!"

[<Theory>]
[<InlineData("{}")>]
[<InlineData("""{ "number": null }""")>]
let ``Omitted and null variables must be rejected as mandatory field of a scalar that is an option itself`` (variables : string) =
    let query = "query Number($number: MaybeNumber) { holder(value: { number: $number }) }"

    ensureRequestError (executeWithoutValidation query variables)
    <| fun errors ->
        Assert.Single errors
        |> ensureCoercionErrorAt
            (ErrorSource.Argument "value")
            [ "number" ]
            "Non-nullable field 'number' expected value of type 'MaybeNumber!', but got 'null'."

[<Theory>]
[<InlineData("{}")>]
[<InlineData("""{ "number": null }""")>]
let ``Omitted and null variables must be rejected as mandatory item of a list of a scalar that is an option itself`` (variables : string) =
    let query = "query Number($number: MaybeNumber) { optionScalarList(values: [$number]) }"
    executeWithoutValidation query """{ "number": "5" }"""
    |> ensureData (NameValueLookup.ofList [ "optionScalarList", "FSharpList`1: Some(5)" ])

    ensureRequestError (executeWithoutValidation query variables)
    <| fun errors ->
        Assert.Single errors
        |> ensureCoercionErrorAt
            (ErrorSource.Argument "values")
            [ 0 ]
            "Non-nullable list item expected value of type 'MaybeNumber!', but got 'null'."

[<Fact>]
let ``Null variable must be rejected as mandatory argument whose definition an input object shares`` () =
    let query = "query Limited($limit: Int) { shared(limit: $limit) }"
    ensureResult "shared" "limit = 5" query "{}"

    ensureRequestError (executeOn schema.Value query """{ "limit": null }""")
    <| fun errors ->
        Assert.Single errors
        |> ensureInputCoercionError
            (ErrorSource.Argument "limit")
            "Non-nullable argument 'limit' expected value of type 'Int!', but got 'null'."
            "Int!"

[<Fact>]
let ``Variable that is not declared must not leave nullable argument to its default`` () =
    // A variable that the request omits leaves the argument to its default, and one that the operation does not declare is no such variable
    executeOn schema.Value "{ nullable(limit: $undeclared) }" "{}"
    |> ensureUndeclaredVariable "undeclared" "limit" "nullable"

[<Theory>]
[<InlineData("count")>]
[<InlineData("limit")>]
let ``Variable that is not declared must not leave fields of literal input object to their defaults`` (field : string) =
    executeOn schema.Value $"{{ limits(input: {{ %s{field}: $undeclared }}) }}" "{}"
    |> ensureUndeclaredVariable "undeclared" "input" "limits"

[<Theory>]
[<InlineData("query Limited { ...limited } fragment limited on Query { nullable(limit: $undeclared) }")>]
[<InlineData("query Limited { ...first } fragment first on Query { ...second } fragment second on Query { nullable(limit: $undeclared) }")>]
let ``Variable that is not declared must not leave nullable argument of a fragment to its default`` (query : string) =
    // The operation that spreads a fragment is the one that declares the variables of the fragment, and a fragment of a fragment is the same
    executeOn schema.Value query "{}"
    |> ensureUndeclaredVariable "undeclared" "limit" "nullable"

[<Theory>]
[<InlineData("{}", "limit = 10")>]
[<InlineData("""{ "limit": 5 }""", "limit = 5")>]
let ``Declared variable must give nullable argument of a fragment its value or its default`` (variables : string, expected : string) =
    // The operation that declares the variable gives it to the fragment, so the argument gets its default for an omitted one
    let query = "query Limited($limit: Int) { ...limited } fragment limited on Query { nullable(limit: $limit) }"
    ensureNullable expected query variables

[<Theory>]
[<InlineData("count")>]
[<InlineData("limit")>]
let ``Variable that is not declared must not leave fields of literal input object of a fragment to their defaults`` (field : string) =
    executeOn
        schema.Value
        $"query Limited {{ ...limited }} fragment limited on Query {{ limits(input: {{ %s{field}: $undeclared }}) }}"
        "{}"
    |> ensureUndeclaredVariable "undeclared" "input" "limits"
