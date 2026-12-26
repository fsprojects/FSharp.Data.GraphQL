/// The variables of the <c>@skip</c> and <c>@include</c> directives
module FSharp.Data.GraphQL.Tests.CollectFieldsTests.DirectiveVariableTests

open System
open System.Collections.Generic
open System.Collections.Immutable
open System.Text.Json
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Tests
open FSharp.Data.GraphQL.Types

[<Theory>]
[<InlineData("query ($skip: Boolean) { x @skip(if: $skip) }")>]
[<InlineData("query ($skip: Boolean) { node { x @skip(if: $skip) } }")>]
// A default value of null leaves the variable null, so it is no more a reason to allow the variable than having no default value
[<InlineData("query ($skip: Boolean = null) { x @skip(if: $skip) }")>]
[<InlineData("query ($skip: Boolean = null) { node { x @include(if: $skip) } }")>]
let ``A nullable variable without a default value other than null is not allowed to exclude a selection`` (query : string) =
    match execute query [| struct ("skip", "true") |] with
    | RequestError errors ->
        let error = Assert.Single errors
        Assert.StartsWith ("A variable '$skip' can not be used in its reference.", error.Message, StringComparison.Ordinal)
    | response -> fail $"Expected a request error, but got\n%A{response}"

[<Theory>]
[<InlineData("query ($value: Boolean) { nullableNode @defer(if: $value) { x } }")>]
[<InlineData("query ($value: Boolean) { nodes @stream(if: $value) { x } }")>]
[<InlineData("query ($value: Int) { nodes @stream(initialCount: $value) { x } }")>]
let ``A nullable variable is allowed where the argument of the directive is nullable or has a default value`` (query : string) =
    match execute query [||] with
    | Deferred (_, errors, _) -> Assert.Empty errors
    | response -> fail $"Expected a response with deferred payloads, but got\n%A{response}"

[<Fact>]
let ``The variable of a directive is checked against the argument of the directive and not of its field`` () =
    let fieldType =
        Define.Object<obj>("Query", [ Define.Field ("field", IntType, [ Define.Input ("if", IntType) ], (fun ctx _ -> ctx.Arg "if")) ])
    let query = "query ($skip: Boolean!, $value: Int!) { field(if: $value) @skip(if: $skip) }"
    let variables =
        ImmutableDictionary.CreateRange [|
            KeyValuePair ("skip", JsonDocument.Parse("false").RootElement)
            KeyValuePair ("value", JsonDocument.Parse("7").RootElement)
        |]

    let response =
        Executor<obj>(Schema fieldType).AsyncExecute(query, getMockInputContext, variables = variables)
        |> sync

    Assert.Equal ("""{"field":7}""", dataOf response)

[<Theory>]
[<InlineData("query ($skip: Boolean = true) { counted x @skip(if: $skip) }")>]
[<InlineData("query ($skip: Boolean = true) { counted node { x @skip(if: $skip) } }")>]
[<InlineData("query ($skip: Boolean = true) { counted nullableNode { ... @skip(if: $skip) { x ... @skip(if: $skip) { y } } } }")>]
[<InlineData("query ($skip: Boolean = true) { counted node { ... @defer { x @skip(if: $skip) } } }")>]
let ``A directive that gets null instead of the default value of its variable fails the request before it is executed`` (query : string) =
    calls <- 0
    let metadata = Metadata.Empty.Add ("key", "value")
    let variables =
        ImmutableDictionary<string, JsonElement>.Empty.Add ("skip", JsonDocument.Parse("null").RootElement)

    let response =
        executor.AsyncExecute (query, getMockInputContext, data = 0, variables = variables, meta = metadata)
        |> sync

    match response with
    | RequestError errors ->
        let error = Assert.Single errors
        Assert.Equal ("Argument 'if' of directive '@skip' must not be null, but variable '$skip' is null.", error.Message)
    | response -> fail $"Expected a request error, but got\n%A{response}"
    Assert.Equal (0, calls)
    response.Metadata.TryFind<string> "key" |> equals (ValueSome "value")

[<Theory>]
[<InlineData("query ($skip: Boolean = true) { x y @skip(if: true) @include(if: $skip) }")>]
[<InlineData("query ($skip: Boolean = true) { x ... @include(if: false) { y @skip(if: $skip) } }")>]
let ``A directive is not evaluated for a selection that is excluded already`` (query : string) =
    Assert.Equal ("{\"x\":1}", dataOf (execute query [| struct ("skip", "null") |]))

[<Theory>]
[<InlineData("query ($include: Boolean = true, $skip: Boolean = false) { x y @include(if: $include) @skip(if: $skip) }")>]
[<InlineData("query ($include: Boolean = true, $skip: Boolean = false) { x y @skip(if: $skip) @include(if: $include) }")>]
let ``A selection that skip excludes does not look at its include, whichever of them is written first`` (query : string) =
    let variables = [| struct ("include", "null"); struct ("skip", "true") |]

    Assert.Equal ("{\"x\":1}", dataOf (execute query variables))
