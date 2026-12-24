module FSharp.Data.GraphQL.IntegrationTests.InputDefaultValuesProviderTests

open Xunit
open FSharp.Data.GraphQL

type Provider = GraphQLProvider<"input_default_values_introspection.json">
type ProviderWithOptionalParameters = GraphQLProvider<"input_default_values_introspection.json", explicitOptionalParameters=true>

type Filter = Provider.Types.Filter
type FilterWithOptionalParameters = ProviderWithOptionalParameters.Types.Filter

[<Fact>]
let ``Should not send a non-null input field with a default value that is not given`` () =
    Assert.Equal<string> ([| "Required" |], Filter(required = "a").ToDictionary().Keys)
    Assert.Equal<string> ([| "Required" |], FilterWithOptionalParameters(required = "a").ToDictionary().Keys)

[<Fact>]
let ``Should take a value for a non-null input field with a default value`` () =
    let filter = Filter (required = "a", defaulted = "b", defaultedTags = [| "c" |])
    Assert.Equal<string option> (Some "b", filter.Defaulted)
    // The default value of the list does not make its items optional
    Assert.Equal<string[] option> (Some [| "c" |], filter.DefaultedTags)
    let filter = FilterWithOptionalParameters (required = "a", defaulted = Some "b", defaultedTags = Some [| "c" |])
    Assert.Equal<string option> (Some "b", filter.Defaulted)
    Assert.Equal<string[] option> (Some [| "c" |], filter.DefaultedTags)
