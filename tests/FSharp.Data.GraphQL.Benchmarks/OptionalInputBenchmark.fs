// The MIT License (MIT)

/// What it costs to put the input values into the options of the definitions and to take them out of options
module FSharp.Data.GraphQL.OptionalInputBenchmark

open System
open System.Collections.Immutable
open System.Text.Json
open System.Text.Json.Serialization
open BenchmarkDotNet.Attributes

open FSharp.Data.GraphQL.ExecutionBenchmark
open FSharp.Data.GraphQL.Parser
open FSharp.Data.GraphQL.Types

/// A value with the type that it is converted into
type Conversion = {
    Name : string
    Value : obj
    OutputType : Type
} with

    // The name of the parameter in the results
    override this.ToString () = this.Name

[<Config(typeof<GraphQLBenchConfig>)>]
[<SimpleJob>]
type OptionalConversionBenchmark () =

    member _.Conversions = [|
        { Name = "int -> int"; Value = 3; OutputType = typeof<int> }
        { Name = "int -> option"; Value = 3; OutputType = typeof<option<int>> }
        { Name = "int -> voption"; Value = 3; OutputType = typeof<voption<int>> }
        { Name = "option -> int"; Value = Some 3; OutputType = typeof<int> }
        { Name = "voption -> int"; Value = ValueSome 3; OutputType = typeof<int> }
        { Name = "option -> voption"; Value = Some 3; OutputType = typeof<voption<int>> }
        { Name = "voption -> option"; Value = ValueSome 3; OutputType = typeof<option<int>> }
        { Name = "null -> voption"; Value = null; OutputType = typeof<voption<int>> }
    |]

    [<ParamsSource("Conversions")>]
    member val Conversion = Unchecked.defaultof<Conversion> with get, set

    [<Benchmark>]
    member this.ConvertOptional () = Values.normalizeOptional this.Conversion.OutputType this.Conversion.Value

type Address = {
    Country : string
    City : string option
    Street : string voption
    House : int option
    Flat : int voption
}

/// The fields of an address to change
type AddressPatch = {
    Country : Skippable<string>
    City : Skippable<string option>
    Street : Skippable<string voption>
    House : Skippable<int>
    Flat : Skippable<int voption>
}

/// The requests whose arguments have optional values
module private OptionalInputs =

    let private addressType =
        Define.InputObject<Address>(
            "Address",
            [
                Define.Input ("country", StringType)
                Define.Input ("city", Nullable StringType)
                Define.Input ("street", StructNullable StringType)
                Define.Input ("house", Nullable IntType)
                Define.Input ("flat", StructNullable IntType)
            ]
        )

    let private addressPatchType =
        Define.InputObject<AddressPatch>(
            "AddressPatch",
            [
                Define.SkippableInput ("country", StringType)
                Define.SkippableInput ("city", Nullable StringType)
                Define.SkippableInput ("street", Nullable StringType)
                Define.SkippableInput ("house", IntType)
                Define.SkippableInput ("flat", Nullable IntType)
            ]
        )

    let private queryType =
        Define.Object<unit>(
            "Query",
            [
                Define.Field (
                    "numbers",
                    IntType,
                    "The number of the values",
                    [ Define.Input ("values", (ListOf (StructNullable IntType) : ListOfDef<voption<int>, voption<int>[]>)) ],
                    fun ctx () -> ctx.Arg<voption<int>[]>("values").Length
                )
                Define.Field (
                    "addresses",
                    IntType,
                    "The number of the values",
                    [ Define.Input ("values", (ListOf addressType : InputDef<Address[]>)) ],
                    fun ctx () -> ctx.Arg<Address[]>("values").Length
                )
                Define.Field (
                    "patches",
                    IntType,
                    "The number of the values",
                    [ Define.Input ("values", (ListOf addressPatchType : InputDef<AddressPatch[]>)) ],
                    fun ctx () -> ctx.Arg<AddressPatch[]>("values").Length
                )
            ]
        )

    let executor = Executor<unit>(Schema (queryType))

    let private numbers = [| for i in 1..1_000 -> if i % 10 = 0 then "null" else string i |]
    let numbersJson = $"""[%s{String.Join (", ", numbers)}]"""

    let private addressCount = 100
    let addressesLiteral =
        let address = """{ country: "PT", city: "Lisbon", street: "Rua Augusta", house: 7, flat: 3 }"""
        $"""[%s{String.Join (", ", Array.replicate addressCount address)}]"""
    let addressesJson =
        let address = """{ "country": "PT", "city": "Lisbon", "street": "Rua Augusta", "house": 7, "flat": 3 }"""
        $"""[%s{String.Join (", ", Array.replicate addressCount address)}]"""

/// The query and the variables of a request, which is planned before it is measured
type private OptionalInputRequest (query : string, variablesJson : string) =

    let plan = OptionalInputs.executor.CreateExecutionPlanOrFail (parse query)
    let variables = JsonSerializer.Deserialize<ImmutableDictionary<string, JsonElement>> variablesJson
    let getInputContext () : IInputExecutionContext = MockInputExecutionContext ()

    member _.Execute () =
        let result =
            OptionalInputs.executor.AsyncExecute (plan, getInputContext, variables = variables)
            |> Async.RunSynchronously
        match result.Content with
        | Direct (ValueSome data, []) -> data
        // The time of a rejected request says nothing of its input values
        | content -> failwith $"Expected the data without errors, but got %A{content}"

[<Config(typeof<GraphQLBenchConfig>)>]
[<SimpleJob>]
type OptionalInputBenchmark () =

    let literalNumbers = OptionalInputRequest ($"{{ numbers(values: %s{OptionalInputs.numbersJson}) }}", "{}")
    let variableNumbers =
        OptionalInputRequest ("query ($values: [Int]!) { numbers(values: $values) }", $"""{{ "values": %s{OptionalInputs.numbersJson} }}""")
    let literalAddresses = OptionalInputRequest ($"{{ addresses(values: %s{OptionalInputs.addressesLiteral}) }}", "{}")
    let variableAddresses =
        OptionalInputRequest (
            "query ($values: [Address!]!) { addresses(values: $values) }",
            $"""{{ "values": %s{OptionalInputs.addressesJson} }}"""
        )
    let literalPatches = OptionalInputRequest ($"{{ patches(values: %s{OptionalInputs.addressesLiteral}) }}", "{}")
    let variablePatches =
        OptionalInputRequest (
            "query ($values: [AddressPatch!]!) { patches(values: $values) }",
            $"""{{ "values": %s{OptionalInputs.addressesJson} }}"""
        )

    [<Benchmark>]
    member _.Benchmark1000LiteralNumbers () = literalNumbers.Execute ()

    [<Benchmark>]
    member _.Benchmark1000VariableNumbers () = variableNumbers.Execute ()

    [<Benchmark>]
    member _.Benchmark100LiteralObjects () = literalAddresses.Execute ()

    [<Benchmark>]
    member _.Benchmark100VariableObjects () = variableAddresses.Execute ()

    [<Benchmark>]
    member _.Benchmark100LiteralSkippableObjects () = literalPatches.Execute ()

    [<Benchmark>]
    member _.Benchmark100VariableSkippableObjects () = variablePatches.Execute ()
