/// The paths and the sources of the errors of an input type that is used in several places of a schema
module FSharp.Data.GraphQL.Tests.InputCollectionTests.ErrorPlaceTests

open System
open System.Collections.Generic
open System.Text.Json.Serialization
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Ast
open FSharp.Data.GraphQL.Types
open FSharp.Data.GraphQL.Validation
open ErrorHelpers

/// Its field is an F# list that is copied into the dictionary, which cannot hold a repeated key
type Entries = { Entries : SortedDictionary<int, string> }
type Outer = { Inner : Entries }
type Range = { Low : int }
type Links = { Parent : voption<Guid>; Related : list<option<Guid>> }

let private entryType =
    Define.InputObject<KeyValuePair<int, string>>("Entry", [ Define.Input ("key", IntType); Define.Input ("value", StringType) ])

let private entriesType =
    Define.InputObject<Entries>("Entries", [ Define.Input ("entries", (ListOf entryType : InputDef<list<KeyValuePair<int, string>>>)) ])

let private outerType = Define.InputObject<Outer>("Outer", [ Define.Input ("inner", entriesType) ])

let private negativeLowMessage = "The low end of the range is negative."

let private rangeType =
    Define.InputObject<Range>(
        "Range",
        [ Define.Input ("low", IntType) ],
        fun range ->
            if range.Low < 0 then
                ValidationError (IGQLError.createList negativeLowMessage)
            else
                Success
    )

/// The error of a GUID, unlike those of a list or of an input object, is only a message
let private linksType =
    Define.InputObject<Links>(
        "Links",
        [
            Define.Input ("parent", StructNullable GuidType)
            Define.Input ("related", (ListOf (Nullable GuidType) : ListOfDef<option<Guid>, list<option<Guid>>>))
        ]
    )

/// Refuses an empty text without saying why
let private silentType =
    let coerceInput (input : InputParameterValue) : Result<string, IGQLError list> =
        match input with
        | InlineConstant (StringValue text) when text <> "" -> Ok text
        | InputParameterValue.Variable element when element.GetString () <> "" -> Ok (element.GetString ())
        | _ -> Error []
    Define.Scalar ("Silent", coerceInput, tryUnbox<string>)

/// Refuses every value with an error that has extensions of its own, one of them with a name that the errors of input values use
let private explainingType =
    let error =
        { new IGQLError with
            member _.Message = "Refused"
          interface IGQLErrorExtensions with
              member _.Extensions =
                  readOnlyDict [ CustomErrorFields.Kind, box "Refusal"; "hint", box "Nothing is valid" ]
                  |> ValueSome
        }
    Define.Scalar ("Explaining", (fun (_ : InputParameterValue) -> Error [ error ]), tryUnbox<string>)

let private describeEntries (input : Entries) = describe input.Entries

let private createExecutor () =
    Executor (
        createSchema [
            Define.Field ("single", StringType, "", [ Define.Input ("input", entriesType) ], fun ctx _ -> describeEntries (ctx.Arg<Entries> "input"))
            Define.Field (
                "many",
                StringType,
                "",
                [ Define.Input ("inputs", (ListOf entriesType : InputDef<list<Entries>>)) ],
                fun ctx _ -> String.Join (" | ", ctx.Arg<list<Entries>> "inputs" |> Seq.map describeEntries)
            )
            Define.Field ("outer", StringType, "", [ Define.Input ("input", outerType) ], fun ctx _ -> describeEntries (ctx.Arg<Outer> "input").Inner)
            Define.Field (
                "outers",
                StringType,
                "",
                [ Define.Input ("inputs", (ListOf outerType : InputDef<list<Outer>>)) ],
                fun ctx _ ->
                    String.Join (
                        " | ",
                        ctx.Arg<list<Outer>> "inputs"
                        |> Seq.map (_.Inner >> describeEntries)
                    )
            )
            Define.Field ("range", IntType, "", [ Define.Input ("input", rangeType) ], (fun ctx _ -> (ctx.Arg<Range> "input").Low))
            Define.Field (
                "ranges",
                IntType,
                "",
                [ Define.Input ("inputs", (ListOf rangeType : InputDef<list<Range>>)) ],
                fun ctx _ -> (ctx.Arg<list<Range>> "inputs").Length
            )
            Define.Field (
                "ids",
                IntType,
                "",
                [ Define.Input ("values", (ListOf GuidType : ListOfDef<Guid, list<Guid>>)) ],
                fun ctx _ -> (ctx.Arg<list<Guid>> "values").Length
            )
            Define.Field ("id", IntType, "", [ Define.Input ("value", GuidType) ], (fun ctx _ -> (ctx.Arg<Guid> "value").ToByteArray().Length))
            Define.Field ("links", IntType, "", [ Define.Input ("input", linksType) ], (fun ctx _ -> (ctx.Arg<Links> "input").Related.Length))
            Define.Field ("text", StringType, "", [ Define.Input ("value", silentType) ], (fun ctx _ -> ctx.Arg<string> "value"))
            Define.Field (
                "texts",
                IntType,
                "",
                [ Define.Input ("values", (ListOf silentType : ListOfDef<string, list<string>>)) ],
                fun ctx _ -> (ctx.Arg<list<string>> "values").Length
            )
            Define.Field (
                "refused",
                IntType,
                "",
                [ Define.Input ("values", (ListOf explainingType : ListOfDef<string, list<string>>)) ],
                fun ctx _ -> (ctx.Arg<list<string>> "values").Length
            )
        ]
    )

/// Values of the type `Entries` whose keys are different and repeated, as literals and as values of variables
let private valid = """{ entries: [{ key: 1, value: "a" }] }"""
let private validJson = """{ "entries": [{ "key": 1, "value": "a" }] }"""
let private repeated = """{ entries: [{ key: 1, value: "a" }, { key: 1, value: "b" }] }"""
let private repeatedJson = """{ "entries": [{ "key": 1, "value": "a" }, { "key": 1, "value": "b" }] }"""

/// Ensures that a request fails with an error for each of the paths of the lists that repeat a key
let private ensureRepeatedKeys (source : ErrorSource) (paths : FieldPath[]) (result : GQLExecutionResult) =
    ensureRequestError result
    <| fun errors ->
        let ensureErrorAt (path : FieldPath) (error : GQLProblemDetails) =
            ensureRepeatedKeyError source path error
            ensureFieldDetails "Entries!" "[Entry!]!" error
        Assert.Equal (paths.Length, errors.Length)
        Seq.iter2 ensureErrorAt paths errors

[<Fact>]
let ``Errors of an input type must have the path of each place that it is used in`` () =
    // All requests have the same executor, whose input types are compiled once for all the places
    let executor = createExecutor ()
    let execute query variables = executeWith executor query variables

    // Literals
    execute $"{{ single(input: %s{repeated}) }}" "{}"
    |> ensureRepeatedKeys (Argument "input") [| [ "entries" ] |]
    execute $"{{ many(inputs: [%s{valid}, %s{repeated}, %s{repeated}]) }}" "{}"
    |> ensureRepeatedKeys (Argument "inputs") [| [ 1; "entries" ]; [ 2; "entries" ] |]
    execute $"{{ outer(input: {{ inner: %s{repeated} }}) }}" "{}"
    |> ensureRepeatedKeys (Argument "input") [| [ "inner"; "entries" ] |]
    execute $"{{ outers(inputs: [{{ inner: %s{valid} }}, {{ inner: %s{repeated} }}]) }}" "{}"
    |> ensureRepeatedKeys (Argument "inputs") [| [ 1; "inner"; "entries" ] |]

    // Variables
    execute "query Places($input: Entries!) { single(input: $input) }" $"""{{ "input": %s{repeatedJson} }}"""
    |> ensureRepeatedKeys (Variable "input") [| [ "entries" ] |]
    execute "query Places($all: [Entries!]!) { many(inputs: $all) }" $"""{{ "all": [%s{validJson}, %s{repeatedJson}, %s{repeatedJson}] }}"""
    |> ensureRepeatedKeys (Variable "all") [| [ 1; "entries" ]; [ 2; "entries" ] |]
    execute "query Places($input: Outer!) { outer(input: $input) }" $"""{{ "input": {{ "inner": %s{repeatedJson} }} }}"""
    |> ensureRepeatedKeys (Variable "input") [| [ "inner"; "entries" ] |]
    execute
        "query Places($all: [Outer!]!) { outers(inputs: $all) }"
        $"""{{ "all": [{{ "inner": %s{validJson} }}, {{ "inner": %s{repeatedJson} }}] }}"""
    |> ensureRepeatedKeys (Variable "all") [| [ 1; "inner"; "entries" ] |]

    // A variable in a literal has a path of its own, as its value is coerced before the literal that it is put into
    execute $"query Places($item: Entries!) {{ many(inputs: [%s{valid}, $item]) }}" $"""{{ "item": %s{repeatedJson} }}"""
    |> ensureRepeatedKeys (Variable "item") [| [ "entries" ] |]

[<Fact>]
let ``Error of a scalar must have the path through the lists and the input objects that hold it`` () =
    let query = "query Places($all: [Entries!]!) { many(inputs: $all) }"
    let variables =
        """{ "all": [{ "entries": [] }, { "entries": [{ "key": 1, "value": "a" }, { "key": "x", "value": "b" }] }] }"""

    ensureRequestError (executeWith (createExecutor ()) query variables)
    <| fun errors ->
        let error = Assert.Single errors
        ensureErrorPlace (Variable "all") [ 1; "entries"; 1; "key" ] error
        ensureFieldDetails "Entry!" "Int!" error

[<Fact>]
let ``Error of a scalar literal must have the path through the lists and the nullable fields that hold it`` () =
    let executor = createExecutor ()
    let id = "\"2f1c8a3e-5b7d-4c6f-9e0a-1d2b3c4d5e6f\""
    let ensureGuidError (source : ErrorSource) (path : FieldPath) (query : string) =
        let mutable guidError = ValueNone
        ensureRequestError (executeWith executor query "{}")
        <| fun errors ->
            let error = Assert.Single errors
            ensureCoercionErrorAt source path "Inline value 'x' cannot be parsed into GUID" error
            guidError <- ValueSome error
        guidError |> ValueOption.get

    $"""{{ ids(values: [%s{id}, "x"]) }}"""
    |> ensureGuidError (Argument "values") [ 1 ]
    |> ignore
    """{ links(input: { parent: "x", related: [] }) }"""
    |> ensureGuidError (Argument "input") [ "parent" ]
    |> ensureFieldDetails "Links!" "Guid"
    $"""{{ links(input: {{ related: [null, %s{id}, "x"] }}) }}"""
    |> ensureGuidError (Argument "input") [ "related"; 2 ]
    |> ignore
    """query Links($input: Links! = { related: ["x"] }) { links(input: $input) }"""
    |> ensureGuidError (Variable "input") [ "related"; 0 ]
    |> ignore

[<Fact>]
let ``Error of a scalar must have the place of the value that is not in a list or an input object`` () =
    let executor = createExecutor ()
    let ensureGuidError (source : ErrorSource) (message : string) (query : string) (variables : string) =
        ensureRequestError (executeWith executor query variables)
        <| fun errors ->
            Assert.Single errors
            |> ensureCoercionErrorAt source [] message

    // The error of a scalar is only a message, which the argument or the variable that has the value must give its place
    let literalMessage = "Inline value 'x' cannot be parsed into GUID"
    ensureGuidError (Argument "value") literalMessage """{ id(value: "x") }""" "{}"
    ensureGuidError (Variable "value") literalMessage """query Ids($value: Guid! = "x") { id(value: $value) }""" "{}"
    ensureGuidError
        (Variable "value")
        "JSON value 'x' of kind 'String' cannot be deserialized into GUID"
        "query Ids($value: Guid!) { id(value: $value) }"
        """{ "value": "x" }"""

[<Fact>]
let ``Value that a scalar refuses without an error must be reported with its place`` () =
    let executor = createExecutor ()
    let ensureRefused (source : ErrorSource) (path : FieldPath) (query : string) (variables : string) =
        ensureRequestError (executeWith executor query variables)
        <| fun errors ->
            Assert.Single errors
            |> ensureCoercionErrorAt source path "Value cannot be coerced to scalar type 'Silent'."

    ensureRefused (Argument "value") [] """{ text(value: "") }""" "{}"
    ensureRefused (Argument "values") [ 1 ] """{ texts(values: ["a", "", "b"]) }""" "{}"
    ensureRefused (Variable "value") [] "query Refused($value: Silent!) { text(value: $value) }" """{ "value": "" }"""
    ensureRefused (Variable "values") [ 1 ] "query Refused($values: [Silent!]!) { texts(values: $values) }" """{ "values": ["a", "", "b"] }"""

[<Fact>]
let ``Extensions of the error of a scalar must be kept next to those that tell the place of the value`` () =
    let executor = createExecutor ()
    let ensureRefused (source : ErrorSource) (query : string) (variables : string) =
        ensureRequestError (executeWith executor query variables)
        <| fun errors ->
            let error = Assert.Single errors
            ensureCoercionErrorAt source [ 0 ] "Refused" error
            match error.Extensions with
            | Skip -> fail "Expected extensions to be present"
            | Include extensions -> equals "Nothing is valid" (unbox extensions["hint"])

    ensureRefused (Argument "values") """{ refused(values: ["a"]) }""" "{}"
    ensureRefused (Variable "values") "query Refused($values: [Explaining!]!) { refused(values: $values) }" """{ "values": ["a"] }"""

[<Fact>]
let ``Result that fails without an error must fail the results that it is among`` () =
    let results : Result<int, IGQLError list> list = [ Ok 1; Error []; Ok 2 ]

    Assert.Equal (Error [], splitSeqErrorsList results)

    // A lazy sequence of the results is split by a function of its own, which enumerates it once
    let enumerations = ref 0
    let lazyResults =
        seq {
            enumerations.Value <- enumerations.Value + 1
            yield! results
        }
    Assert.Equal (Error [], splitSeqErrorsListOnce lazyResults)
    Assert.Equal (1, enumerations.Value)

[<Fact>]
let ``Null must be rejected as a mandatory input object of a variable`` () =
    let executor = createExecutor ()
    let ensureNullError (path : FieldPath) (message : string) (query : string) (variables : string) =
        ensureRequestError (executeWith executor query variables)
        <| fun errors ->
            Assert.Single errors
            |> ensureCoercionErrorAt (Variable "input") path message

    ensureNullError
        []
        "Non-nullable variable '$input' expected value of type 'Range!', but got 'null'."
        "query Nulls($input: Range!) { range(input: $input) }"
        """{ "input": null }"""
    ensureNullError
        [ 1 ]
        "Non-nullable variable '$input' expected value of type '[Range!]!', but got 'null'."
        "query Nulls($input: [Range!]!) { ranges(inputs: $input) }"
        """{ "input": [{ "low": 1 }, null] }"""

    for variables in [| """{ "input": { "inner": null } }"""; """{ "input": {} }""" |] do
        ensureNullError
            [ "inner" ]
            "Non-nullable field 'inner' expected value of type 'Entries!', but got 'null'."
            "query Nulls($input: Outer!) { outer(input: $input) }"
            variables

[<Fact>]
let ``Validation error of an input object in a list must have the index and the type of the object`` () =
    let executor = createExecutor ()
    let query = "query Ranges($inputs: [Range!]!) { ranges(inputs: $inputs) }"

    ensureRequestError (executeWith executor "{ ranges(inputs: [{ low: 1 }, { low: -1 }]) }" "{}")
    <| fun errors ->
        Assert.Single errors
        |> ensureInputObjectValidationError (Argument "inputs") negativeLowMessage [ 1 ] "Range!"

    ensureRequestError (executeWith executor query """{ "inputs": [{ "low": 1 }, { "low": -1 }] }""")
    <| fun errors ->
        Assert.Single errors
        |> ensureInputObjectValidationError (Variable "inputs") negativeLowMessage [ 1 ] "Range!"

[<Fact>]
let ``Errors must not name a variable of an earlier request`` () =
    let executor = createExecutor ()
    let ensureErrorsOfOwnVariables () =
        executeWith executor "query Sources($input: Entries!) { single(input: $input) }" $"""{{ "input": %s{repeatedJson} }}"""
        |> ensureRepeatedKeys (Variable "input") [| [ "entries" ] |]

        ensureRequestError (executeWith executor "query Sources($range: Range!) { range(input: $range) }" """{ "range": { "low": -1 } }""")
        <| fun errors ->
            Assert.Single errors
            |> ensureInputObjectValidationError (Variable "range") negativeLowMessage [] "Range!"

    ensureErrorsOfOwnVariables ()

    // The defaults of these variables are coerced by the same compiled types
    executeWith executor $"query Sources($other: [Entries!]! = [%s{valid}]) {{ many(inputs: $other) }}" "{}"
    |> ensureData (NameValueLookup.ofList [ "many", upcast "SortedDictionary`2: [1, a]" ])
    executeWith executor "query Sources($others: [Range!]! = [{ low: 1 }]) { ranges(inputs: $others) }" "{}"
    |> ensureData (NameValueLookup.ofList [ "ranges", upcast 1 ])
    executeWith executor $"query Sources($other: Entries! = %s{repeated}) {{ single(input: $other) }}" "{}"
    |> ensureRepeatedKeys (Variable "other") [| [ "entries" ] |]

    ensureErrorsOfOwnVariables ()
