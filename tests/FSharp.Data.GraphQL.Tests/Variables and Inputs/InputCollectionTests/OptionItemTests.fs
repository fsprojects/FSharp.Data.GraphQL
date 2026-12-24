/// The lists whose items are options or value options
module FSharp.Data.GraphQL.Tests.InputCollectionTests.OptionItemTests

open System
open System.Collections.Immutable
open System.Text.Json.Serialization
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Types

/// Each of the following input objects has a single optional list, whose items are options or value options,
/// and the collection type of the parameter of the list is the only difference between them
type ListInput<'Item> = { Items : option<list<'Item>> }
type ArrayInput<'Item> = { Items : option<'Item[]> }
type ResizeArrayInput<'Item> = { Items : option<ResizeArray<'Item>> }
type ImmutableArrayInput<'Item> = { Items : option<ImmutableArray<'Item>> }
type SkippableListInput<'Item> = { Items : Skippable<ResizeArray<'Item>> }

/// Its list holds the nullable lists, whose type is the type argument
type NestedListInput<'Nested> = { Items : option<ResizeArray<'Nested>> }

let private valueOptionField<'Collection when 'Collection :> seq<voption<int>>> (name : string) (listType : ListOfDef<voption<int>, 'Collection>) =
    Define.Field (name, StringType, "", [ Define.Input ("values", listType) ], fun ctx _ -> describeValueOptions (ctx.Arg<'Collection> "values"))

let private valueOptionList =
    ListOf (StructNullable IntType) : ListOfDef<voption<int>, ResizeArray<voption<int>>>

// Lazy so that a type that cannot be converted fails the tests instead of the initialization of the module
let private valueOptionSchema =
    lazy
        createSchema [
            valueOptionField "array" (ListOf (StructNullable IntType) : ListOfDef<voption<int>, voption<int>[]>)
            valueOptionField "resizeArray" valueOptionList
            valueOptionField "list" (ListOf (StructNullable IntType) : ListOfDef<voption<int>, list<voption<int>>>)
            valueOptionField "immutableArray" (ListOf (StructNullable IntType) : ListOfDef<voption<int>, ImmutableArray<voption<int>>>)
            valueOptionField "set" (ListOf (StructNullable IntType) : ListOfDef<voption<int>, Set<voption<int>>>)
            Define.Field (
                "nested",
                StringType,
                "",
                [
                    Define.Input (
                        "values",
                        (ListOf (StructNullable valueOptionList)
                        : ListOfDef<voption<ResizeArray<voption<int>>>, ResizeArray<voption<ResizeArray<voption<int>>>>>)
                    )
                ],
                fun ctx _ ->
                    let values = ctx.Arg<ResizeArray<voption<ResizeArray<voption<int>>>>> "values"
                    let items =
                        values
                        |> Seq.map (
                            ValueOption.map describeValueOptions
                            >> ValueOption.defaultValue "null"
                        )
                    $"""%s{values.GetType().Name}: %s{String.Join (" | ", items)}"""
            )
        ]

[<Fact>]
let ``Nullable items of a variable list must be built as the value options of the collection types of their definitions`` () =
    let literals =
        """{
          array(values: [3, null, 2])
          resizeArray(values: [3, null, 2])
          list(values: [3, null, 2])
          immutableArray(values: [3, null, 2])
          set(values: [3, null, 2])
        }"""
    // A variable wraps the items of its nullable list into options, as the type of the variable does not know the definition it is used for
    let query =
        """query ValueOptions($values: [Int]!) {
          array(values: $values)
          resizeArray(values: $values)
          list(values: $values)
          immutableArray(values: $values)
          set(values: $values)
        }"""
    let expected =
        NameValueLookup.ofList [
            "array", upcast "FSharpValueOption`1[]: ValueSome(3), ValueNone, ValueSome(2)"
            "resizeArray", upcast "List`1: ValueSome(3), ValueNone, ValueSome(2)"
            "list", upcast "FSharpList`1: ValueSome(3), ValueNone, ValueSome(2)"
            "immutableArray", upcast "ImmutableArray`1: ValueSome(3), ValueNone, ValueSome(2)"
            "set", upcast "FSharpSet`1: ValueNone, ValueSome(2), ValueSome(3)"
        ]

    executeOn valueOptionSchema.Value literals "{}"
    |> ensureData expected
    executeOn valueOptionSchema.Value query """{ "values": [3, null, 2] }"""
    |> ensureData expected

[<Fact>]
let ``Nested nullable lists of nullable items of a variable must be built as the value options of their collection types`` () =
    let query = "query ValueOptions($values: [[Int]]!) { nested(values: $values) }"
    let expected =
        NameValueLookup.ofList [ "nested", upcast "List`1: List`1: ValueSome(3), ValueNone | null | List`1: ValueSome(2)" ]

    executeOn valueOptionSchema.Value "{ nested(values: [[3, null], null, [2]]) }" "{}"
    |> ensureData expected
    executeOn valueOptionSchema.Value query """{ "values": [[3, null], null, [2]] }"""
    |> ensureData expected

// The results are compared as text, as it writes the case of a value option, which `string` of one leaves out
let private convert (outputType : Type) (value : obj) = $"%A{Values.normalizeOptional outputType value}"

[<Fact>]
let ``Optional values must be converted between options and value options`` () =
    Assert.Equal ("ValueSome 3", convert typeof<voption<int>> (Some 3))
    // An option none is null
    Assert.Equal ("ValueNone", convert typeof<voption<int>> null)
    Assert.Equal ("Some 3", convert typeof<option<int>> (ValueSome 3))
    Assert.Null (Values.normalizeOptional typeof<option<int>> (ValueNone : voption<int>))

    // The wrappers are kept for the same kind, and are added to and taken off a plain value
    Assert.Equal ("ValueSome 3", convert typeof<voption<int>> (ValueSome 3))
    Assert.Equal ("Some 3", convert typeof<option<int>> (Some 3))
    Assert.Equal ("ValueSome 3", convert typeof<voption<int>> 3)
    Assert.Equal ("3", convert typeof<int> (ValueSome 3))
    Assert.Equal ("3", convert typeof<int> (Some 3))

    // An option is a value of the type obj, but it is still converted into the option of the other kind, and not wrapped by it
    Assert.Equal ("ValueSome 3", convert typeof<voption<obj>> (Some (box 3)))
    Assert.Equal ("Some 3", convert typeof<option<obj>> (ValueSome (box 3)))
    Assert.Equal ("ValueSome 3", convert typeof<voption<obj>> (box 3))
    Assert.Equal ("Some 3", convert typeof<option<obj>> (box 3))

[<Fact>]
let ``An option that a scalar gives must be put into the option that holds it and taken out of it`` () =
    // The type of a scalar may be an option, so the option of its nullable definition is the option of an option
    Assert.Equal ("Some (Some 3)", convert typeof<option<option<int>>> (Some 3))
    Assert.Equal ("ValueSome (ValueSome 3)", convert typeof<voption<voption<int>>> (ValueSome 3))

    // The option is taken out of the one that holds it when the definition is not nullable
    Assert.Equal ("Some 3", convert typeof<option<int>> (Some (Some 3)))
    Assert.Equal ("ValueSome 3", convert typeof<voption<int>> (ValueSome (ValueSome 3)))

    // The option that holds it may be of the other kind
    Assert.Equal ("ValueSome (Some 3)", convert typeof<voption<option<int>>> (Some 3))
    Assert.Equal ("Some (ValueSome 3)", convert typeof<option<voption<int>>> (ValueSome 3))

    // Nothing is none, however many options the output type has
    Assert.Null (Values.normalizeOptional typeof<option<option<int>>> null)

[<Fact>]
let ``An option must stay as it is when the output option holds nothing of it`` () =
    // An option of a text does not hold an option of a number
    Assert.Equal ("Some 3", convert typeof<option<option<string>>> (Some 3))
    Assert.Equal ("ValueSome 3", convert typeof<voption<voption<string>>> (ValueSome 3))

/// A scalar whose values are objects, which an option is a value of as well
let private anyType =
    Define.Scalar<obj> (
        "Any",
        (fun input ->
            match input with
            | InputParameterValue.Variable element -> Ok (box (element.GetString ()))
            | InputParameterValue.InlineConstant (Ast.StringValue value) -> Ok (box value)
            | _ -> Error "Only strings are values of Any" : Result<obj, string>
        ),
        Some
    )

/// The items are written with the case that they hold and the type of their value, which tells a value from an option wrapped around it
let private describeAnyItems (items : ResizeArray<voption<obj>>) =
    let describeItem =
        function
        | ValueSome (value : obj) -> $"ValueSome(%s{value.GetType().Name})"
        | ValueNone -> "ValueNone"
    $"""%s{items.GetType().Name}: %s{String.Join (", ", items |> Seq.map describeItem)}"""

let private anyItemSchema =
    lazy
        createSchema [
            Define.Field (
                "any",
                StringType,
                "",
                [ Define.Input ("values", (ListOf (StructNullable anyType) : ListOfDef<voption<obj>, ResizeArray<voption<obj>>>)) ],
                fun ctx _ -> describeAnyItems (ctx.Arg<ResizeArray<voption<obj>>> "values")
            )
        ]

[<Fact>]
let ``Nullable items of a variable list must be built as the value options of items that an option is a value of`` () =
    let expected = NameValueLookup.ofList [ "any", upcast "List`1: ValueSome(String), ValueNone" ]

    executeOn anyItemSchema.Value """{ any(values: ["a", null]) }""" "{}"
    |> ensureData expected
    executeOn anyItemSchema.Value "query Items($values: [Any]!) { any(values: $values) }" """{ "values": ["a", null] }"""
    |> ensureData expected

let private describeOptionalList<'Item, 'Collection when 'Collection :> seq<'Item>>
    (describeItems : seq<'Item> -> string)
    (items : option<'Collection>)
    =
    items
    |> Option.map (fun items -> describeItems (items :> seq<'Item>))
    |> Option.defaultValue "None"

let private inputField<'Input> (name : string) (inputType : InputObjectDefinition<'Input>) (describeInput : 'Input -> string) =
    Define.Field (name, StringType, "", [ Define.Input ("input", inputType) ], fun ctx _ -> describeInput (ctx.Arg<'Input> "input"))

/// Creates the schema that has a field for each collection type of the list of an input object, and the items of the list
/// are the options or the value options that the definitions give
let private createListInputSchema<'Item, 'Nested>
    (item : InputDef<'Item>)
    (nested : InputDef<'Nested>)
    (describeItems : seq<'Item> -> string)
    (describeNested : 'Nested -> string)
    =
    createSchema [
        inputField
            "list"
            (Define.InputObject<ListInput<'Item>>("ListInput", [ Define.Input ("items", Nullable (ListOf item : InputDef<list<'Item>>)) ]))
            (fun input -> describeOptionalList describeItems input.Items)
        inputField
            "array"
            (Define.InputObject<ArrayInput<'Item>>("ArrayInput", [ Define.Input ("items", Nullable (ListOf item : InputDef<'Item[]>)) ]))
            (fun input -> describeOptionalList describeItems input.Items)
        inputField
            "resizeArray"
            (Define.InputObject<ResizeArrayInput<'Item>>(
                "ResizeArrayInput",
                [ Define.Input ("items", Nullable (ListOf item : InputDef<ResizeArray<'Item>>)) ]
            ))
            (fun input -> describeOptionalList describeItems input.Items)
        inputField
            "immutableArray"
            (Define.InputObject<ImmutableArrayInput<'Item>>(
                "ImmutableArrayInput",
                [ Define.Input ("items", Nullable (ListOf item : InputDef<ImmutableArray<'Item>>)) ]
            ))
            (fun input -> describeOptionalList describeItems input.Items)
        // The field has the F# list, which the parameter of another collection type gets the items copied into
        inputField
            "converted"
            (Define.InputObject<ResizeArrayInput<'Item>>("ConvertedInput", [ Define.Input ("items", Nullable (ListOf item : InputDef<list<'Item>>)) ]))
            (fun input -> describeOptionalList describeItems input.Items)
        inputField
            "skippable"
            (Define.InputObject<SkippableListInput<'Item>>(
                "SkippableListInput",
                [ Define.SkippableInput ("items", (ListOf item : InputDef<ResizeArray<'Item>>)) ]
            ))
            (fun input ->
                match input.Items with
                | Include items -> describeItems items
                | Skip -> "Skip"
            )
        inputField
            "nested"
            (Define.InputObject<NestedListInput<'Nested>>(
                "NestedListInput",
                [ Define.Input ("items", Nullable (ListOf nested : InputDef<ResizeArray<'Nested>>)) ]
            ))
            (fun input ->
                match input.Items with
                | Some lists -> $"""%s{lists.GetType().Name}: %s{String.Join (" | ", lists |> Seq.map describeNested)}"""
                | None -> "None"
            )
    ]

/// The items of the lists are options or value options, the executor of the schema of which and the way to write them are given
type private ListFlavor = {
    /// Lazy so that a schema that cannot be created fails only the tests of its flavor
    Executor : Executor<unit> Lazy
    /// The name of the type of the items of an array
    ItemType : string
    /// The way to write the item 3, a missing item, and the item 2
    Three : string
    Missing : string
    Two : string
}

let private valueOptionFlavor = {
    Executor =
        lazy
            (let item : InputDef<voption<int>> = upcast (StructNullable IntType)
             let nested : InputDef<voption<ResizeArray<voption<int>>>> =
                 StructNullable (ListOf item : InputDef<ResizeArray<voption<int>>>)
             let describeNested =
                 ValueOption.map describeValueOptions
                 >> ValueOption.defaultValue "null"
             Executor (createListInputSchema item nested describeValueOptions describeNested))
    ItemType = "FSharpValueOption`1"
    Three = "ValueSome(3)"
    Missing = "ValueNone"
    Two = "ValueSome(2)"
}

let private optionFlavor = {
    Executor =
        lazy
            (let item : InputDef<option<int>> = upcast (Nullable IntType)
             let nested : InputDef<option<ResizeArray<option<int>>>> =
                 Nullable (ListOf item : InputDef<ResizeArray<option<int>>>)
             let describeNested = Option.map describeOptions >> Option.defaultValue "null"
             Executor (createListInputSchema item nested describeOptions describeNested))
    ItemType = "FSharpOption`1"
    Three = "Some(3)"
    Missing = "None"
    Two = "Some(2)"
}

/// The fields and the input objects of the kinds of lists that the schemas have, except for the nested ones
let private listInputs = [|
    struct ("list", "ListInput")
    struct ("array", "ArrayInput")
    struct ("resizeArray", "ResizeArrayInput")
    struct ("immutableArray", "ImmutableArrayInput")
    struct ("converted", "ConvertedInput")
    struct ("skippable", "SkippableListInput")
|]

let private nestedInputs = [| struct ("nested", "NestedListInput") |]

/// Writes what a request gives for the field, or the way it has failed, so that a difference between the requests can be read
let private describeResult (field : string) (result : GQLExecutionResult) =
    match result with
    | Direct (ValueSome data, []) -> $"%s{field}: %O{data[field]}"
    | Direct (_, errors)
    | RequestError errors -> $"""%s{field}: failed with %s{String.Join (" | ", errors |> Seq.map _.Message)}"""
    | result -> $"%s{field}: unexpected %A{result.Content}"

/// Requests every field with the input object that is written as a literal, is given by a variable, and is the default
/// of a variable, and writes what the requests give, a line for a field
let private describeInputs
    (executor : Executor<unit>)
    (inputs : struct (string * string)[])
    (literal : string)
    (variable : string)
    : struct (string * string * string) =
    let describeAll describe =
        let lines =
            inputs
            |> Seq.map (fun struct (field, inputType) -> describe field inputType)
        String.Join ("\n", lines)

    let literals =
        describeAll (fun field _ -> describeResult field (executeWith executor $"{{ %s{field}(input: %s{literal}) }}" "{}"))
    let variables =
        describeAll (fun field inputType ->
            let query = $"query Inputs($input: %s{inputType}!) {{ %s{field}(input: $input) }}"
            describeResult field (executeWith executor query $"""{{ "input": %s{variable} }}""")
        )
    let defaults =
        describeAll (fun field inputType ->
            let query = $"query Inputs($input: %s{inputType}! = %s{literal}) {{ %s{field}(input: $input) }}"
            describeResult field (executeWith executor query "{}")
        )
    struct (literals, variables, defaults)

/// The literal has the expected result, and the variable object and the default of a variable give the same
let private ensureSameAsLiteral (expected : string) (struct (literals : string, variables : string, defaults : string)) =
    Assert.Equal (expected, literals)
    Assert.Equal (literals, variables)
    Assert.Equal (literals, defaults)

let private expectedLists (flavor : ListFlavor) (items : string) =
    String.Join (
        "\n",
        [|
            $"list: FSharpList`1: %s{items}"
            $"array: %s{flavor.ItemType}[]: %s{items}"
            $"resizeArray: List`1: %s{items}"
            $"immutableArray: ImmutableArray`1: %s{items}"
            $"converted: List`1: %s{items}"
            $"skippable: List`1: %s{items}"
        |]
    )

let private expectedNoLists =
    String.Join (
        "\n",
        [|
            "list: None"
            "array: None"
            "resizeArray: None"
            "immutableArray: None"
            "converted: None"
            "skippable: Skip"
        |]
    )

let private ensureListsBuilt (flavor : ListFlavor) =
    let items = $"%s{flavor.Three}, %s{flavor.Missing}, %s{flavor.Two}"
    describeInputs flavor.Executor.Value listInputs "{ items: [3, null, 2] }" """{ "items": [3, null, 2] }"""
    |> ensureSameAsLiteral (expectedLists flavor items)

let private ensureSingleValueBuilt (flavor : ListFlavor) =
    describeInputs flavor.Executor.Value listInputs "{ items: 3 }" """{ "items": 3 }"""
    |> ensureSameAsLiteral (expectedLists flavor flavor.Three)

let private ensureNoListsBuilt (flavor : ListFlavor) =
    describeInputs flavor.Executor.Value listInputs "{ items: null }" """{ "items": null }"""
    |> ensureSameAsLiteral expectedNoLists
    describeInputs flavor.Executor.Value listInputs "{}" "{}"
    |> ensureSameAsLiteral expectedNoLists

let private ensureNestedListsBuilt (flavor : ListFlavor) =
    let nested =
        $"nested: List`1: List`1: %s{flavor.Three}, %s{flavor.Missing} | null | List`1: %s{flavor.Two}"
    describeInputs flavor.Executor.Value nestedInputs "{ items: [[3, null], null, [2]] }" """{ "items": [[3, null], null, [2]] }"""
    |> ensureSameAsLiteral nested

    // A single value is the only item of the only list
    describeInputs flavor.Executor.Value nestedInputs "{ items: 3 }" """{ "items": 3 }"""
    |> ensureSameAsLiteral $"nested: List`1: List`1: %s{flavor.Three}"

    describeInputs flavor.Executor.Value nestedInputs "{ items: null }" """{ "items": null }"""
    |> ensureSameAsLiteral "nested: None"
    describeInputs flavor.Executor.Value nestedInputs "{}" "{}"
    |> ensureSameAsLiteral "nested: None"

[<Fact>]
let ``Lists of value options of a variable object must be built as the lists of a literal object`` () = ensureListsBuilt valueOptionFlavor

[<Fact>]
let ``A single value of a variable object must be built as the list of one value option`` () = ensureSingleValueBuilt valueOptionFlavor

[<Fact>]
let ``Null and omitted lists of value options of a variable object must be built as those of a literal object`` () =
    ensureNoListsBuilt valueOptionFlavor

[<Fact>]
let ``Nested lists of value options of a variable object must be built as those of a literal object`` () = ensureNestedListsBuilt valueOptionFlavor

[<Fact>]
let ``Lists of options of a variable object must still be built as the lists of a literal object`` () =
    ensureListsBuilt optionFlavor
    ensureSingleValueBuilt optionFlavor
    ensureNoListsBuilt optionFlavor
    ensureNestedListsBuilt optionFlavor

[<Fact>]
let ``Single literal must be normalized into the nullable items of its collection`` () =
    let schema =
        createSchema [
            Define.Field (
                "numbers",
                StringType,
                "",
                [ Define.Input ("values", (ListOf (Nullable IntType) : ListOfDef<option<int>, ResizeArray<option<int>>>)) ],
                fun ctx _ -> ctx.Arg<ResizeArray<option<int>>> "values" |> describeOptions
            )
        ]
    let expected = NameValueLookup.ofList [ "numbers", upcast "List`1: Some(3)" ]

    executeOn schema "{ numbers(values: 3) }" "{}"
    |> ensureData expected

/// A scalar whose values are options of numbers themselves. Its numbers are written as texts, as the literal of a custom
/// scalar is a text
let private defineNumberOption<'Value> (name : string) (wrap : int -> 'Value) : ScalarDefinition<'Value> =
    let coerceInput (value : InputParameterValue) : Result<'Value, IGQLError list> =
        match value with
        | InputParameterValue.InlineConstant (Ast.StringValue text) -> Ok (wrap (int text))
        | InputParameterValue.Variable element -> Ok (wrap (int (element.GetString ())))
        | _ -> Error []
    Define.Scalar (name, coerceInput, tryUnbox<'Value>)

/// Its values are options themselves, such as a number that may be unknown, so the option of its nullable definition holds an
/// option
let private maybeNumberType = defineNumberOption "MaybeNumber" Some

let private describeNumberOption =
    function
    | Some (Some number) -> $"Some(Some(%i{number}))"
    | Some None -> "Some(None)"
    | None -> "None"

let private maybeNumberSchema =
    lazy
        createSchema [
            Define.Field (
                "numbers",
                StringType,
                "",
                [
                    Define.Input (
                        "values",
                        (ListOf (Nullable maybeNumberType) : ListOfDef<option<option<int>>, list<option<option<int>>>>)
                    )
                ],
                fun ctx _ ->
                    ctx.Arg<list<option<option<int>>>> "values"
                    |> Seq.map describeNumberOption
                    |> String.concat ", "
            )
        ]

[<Fact>]
let ``Nullable items of a scalar that is an option itself must be wrapped into the options of their definition`` () =
    let expected = NameValueLookup.ofList [ "numbers", upcast "Some(Some(3)), None, Some(Some(2))" ]

    executeOn maybeNumberSchema.Value """{ numbers(values: ["3", null, "2"]) }""" "{}"
    |> ensureData expected
    executeOn maybeNumberSchema.Value "query Numbers($values: [MaybeNumber]!) { numbers(values: $values) }" """{ "values": ["3", null, "2"] }"""
    |> ensureData expected

/// Like MaybeNumber, but its values are value options
let private maybeValueNumberType = defineNumberOption "MaybeValueNumber" ValueSome

/// The items of each list are of the other kind of option than the values of their scalar
let private otherKindSchema =
    lazy
        createSchema [
            Define.Field (
                "valueOptions",
                StringType,
                "",
                [
                    Define.Input (
                        "values",
                        (ListOf (StructNullable maybeNumberType) : ListOfDef<voption<option<int>>, list<voption<option<int>>>>)
                    )
                ],
                fun ctx _ -> $"""%A{ctx.Arg<list<voption<option<int>>>> "values"}"""
            )
            Define.Field (
                "options",
                StringType,
                "",
                [
                    Define.Input (
                        "values",
                        (ListOf (Nullable maybeValueNumberType) : ListOfDef<option<voption<int>>, list<option<voption<int>>>>)
                    )
                ],
                fun ctx _ -> $"""%A{ctx.Arg<list<option<voption<int>>>> "values"}"""
            )
        ]

[<Fact>]
let ``Nullable items of a scalar that is an option must be wrapped into the options of the other kind`` () =
    for struct (field, scalar, items, mandatoryItems) in
        [|
            struct ("valueOptions",
                    "MaybeNumber",
                    "[ValueSome (Some 3); ValueNone; ValueSome (Some 2)]",
                    "[ValueSome (Some 3); ValueSome (Some 2)]")
            struct ("options",
                    "MaybeValueNumber",
                    "[Some (ValueSome 3); None; Some (ValueSome 2)]",
                    "[Some (ValueSome 3); Some (ValueSome 2)]")
        |] do
        let expected = NameValueLookup.ofList [ field, upcast items ]

        executeOn otherKindSchema.Value $"""{{ %s{field}(values: ["3", null, "2"]) }}""" "{}"
        |> ensureData expected
        executeOn otherKindSchema.Value $"query Numbers($values: [%s{scalar}]!) {{ %s{field}(values: $values) }}" """{ "values": ["3", null, "2"] }"""
        |> ensureData expected
        // A variable with mandatory items holds the values of the scalar themselves, which are put into the options as well
        executeOn otherKindSchema.Value $"query Numbers($values: [%s{scalar}!]!) {{ %s{field}(values: $values) }}" """{ "values": ["3", "2"] }"""
        |> ensureData (NameValueLookup.ofList [ field, upcast mandatoryItems ])

type NestedNumberInput = { Number : option<option<int>> }

/// Its values are options of options, where Some None, written as 0, is not the same as None
let private nestedNumberType =
    defineNumberOption "NestedNumber" (fun number -> if number = 0 then Some None else Some (Some number))

let private nestedNumberSchema =
    lazy
        let inputType =
            Define.InputObject<NestedNumberInput> ("NestedNumberInput", [ Define.Input ("number", nestedNumberType) ])
        createSchema [ inputField "nested" inputType (fun input -> describeNumberOption input.Number) ]

[<Fact>]
let ``A value of a scalar that is an option of an option must reach the parameter of its input object as it is`` () =
    let expected = NameValueLookup.ofList [ "nested", upcast "Some(None)" ]

    executeOn nestedNumberSchema.Value """{ nested(input: { number: "0" }) }""" "{}"
    |> ensureData expected
    executeOn nestedNumberSchema.Value "query Nested($input: NestedNumberInput!) { nested(input: $input) }" """{ "input": { "number": "0" } }"""
    |> ensureData expected