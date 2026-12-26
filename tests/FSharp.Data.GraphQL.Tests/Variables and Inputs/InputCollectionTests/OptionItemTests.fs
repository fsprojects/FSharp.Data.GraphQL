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

/// Its values are objects, and here options of numbers
let private objectOptionType = defineNumberOption<obj> "ObjectOption" (fun number -> Some number)

/// Its values are objects, and here value options of numbers
let private objectValueOptionType = defineNumberOption<obj> "ObjectValueOption" (fun number -> ValueSome number)

/// Its values are objects, and here the very options that a nullable list of them has for its items
let private itemOptionType = defineNumberOption<obj> "ItemOption" (fun number -> Some (box number))

/// The items are written with their cases, which tell whether the option that the scalar gives is kept as it is
let private writtenItemsField (name : string) (itemsType : ListOfDef<'Item, list<'Item>>) =
    Define.Field (name, StringType, "", [ Define.Input ("values", itemsType) ], fun ctx _ -> $"""%A{ctx.Arg<list<'Item>> "values"}""")

let private objectOptionSchema =
    lazy
        createSchema [
            writtenItemsField "options" (ListOf (Nullable objectOptionType))
            writtenItemsField "valueOptions" (ListOf (Nullable objectValueOptionType))
            writtenItemsField "optionsInValueOptions" (ListOf (StructNullable objectOptionType))
            writtenItemsField "valueOptionsInValueOptions" (ListOf (StructNullable objectValueOptionType))
            writtenItemsField "itemOptions" (ListOf (Nullable itemOptionType))
        ]

[<Theory>]
[<InlineData("options", "ObjectOption", "[Some (Some 3); None]")>]
[<InlineData("valueOptions", "ObjectValueOption", "[Some (ValueSome 3); None]")>]
[<InlineData("optionsInValueOptions", "ObjectOption", "[ValueSome (Some 3); ValueNone]")>]
[<InlineData("valueOptionsInValueOptions", "ObjectValueOption", "[ValueSome (ValueSome 3); ValueNone]")>]
[<InlineData("itemOptions", "ItemOption", "[Some 3; None]")>]
let ``An option that a scalar of objects gives must be wrapped unless it is the item of the list itself``
    (field : string)
    (scalar : string)
    (expected : string)
    =
    let query = $"query Items($values: [%s{scalar}]!) {{ %s{field}(values: $values) }}"
    let itemQuery = $"query Item($value: %s{scalar}) {{ %s{field}(values: [$value, null]) }}"
    let expected = NameValueLookup.ofList [ field, upcast expected ]

    executeOn objectOptionSchema.Value $"""{{ %s{field}(values: ["3", null]) }}""" "{}"
    |> ensureData expected
    executeOn objectOptionSchema.Value itemQuery """{ "value": "3" }"""
    |> ensureData expected
    executeOn objectOptionSchema.Value query """{ "values": ["3", null] }"""
    |> ensureData expected

[<Theory>]
[<InlineData("options", "ObjectOption", "[Some (Some 3)]")>]
[<InlineData("valueOptions", "ObjectValueOption", "[Some (ValueSome 3)]")>]
[<InlineData("optionsInValueOptions", "ObjectOption", "[ValueSome (Some 3)]")>]
[<InlineData("valueOptionsInValueOptions", "ObjectValueOption", "[ValueSome (ValueSome 3)]")>]
[<InlineData("itemOptions", "ItemOption", "[Some 3]")>]
let ``A single value of a scalar of objects that is taken for a list must be wrapped as an item of the list is``
    (field : string)
    (scalar : string)
    (expected : string)
    =
    let query = $"query Items($values: [%s{scalar}]!) {{ %s{field}(values: $values) }}"
    let expected = NameValueLookup.ofList [ field, upcast expected ]

    executeOn objectOptionSchema.Value $"""{{ %s{field}(values: "3") }}""" "{}"
    |> ensureData expected
    executeOn objectOptionSchema.Value query """{ "values": "3" }"""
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

type ValueInput<'Value> = { Value : 'Value }

/// The value of the only field of the input object is written with its cases, which tell whether the option that the scalar
/// gives is kept as it is
let private valueInputField<'Value> (name : string) (value : InputFieldDef) =
    inputField name (Define.InputObject<ValueInput<'Value>> ($"%s{name}Input", [ value ])) (fun input -> $"%A{input.Value}")

let private objectOptionInputSchema =
    lazy
        createSchema [
            valueInputField<option<obj>> "options" (Define.Input ("value", Nullable objectOptionType))
            valueInputField<option<obj>> "valueOptions" (Define.Input ("value", Nullable objectValueOptionType))
            valueInputField<voption<obj>> "optionsInValueOptions" (Define.Input ("value", StructNullable objectOptionType))
            valueInputField<option<obj>> "itemOptions" (Define.Input ("value", Nullable itemOptionType))
            // The parameter is a value option, while the definition of the field is an option
            valueInputField<voption<obj>> "optionsForValueOptions" (Define.Input ("value", Nullable objectOptionType))
            valueInputField<option<option<int>>> "maybeNumbers" (Define.Input ("value", Nullable maybeNumberType))
            valueInputField<option<obj>> "defaulted" (Define.Input ("value", Nullable objectOptionType, defaultValue = Some (box 5)))
            valueInputField<Skippable<option<obj>>> "skippable" (Define.SkippableInput ("value", Nullable objectOptionType))
        ]

[<Theory>]
[<InlineData("options", "ObjectOption", "Some (Some 3)", "None")>]
[<InlineData("valueOptions", "ObjectValueOption", "Some (ValueSome 3)", "None")>]
[<InlineData("optionsInValueOptions", "ObjectOption", "ValueSome (Some 3)", "ValueNone")>]
// The scalar gives the very option of the definition, which is taken for it, as for an item of a nullable list
[<InlineData("itemOptions", "ItemOption", "Some 3", "None")>]
[<InlineData("optionsForValueOptions", "ObjectOption", "ValueSome (Some 3)", "ValueNone")>]
[<InlineData("maybeNumbers", "MaybeNumber", "Some (Some 3)", "None")>]
[<InlineData("defaulted", "ObjectOption", "Some (Some 3)", "None")>]
[<InlineData("skippable", "ObjectOption", "Include (Some (Some 3))", "Include None")>]
let ``An option that a scalar of objects gives to a field of an input object must reach its parameter as it is``
    (field : string)
    (scalar : string)
    (expected : string)
    (expectedNull : string)
    =
    let valueQuery = $"query Value($value: %s{scalar}) {{ %s{field}(input: {{ value: $value }}) }}"
    let inputQuery = $"query Input($input: %s{field}Input!) {{ %s{field}(input: $input) }}"
    let ensureWritten (written : string) = ensureData (NameValueLookup.ofList [ field, upcast written ])

    executeOn objectOptionInputSchema.Value $"""{{ %s{field}(input: {{ value: "3" }}) }}""" "{}"
    |> ensureWritten expected
    executeOn objectOptionInputSchema.Value valueQuery """{ "value": "3" }"""
    |> ensureWritten expected
    executeOn objectOptionInputSchema.Value inputQuery """{ "input": { "value": "3" } }"""
    |> ensureWritten expected
    executeOn objectOptionInputSchema.Value $"""{{ %s{field}(input: {{ value: null }}) }}""" "{}"
    |> ensureWritten expectedNull
    executeOn objectOptionInputSchema.Value inputQuery """{ "input": { "value": null } }"""
    |> ensureWritten expectedNull

[<Fact>]
let ``The default of a field of a scalar of objects must reach the parameter as the definition has it`` () =
    let expected = NameValueLookup.ofList [ "defaulted", upcast "Some 5" ]

    executeOn objectOptionInputSchema.Value "{ defaulted(input: {}) }" "{}"
    |> ensureData expected
    executeOn objectOptionInputSchema.Value "query Input($input: defaultedInput!) { defaulted(input: $input) }" """{ "input": {} }"""
    |> ensureData expected

let private objectOptionArgumentSchema =
    lazy
        createSchema [
            Define.Field (
                "value",
                StringType,
                "",
                [ Define.Input ("value", Nullable objectOptionType) ],
                fun ctx _ -> $"""%A{ctx.TryArg<obj> "value"}"""
            )
        ]

[<Fact>]
let ``An option that a scalar of objects gives to a nullable argument must reach the resolver as it is`` () =
    let expected = NameValueLookup.ofList [ "value", upcast "ValueSome (Some 3)" ]

    executeOn objectOptionArgumentSchema.Value """{ value(value: "3") }""" "{}"
    |> ensureData expected
    executeOn objectOptionArgumentSchema.Value "query Value($value: ObjectOption) { value(value: $value) }" """{ "value": "3" }"""
    |> ensureData expected
    executeOn objectOptionArgumentSchema.Value "{ value(value: null) }" "{}"
    |> ensureData (NameValueLookup.ofList [ "value", upcast "ValueNone" ])

/// The positions that have no option of the definition: items and fields that cannot be null, and parameters that are not options
let private nonOptionalSchema =
    lazy
        createSchema [
            writtenItemsField "items" (ListOf objectOptionType)
            writtenItemsField "valueItems" (ListOf objectValueOptionType)
            valueInputField<obj> "field" (Define.Input ("value", objectOptionType))
            valueInputField<obj> "valueField" (Define.Input ("value", objectValueOptionType))
            // The field cannot be null, while the parameter is an option, which holds the option of the scalar
            valueInputField<option<obj>> "optionField" (Define.Input ("value", objectOptionType))
            valueInputField<voption<obj>> "valueOptionField" (Define.Input ("value", objectValueOptionType))
            // The values of the scalar are options, and here its type says so
            valueInputField<option<obj>> "maybeField" (Define.Input ("value", maybeNumberType))
            valueInputField<voption<obj>> "maybeValueField" (Define.Input ("value", maybeNumberType))
            valueInputField<obj> "defaulted" (Define.Input ("value", Nullable objectOptionType, defaultValue = Some (box 5)))
            valueInputField<Skippable<obj>> "skippable" (Define.SkippableInput ("value", Nullable objectOptionType))
        ]

[<Theory>]
[<InlineData("items", "ObjectOption", "[Some 3]")>]
[<InlineData("valueItems", "ObjectValueOption", "[ValueSome 3]")>]
let ``A mandatory item of a literal list must be what the scalar of objects gives, as the item of a variable list is``
    (field : string)
    (scalar : string)
    (expected : string)
    =
    let query = $"query Items($values: [%s{scalar}!]!) {{ %s{field}(values: $values) }}"
    let itemQuery = $"query Item($value: %s{scalar}!) {{ %s{field}(values: [$value]) }}"
    let expected = NameValueLookup.ofList [ field, upcast expected ]

    executeOn nonOptionalSchema.Value $"""{{ %s{field}(values: ["3"]) }}""" "{}"
    |> ensureData expected
    executeOn nonOptionalSchema.Value $"""{{ %s{field}(values: "3") }}""" "{}"
    |> ensureData expected
    executeOn nonOptionalSchema.Value itemQuery """{ "value": "3" }"""
    |> ensureData expected
    executeOn nonOptionalSchema.Value query """{ "values": ["3"] }"""
    |> ensureData expected
    executeOn nonOptionalSchema.Value query """{ "values": "3" }"""
    |> ensureData expected

[<Theory>]
[<InlineData("field", "ObjectOption", "Some 3")>]
[<InlineData("valueField", "ObjectValueOption", "ValueSome 3")>]
[<InlineData("optionField", "ObjectOption", "Some (Some 3)")>]
[<InlineData("valueOptionField", "ObjectValueOption", "ValueSome (ValueSome 3)")>]
[<InlineData("maybeField", "MaybeNumber", "Some (Some 3)")>]
[<InlineData("maybeValueField", "MaybeNumber", "ValueSome (Some 3)")>]
let ``A mandatory field of an input object must give its parameter what the scalar gives``
    (field : string)
    (scalar : string)
    (expected : string)
    =
    let valueQuery = $"query Value($value: %s{scalar}!) {{ %s{field}(input: {{ value: $value }}) }}"
    let inputQuery = $"query Input($input: %s{field}Input!) {{ %s{field}(input: $input) }}"
    let expected = NameValueLookup.ofList [ field, upcast expected ]

    executeOn nonOptionalSchema.Value $"""{{ %s{field}(input: {{ value: "3" }}) }}""" "{}"
    |> ensureData expected
    executeOn nonOptionalSchema.Value valueQuery """{ "value": "3" }"""
    |> ensureData expected
    executeOn nonOptionalSchema.Value inputQuery """{ "input": { "value": "3" } }"""
    |> ensureData expected

[<Fact>]
let ``A nullable field with a default must give a parameter that is not an option what the scalar of objects gives`` () =
    let query = "query Input($input: defaultedInput!) { defaulted(input: $input) }"
    let given = NameValueLookup.ofList [ "defaulted", upcast "Some 3" ]
    let byDefault = NameValueLookup.ofList [ "defaulted", upcast "5" ]

    executeOn nonOptionalSchema.Value """{ defaulted(input: { value: "3" }) }""" "{}"
    |> ensureData given
    executeOn nonOptionalSchema.Value query """{ "input": { "value": "3" } }"""
    |> ensureData given
    executeOn nonOptionalSchema.Value "{ defaulted(input: {}) }" "{}"
    |> ensureData byDefault
    executeOn nonOptionalSchema.Value query """{ "input": {} }"""
    |> ensureData byDefault

[<Fact>]
let ``A skippable field must give a parameter that is not an option what the scalar of objects gives`` () =
    let query = "query Input($input: skippableInput!) { skippable(input: $input) }"
    let given = NameValueLookup.ofList [ "skippable", upcast "Include (Some 3)" ]
    let skipped = NameValueLookup.ofList [ "skippable", upcast "Skip" ]

    executeOn nonOptionalSchema.Value """{ skippable(input: { value: "3" }) }""" "{}"
    |> ensureData given
    executeOn nonOptionalSchema.Value "query Value($value: ObjectOption) { skippable(input: { value: $value }) }" """{ "value": "3" }"""
    |> ensureData given
    executeOn nonOptionalSchema.Value query """{ "input": { "value": "3" } }"""
    |> ensureData given
    executeOn nonOptionalSchema.Value "{ skippable(input: { value: null }) }" "{}"
    |> ensureData skipped
    executeOn nonOptionalSchema.Value "{ skippable(input: {}) }" "{}"
    |> ensureData skipped
