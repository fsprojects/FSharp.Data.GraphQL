// The MIT License (MIT)
// Copyright (c) 2016 Bazinga Technologies Inc

[<AutoOpen>]
module internal FSharp.Data.GraphQL.Values

open System
open System.Collections
open System.Collections.Generic
open System.Collections.Immutable
open System.Diagnostics
open System.Linq
open System.Reflection
open System.Text.Json
open FsToolkit.ErrorHandling

open FSharp.Data.GraphQL.Ast
open FSharp.Data.GraphQL.Types
open FSharp.Data.GraphQL.Types.Patterns
open FSharp.Data.GraphQL.Validation

/// <summary>
/// The value that a type has for nothing: <see cref="ValueNone"/> for a value option, the default for another value type,
/// and <see langword="null"/> for an option, whose <see cref="None"/> is <see langword="null"/>, and for any other
/// reference type.
/// </summary>
let private wrapOptionalNone (outputType : Type) (inputType : Type) =
    if inputType.Name <> outputType.Name then
        if ReflectionHelper.isValueOptionType outputType then
            (ReflectionHelper.valueOptionOfType outputType.GenericTypeArguments[0]).None
        elif outputType.IsValueType then
            Activator.CreateInstance (outputType)
        else
            null
    else
        null

/// <summary>
/// Tells whether one of two different options of the same kind holds the other, such as <c>option&lt;option&lt;int&gt;&gt;</c>
/// and <c>option&lt;int&gt;</c>. An option of a text does not hold an option of a number, and an option of objects does not hold
/// an option of a number either: the value of one is not changed to be the value of the other.
/// </summary>
let private holdsOther (inputType : Type) (outputType : Type) =
    not (Type.(=) (inputType, outputType))
    && ((ReflectionHelper.isOptionType inputType && ReflectionHelper.isOptionType outputType)
        || (ReflectionHelper.isValueOptionType inputType && ReflectionHelper.isValueOptionType outputType))
    && (Type.(=) (outputType.GenericTypeArguments[0], inputType) || Type.(=) (inputType.GenericTypeArguments[0], outputType))

/// <summary>
/// Puts a value into the option that the output type has for it, takes it out of the option it is in, or changes one kind of
/// option into the other, so that the value can be passed to what expects the output type.
/// </summary>
/// <remarks>
/// The type of the value and the output type are known at run time only, so either of them may be <c>'T</c>, <c>option&lt;'T&gt;</c>
/// or <c>voption&lt;'T&gt;</c>. A value that differs from the output type in more than the option is returned as it is.
/// </remarks>
let normalizeOptional (outputType : Type) value =
    match value with
    // Nothing for any output type. None is here as well, since it is null at run time, so an option below is always Some
    | null -> wrapOptionalNone outputType typeof<obj>
    | value ->
        let inputType = value.GetType ()
        // The name of a generic type does not have its arguments, so two options of any items have the same name, and there is
        // nothing to add or to take off, unless one holds the other. The type of a scalar may be an option, so the option of its
        // nullable definition is an option of an option: the value is put into it, or taken out of it when it is not nullable
        if inputType.Name <> outputType.Name || holdsOther inputType outputType then
            // The 'T of the output type, which only an option or a value option uses below
            let expectedOutputType = outputType.GenericTypeArguments.FirstOrDefault ()
            // 'T -> option<'T>: 3 -> Some 3, and Some 3 -> Some (Some 3) for an option that a scalar gives. An option of the other
            // kind is not a plain value to put into one, though it is a value of the type obj as well: it is changed into the
            // option of this kind by the conversions below. It is put into one only when it is of the very type that the output
            // holds, as the values of a scalar of an option type are: ValueSome 3 -> Some (ValueSome 3)
            if
                ReflectionHelper.isOptionType outputType
                && expectedOutputType.IsAssignableFrom inputType
                && (Type.(=) (expectedOutputType, inputType)
                    || not (ReflectionHelper.isValueOptionType inputType))
            then
                (ReflectionHelper.optionOfType expectedOutputType).Some value
            // 'T -> voption<'T>: 3 -> ValueSome 3. An option is wrapped into a value option in the same cases only
            elif
                ReflectionHelper.isValueOptionType outputType
                && expectedOutputType.IsAssignableFrom inputType
                && (Type.(=) (expectedOutputType, inputType)
                    || not (ReflectionHelper.isOptionType inputType))
            then
                (ReflectionHelper.valueOptionOfType expectedOutputType).Some value
            else
                // The 'T of the type of the value, which only an option or a value option uses below
                let actualInputType = inputType.GenericTypeArguments.FirstOrDefault ()
                // option<'T> -> 'T: Some 3 -> 3, and Some (Some 3) -> Some 3 for an option that a scalar gives
                if
                    ReflectionHelper.isOptionType inputType
                    && outputType.IsAssignableFrom actualInputType
                then
                    (ReflectionHelper.optionOfType actualInputType).GetValue value
                // voption<'T> -> 'T: ValueSome 3 -> 3, ValueNone -> null. ValueNone is a structure, so it is not null when boxed
                elif
                    ReflectionHelper.isValueOptionType inputType
                    && outputType.IsAssignableFrom actualInputType
                then
                    let actual = ReflectionHelper.valueOptionOfType actualInputType
                    if value = actual.None then null else actual.GetValue value
                // option<'T> -> voption<'T>: Some 3 -> ValueSome 3. A variable holds the items of its nullable list as options,
                // while the list of the definition that they are copied into may have value options for items
                elif
                    ReflectionHelper.isOptionType inputType
                    && ReflectionHelper.isValueOptionType outputType
                    && expectedOutputType.IsAssignableFrom actualInputType
                then
                    let actual = ReflectionHelper.optionOfType actualInputType
                    (ReflectionHelper.valueOptionOfType expectedOutputType).Some (actual.GetValue value)
                // voption<'T> -> option<'T>: ValueSome 3 -> Some 3, ValueNone -> None, which is null. A default value may be
                // a value option, while the parameter that gets it is an option
                elif
                    ReflectionHelper.isValueOptionType inputType
                    && ReflectionHelper.isOptionType outputType
                    && expectedOutputType.IsAssignableFrom actualInputType
                then
                    let actual = ReflectionHelper.valueOptionOfType actualInputType
                    if value = actual.None then
                        null
                    else
                        (ReflectionHelper.optionOfType expectedOutputType).Some (actual.GetValue value)
                // The types do not differ in the option, such as int and string
                else
                    value
        // The same type, or options of the same kind: there is nothing to add or to take off
        else
            value

/// Creates the function that builds a collection of the type of a GraphQL list from its coerced items. A list of a type
/// that no collection can be built for is rejected when the schema is created, instead of failing every request that has it.
let private createListCollection (listDef : InputDef) (itemType : Type) : obj -> obj =
    ReflectionHelper.tryCreateCollectionFactory listDef.Type itemType
    |> ValueOption.defaultWith (fun () ->
        let message =
            $"List '%s{string listDef}' refers to type '%O{listDef.Type}', but no collection of this type can be built from items of type '%O{itemType}'"
        raise (InvalidInputTypeException (message, ImmutableHashSet.Empty))
    )

/// Builds a collection, and returns the reason it cannot be built instead of throwing when the collection type refuses
/// the items, as a dictionary does a repeated key. Reflection reports the failure of a constructor, a builder or
/// an Add method as a TargetInvocationException, which says nothing of what has failed.
let private tryBuild (create : obj -> obj) (items : obj) : Result<obj, string> =
    try
        Ok (create items)
    with :? TargetInvocationException as error ->
        Error (
            match error.InnerException with
            | null -> error.Message
            | inner -> inner.Message
        )

/// The message about a list whose collection type refuses its items, with the reason the type gives.
let private describeCollectionFailure (reason : string) = $"The items of the list cannot be collected: %s{reason}"

/// The message about a null for a field of an input object that must have a value.
let private describeNullField (fieldName : string) (fieldDef : InputDef) =
    $"Non-nullable field '%s{fieldName}' expected value of type '%s{string fieldDef}', but got 'null'."

/// Creates the error of a value that cannot be coerced. The function that coerces the value does not know where it is used,
/// so those that call the function add the source and the path.
let private createCoercionError (message : string) : IGQLError list = [
    {
        CoercionError.InputSource = Unknown
        CoercionError.Message = message
        CoercionError.ErrorKind = InputCoercion
        CoercionError.Path = []
        CoercionError.FieldErrorDetails = ValueNone
    }
]

/// Gives an error to the result of a scalar that refuses a value without saying why. A request fails only when there are errors
/// to report, so without one the resolver would run as if the value had not been given
let private explainRefusal (scalarDef : ScalarDef) (result : Result<obj, IGQLError list>) =
    match result with
    | Error [] -> Error (createCoercionError $"Value cannot be coerced to scalar type '%s{scalarDef.Name}'.")
    | result -> result

/// <summary>
/// Adds the path to what holds a value, such as the index of an item of a list, to the errors of that value.
/// </summary>
/// <remarks>
/// The function that coerces a value is compiled once for all the places that its type is used in, so its errors have
/// the path inside the value only, and everything that holds the value adds its own part. The error of a scalar is only
/// a message, so it is wrapped into an error that can have a path.
/// </remarks>
let private nestErrors (path : FieldPath) (fieldErrorDetails : ObjectFieldErrorDetails voption) (errors : IGQLError list) : IGQLError list =
    errors
    |> List.map (fun error ->
        let error : IInputSourceError =
            match error with
            | :? IInputSourceError as error -> error
            | scalarError -> {
                CoercionErrorWrapper.InputSource = Unknown
                InnerError = scalarError
                ErrorKind = InputCoercion
                Path = []
                FieldErrorDetails = ValueNone
              }
        // An error about a part of the value is not about the field that has the value
        if error.Path.IsEmpty then
            error.FieldErrorDetails <-
                error.FieldErrorDetails
                |> ValueOption.orElse fieldErrorDetails
        error.Path <- [ yield! error.Path; yield! path ]
        error :> IGQLError
    )

/// Adds the index of an item of a list to the errors of the item. It takes the result and not the errors, as an item without
/// errors needs no path.
let private nestItemErrors (index : int) (item : Result<obj, IGQLError list>) : Result<obj, IGQLError list> =
    item
    |> Result.mapError (fun errors -> nestErrors [ box index ] ValueNone errors)

/// Builds a collection, and gives an error with the reason when the collection type refuses the items.
let private collectItems (create : obj -> obj) (items : obj) : Result<obj, IGQLError list> =
    tryBuild create items
    |> Result.mapError (describeCollectionFailure >> createCoercionError)

/// The definition of the items of a list definition, which a nullable definition may wrap.
let private tryGetListItemDef (typeDef : InputDef) : voption<InputDef> =
    match typeDef with
    | Nullable (List (Input itemDef))
    | List (Input itemDef) -> ValueSome itemDef
    | _ -> ValueNone

/// The type of the items of the collection that a definition gives: that of the items of a list, or else that of the
/// collection type of the definition, as a scalar of a collection type has no definition of its items.
let private tryGetCollectionItemType (typeDef : InputDef) : voption<Type> =
    match tryGetListItemDef typeDef with
    | ValueSome itemDef -> ValueSome itemDef.Type
    | ValueNone -> ReflectionHelper.getItemTypes (ReflectionHelper.unwrapOptions typeDef.Type) |> Seq.vtryHead

/// <summary>
/// The items of a value of a variable that is a list.
/// </summary>
/// <remarks>
/// A variable has the lists of its type as F# lists, and a field of an input object variable has the collection type of its
/// definition, so no other collection is a list, though it enumerates items: a text enumerates its characters, and a scalar
/// may have a collection for its values. The type that the variable is declared with is not known where it is read, so the type
/// of the value tells. Only a scalar whose values have the collection type of the definition itself cannot be told from a list.
/// </remarks>
[<return : Struct>]
let private (|ListItems|_|) (collectionType : Type) (value : obj) : voption<IEnumerable> =
    match value with
    | :? IEnumerable as items when
        ReflectionHelper.isListType (items.GetType ())
        || collectionType.IsInstanceOfType items
        ->
        ValueSome items
    | _ -> ValueNone

/// <summary>
/// Creates the function that converts a coerced value into the type of the items of a list, such as an option, which the value
/// is wrapped into.
/// </summary>
/// <remarks>
/// A value that cannot be an item is an error. Validation compares the type of a variable with the type of an argument only,
/// so a variable inside a literal may have a <see langword="null"/> for a list of non-null items, or a value of another type.
/// </remarks>
let private createItemNormalizer (itemDef : InputDef) : obj -> Result<obj, IGQLError list> =
    let itemType = itemDef.Type
    // Only the GraphQL definition tells whether a null item is allowed. An option as the .NET type of the items does not allow it:
    // the values of a mandatory custom scalar may be options themselves
    let isNullable = itemDef :? NullableDef
    fun value ->
        let item =
            match value with
            // The default of a value type is a value of its own, such as 0
            | null when not isNullable -> null
            | value -> normalizeOptional itemType value
        match item with
        | null when isNullable -> Ok null
        | null -> Error (createCoercionError $"Non-nullable list item expected value of type '%s{string itemDef}', but got 'null'.")
        | item when itemType.IsInstanceOfType item -> Ok item
        | _ -> Error (createCoercionError $"List item expected value of type '%s{string itemDef}', but got a value of another type.")

/// <summary>
/// Creates the function that checks whether a collection has items of exactly the type given, which need no conversion.
/// </summary>
/// <remarks>
/// A cast is not enough of a check when other types derive from the type of the items, since
/// <see cref="T:System.Collections.Generic.IEnumerable`1"/> is covariant: a list of options is a sequence of objects as well,
/// though each of its objects still has to be unwrapped.
/// </remarks>
let private createItemTypeCheck (itemType : Type) : IEnumerable -> bool =
    let itemsType = ReflectionHelper.getItemsType itemType
    // An array type is sealed, but arrays are covariant too
    let isCastEnough = itemType.IsSealed && not itemType.IsArray
    // A variable holds every list as an F# list, which has items of one type only, so its interfaces need not be searched
    let listType = typedefof<_ list>.MakeGenericType itemType
    fun items ->
        itemsType.IsInstanceOfType items
        && (isCastEnough
            || Type.(=) (items.GetType (), listType)
            || ReflectionHelper.getItemTypes (items.GetType ())
               |> Seq.exists (fun ownItemType -> Type.(=) (ownItemType, itemType)))

/// <summary>
/// Creates the function that converts a list that a variable holds into the collection type of a list definition,
/// which the function given builds from items of the type that the definition has for them.
/// </summary>
/// <remarks>
/// A variable is coerced once, by the type that the query declares for it, and may then be passed to arguments whose
/// definitions have different collection types. The declared type, such as <c>[[Int]]</c>, names none of them, so every list
/// of the variable is an F# list, and every item that may be <see langword="null"/> is an option. The definition of the argument
/// may have, for example, arrays of value options instead: each nested list is converted into the collection type of its own
/// definition, down to the innermost one, and each option is turned into the one of the definition. The items are converted
/// one by one only when they are not of the type of the definition already.
/// </remarks>
let rec private createListConverter
    (collectionType : Type)
    (create : obj -> obj)
    (itemDef : InputDef)
    : IEnumerable -> Result<obj, IGQLError list> =
    let hasItemsOfDefinition = createItemTypeCheck itemDef.Type
    let convertItem = createItemConverter itemDef
    let buildCollection (items : ICollection) =
        items |> ReflectionHelper.createItemArray itemDef.Type |> collectItems create
    fun items ->
        if not (hasItemsOfDefinition items) then
            items
            |> Seq.cast<obj>
            |> Seq.mapi (fun index item -> convertItem item |> nestItemErrors index)
            |> collectSeqValues
            |> Result.bind buildCollection
        elif collectionType.IsInstanceOfType items then
            Ok (items :> obj)
        else
            collectItems create items

/// Creates the function that converts an item of a list that a variable holds into the type that the definition of the list
/// the variable is passed to has for its items.
and private createItemConverter (itemDef : InputDef) : obj -> Result<obj, IGQLError list> =
    let toItem = createItemNormalizer itemDef
    let convertList = voption {
        // Only an item that is a list by its definition is converted, so a collection of its own items is not converted forever
        let! nestedItemDef = tryGetListItemDef itemDef
        let collectionType = ReflectionHelper.unwrapOptions itemDef.Type
        let! create = ReflectionHelper.tryCreateCollectionFactory collectionType nestedItemDef.Type
        return struct (collectionType, createListConverter collectionType create nestedItemDef)
    }
    match convertList with
    | ValueNone -> toItem
    | ValueSome struct (collectionType, convertList) ->
        fun item ->
            match Helpers.unwrap item with
            | ListItems collectionType items -> convertList items |> Result.bind toItem
            | item -> toItem item

/// Creates the function that copies the collection a GraphQL list field builds into the collection type
/// of the constructor parameter that the field is bound to, when the parameter has another collection type.
/// The value of a field that is an option is taken out of the option, which the parameter gets wrapped into again afterwards,
/// unless the parameter takes the value as it is.
let private createCollectionConverter (fieldDef : InputDef) (parameterType : Type) : obj -> obj =
    // The type of the value of the parameter, which a skippable parameter holds
    let valueType =
        if ReflectionHelper.isSkippableType parameterType then
            parameterType.GenericTypeArguments[0]
        else
            parameterType
    let targetType = ReflectionHelper.unwrapOptions valueType
    if targetType.IsAssignableFrom (ReflectionHelper.unwrapOptions fieldDef.Type) then
        // The default value of an optional field is an option of the type of the field, which a parameter that is an option
        // of another type, such as an interface that the collection implements, does not take as it is. What the parameter
        // takes is left alone: a value of a scalar of an option type, such as Some None, would lose its outer option
        if ReflectionHelper.isTypeOptional fieldDef.Type then
            fun value -> if valueType.IsInstanceOfType value then value else Helpers.unwrap value
        else
            id
    else
        tryGetCollectionItemType fieldDef
        |> ValueOption.bind (ReflectionHelper.tryCreateCollectionFactory targetType)
        |> ValueOption.map (fun create ->
            fun value ->
                // The default value of a nullable list is an option, which the parameter gets wrapped again afterwards
                match Helpers.unwrap value with
                | :? IEnumerable as items when not (targetType.IsInstanceOfType items) -> create items
                | value -> value
        )
        |> ValueOption.defaultValue id

/// Tries to convert type defined in AST into one of the type defs known in schema.
let inline tryConvertAst schema ast =
    let rec convert isNullable (schema : ISchema) (ast : InputType) : TypeDef voption =
        match ast with
        | NamedType name ->
            schema.TryFindType name
            |> ValueOption.map (fun namedDef ->
                if isNullable then
                    upcast namedDef.MakeNullable ()
                else
                    upcast namedDef
            )
        | ListType inner ->
            convert true schema inner
            |> ValueOption.map (fun i ->
                if isNullable then
                    upcast i.MakeList().MakeNullable ()
                else
                    upcast i.MakeList ())
        | NonNullType inner -> convert false schema inner

    convert true schema ast

let rec internal compileByType
    (originalInputDef : InputDef, inputDef : InputDef)
    (getInputContext : InputExecutionContextProvider)
    : ExecuteInput =
    match inputDef with

    | Scalar scalarDef -> variableOrElse (InlineConstant >> scalarDef.CoerceInput >> explainRefusal scalarDef)
    | InputCustom customDef -> fun inputContext value variables -> customDef.CoerceInput inputContext (InlineConstant value) variables
    | InputObject objDef ->
        let objType = objDef.Type
        let ctor = ReflectionHelper.matchConstructor objType (objDef.Fields |> Array.map _.Name)

        let parametersMap =
            let typeMismatchParameters = HashSet ()
            let skippableMismatchParameters = HashSet ()
            let nullableMismatchParameters = HashSet ()
            let missingParameters = HashSet ()

            let allParameters =
                ctor.GetParameters ()
                |> Array.fold
                    (fun (allParameters : _ ResizeArray) param ->
                        match
                            objDef.Fields
                            // TODO: Improve parameter name matching logic
                            |> Array.tryFind (fun field -> String.Equals (field.Name, param.Name, StringComparison.InvariantCultureIgnoreCase))
                        with
                        | Some field ->
                            let isParameterSkippable = ReflectionHelper.isParameterSkippable param
                            match field.TypeDef with
                            | Nullable _ when field.IsSkippable <> isParameterSkippable -> skippableMismatchParameters.Add param.Name |> ignore
                            | Nullable _ when
                                not (isParameterSkippable)
                                && ReflectionHelper.isPrameterMandatory param
                                // The default is for an omitted field only, and a collection that is a structure has no value for a null:
                                // its own default, such as that of an immutable array, cannot even be enumerated
                                && (field.DefaultValue.IsNone
                                    || (param.ParameterType.IsValueType
                                        && (tryGetListItemDef field.TypeDef).IsSome))
                                ->
                                nullableMismatchParameters.Add param.Name |> ignore
                            | inputDef ->
                                let inputType, paramType =
                                    if isParameterSkippable then
                                        inputDef.Type, param.ParameterType.GenericTypeArguments[0]
                                    else
                                        inputDef.Type, param.ParameterType
                                if ReflectionHelper.isAssignableWithUnwrap (tryGetCollectionItemType inputDef) inputType paramType then
                                    allParameters.Add (struct (ValueSome field, param, createCollectionConverter inputDef paramType))
                                else
                                    let expectedType = inputDef.Type.ToString ()
                                    let actualType = paramType.ToString ()
                                    typeMismatchParameters.Add (struct (param.Name, expectedType, actualType))
                                    |> ignore
                        | None ->
                            if
                                ReflectionHelper.isParameterSkippable param
                                || ReflectionHelper.isParameterOptional param
                            then
                                allParameters.Add <| struct (ValueNone, param, id)
                            else
                                missingParameters.Add param.Name |> ignore
                        allParameters)
                    (ResizeArray ())
                |> ImmutableArray.CreateRange

            let exceptions : exn list = [
                if missingParameters.Any () then
                    let message =
                        let ``params`` = String.Join ("', '", missingParameters)
                        $"Input object '%s{objDef.Name}' refers to type '%O{objType}', but mandatory constructor parameters '%s{``params``}' don't match any of the defined GraphQL input fields"
                    InvalidInputTypeException (message, missingParameters.ToImmutableHashSet ())
                if nullableMismatchParameters.Any () then
                    let message =
                        let ``params`` = String.Join ("', '", nullableMismatchParameters)
                        $"Input object %s{objDef.Name} refers to type '%O{objType}', but constructor parameters for optional GraphQL fields '%s{``params``}' are not optional"
                    InvalidInputTypeException (message, nullableMismatchParameters.ToImmutableHashSet ())
                if skippableMismatchParameters.Any () then
                    let message =
                        let ``params`` = String.Join ("', '", skippableMismatchParameters)
                        $"Input object %s{objDef.Name} refers to type '%O{objType}', but skippable '%s{``params``}' GraphQL fields and constructor parameters do not match"
                    InvalidInputTypeException (message, skippableMismatchParameters.ToImmutableHashSet ())
                if typeMismatchParameters.Any () then

                    let typeMismatchParameterNames = HashSet ()

                    let details = 
                        typeMismatchParameters 
                        |> Seq.map (fun struct (name, expected, actual) ->
                            typeMismatchParameterNames.Add name |> ignore
                            $"Parameter '%s{name}': expected '%s{expected}', got %s{actual}")
                        |> String.concat "; "

                    let message =
                        let ``params`` = String.Join ("', '", typeMismatchParameters)
                        $"Input object %s{objDef.Name} refers to type '%O{objType}', but GraphQL fields '%s{``params``}' have different types than constructor parameters: {details}"
                    InvalidInputTypeException (message, typeMismatchParameterNames.ToImmutableHashSet ())
            ]
            match exceptions with
            | [] -> ()
            | [ ex ] -> raise ex
            | _ -> raise (AggregateException ($"Invalid input object '%O{objType}'", exceptions))

            allParameters

        /// Gives the errors of a field their place in the object. It takes the result and not the errors, as a field without
        /// errors needs no place
        let attachFieldErrorExtensions (field : InputFieldDef) (value : Result<obj, IGQLError list>) =
            value
            |> Result.mapError (fun errors ->
                nestErrors [ box field.Name ] (ValueSome { ObjectDef = originalInputDef; FieldDef = ValueSome field }) errors
            )

        /// Finds the literal that an input object has for a field. A variable that the request omits is not a value, so the field is
        /// as if it was not written, and has its default value, as an argument does
        let tryFindFieldLiteral (variables : IReadOnlyDictionary<string, obj>) (field : InputFieldDef) props =
            match Map.vtryFind field.Name props with
            | ValueSome (VariableName variableName) when not (variables.ContainsKey variableName) -> ValueNone
            | literal -> literal

        /// <summary>
        /// Coerces the value that a literal input object has for a field, and rejects a null for a mandatory field.
        /// </summary>
        /// <remarks>
        /// As the specification says, validation accepts a nullable variable for a mandatory field that has a default value, such as
        /// <c>$limit: Int</c> in <c>limits(input: { limit: $limit })</c>. So a request can send a null for the field, and that null is
        /// rejected here. The default value does not replace it, as a default value is only for a field that has no value.
        /// </remarks>
        let coerceFieldLiteral getInputContext (field : InputFieldDef) literal variables =
            match field.ExecuteInput getInputContext literal variables with
            // Only the GraphQL definition tells whether a null is allowed. An option as the .NET type of the field does not allow it:
            // the values of a mandatory custom scalar may be options themselves
            | Ok null when not (field.TypeDef :? NullableDef) ->
                Error (createCoercionError (describeNullField field.Name field.TypeDef))
            | result -> result

        /// Creates the argument for the constructor parameter from the coerced value of its field, which is of the type of the field
        let createArgument (field : InputFieldDef) (param : ParameterInfo) convertCollection (value : Result<obj, IGQLError list>) =
            value
            // The collection type of the parameter may refuse the items of the list that the field has built
            |> Result.bind (collectItems convertCollection)
            |> Result.map (fun value ->
                if field.IsSkippable then
                    let innerType = param.ParameterType.GenericTypeArguments[0]
                    // The field is in the request, so only a coercion to `null` means that there is no value:
                    // `0`, `false` and an empty `Guid` are values as well
                    if not (ReflectionHelper.isTypeOptional innerType) && value = null then
                        Activator.CreateInstance param.ParameterType
                    else
                        let ``include``, _ = ReflectionHelper.ofSkippable param.ParameterType
                        normalizeOptional innerType value |> ``include``
                else
                    normalizeOptional param.ParameterType value
            )
            |> attachFieldErrorExtensions field

        let mapInputObjectError (err : IGQLError) : IGQLError = {
            InputSource = Unknown
            InnerError = err
            ErrorKind = InputObjectValidation
            Path = []
            FieldErrorDetails = ValueSome { ObjectDef = originalInputDef; FieldDef = ValueNone }
        }

        fun getInputContext value variables ->
#if DEBUG
            let objDef = objDef
#endif
            match value with
            | ObjectValue props -> result {
                let argResults =
                    parametersMap
                    |> Seq.map (fun struct (field, param, convertCollection) ->
                        match field with
                        | ValueSome field ->
                            match tryFindFieldLiteral variables field props with
                            | ValueNone when field.IsSkippable -> Ok (Activator.CreateInstance param.ParameterType)
                            | ValueNone ->
                                match field.DefaultValue with
                                | ValueSome defaultValue -> createArgument field param convertCollection (Ok defaultValue)
                                // A nullable field may be left out of a literal, or have a variable that the request omits. It has
                                // no value then, and no default value either, so its parameter gets none
                                | ValueNone when (field.TypeDef :? NullableDef) ->
                                    Ok (wrapOptionalNone param.ParameterType field.TypeDef.Type)
                                // Validation requires a mandatory field in a literal, so its variable is omitted
                                | ValueNone ->
                                    Error (createCoercionError (describeNullField field.Name field.TypeDef))
                                    |> attachFieldErrorExtensions field
                            | ValueSome prop ->
                                let value = coerceFieldLiteral getInputContext field prop variables
                                createArgument field param convertCollection value
                        | ValueNone -> Ok (wrapOptionalNone param.ParameterType typeof<obj>)
                    )

                let! args = argResults |> splitSeqErrorsListOnce

                let instance = ctor.Invoke args
                do!
                    objDef.Validator instance
                    |> ValidationResult.mapErrors mapInputObjectError
                return instance
              }
            | VariableName variableName -> result {
                match variables.TryGetValue variableName with
                | true, found ->
                    match found with
                    | :? IReadOnlyDictionary<string, obj> as objectFields ->

                        let argResults =
                            parametersMap
                            |> Seq.map (fun struct (field, param, convertCollection) ->
                                match field with
                                | ValueSome field when field.IsSkippable && not (objectFields.ContainsKey field.Name) ->
                                    Ok (Activator.CreateInstance param.ParameterType)
                                | ValueSome field ->
                                    let value = field.ExecuteInput getInputContext (VariableName field.Name) objectFields
                                    createArgument field param convertCollection value
                                | ValueNone -> Ok (wrapOptionalNone param.ParameterType typeof<obj>)
                            )

                        let! args = argResults |> splitSeqErrorsListOnce

                        let instance = ctor.Invoke args
                        do!
                            objDef.Validator instance
                            |> ValidationResult.mapErrors mapInputObjectError
                        return instance
                    | null -> return null
                    // The default value of a nullable field is an option or a value option
                    | _ when Type.(=) (ReflectionHelper.unwrapOptions (found.GetType ()), objType) -> return found
                    | _ ->
                        Debugger.Break ()
                        return! Error (createCoercionError $"A variable '$%s{variableName}' is not an object")
                | false, _ -> return null
              }
            | _ -> Ok null

    | List (Input innerDef) ->
        let itemType = innerDef.Type
        let createCollection = createListCollection inputDef itemType
        // The collection type of the list may refuse its items
        let buildCollection (items : ICollection) =
            items |> ReflectionHelper.createItemArray itemType |> collectItems createCollection
        // A variable is coerced by its own type, so its list is converted into the collection type of this one
        let collectionType = inputDef.Type
        let convertVariable = createListConverter collectionType createCollection innerDef
        let coerceValue = compileByType (innerDef, innerDef) getInputContext
        let toItem = createItemNormalizer innerDef
        let coerceItem getInputContext variables index value =
            coerceValue getInputContext value variables
            |> Result.bind toItem
            |> nestItemErrors index

        fun getInputContext value variables ->
            match value with
            | ListValue list ->
                list
                |> Seq.mapi (coerceItem getInputContext variables)
                |> collectSeqValues
                |> Result.bind buildCollection
            | VariableName variableName ->
                match variables.TryGetValue variableName with
                | true, found ->
                    // The default value of a nullable field is an option or a value option
                    match Helpers.unwrap found with
                    | null -> Ok null
                    | ListItems collectionType items -> convertVariable items
                    | _ -> Error (createCoercionError $"A variable '$%s{variableName}' is not a list")
                // The request omits the variable, which has no entry then
                | false, _ -> Ok null
            // Null is no list at all rather than a list with a null item
            | NullValue -> Ok null
            | _ -> result {
                // try to construct a list from single element
                let! single = coerceValue getInputContext value variables |> nestItemErrors 0

                // The item is wrapped even if its type coerces the value to null, and an item of a list of nullable items is an
                // option, just like the items of a list literal above
                return! buildCollection [| normalizeOptional itemType single |]
              }

    | Nullable (Input innerDef) ->
        let inner = compileByType (inputDef, innerDef) getInputContext
        fun getInputContext value variables ->
            match value with
            | NullValue -> Ok null
            | _ -> inner getInputContext value variables

    | Enum enumDef ->
        fun _ value variables ->
            match value with
            | VariableName variableName ->
                match variables.TryGetValue variableName with
                | true, var -> Ok var
                // The request omits the variable, which has no entry then
                | false, _ -> Ok null
            | _ -> result {
                let! coerced = coerceEnumInput value

                match coerced with
                | null -> return null
                | s ->
                    return
                        enumDef.Options
                        |> Seq.tryFind (fun v -> v.Name = s)
                        |> Option.map (fun x -> x.Value :?> _)
                        |> Option.defaultWith (fun () -> ReflectionHelper.parseUnion enumDef.Type s)
              }
    | _ ->
        Debug.Fail "Unexpected InputDef"
        failwithf $"Unexpected value of inputDef: {inputDef}"

type CoerceVariableContext = {
    IsNullable : bool
    InputObjectPath : FieldPath
    ObjectFieldErrorDetails : ObjectFieldErrorDetails voption
    OriginalTypeDef : InputDef
    TypeDef : InputDef
    VarDef : VarDef
    Input : JsonElement
}

type CoerceVariableInputContext = {
    InputObjectPath : FieldPath
    OriginalObjectDef : InputDef
    ObjectDef : InputObjectDef
    VarDef : VarDef
    Input : JsonElement
}

/// Creates the function that wraps an item of a nullable list into the option, or into the value option, that the
/// definition of the list has for its items. The functions that make the wrappers are looked up once for a list, not for each item.
let private createNullableItemWrapper (itemType : Type) : obj -> obj =
    let wrapper =
        let valueType = itemType.GenericTypeArguments[0]
        if ReflectionHelper.isValueOptionType itemType then
            ReflectionHelper.valueOptionOfType valueType
        else
            ReflectionHelper.optionOfType valueType
    fun item -> if item = null then wrapper.None else wrapper.Some item

/// The value of a field that the JSON object of a variable does not have.
let private nullElement = JsonDocument.Parse("null").RootElement

let rec internal coerceVariableValue (ctx : CoerceVariableContext, inputContext : InputExecutionContextProvider) : Result<obj, IGQLError list> =

    //let {
    //        IsNullable = isNullable
    //        InputObjectPath = inputObjectPath
    //        ObjectFieldErrorDetails = objectFieldErrorDetails
    //        OriginalTypeDef = originalTypeDef
    //        TypeDef = typeDef
    //        VarDef = varDef
    //        Input = input
    //    } =
    //    ctx

    let createVariableCoercionError message =
        Error [
            {
                CoercionError.InputSource = InputSource.Variable ctx.VarDef
                CoercionError.Message = message
                CoercionError.ErrorKind = InputCoercion
                CoercionError.Path = ctx.InputObjectPath
                CoercionError.FieldErrorDetails = ctx.ObjectFieldErrorDetails
            }
            :> IGQLError
        ]

    let createNullError typeDef =
        let message =
            match ctx.ObjectFieldErrorDetails with
            | ValueSome details -> describeNullField details.FieldDef.Value.Name typeDef
            | ValueNone -> $"Non-nullable variable '$%s{ctx.VarDef.Name}' expected value of type '%s{string typeDef}', but got 'null'."
        createVariableCoercionError message

    let mapInputError varDef inputObjectPath (objectFieldErrorDetails : ObjectFieldErrorDetails voption) (err : IGQLError) : IGQLError = {
        InnerError = err
        ErrorKind = InputCoercion
        InputSource = InputSource.Variable varDef
        Path = inputObjectPath
        FieldErrorDetails = objectFieldErrorDetails
    }

    match ctx.TypeDef with
    | Scalar scalarDef ->
        if ctx.Input.ValueKind = JsonValueKind.Null then
            createNullError ctx.OriginalTypeDef
        else
            let result =
                scalarDef.CoerceInput (InputParameterValue.Variable ctx.Input)
                |> explainRefusal scalarDef
            match result with
            | Ok null when ctx.IsNullable -> Ok null
            // TODO: Capture position in the JSON document
            | Ok null -> createNullError ctx.OriginalTypeDef
            | Ok value when not ctx.IsNullable ->
                let ``type`` = value.GetType ()
                if
                    ``type``.IsValueType
                    && ReflectionHelper.isValueOptionType ``type``
                    && value = Activator.CreateInstance ``type``
                then
                    createNullError ctx.OriginalTypeDef
                else
                    Ok value
            | result ->
                result
                |> Result.mapError (List.map (mapInputError ctx.VarDef ctx.InputObjectPath ctx.ObjectFieldErrorDetails))
    | Nullable (InputObject innerdef) ->
        if ctx.Input.ValueKind = JsonValueKind.Null then
            Ok null
        else
            let ctx' = {
                ctx with
                    IsNullable = true
                    ObjectFieldErrorDetails = ValueNone
                    OriginalTypeDef = ctx.TypeDef
                    TypeDef = innerdef :> InputDef
            }
            coerceVariableValue(ctx', inputContext)
    | Nullable (Input innerDef) ->
        if ctx.Input.ValueKind = JsonValueKind.Null then
            Ok null
        else
            let ctx' = {
                ctx with
                    IsNullable = true
                    ObjectFieldErrorDetails = ValueNone
                    OriginalTypeDef = ctx.TypeDef
                    TypeDef = innerDef
            }
            coerceVariableValue(ctx', inputContext)
    | List (Input innerDef) ->
        match ctx.Input with
        | _ when ctx.Input.ValueKind = JsonValueKind.Null && ctx.IsNullable -> Ok null
        | _ when ctx.Input.ValueKind = JsonValueKind.Null -> createNullError ctx.TypeDef
        | _ -> result {
            let areItemsNullable =
                match innerDef with
                | Nullable _ -> true
                | _ -> false

            let wrapItem =
                if areItemsNullable then
                    createNullableItemWrapper innerDef.Type
                else
                    id
            let createItemArray (items : ICollection) = ReflectionHelper.createItemArray innerDef.Type items

            let! items =
                if ctx.Input.ValueKind = JsonValueKind.Array then
                    ctx.Input.EnumerateArray ()
                    |> Seq.mapi (fun i elem ->
                        let ctx' = {
                            ctx with
                                IsNullable = areItemsNullable
                                InputObjectPath = (box i) :: ctx.InputObjectPath
                                ObjectFieldErrorDetails = ValueNone
                                TypeDef = innerDef
                                Input = elem
                        }
                        coerceVariableValue(ctx', inputContext) |> Result.map wrapItem
                    )
                    |> collectSeqValues
                    |> Result.map createItemArray
                else
                    let ctx' = {
                        ctx with
                            IsNullable = areItemsNullable
                            ObjectFieldErrorDetails = ValueNone
                            OriginalTypeDef = innerDef
                            TypeDef = innerDef
                    }
                    coerceVariableValue(ctx', inputContext) |> Result.map (fun item -> createItemArray [| wrapItem item |])

            let createCollection = createListCollection ctx.TypeDef innerDef.Type
            // The collection type of the variable, which an input object field gives it, may refuse its items
            match tryBuild createCollection items with
            | Ok collection -> return collection
            | Error reason -> return! createVariableCoercionError (describeCollectionFailure reason)
          }
    // A nullable definition has accepted a null before it got to the one that it wraps
    | InputObject _ when ctx.Input.ValueKind = JsonValueKind.Null -> createNullError ctx.OriginalTypeDef
    | InputObject objDef ->
        coerceVariableInputObject ({
            InputObjectPath = ctx.InputObjectPath
            // The original definition of an item of a list is the list
            OriginalObjectDef = if ctx.IsNullable then ctx.OriginalTypeDef else objDef
            ObjectDef = objDef
            VarDef = ctx.VarDef
            Input = ctx.Input
        }, inputContext)
    | Enum enumDef ->
        match ctx.Input with
        | _ when ctx.Input.ValueKind = JsonValueKind.Null && ctx.IsNullable -> Ok null
        | _ when ctx.Input.ValueKind = JsonValueKind.Null ->
            createVariableCoercionError $"A variable '$%s{ctx.VarDef.Name}' expected value of type '%s{enumDef.Name}!', but no value was found."
        | _ when ctx.Input.ValueKind = JsonValueKind.String ->
            let value = ctx.Input.GetString ()
            match
                enumDef.Options
                |> Array.tryFind (fun o -> o.Name.Equals (value, StringComparison.InvariantCultureIgnoreCase))
            with
            | Some option -> Ok option.Value
            | None -> createVariableCoercionError $"A value '%s{value}' is not defined in Enum '%s{enumDef.Name}'."
        | _ -> createVariableCoercionError $"Enum values must be strings but got '%O{ctx.Input.ValueKind}'."
    | InputCustom customDef ->
        if ctx.Input.ValueKind = JsonValueKind.Null then
            createNullError ctx.OriginalTypeDef
        else
            match customDef.CoerceInput inputContext (InputParameterValue.Variable ctx.Input) ImmutableDictionary.Empty with
            | Ok null when ctx.IsNullable -> Ok null
            // TODO: Capture position in the JSON document
            | Ok null -> createNullError ctx.OriginalTypeDef
            | Ok value when not ctx.IsNullable ->
                let ``type`` = value.GetType ()
                if
                    ``type``.IsValueType
                    && ReflectionHelper.isValueOptionType ``type``
                    && value = Activator.CreateInstance ``type``
                then
                    createNullError ctx.OriginalTypeDef
                else
                    Ok value
            | result ->
                result
                |> Result.mapError (List.map (mapInputError ctx.VarDef ctx.InputObjectPath ctx.ObjectFieldErrorDetails))
    | _ -> failwith $"Variable '$%s{ctx.VarDef.Name}': Only Scalars, Nullables, Lists, and InputObjects are valid type definitions."

and private coerceVariableInputObject (ctx : CoerceVariableInputContext, getInputContext : InputExecutionContextProvider) =
    match ctx.Input.ValueKind with
    | JsonValueKind.Object -> result {
        let mappedResult =
            ctx.ObjectDef.Fields
            |> Seq.vchoose (fun field ->
                let inline coerce value =
                    let inputObjectPath' = (box field.Name) :: ctx.InputObjectPath
                    let objectFieldErrorDetails =
                        ValueSome
                        <| { ObjectDef = ctx.OriginalObjectDef; FieldDef = ValueSome field }
                    let fieldTypeDef = field.TypeDef
                    let value =
                        let ctx = {
                            IsNullable = false
                            InputObjectPath = inputObjectPath'
                            ObjectFieldErrorDetails = objectFieldErrorDetails
                            OriginalTypeDef = fieldTypeDef
                            TypeDef = fieldTypeDef
                            VarDef = ctx.VarDef
                            Input = value
                        }
                        coerceVariableValue(ctx, getInputContext)
                    KeyValuePair (field.Name, value)
                match ctx.Input.TryGetProperty field.Name with
                | true, value -> coerce value |> ValueSome
                | false, _ when field.IsSkippable -> ValueNone
                | false, _ ->
                    match field.DefaultValue with
                    | ValueSome value -> KeyValuePair (field.Name, Ok value)
                    | ValueNone -> coerce nullElement
                    |> ValueSome)
            |> ImmutableDictionary.CreateRange

        let! mapped = mappedResult |> splitObjectErrorsList
        // TODO: Improve without creating a dictionary
        let variables =
            seq { KeyValuePair (ctx.VarDef.Name, mapped :> obj) }
            |> ImmutableDictionary.CreateRange

        return!
            ctx.ObjectDef.ExecuteInput getInputContext (VariableName ctx.VarDef.Name) variables
            |> Result.mapError (fun errors ->
                for error in errors do
                    match error with
                    | :? IInputSourceError as error ->
                        // The function is compiled for the type of the object itself, which may be nullable here
                        error.FieldErrorDetails <-
                            error.FieldErrorDetails
                            |> ValueOption.map (fun details -> { details with ObjectDef = ctx.OriginalObjectDef })
                    | _ -> ()
                errors |> nestErrors ctx.InputObjectPath ValueNone
            )
      }
    | valueKind ->
        Error [
            {
                InputSource = InputSource.Variable ctx.VarDef
                Message = $"A variable '$%s{ctx.VarDef.Name}' expected to be '%O{JsonValueKind.Object}' but got '%O{valueKind}'."
                ErrorKind = InputCoercion
                Path = ctx.InputObjectPath
                FieldErrorDetails = ValueSome { ObjectDef = ctx.OriginalObjectDef; FieldDef = ValueNone }
            }
            :> IGQLError
        ]
