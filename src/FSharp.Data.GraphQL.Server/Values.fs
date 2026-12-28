// The MIT License (MIT)
// Copyright (c) 2016 Bazinga Technologies Inc

[<AutoOpen>]
module internal FSharp.Data.GraphQL.Values

open System
open System.Collections
open System.Collections.Concurrent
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

/// The functions that give the value that a structure has for nothing, by the type of the structure.
let private structureNothings = ConcurrentDictionary<Type, unit -> objnull> ()

/// <summary>
/// Gives what a reference type has for nothing, which is <see langword="null"/>, as <see cref="None"/> is for an option.
/// </summary>
let private noReference : unit -> objnull = fun () -> null

/// <summary>
/// Creates the function that gives the value that a structure has for nothing, which is <see cref="ValueNone"/> for a value
/// option and <see cref="Skip"/> for a skippable value.
/// </summary>
/// <remarks>
/// A structure that has no constructor of its own, such as those two, is zeroed, so the one box of its default can stand for
/// all the nothings: a list may have a null for every item, and a boxed structure is copied when it is unboxed. The constructor
/// of a structure may build a state that the values must not share, such as a list, so it runs for each nothing. It runs when a
/// nothing is needed, and not earlier, as a constructor may fail, while a type whose values are always given never needs one.
/// </remarks>
let private createStructureNothing (t : Type) : unit -> objnull =
    match t.GetConstructor Type.EmptyTypes with
    | null ->
        let nothing = Activator.CreateInstance t
        fun () -> nothing
    | _ -> fun () -> Activator.CreateInstance t

/// Gets the function that gives the value that a type has for nothing: null for a reference type, and the default of a structure.
let private getNothingFactory (t : Type) : unit -> objnull =
    if not t.IsValueType then
        noReference
    else
        match structureNothings.TryGetValue t with
        | true, create -> create
        | false, _ -> structureNothings.GetOrAdd (t, createStructureNothing t)

/// <summary>
/// The value that a type has for nothing: <see langword="null"/> for a reference type, which is <see cref="None"/> for an
/// option, and the default of a structure, which is <see cref="ValueNone"/> for a value option and <see cref="Skip"/> for a
/// skippable value.
/// </summary>
let private getNothing (t : Type) : objnull = getNothingFactory t ()

/// <summary>
/// Whether the value is <see cref="ValueNone"/>, which is a structure, so it is not <see langword="null"/> when it is boxed.
/// </summary>
let private isValueNone (value : obj) : bool =
    let valueType = value.GetType ()
    ReflectionHelper.isValueOptionType valueType && value.Equals (getNothing valueType)

/// <summary>
/// The conversions between the values of a type and the options of them, for a type that is known at run time only.
/// </summary>
/// <remarks>
/// The class is compiled for the type, so a conversion takes a few nanoseconds. Calling the constructor and the property of an option
/// through reflection takes hundreds of them, and allocates an array for the arguments of every call.
/// </remarks>
[<AbstractClass>]
type private OptionalConversions () =

    /// 3 -> Some 3, null -> None, which is null
    abstract ToOption : (objnull -> objnull)

    /// 3 -> ValueSome 3, null -> ValueNone
    abstract ToValueOption : (objnull -> objnull)

    /// Some 3 -> 3
    abstract OfOption : (objnull -> objnull)

    /// ValueSome 3 -> 3, ValueNone -> null
    abstract OfValueOption : (objnull -> objnull)

type private OptionalConversions<'Item> () =
    inherit OptionalConversions ()

    override _.ToOption =
        function
        | null -> null
        | item -> Some (unbox<'Item> item)

    override _.ToValueOption =
        function
        | null -> (ValueNone : voption<'Item>)
        | item -> ValueSome (unbox<'Item> item)

    override _.OfOption = fun option -> (unbox<option<'Item>> option).Value

    override _.OfValueOption =
        fun option ->
            match unbox<voption<'Item>> option with
            | ValueSome item -> box item
            | ValueNone -> null

let private createOptionalConversions (itemType : Type) : OptionalConversions =
    typedefof<OptionalConversions<_>>.MakeGenericType itemType
    |> Activator.CreateInstance
    |> unbox

/// Matches the type of an option and gives the type of its item.
[<return : Struct>]
let private (|OptionOf|_|) (t : Type) =
    if ReflectionHelper.isOptionType t then
        ValueSome t.GenericTypeArguments[0]
    else
        ValueNone

/// Matches the type of a value option and gives the type of its item.
[<return : Struct>]
let private (|ValueOptionOf|_|) (t : Type) =
    if ReflectionHelper.isValueOptionType t then
        ValueSome t.GenericTypeArguments[0]
    else
        ValueNone

/// <summary>
/// Chooses the function that converts the values of one type into the other, as <see cref="normalizeOptional"/> describes.
/// </summary>
let private createConversion (inputType : Type) (outputType : Type) : objnull -> objnull =
    // The type of a scalar may be an option itself, and the option of a nullable definition around it is then option<option<int>>.
    // It is not an option of the same kind as option<int>, since it holds that one: the value is put into it, or taken out of it
    let holdsOther (inputItemType : Type) (outputItemType : Type) =
        Type.(=) (outputItemType, inputType) || Type.(=) (inputItemType, outputType)
    match inputType, outputType with
    // Options of the same kind, which hold nothing of each other: there is nothing to add or to take off
    | OptionOf inputItemType, OptionOf outputItemType
    | ValueOptionOf inputItemType, ValueOptionOf outputItemType when not (holdsOther inputItemType outputItemType) -> id
    // 'T -> option<'T>: 3 -> Some 3, and Some 3 -> Some (Some 3) for an option that the scalar gives. A value option is a value
    // of the type obj as well, but it is not wrapped into an option: it is changed into the option by the conversions below
    | _, OptionOf itemType when
        itemType.IsAssignableFrom inputType
        && (Type.(=) (itemType, inputType) || not (ReflectionHelper.isValueOptionType inputType))
        ->
        (createOptionalConversions itemType).ToOption
    // 'T -> voption<'T>: 3 -> ValueSome 3. An option is not wrapped into a value option, for the same reason
    | _, ValueOptionOf itemType when
        itemType.IsAssignableFrom inputType
        && (Type.(=) (itemType, inputType) || not (ReflectionHelper.isOptionType inputType))
        ->
        (createOptionalConversions itemType).ToValueOption
    // option<'T> -> 'T: Some 3 -> 3, and Some (Some 3) -> Some 3 for an option that the scalar gives
    | OptionOf itemType, _ when outputType.IsAssignableFrom itemType -> (createOptionalConversions itemType).OfOption
    // voption<'T> -> 'T: ValueSome 3 -> 3, ValueNone -> null. ValueNone is a structure, so it is not null when boxed
    | ValueOptionOf itemType, _ when outputType.IsAssignableFrom itemType -> (createOptionalConversions itemType).OfValueOption
    // option<'T> -> voption<'T>: Some 3 -> ValueSome 3. A variable holds the items of its nullable list as options, while the
    // list of the definition that they are copied into may have value options for items
    | OptionOf itemType, ValueOptionOf expectedType when expectedType.IsAssignableFrom itemType ->
        (createOptionalConversions itemType).OfOption
        >> (createOptionalConversions expectedType).ToValueOption
    // voption<'T> -> option<'T>: ValueSome 3 -> Some 3, ValueNone -> None, which is null. A default value may be a value
    // option, while the parameter that gets it is an option
    | ValueOptionOf itemType, OptionOf expectedType when expectedType.IsAssignableFrom itemType ->
        (createOptionalConversions itemType).OfValueOption
        >> (createOptionalConversions expectedType).ToOption
    // The types do not differ in the option, such as int and string
    | _ -> id

/// The conversions chosen so far, by the type of the value and the output type. The types come from the definitions of the
/// schemas and from the values that these give, not from the requests, so there are only so many pairs of them.
let private conversions = ConcurrentDictionary<struct (Type * Type), objnull -> objnull> ()

/// <summary>
/// Puts a value into the option that the output type has for it, takes it out of the option it is in, or changes one kind of
/// option into the other, so that the value can be passed to what expects the output type.
/// </summary>
/// <remarks>
/// The type of the value and the output type are known at run time only, so either of them may be <c>'T</c>, <c>option&lt;'T&gt;</c>
/// or <c>voption&lt;'T&gt;</c>. A value that differs from the output type in more than the option is returned as it is.
/// The conversion is chosen once for two types, as this is called for every field of an input object and every item of a list.
/// </remarks>
let normalizeOptional (outputType : Type) value =
    match value with
    // Nothing for any output type. None is here as well, since it is null at run time, so an option below is always Some
    | null -> getNothing outputType
    | value ->
        let inputType = value.GetType ()
        // Comparing the types is much cheaper than looking for the conversion, and most values need none
        if Type.(=) (inputType, outputType) then
            value
        else
            let types = struct (inputType, outputType)
            match conversions.TryGetValue types with
            | true, convert -> convert value
            | false, _ -> conversions.GetOrAdd (types, createConversion inputType outputType) value

/// <summary>
/// Creates the function that puts an item of a nullable list into the option, or into the value option, that the definition of
/// the list has for its items.
/// </summary>
/// <remarks>
/// The item is wrapped as it is, unlike by <see cref="normalizeOptional"/>: a value of a scalar of objects may be an option
/// itself, which is not to be taken for the option of the definition or changed into it.
/// </remarks>
let private createNullableItemWrapper (itemType : Type) : objnull -> objnull =
    let conversions = createOptionalConversions itemType.GenericTypeArguments[0]
    let wrap =
        if ReflectionHelper.isValueOptionType itemType then
            conversions.ToValueOption
        else
            conversions.ToOption
    function
    | null -> wrap null
    // A scalar may give the very option of the definition, which is the item then
    | item when Type.(=) (item.GetType (), itemType) -> item
    | item -> wrap item

/// The wrappers of the items of nullable lists created so far, by the type that the definition of a list has for its items.
let private nullableItemWrappers = ConcurrentDictionary<Type, objnull -> objnull> ()

let private getNullableItemWrapper (itemType : Type) : objnull -> objnull =
    match nullableItemWrappers.TryGetValue itemType with
    | true, wrap -> wrap
    | false, _ -> nullableItemWrappers.GetOrAdd (itemType, createNullableItemWrapper itemType)

/// <summary>
/// Creates the function that puts a value that a literal or a variable is coerced to into the option, or into the value option,
/// of the type given, as it is.
/// </summary>
/// <remarks>
/// The value of a scalar of objects may be an option itself, which <see cref="normalizeOptional"/> would take for the option of
/// the type. A value that the option cannot hold as it is, such as one of another type, is left for what follows to convert or
/// to reject.
/// </remarks>
let private createCoercedValueWrapper (optionalType : Type) : objnull -> objnull =
    let valueType = optionalType.GenericTypeArguments[0]
    let wrap = getNullableItemWrapper optionalType
    function
    | null -> wrap null
    | value when valueType.IsInstanceOfType value -> wrap value
    | value -> value

/// <summary>
/// Creates the function that puts a value that a literal or a variable is coerced to, or a default value, into a type that holds
/// no option of the definition: that of an item of a list that cannot be null, or of a parameter that is not an option.
/// </summary>
/// <remarks>
/// <para>
/// The value of a scalar of objects may be an option itself, which such a type takes as it is, while
/// <see cref="normalizeOptional"/> would take the option off. Only the option of a nullable definition, such as that of its
/// default value, is taken off.
/// </para>
/// <para>
/// <see cref="ValueNone"/> is no value for a definition that cannot be null, as it is none for an item of a variable list.
/// </para>
/// </remarks>
let private createNonOptionalValueConversion (definition : InputDef) (targetType : Type) : objnull -> objnull =
    // Tells a value that the type can hold, but that is not to be taken as it is
    let isToBeConverted : obj -> bool =
        match definition with
        | :? NullableDef ->
            let definitionType = definition.Type
            fun value -> Type.(=) (value.GetType (), definitionType)
        | _ -> isValueNone
    function
    | null -> normalizeOptional targetType null
    | value when targetType.IsInstanceOfType value && not (isToBeConverted value) -> value
    | value -> normalizeOptional targetType value

/// <summary>
/// Creates the function that puts the value of a skippable field into the <see cref="T:System.Text.Json.Serialization.Skippable`1"/>
/// that the constructor parameter has for it. The members of the type are looked up here, once for the parameter, and not for
/// every value of the field.
/// </summary>
let private createSkippableWrapper (fieldDef : InputDef) (parameterType : Type) : objnull -> objnull =
    let ``include``, skip = ReflectionHelper.ofSkippable parameterType
    let valueType = parameterType.GenericTypeArguments[0]
    if ReflectionHelper.isTypeOptional valueType then
        fun value -> ``include`` (normalizeOptional valueType value)
    else
        let convert = createNonOptionalValueConversion fieldDef valueType
        // The field is in the request, so only a coercion to `null` means that there is no value: `0`, `false` and an empty
        // `Guid` are values as well. A parameter that is not optional cannot hold a null, so the field is skipped then
        function
        | null -> skip
        | value -> ``include`` (convert value)

/// Creates the function that builds a collection of the type of a GraphQL list from its coerced items. A list of a type
/// that no collection can be built for is rejected when the schema is created, instead of failing every request that has it.
let private createListCollection (listDef : InputDef) (itemType : Type) : obj -> obj =
    ReflectionHelper.tryCreateCollectionFactory listDef.Type itemType
    |> ValueOption.defaultWith (fun () ->
        let message =
            $"List '%s{string listDef}' refers to type '%O{listDef.Type}', but no collection of this type can be built from items of type '%O{itemType}'"
        raise (InvalidInputTypeException (message, ImmutableHashSet.Empty))
    )

/// <summary>
/// Creates the error of a list whose collection type has failed to take the items. The error does not know where the list is.
/// </summary>
/// <remarks>
/// A collection refuses items with an <see cref="ArgumentException"/>, as a dictionary does a repeated key, or with an exception
/// that reports a GraphQL error on purpose, and the client gets the reason. Any other exception is a failure of the server, so the
/// error keeps it, which lets the server log it and hide its message from the client.
/// </remarks>
let private createCollectionError (failure : exn) : IGQLError =
    let describe (reason : string) = $"The items of the list cannot be collected: %s{reason}"
    match clientMessageOf failure with
    // The message of the exception itself may be for the server only, and the masking replaces it only when it is the whole message
    // of an error, so it must not get behind the prefix
    | ValueSome clientMessage -> IGQLError.create (describe clientMessage)
    | ValueNone ->
        match failure with
        | :? ArgumentException -> IGQLError.create (describe failure.Message)
        | _ ->
            { new IGQLExceptionError with
                member _.Message = describe failure.Message
                member _.Exception = failure
            }

/// <summary>
/// The exception behind a <see cref="TargetInvocationException"/>, with which reflection reports the failure of what it has called,
/// and which says nothing of what has failed. The called method may use reflection itself, so there may be several of them.
/// </summary>
let rec private unwrapInvocationFailure (failure : exn) : exn =
    match failure with
    | :? TargetInvocationException as invocationFailure ->
        match invocationFailure.InnerException with
        | null -> failure
        | inner -> unwrapInvocationFailure inner
    | _ -> failure

/// Builds a collection, and returns an error instead of throwing when the collection type fails to take the items. Its
/// constructor, its builder or its Add method is called through reflection.
let private tryBuild (create : obj -> obj) (items : obj) : Result<obj, IGQLError> =
    try
        Ok (create items)
    with :? TargetInvocationException as failure ->
        Error (createCollectionError (unwrapInvocationFailure failure))

/// The message about a null for a field of an input object that must have a value.
let private describeNullField (fieldName : string) (fieldDef : InputDef) =
    $"Non-nullable field '%s{fieldName}' expected value of type '%s{string fieldDef}', but got 'null'."

/// Creates the error of a value that cannot be coerced. The function that coerces the value does not know where it is used,
/// so those that call the function add the source and the path.
let private createCoercionError (message : string) : IGQLError list = [ CoercionError.Create (Unknown, message, []) ]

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

/// Builds a collection, and gives the errors of a coercion when the collection type fails to take the items.
let private collectItems (create : obj -> obj) (items : obj) : Result<obj, IGQLError list> =
    tryBuild create items |> Result.mapError List.singleton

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
/// Creates the function that puts a value that a literal is coerced to, the variables in it included, into the type of the items
/// of a list: an item of a list literal, or the single value that is taken for a list.
/// </summary>
/// <remarks>
/// An item of a nullable list is wrapped as it is, and one of a list that cannot have nulls is taken as it is, as those of a
/// variable list are. There is no default value among these values, so none of them is an option of another kind that is to be
/// changed into that of the definition.
/// </remarks>
let private createLiteralItemConversion (itemDef : InputDef) : objnull -> objnull =
    match itemDef with
    | :? NullableDef -> createCoercedValueWrapper itemDef.Type
    | _ -> createNonOptionalValueConversion itemDef itemDef.Type

/// <summary>
/// Creates the function that converts a coerced value into the type of the items of a list with the function given, such as one
/// that wraps the value into an option, and checks that it can be an item.
/// </summary>
/// <remarks>
/// A value that cannot be an item is an error. Validation compares the type of a variable with the type of an argument only,
/// so a variable inside a literal may have a <see langword="null"/> for a list of non-null items, or a value of another type.
/// </remarks>
let private createItemNormalizer (normalize : objnull -> objnull) (itemDef : InputDef) : obj -> Result<obj, IGQLError list> =
    let itemType = itemDef.Type
    // Only the GraphQL definition tells whether a null item is allowed. An option as the .NET type of the items does not allow it:
    // the values of a mandatory custom scalar may be options themselves
    let isNullable = itemDef :? NullableDef
    fun value ->
        let item =
            match value with
            // The default of a value type is a value of its own, such as 0
            | null when not isNullable -> null
            | value -> normalize value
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
    // The items of a variable list or of a default value are options of their own definitions already, which may be of another
    // kind than the options of this one
    let toItem = createItemNormalizer (normalizeOptional itemDef.Type) itemDef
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

/// <summary>
/// Creates the function that puts the value that a field of an input object is coerced to into the option, or into the value
/// option, that the parameter of the field has.
/// </summary>
/// <remarks>
/// <para>
/// It is put there before <see cref="createCollectionConverter"/> and <see cref="normalizeOptional"/> get it, which would take
/// the option that a scalar of objects gives for the option of the parameter or of the definition.
/// </para>
/// <para>
/// A value of the very type of a nullable definition, such as its default value, is left to them, and so are the value of a
/// parameter that is not optional and <see cref="ValueNone"/> for a field that cannot be null, which is no value.
/// </para>
/// </remarks>
let private createFieldValueWrapper (fieldDef : InputDef) (parameterType : Type) : obj -> obj =
    if ReflectionHelper.isTypeOptional parameterType then
        let definitionType = fieldDef.Type
        let isNullable = fieldDef :? NullableDef
        let wrap = createCoercedValueWrapper parameterType
        fun value ->
            match withNull value with
            | null -> wrap null
            | value when isNullable && Type.(=) (value.GetType (), definitionType) -> value
            | value when not isNullable && isValueNone value -> value
            | value -> wrap value
    else
        id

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
                        // Gives what the constructor gets when the object has no value for the parameter. It is a function, since the
                        // constructor of a structure may fail or build a state, so it runs when a value is omitted and not when the
                        // schema is compiled: a mandatory parameter never needs it
                        let nothing = getNothingFactory param.ParameterType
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
                                    let wrap =
                                        if field.IsSkippable then
                                            createSkippableWrapper inputDef param.ParameterType
                                        elif ReflectionHelper.isTypeOptional param.ParameterType then
                                            normalizeOptional param.ParameterType
                                        else
                                            createNonOptionalValueConversion inputDef param.ParameterType
                                    let convert =
                                        createFieldValueWrapper inputDef paramType
                                        >> createCollectionConverter inputDef paramType
                                    allParameters.Add (struct (ValueSome field, nothing, convert, wrap))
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
                                allParameters.Add <| struct (ValueNone, nothing, id, id)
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
        let createArgument (field : InputFieldDef) convertCollection wrap (value : Result<obj, IGQLError list>) =
            value
            // The collection type of the parameter may refuse the items of the list that the field has built
            |> Result.bind (collectItems convertCollection)
            |> Result.map wrap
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
                    |> Seq.map (fun struct (field, nothing, convertCollection, wrap) ->
                        match field with
                        | ValueSome field ->
                            match tryFindFieldLiteral variables field props with
                            | ValueNone when field.IsSkippable -> Ok (nothing ())
                            | ValueNone ->
                                match field.DefaultValue with
                                | ValueSome defaultValue -> createArgument field convertCollection wrap (Ok defaultValue)
                                // A nullable field may be left out of a literal, or have a variable that the request omits. It has
                                // no value then, and no default value either, so its parameter gets none
                                | ValueNone when (field.TypeDef :? NullableDef) -> Ok (nothing ())
                                // Validation requires a mandatory field in a literal, so its variable is omitted
                                | ValueNone ->
                                    Error (createCoercionError (describeNullField field.Name field.TypeDef))
                                    |> attachFieldErrorExtensions field
                            | ValueSome prop ->
                                let value = coerceFieldLiteral getInputContext field prop variables
                                createArgument field convertCollection wrap value
                        | ValueNone -> Ok (nothing ())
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
                            |> Seq.map (fun struct (field, nothing, convertCollection, wrap) ->
                                match field with
                                | ValueSome field when field.IsSkippable && not (objectFields.ContainsKey field.Name) -> Ok (nothing ())
                                | ValueSome field ->
                                    let value = field.ExecuteInput getInputContext (VariableName field.Name) objectFields
                                    createArgument field convertCollection wrap value
                                | ValueNone -> Ok (nothing ())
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
        let convertLiteralItem = createLiteralItemConversion innerDef
        let toItem = createItemNormalizer convertLiteralItem innerDef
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
            // A single value is a list of one item, which is coerced and checked as an item of a list literal is. It stays an
            // item even if its type coerces it to null, which a list of non-null items rejects
            | _ -> result {
                let! item = coerceItem getInputContext variables 0 value
                return! buildCollection [| item |]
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

/// The value of a field that the JSON object of a variable does not have.
let private nullElement = JsonDocument.Parse("null").RootElement

/// Tells that the text at the path inside a variable is not valid Unicode. JSON allows such text, as the lone surrogate "\uD800", and
/// only reading it fails. It is an exception because the first such text rejects the whole variable: catching the failure of every
/// item would make a long list of them expensive
exception private UnreadableTextException of Path : FieldPath

/// The paths of the texts in the JSON value that cannot be read, each with the exception that reading it throws
let rec private findUnreadableTexts (path : FieldPath) (element : JsonElement) : struct (FieldPath * InvalidOperationException) seq =
    let tryGetReadFailure (read : unit -> string | null) =
        try
            read () |> ignore
            ValueNone
        with :? InvalidOperationException as failure ->
            ValueSome failure
    seq {
        match element.ValueKind with
        | JsonValueKind.String ->
            match tryGetReadFailure element.GetString with
            | ValueSome failure -> struct (path, failure)
            | ValueNone -> ()
        | JsonValueKind.Array ->
            yield!
                element.EnumerateArray ()
                |> Seq.mapi (fun i item -> findUnreadableTexts (box i :: path) item)
                |> Seq.concat
        | JsonValueKind.Object ->
            for property in element.EnumerateObject () do
                match tryGetReadFailure (fun () -> property.Name) with
                | ValueSome failure ->
                    struct (path, failure)
                    // The name cannot be a part of the path
                    yield! findUnreadableTexts path property.Value
                | ValueNone -> yield! findUnreadableTexts (box property.Name :: path) property.Value
        | _ -> ()
    }

/// How many texts that cannot be read are compared with the failure of a scalar. Every one of them costs an exception, so the 1 MiB
/// that the variables of a request may take by default would keep the server busy for more than a second
let [<Literal>] private MaxComparedTexts = 100

/// Coerces a value with the function of a scalar, which reads the text itself, whatever it is made of. So the text is looked for only
/// once the function has failed, and only in the value that it got. The function need not have read all of that value, so only the
/// failure that reading the text causes is blamed on it: any other exception stays as it is, for masking and logging
let private coerceScalarValue (path : FieldPath) (element : JsonElement) (coerceInput : InputParameterValue -> Result<obj, IGQLError list>) =
    try
        coerceInput (InputParameterValue.Variable element)
    with :? InvalidOperationException as failure ->
        let cause =
            findUnreadableTexts path element
            |> Seq.truncate MaxComparedTexts
            |> Seq.vtryFind (fun struct (_, readFailure) -> String.Equals (failure.Message, readFailure.Message, StringComparison.Ordinal))
        match cause with
        | ValueSome struct (path, _) -> raise (UnreadableTextException path)
        | ValueNone -> reraise ()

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
            CoercionError.Create (
                inputSource = InputSource.Variable ctx.VarDef,
                message = message,
                path = ctx.InputObjectPath,
                ?fieldErrorDetails = ctx.ObjectFieldErrorDetails
            )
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
                scalarDef.CoerceInput
                |> coerceScalarValue ctx.InputObjectPath ctx.Input
                |> explainRefusal scalarDef
            match result with
            | Ok null when ctx.IsNullable -> Ok null
            // TODO: Capture position in the JSON document
            | Ok null -> createNullError ctx.OriginalTypeDef
            | Ok value when not ctx.IsNullable && isValueNone value -> createNullError ctx.OriginalTypeDef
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

            // An item of a nullable list is the option, or the value option, that the definition of the list has for its items
            let wrapItem =
                if areItemsNullable then
                    getNullableItemWrapper innerDef.Type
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
            return!
                collectItems createCollection items
                |> Result.mapError (List.map (mapInputError ctx.VarDef ctx.InputObjectPath ctx.ObjectFieldErrorDetails))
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
            let value =
                try
                    ctx.Input.GetString ()
                with :? InvalidOperationException ->
                    raise (UnreadableTextException ctx.InputObjectPath)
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
            let coerceInput input = customDef.CoerceInput inputContext input ImmutableDictionary.Empty
            match coerceInput |> coerceScalarValue ctx.InputObjectPath ctx.Input with
            | Ok null when ctx.IsNullable -> Ok null
            // TODO: Capture position in the JSON document
            | Ok null -> createNullError ctx.OriginalTypeDef
            | Ok value when not ctx.IsNullable && isValueNone value -> createNullError ctx.OriginalTypeDef
            | result ->
                result
                |> Result.mapError (List.map (mapInputError ctx.VarDef ctx.InputObjectPath ctx.ObjectFieldErrorDetails))
    | _ -> failwith $"Variable '$%s{ctx.VarDef.Name}': Only Scalars, Nullables, Lists, and InputObjects are valid type definitions."

and private coerceVariableInputObject (ctx : CoerceVariableInputContext, getInputContext : InputExecutionContextProvider) =
    match ctx.Input.ValueKind with
    | JsonValueKind.Object -> result {
        // The specification refuses an entry that no field of the type has the name of, as validation does for a literal. All
        // of them are reported, along with the errors of the fields that the type has. They come first, because a name that is not
        // valid Unicode, which is the only thing that can fail here, would also fail the lookup of the fields
        let unknownFieldErrors =
            try
                [
                    for property in ctx.Input.EnumerateObject () do
                        if not (ctx.ObjectDef.Fields |> Array.exists (fun field -> property.NameEquals field.Name)) then
                            CoercionError.Create (
                                inputSource = InputSource.Variable ctx.VarDef,
                                message = $"A field '%s{property.Name}' is not defined in input object '%s{ctx.ObjectDef.Name}'.",
                                path = (box property.Name) :: ctx.InputObjectPath,
                                fieldErrorDetails = { ObjectDef = ctx.OriginalObjectDef; FieldDef = ValueNone }
                            )
                ]
            with :? InvalidOperationException ->
                raise (UnreadableTextException ctx.InputObjectPath)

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

        let! mapped =
            match splitObjectErrorsList mappedResult with
            | Ok mapped when unknownFieldErrors.IsEmpty -> Ok mapped
            | Ok _ -> Error unknownFieldErrors
            | Error errors -> Error [ yield! errors; yield! unknownFieldErrors ]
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
            CoercionError.Create (
                inputSource = InputSource.Variable ctx.VarDef,
                message = $"A variable '$%s{ctx.VarDef.Name}' expected to be '%O{JsonValueKind.Object}' but got '%O{valueKind}'.",
                path = ctx.InputObjectPath,
                fieldErrorDetails = { ObjectDef = ctx.OriginalObjectDef; FieldDef = ValueNone }
            )
        ]

/// Coerces the whole value of a variable
let internal coerceVariable (ctx : CoerceVariableContext, inputContext : InputExecutionContextProvider) : Result<obj, IGQLError list> =
    try
        coerceVariableValue (ctx, inputContext)
    with UnreadableTextException path ->
        let message = $"A variable '$%s{ctx.VarDef.Name}' contains text that is not valid Unicode."
        Error [ CoercionError.Create (InputSource.Variable ctx.VarDef, message, path) ]
