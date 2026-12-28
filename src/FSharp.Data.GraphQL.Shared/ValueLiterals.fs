/// <summary>
/// Prints .NET values of GraphQL input types as GraphQL value literals
/// (<see href="https://spec.graphql.org/October2021/#sec-Input-Values">§2.9 Input Values</see>), the format in which
/// <see href="https://spec.graphql.org/October2021/#sec-The-__InputValue-Type">introspection</see> reports
/// the default value of an argument or an input object field.
/// </summary>
module internal FSharp.Data.GraphQL.ValueLiterals

open System
open System.Collections
open System.Globalization
open System.Numerics
open System.Reflection
open System.Text
open System.Text.Json
open FSharp.Reflection
open FSharp.Data.GraphQL.Ast.Extensions
open FSharp.Data.GraphQL.Types
open FSharp.Data.GraphQL.Types.Patterns

/// <summary>
/// The number of lists and input objects that a default value may nest, the default nesting limit of
/// <see cref="T:System.Text.Json.JsonSerializer"/>. A value that references itself has no end to it,
/// and the stack overflow of printing it would terminate the process.
/// </summary>
[<Literal>]
let private MaxDepth = 64

/// Whether the text is a GraphQL name, /[_A-Za-z][_0-9A-Za-z]*/, which can name an input object field.
let private isName (text : string) =
    let isNameStart character =
        character = '_'
        || (character >= 'A' && character <= 'Z')
        || (character >= 'a' && character <= 'z')
    text.Length > 0
    && isNameStart text[0]
    && text
       |> String.forall (fun character ->
           isNameStart character
           || (character >= '0' && character <= '9')
       )

/// Appends the items separated by commas, the way lists and input objects separate them,
/// and stops at the first item that has no literal.
let private tryAppendSeparated (builder : StringBuilder) (tryAppendItem : 'Item -> bool) (items : 'Item seq) =
    use enumerator = items.GetEnumerator ()
    let mutable printed = true
    let mutable isFirst = true
    while printed && enumerator.MoveNext () do
        if not isFirst then
            builder.Append (", ") |> ignore
        isFirst <- false
        printed <- tryAppendItem enumerator.Current
    printed

/// Whether every half of a surrogate pair in the text has its other half. A half alone is not a character, so no GraphQL string
/// can hold it, not even as an escape, and the serializer of a response replaces it with another character.
let private isWellFormed (text : string) =
    let rec isWellFormedFrom (index : int) =
        if index >= text.Length then
            true
        elif Char.IsSurrogatePair (text, index) then
            isWellFormedFrom (index + 2)
        elif Char.IsSurrogate text[index] then
            false
        else
            isWellFormedFrom (index + 1)
    isWellFormedFrom 0

let private tryAppendText (builder : StringBuilder) (text : string) =
    if isWellFormed text then
        appendStringValue builder text
        true
    else
        false

/// The character that the JSON serializer writes in place of half of a surrogate pair. It is given by its code, as Fantomas
/// writes the escape sequence out unescaped.
let private replacementCharacter = char 0xFFFD

/// Appends a JSON value as the equal GraphQL value. A JSON number already is a valid GraphQL number,
/// so only an object with a key that is not a GraphQL name and a text that may have lost a character have no literal.
let rec private tryAppendJson (builder : StringBuilder) (element : JsonElement) =
    match element.ValueKind with
    | JsonValueKind.Null ->
        builder.Append ("null") |> ignore
        true
    | JsonValueKind.True ->
        builder.Append ("true") |> ignore
        true
    | JsonValueKind.False ->
        builder.Append ("false") |> ignore
        true
    | JsonValueKind.Number ->
        builder.Append (element.GetRawText ()) |> ignore
        true
    | JsonValueKind.String ->
        match element.GetString () with
        | null ->
            builder.Append ("null") |> ignore
            true
        // The text of the value may have been another one, which cannot be told anymore. A wrong default value would be worse
        // than none
        | text when text.IndexOf replacementCharacter >= 0 -> false
        | text -> tryAppendText builder text
    | JsonValueKind.Array ->
        builder.Append ('[') |> ignore
        let printed =
            element.EnumerateArray ()
            |> tryAppendSeparated builder (tryAppendJson builder)
        builder.Append (']') |> ignore
        printed
    | JsonValueKind.Object ->
        builder.Append ('{') |> ignore
        let printed =
            element.EnumerateObject ()
            |> tryAppendSeparated builder (fun property ->
                if isName property.Name then
                    builder.Append(property.Name).Append(": ") |> ignore
                    tryAppendJson builder property.Value
                else
                    false
            )
        builder.Append ('}') |> ignore
        printed
    | _ -> false

/// Appends the JSON serialization of a value as the equal GraphQL value, or returns false for a JSON null: it would
/// stand for a value that is not there, while a missing nullable input is printed before its value is serialized.
let private tryAppendConverted (jsonOptions : JsonSerializerOptions) (builder : StringBuilder) (value : obj) =
    let element = JsonSerializer.SerializeToElement (value, value.GetType (), jsonOptions)
    element.ValueKind <> JsonValueKind.Null
    && tryAppendJson builder element

/// Appends the serialized value of a scalar, the one a response holds, as a GraphQL value. A value of a type
/// that has no literal of its own, like a date, a GUID or a URI, is printed the way a response serializes it.
let private tryAppendSerialized (jsonOptions : JsonSerializerOptions) (builder : StringBuilder) (serialized : objnull) =
    match serialized with
    // A successful output coercion can still have nothing in it, which is not a value of the scalar
    | null -> false
    | :? bool as value ->
        builder.Append (if value then "true" else "false") |> ignore
        true
    | :? string as value -> tryAppendText builder value
    | :? char as value -> tryAppendText builder (string value)
    | :? sbyte
    | :? byte
    | :? int16
    | :? uint16
    | :? int
    | :? uint32
    | :? int64
    | :? uint64
    | :? BigInteger
    | :? decimal ->
        builder.Append (Convert.ToString (serialized, CultureInfo.InvariantCulture))
        |> ignore
        true
    // The round-trip format keeps the precision, and its exponent notation is valid in a GraphQL float
    | :? double as value when not (Double.IsNaN value || Double.IsInfinity value) ->
        builder.Append (value.ToString ("R", CultureInfo.InvariantCulture))
        |> ignore
        true
    | :? single as value when not (Single.IsNaN value || Single.IsInfinity value) ->
        builder.Append (value.ToString ("R", CultureInfo.InvariantCulture))
        |> ignore
        true
    // GraphQL has no literal for NaN and the infinities
    | :? double
    | :? single -> false
    | value -> tryAppendConverted jsonOptions builder value

/// The property that holds the value of an input object field. The runtime passes the fields of an input object
/// to the constructor parameters of the same names, ignoring case, and records and classes expose
/// those parameters through properties of the same names.
let private tryFindFieldProperty (objectType : Type) (fieldName : string) : PropertyInfo voption =
    match objectType.GetProperty (fieldName, BindingFlags.Public ||| BindingFlags.Instance) with
    | null ->
        match
            objectType.GetProperty (
                fieldName,
                BindingFlags.Public
                ||| BindingFlags.Instance
                ||| BindingFlags.IgnoreCase
            )
        with
        | null -> ValueNone
        | property -> ValueSome property
    | property -> ValueSome property

/// The value of an input object field with the CLR type that it is declared with, or ValueNone when the field is
/// a skippable one that is skipped. The declared type tells it: a skippable value in a property of another type, such as
/// object, is the value of the field itself, which an enum can map to a name.
let private tryGetFieldValue (property : PropertyInfo) (inputObject : obj) : struct (objnull * Type) voption =
    let declaredType = property.PropertyType
    let value = property.GetValue inputObject
    if ReflectionHelper.isSkippableType declaredType then
        match FSharpValue.GetUnionFields (value, declaredType) with
        | _, [| item |] -> ValueSome (struct (item, declaredType.GenericTypeArguments[0]))
        | _ -> ValueNone
    else
        ValueSome (struct (value, declaredType))

/// The CLR type that the items of a collection are declared with.
let private getItemType (declaredType : Type) (items : IEnumerable) : Type =
    let tryFindItemType (collectionType : Type) =
        seq {
            yield collectionType
            yield! collectionType.GetInterfaces ()
        }
        |> Seq.vtryFind (ReflectionHelper.isConstructedFrom typedefof<_ seq>)
        |> ValueOption.map (fun enumerableType -> enumerableType.GenericTypeArguments[0])
    let declaredItemType =
        if declaredType.IsInstanceOfType items then
            tryFindItemType declaredType
        else
            ValueNone
    declaredItemType
    |> ValueOption.orElseWith (fun () -> tryFindItemType (items.GetType ()))
    |> ValueOption.defaultValue typeof<obj>

/// The name of the value of an enum that maps to the value, matched the way execution serializes an enum value,
/// which is not the structural equality of F#. An enum may map a value to null, like the None of an option.
let private tryFindEnumName (typeDef : TypeDef) (value : objnull) : string voption =
    match typeDef with
    | Enum enumDef ->
        enumDef.Options
        |> Array.vtryFind (fun enumValue -> Object.Equals (enumValue.Value, value))
        |> ValueOption.map _.Name
    | _ -> ValueNone

/// The input type that the nullable ones wrap, and whether there are any. The type of a skippable field of a nullable
/// type is wrapped twice.
let rec private withoutNullable (typeDef : TypeDef) : struct (TypeDef * bool) =
    match typeDef with
    | Nullable innerDef ->
        let struct (ownDef, _) = withoutNullable innerDef
        struct (ownDef, true)
    | _ -> struct (typeDef, false)

/// <summary>
/// The value of the input type itself, without the options around it that only tell whether there is a value: those of a
/// nullable input, and that of an input object member whose constructor parameter is optional. The CLR type that the value is
/// declared with comes with it. The result is <see cref="ValueNone"/> when one of the options is empty.
/// </summary>
/// <remarks>
/// A scalar or an enum may have an option as its own CLR type, or <see cref="T:System.Object"/>, whose values may be options as
/// well. The type that the value is declared with tells such an option from those around it, and where that is a broader one,
/// such as <see cref="T:System.Object"/>, the type of the value does.
/// </remarks>
/// <param name="ownDef">The input type, which is not a nullable one.</param>
/// <param name="declaredType">The CLR type that the value is declared with, such as that of the member that holds it.</param>
/// <param name="value">The value.</param>
let rec private tryGetOwnValue (ownDef : TypeDef) (declaredType : Type) (value : objnull) : struct (objnull * Type) voption =
    match value with
    | _ when Type.(=) (declaredType, ownDef.Type) -> ValueSome (struct (value, declaredType))
    | null -> ValueNone
    | value ->
        let valueType = value.GetType ()
        let isValueOption = ReflectionHelper.isValueOptionType valueType
        let isOwnValue =
            not (isValueOption || ReflectionHelper.isOptionType valueType)
            || Type.(=) (valueType, ownDef.Type)
            // An enum lists its values, so an option that is one of them is its own, unless it is an option of exactly the CLR type
            // of the enum: that is what a nullable input puts around a value
            || (not (Type.(=) (valueType.GenericTypeArguments[0], ownDef.Type))
                && (tryFindEnumName ownDef value).IsSome)
        if isOwnValue then
            ValueSome (struct (value, declaredType))
        elif isValueOption && value.Equals (Activator.CreateInstance valueType) then
            ValueNone
        else
            tryGetOwnValue ownDef valueType.GenericTypeArguments[0] (Helpers.unwrap value)

let private appendName (builder : StringBuilder) (name : string voption) =
    match name with
    | ValueSome name ->
        builder.Append (name) |> ignore
        true
    | ValueNone -> false

/// Appends a value of the input type as a GraphQL value, or returns false when the value has no literal.
/// The depth is the number of lists and input objects that hold the value, and the declared type is the CLR type
/// that the value is declared with.
let rec private tryAppendValue
    (jsonOptions : JsonSerializerOptions)
    (builder : StringBuilder)
    (depth : int)
    (typeDef : TypeDef)
    (declaredType : Type)
    (value : objnull)
    =
    let struct (ownDef, isNullable) = withoutNullable typeDef
    // An input that is not nullable has no literal for the missing value of its optional member
    let missingValue = if isNullable then ValueSome "null" else ValueNone
    match tryGetOwnValue ownDef declaredType value with
    | ValueNone when isNullable -> appendName builder missingValue
    // An enum may map the null to a value
    | ValueNone
    | ValueSome (struct (null, _)) -> appendName builder (tryFindEnumName ownDef null |> ValueOption.orElse missingValue)
    | ValueSome (struct (value, declaredType)) -> tryAppendPresentValue jsonOptions builder depth ownDef declaredType value

/// Appends a value that is there, of an input type that is not nullable.
and private tryAppendPresentValue
    (jsonOptions : JsonSerializerOptions)
    (builder : StringBuilder)
    (depth : int)
    (typeDef : TypeDef)
    (declaredType : Type)
    (value : obj)
    =
    match typeDef with
    | List itemDef ->
        match value with
        // A string is a sequence of characters, but it is a single list item
        | :? string -> tryAppendValue jsonOptions builder depth itemDef declaredType value
        | :? IEnumerable when depth = MaxDepth -> false
        | :? IEnumerable as items ->
            let itemType = getItemType declaredType items
            builder.Append ('[') |> ignore
            let printed =
                items
                |> Seq.cast<obj>
                |> tryAppendSeparated builder (tryAppendValue jsonOptions builder (depth + 1) itemDef itemType)
            builder.Append (']') |> ignore
            printed
        // Input coercion accepts a single item in place of a list
        | _ -> tryAppendValue jsonOptions builder depth itemDef declaredType value
    // A value that is not one of the enum values has no literal
    | Enum _ -> appendName builder (tryFindEnumName typeDef value)
    | Scalar scalarDef ->
        match scalarDef.CoerceOutput value with
        | Some serialized -> tryAppendSerialized jsonOptions builder serialized
        // A value that the scalar cannot serialize has no literal
        | None -> false
    | InputObject objectDef ->
        let objectType = value.GetType ()
        let fieldProperties =
            objectDef.Fields
            |> Array.vchoose (fun field ->
                tryFindFieldProperty objectType field.Name
                |> ValueOption.map (fun property -> struct (field, property))
            )
        // The value of a field without a property is unknown
        if depth = MaxDepth || fieldProperties.Length < objectDef.Fields.Length then
            false
        else
            builder.Append ('{') |> ignore
            let printed =
                fieldProperties
                |> Seq.vchoose (fun struct (field, property) ->
                    tryGetFieldValue property value
                    |> ValueOption.map (fun struct (fieldValue, declaredType) -> struct (field, declaredType, fieldValue))
                )
                |> tryAppendSeparated builder (fun struct (field, declaredType, fieldValue) ->
                    builder.Append(field.Name).Append(": ") |> ignore
                    tryAppendValue jsonOptions builder (depth + 1) field.TypeDef declaredType fieldValue
                )
            builder.Append ('}') |> ignore
            printed
    // A custom input type, like the object list filter, defines only how its value is read, not how it is written
    | _ -> false

/// <summary>
/// Prints a value of an input type as a GraphQL value literal, the format in which introspection reports
/// the default value of an argument or an input object field.
/// </summary>
/// <remarks>
/// <para>
/// An enum value is printed as the name of its <see cref="T:FSharp.Data.GraphQL.Types.EnumValue`1"/>,
/// a scalar value as its output coercion serializes it, and an input object with the GraphQL names of its fields.
/// </para>
/// <para>
/// The function never throws: the introspected schema backs the validation of every request,
/// so a default value that fails to print must not fail them all.
/// </para>
/// </remarks>
/// <param name="jsonOptions">
/// The JSON options of the schema. They serialize a scalar value that has no literal of its own, like a date,
/// the same way they serialize it in a response.
/// </param>
/// <param name="typeDef">The input type of the value.</param>
/// <param name="value">The value to print.</param>
/// <returns>
/// The literal, or <see cref="ValueNone"/> when the value has none: an enum value that is not one of the enum values,
/// a float that is not a number or is infinite, a text with half of a surrogate pair, a value that its scalar cannot
/// serialize or serializes to null,
/// a missing value of an input that is not nullable, a value of a custom input type, like the object list filter,
/// an input object that has no property for one of its fields, or a value that nests more than 64 lists and input
/// objects, like one that references itself.
/// </returns>
let tryPrint (jsonOptions : JsonSerializerOptions) (typeDef : InputDef) (value : objnull) : string voption =
    let builder = StringBuilder ()
    let printed =
        try
            // The definition of an argument or of an input object field takes a default value of the CLR type of the input
            tryAppendValue jsonOptions builder 0 typeDef typeDef.Type value
        with _ ->
            // An output coercion, a property getter or a JSON converter of a custom type has thrown
            false
    if printed then
        ValueSome (builder.ToString ())
    else
        ValueNone
