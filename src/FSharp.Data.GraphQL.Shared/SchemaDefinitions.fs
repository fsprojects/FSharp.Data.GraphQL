// The MIT License (MIT)
// Copyright (c) 2016 Bazinga Technologies Inc
namespace FSharp.Data.GraphQL.Types

open System
open System.Reflection
open System.Collections.Generic
open System.Text.Json
open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Ast
open FSharp.Data.GraphQL.Types
open FSharp.Data.GraphQL.Validation
open FSharp.Quotations

[<AutoOpen>]
module SchemaDefinitions =

    module Errors =

        type InputValue with

            member inputValue.GetCoerceError(destinationType) =
                let getMessage inputType value = $"Inline value '{value}' of type %s{inputType} cannot be converted into %s{destinationType}"
                let message =
                    match inputValue with
                    | IntValue value -> getMessage "integer" value
                    | FloatValue value -> getMessage "float" value
                    | BooleanValue value -> getMessage "boolean" value
                    | StringValue value -> getMessage "string" value
                    | NullValue ->  $"Inline value 'null' cannot be converted into {destinationType}"
                    | EnumValue value ->  getMessage "enum" value
                    | value -> raise <| NotSupportedException $"{value} cannot be passed as scalar input"
                Error [{ new IGQLError with member _.Message = message }]

            member inputValue.GetCoerceRangeError(destinationType, minValue, maxValue) =
                let getMessage inputType value = $"Inline value '{value}' of type %s{inputType} cannot be converted into %s{destinationType} of range from {minValue} to {maxValue}"
                let message =
                    match inputValue with
                    | IntValue value -> getMessage "integer" value
                    | FloatValue value -> getMessage "float" value
                    | BooleanValue value -> getMessage "boolean" value
                    | StringValue value -> getMessage "string" value
                    | NullValue ->  $"Inline value 'null' cannot be converted into {destinationType}"
                    | EnumValue value ->  getMessage "enum" value
                    | value -> raise <| NotSupportedException $"{value} cannot be passed as scalar input"
                Error [{ new IGQLError with member _.Message = message }]

        type JsonElement with

            member e.GetDeserializeError(destinationType, minValue, maxValue ) =
                let jsonValue = match e.ValueKind with JsonValueKind.String -> e.GetString() | _ -> e.GetRawText()
                Error [{ new IGQLError with member _.Message = $"JSON value '{jsonValue}' of kind '{e.ValueKind}' cannot be deserialized into %s{destinationType} of range from {minValue} to {maxValue}" }]

            member e.GetDeserializeError(destinationType) =
                let jsonValue = match e.ValueKind with JsonValueKind.String -> e.GetString() | _ -> e.GetRawText()
                Error [{ new IGQLError with member _.Message = $"JSON value '{jsonValue}' of kind '{e.ValueKind}' cannot be deserialized into %s{destinationType}" }]

        let getParseRangeError (destinationType, minValue, maxValue) value =
            Error [{ new IGQLError with member _.Message = $"Inline value '%s{value}' cannot be parsed into %s{destinationType} of range from {minValue} to {maxValue}" }]

        let getParseError destinationType value =
            Error [{ new IGQLError with member _.Message = $"Inline value '%s{value}' cannot be parsed into %s{destinationType}" }]

        module Variables =

            let getVariableNotFoundError (variableName : string) =
                Error [{ new IGQLError with member _.Message = $"A variable '$%s{variableName}' not found" }]

    open System.Globalization
    open Errors

    /// Tries to convert any value to int.
    let coerceIntValue (x : obj) : int option =
        match x with
        | null -> None
        | other ->
            try
                Some(System.Convert.ToInt32 other)
            with _ -> None

    /// Tries to convert any value to int64.
    let coerceLongValue (x : obj) : int64 option =
        match x with
        | null -> None
        | :? int as i -> Some (int64 i)
        | :? int64 as l -> Some(l)
        | :? double as d -> Some(int64 d)
        | :? string as s ->
            match Int64.TryParse(s) with
            | true, i -> Some i
            | false, _ -> None
        | :? bool as b ->
            Some(if b then 1L else 0L)
        | other ->
            try
                Some(System.Convert.ToInt64 other)
            with _ -> None

    /// Tries to convert any value to double.
    let coerceFloatValue (x : obj) : double option =
        match x with
        | null -> None
        | :? int as i -> Some(double i)
        | :? int64 as l -> Some(double l)
        | :? double as d -> Some d
        | :? string as s ->
            match Double.TryParse(s) with
            | true, i -> Some i
            | false, _ -> None
        | :? bool as b ->
            Some(if b then 1.
                 else 0.)
        | other ->
            try
                Some(System.Convert.ToDouble other)
            with _ -> None

    /// Tries to convert any value to bool.
    let coerceBoolValue (x : obj) : bool option =
        match x with
        | null -> None
        | other ->
            try
                Some(System.Convert.ToBoolean other)
            with _ -> None

    /// Tries to convert any value to URI.
    let coerceUriValue (x : obj) : Uri option =
        match x with
        | null -> None
        | :? Uri as u -> Some u
        | :? string as s ->
            match Uri.TryCreate(s, UriKind.RelativeOrAbsolute) with
            | true, uri -> Some uri
            | false, _ -> None
        | other -> None

    /// Tries to convert any value to DateTimeOffset.
    let coerceDateTimeOffsetValue (x : obj) : DateTimeOffset option =
        match x with
        | null -> None
        | :? DateTimeOffset as d -> Some d
        | :? DateTime as d -> Some (DateTimeOffset d)
        | :? string as s ->
            match DateTimeOffset.TryParse(s) with
            | true, date -> Some date
            | false, _ -> None
        | other -> None

    /// Tries to convert any value to DateOnly.
    let coerceDateOnlyValue (x : obj) : DateOnly option =
        match x with
        | null -> None
        | :? DateOnly as d -> Some d
        | :? DateTime as d -> Some (DateOnly.FromDateTime d)
        | :? string as s ->
            match DateOnly.TryParse(s) with
            | true, date -> Some date
            | false, _ -> None
        | other -> None

    /// Tries to convert any value to TimeOnly.
    let coerceTimeOnlyValue (x : obj) : TimeOnly option =
        match x with
        | null -> None
        | :? TimeOnly as d -> Some d
        | :? DateTime as d -> Some (TimeOnly.FromDateTime d)
        | :? string as s ->
            match TimeOnly.TryParse(s) with
            | true, time -> Some time
            | false, _ -> None
        | other -> None

    /// Tries to convert any value to Guid.
    let coerceGuidValue (x : obj) : Guid option =
        match x with
        | null -> None
        | :? Guid as g -> Some g
        | :? string as s ->
            match Guid.TryParse(s) with
            | true, guid -> Some guid
            | false, _ -> None
        | other -> None

    /// Check if provided obj value is an Option and extract its wrapped value as object if possible
    [<return: Struct>]
    let private (|Option|_|) (x : obj) =
        if isNull x then ValueNone
        else
            let t = x.GetType().GetTypeInfo()
            if t.IsGenericType && t.GetGenericTypeDefinition() = typedefof<option<_>> then
                t.GetDeclaredProperty("Value").GetValue(x) |> ValueSome
            else ValueNone

    /// Tries to convert any value to string.
    let coerceStringValue (x : obj) : string option =
        match x with
        | null -> None
        | :? string as s -> Some s
        | :? bool as b ->
            Some(if b then "true"
                 else "false")
        | Option o -> Some(o.ToString())
        | _ -> Some(x.ToString())

    /// Tries to convert any value to string.
    let coerceFileValue (context : IInputExecutionContext) (value : obj) : Result<FileData, string>  =
        match coerceStringValue value with
        | Some fileName -> context.GetFile fileName
        | None -> Error "Only string value can be used as file name"

    /// Tries to convert any value to generic type parameter.
    let coerceIdValue (x : obj) : string option =
        match x with
        | null -> None
        | :? string as s -> Some s
        | Option o -> Some(string o)
        | _ -> Some(string x)


    /// Tries to resolve AST query input to int.
    let coerceIntInput =
        let destinationType = "integer"
        function
        | Variable e when e.ValueKind = JsonValueKind.Number ->
            match e.TryGetInt32() with
            | true, value -> Ok value
            | false, _ -> e.GetDeserializeError(destinationType, Int32.MinValue, Int32.MaxValue)
        | Variable e when e.ValueKind = JsonValueKind.True -> Ok 1
        | Variable e when e.ValueKind = JsonValueKind.False -> Ok 0
        | Variable e -> e.GetDeserializeError (destinationType, Int32.MinValue, Int32.MaxValue)
        // A literal outside of the range is left to the error below, instead of overflowing into another number
        | InlineConstant (IntValue i) when i >= int64 Int32.MinValue && i <= int64 Int32.MaxValue -> Ok (int i)
        | InlineConstant (BooleanValue b) -> Ok (if b then 1 else 0)
        | InlineConstant value -> value.GetCoerceRangeError(destinationType, Int32.MinValue, Int32.MaxValue)

    /// Tries to resolve AST query input to int64.
    let coerceLongInput =
        let destinationType = "integer"
        function
        | Variable e when e.ValueKind = JsonValueKind.Number ->
            match e.TryGetInt64() with
            | true, value -> Ok value
            | false, _ -> e.GetDeserializeError(destinationType, Int64.MinValue, Int64.MaxValue)
        | Variable e when e.ValueKind = JsonValueKind.True -> Ok 1L
        | Variable e when e.ValueKind = JsonValueKind.False -> Ok 0L
        | Variable e -> e.GetDeserializeError (destinationType, Int64.MinValue, Int64.MaxValue)
        | InlineConstant (IntValue i) -> Ok (int64 i)
        | InlineConstant (BooleanValue b) -> Ok(if b then 1L else 0L)
        | InlineConstant value -> value.GetCoerceRangeError(destinationType, Int64.MinValue, Int64.MaxValue)

    /// Tries to resolve AST query input to double.
    let coerceFloatInput =
        let destinationType = "float"
        function
        | Variable e when e.ValueKind = JsonValueKind.Number -> Ok (e.GetDouble())
        | Variable e when e.ValueKind = JsonValueKind.True -> Ok 1.
        | Variable e when e.ValueKind = JsonValueKind.False -> Ok 0.
        | Variable e -> e.GetDeserializeError (destinationType, Double.MinValue, Double.MaxValue)
        | InlineConstant (IntValue i) -> Ok(double i)
        | InlineConstant (FloatValue f) -> Ok f
        | InlineConstant (BooleanValue b) -> Ok(if b then 1. else 0.)
        | InlineConstant value -> value.GetCoerceRangeError(destinationType, Double.MinValue, Double.MaxValue)

    /// Tries to resolve AST query input to string.
    let coerceStringInput =
        let destinationType = "string"
        function
        | Variable e ->
            match e.ValueKind with
            | JsonValueKind.String -> Ok (e.GetString())
            | JsonValueKind.True
            | JsonValueKind.False
            | JsonValueKind.Number -> Ok (e.GetRawText())
            | _ -> e.GetDeserializeError destinationType
        | InlineConstant (IntValue i) -> Ok(i.ToString(CultureInfo.InvariantCulture))
        | InlineConstant (FloatValue f) -> Ok(f.ToString(CultureInfo.InvariantCulture))
        | InlineConstant (StringValue s) -> Ok s
        | InlineConstant (BooleanValue b) -> Ok (if b then "true" else "false")
        | InlineConstant (EnumValue e) -> Ok e
        | InlineConstant value -> value.GetCoerceError destinationType

    let coerceEnumInput =
        function
        | EnumValue e -> Ok e
        | value -> value.GetCoerceError "enum"

    /// Tries to resolve AST query input to bool.
    let coerceBoolInput =
        let destinationType = "boolean"
        function
        | Variable e when e.ValueKind = JsonValueKind.True -> Ok true
        | Variable e when e.ValueKind = JsonValueKind.False -> Ok false
        | Variable e when e.ValueKind = JsonValueKind.Number -> Ok (if e.GetDouble() = 0. then false else true)
        | Variable e -> e.GetDeserializeError destinationType
        | InlineConstant (IntValue i) -> Ok(if i = 0L then false else true)
        | InlineConstant (FloatValue f) -> Ok(if f = 0. then false else true)
        | InlineConstant (BooleanValue b) -> Ok b
        | InlineConstant value -> value.GetCoerceError destinationType

    /// Tries to resolve AST query input to provided generic type.
    let coerceIdInput input : Result<string, IGQLError list> =
        let destinationType = "identifier"
        match input with
        | Variable e when e.ValueKind = JsonValueKind.String -> Ok (e.GetString())
        | Variable e when e.ValueKind = JsonValueKind.Number ->
            try
                e.GetInt64() |> ignore
                Ok (e.GetRawText())
            with :? FormatException ->
                e.GetDeserializeError(destinationType, Int64.MinValue, Int64.MaxValue)
        | Variable e -> e.GetDeserializeError destinationType
        | InlineConstant (IntValue i) -> Ok(string i)
        | InlineConstant (FloatValue i) -> (FloatValue i).GetCoerceRangeError(destinationType, Int64.MinValue, Int64.MaxValue)
        | InlineConstant (StringValue s) -> Ok s
        | InlineConstant value -> value.GetCoerceError destinationType

    /// Tries to resolve AST query input to URI.
    let coerceUriInput =
        let destinationType = "URI"
        function
        | Variable e when e.ValueKind = JsonValueKind.String ->
            match Uri.TryCreate(e.GetString(), UriKind.RelativeOrAbsolute) with
            | true, uri -> Ok uri
            | false, _ -> e.GetDeserializeError destinationType
        | Variable e -> e.GetDeserializeError destinationType
        | InlineConstant (StringValue s) ->
            match Uri.TryCreate(s, UriKind.RelativeOrAbsolute) with
            | true, uri -> Ok uri
            | false, _ -> getParseError destinationType s
        | InlineConstant value -> value.GetCoerceError destinationType

    /// Tries to resolve AST query input to DateTimeOffset.
    let coerceDateTimeOffsetInput =
        let destinationType = "date and time with offset"
        function
        | Variable e when e.ValueKind = JsonValueKind.String ->
            let s = e.GetString()
            match DateTimeOffset.TryParse(s) with
            | true, date -> Ok date
            | false, _ -> e.GetDeserializeError destinationType
        | Variable e -> e.GetDeserializeError destinationType
        | InlineConstant (StringValue s) ->
            match DateTimeOffset.TryParse(s) with
            | true, date -> Ok date
            | false, _ -> getParseRangeError(destinationType, DateTimeOffset.MinValue, DateTimeOffset.MaxValue) s
        | InlineConstant value -> value.GetCoerceRangeError(destinationType, DateTimeOffset.MinValue, DateTimeOffset.MaxValue)

    /// Tries to resolve AST query input to DateOnly.
    let coerceDateOnlyInput =
        let destinationType = "date"
        function
        | Variable e when e.ValueKind = JsonValueKind.String ->
            let s = e.GetString()
            match DateOnly.TryParse(s) with
            | true, date -> Ok date
            | false, _ -> e.GetDeserializeError destinationType
        | Variable e -> e.GetDeserializeError destinationType
        | InlineConstant (StringValue s) ->
            match DateOnly.TryParse(s) with
            | true, date -> Ok date
            | false, _ -> getParseRangeError(destinationType, DateOnly.MinValue, DateOnly.MaxValue) s
        | InlineConstant value -> value.GetCoerceRangeError(destinationType, DateOnly.MinValue, DateOnly.MaxValue)

    /// Tries to resolve AST query input to TimeOnly.
    let coerceTimeOnlyInput =
        let destinationType = "time"
        function
        | Variable e when e.ValueKind = JsonValueKind.String ->
            let s = e.GetString()
            match TimeOnly.TryParse(s) with
            | true, time -> Ok time
            | false, _ -> e.GetDeserializeError destinationType
        | Variable e -> e.GetDeserializeError destinationType
        | InlineConstant (StringValue s) ->
            match TimeOnly.TryParse(s) with
            | true, time -> Ok time
            | false, _ -> getParseRangeError(destinationType, TimeOnly.MinValue, TimeOnly.MaxValue) s
        | InlineConstant value -> value.GetCoerceRangeError(destinationType, TimeOnly.MinValue, TimeOnly.MaxValue)

    /// Tries to resolve AST query input to Guid.
    let coerceGuidInput =
        let destinationType = "GUID"
        function
        | Variable e when e.ValueKind = JsonValueKind.String ->
            let s = e.GetString()
            match Guid.TryParse(s) with
            | true, guid -> Ok guid
            | false, _ -> e.GetDeserializeError destinationType
        | Variable e -> e.GetDeserializeError destinationType
        | InlineConstant (StringValue s) ->
            match Guid.TryParse(s) with
            | true, guid -> Ok guid
            | false, _ -> getParseError destinationType s
        | InlineConstant value -> value.GetCoerceError destinationType

    type TypeWrapperStaticDispatch =

        static member Nullable<'Val>(innerDef : InputOutputDef<'Val>) : NullableDef<'Val> =
            let ofType : TypeDef<'Val> = upcast innerDef
            upcast { NullableDefinition.OfType = ofType }

        static member Nullable<'Val>(innerDef : InputDef<'Val>) : InputDef<'Val option> =
            let ofType : TypeDef<'Val> = upcast innerDef
            upcast { NullableDefinition.OfType = ofType }

        static member Nullable<'Val>(innerDef : OutputDef<'Val>) : OutputDef<'Val option> =
            let ofType : TypeDef<'Val> = upcast innerDef
            upcast { NullableDefinition.OfType = ofType }

        static member StructNullable<'Val>(innerDef : InputOutputDef<'Val>) : StructNullableDef<'Val> =
            let ofType : TypeDef<'Val> = upcast innerDef
            upcast { StructNullableDefinition.OfType = ofType }

        static member StructNullable<'Val>(innerDef : InputDef<'Val>) : InputDef<'Val voption> =
            let ofType : TypeDef<'Val> = upcast innerDef
            upcast { StructNullableDefinition.OfType = ofType }

        static member StructNullable<'Val>(innerDef : OutputDef<'Val>) : OutputDef<'Val voption> =
            let ofType : TypeDef<'Val> = upcast innerDef
            upcast { StructNullableDefinition.OfType = ofType }

        static member ListOf<'Val, 'Seq when 'Seq :> 'Val seq>(innerDef : InputOutputDef<'Val>) : ListOfDef<'Val, 'Seq> =
            let ofType : TypeDef<'Val> = upcast innerDef
            upcast { ListOfDefinition.OfType = ofType }

        static member ListOf<'Val, 'Seq when 'Seq :> 'Val seq>(innerDef : InputDef<'Val>) : InputDef<'Seq> =
            let ofType : TypeDef<'Val> = upcast innerDef
            upcast { ListOfDefinition.OfType = ofType }

        static member ListOf<'Val, 'Seq when 'Seq :> 'Val seq>(innerDef : OutputDef<'Val>) : OutputDef<'Seq> =
            let ofType : TypeDef<'Val> = upcast innerDef
            upcast { ListOfDefinition.OfType = ofType }

    /// Wraps a GraphQL input or output type definition, allowing defining field/argument
    /// to take option of provided value while preserving input/output kind of wrapped type.
    /// Input wrappers produce input definitions, output wrappers produce output definitions,
    /// and wrappers over types implementing both kinds keep both capabilities.
    /// Dispatch is selected at compile time via SRTP.
    let inline Nullable< ^Def, ^Wrapped when (^Def or TypeWrapperStaticDispatch) : (static member Nullable : ^Def -> ^Wrapped) >
        (innerDef : ^Def)
        : ^Wrapped =
        ((^Def or TypeWrapperStaticDispatch) : (static member Nullable : ^Def -> ^Wrapped) innerDef)

    /// Wraps a GraphQL input or output type definition, allowing defining field/argument
    /// to take voption of provided value while preserving input/output kind of wrapped type.
    /// Input wrappers produce input definitions, output wrappers produce output definitions,
    /// and wrappers over types implementing both kinds keep both capabilities.
    /// Dispatch is selected at compile time via SRTP.
    let inline StructNullable< ^Def, ^Wrapped when (^Def or TypeWrapperStaticDispatch) : (static member StructNullable : ^Def -> ^Wrapped) >
        (innerDef : ^Def)
        : ^Wrapped =
        ((^Def or TypeWrapperStaticDispatch) : (static member StructNullable : ^Def -> ^Wrapped) innerDef)

    /// Wraps a GraphQL input or output type definition, allowing defining field/argument
    /// to take collection of provided value while preserving input/output kind of wrapped type.
    /// Input wrappers produce input definitions, output wrappers produce output definitions,
    /// and wrappers over types implementing both kinds keep both capabilities.
    /// Dispatch is selected at compile time via SRTP.
    let inline ListOf< ^Def, ^Wrapped when (^Def or TypeWrapperStaticDispatch) : (static member ListOf : ^Def -> ^Wrapped) >
        (innerDef : ^Def)
        : ^Wrapped =
        ((^Def or TypeWrapperStaticDispatch) : (static member ListOf : ^Def -> ^Wrapped) innerDef)

    let internal variableOrElse other (_ : InputExecutionContextProvider) value (variables : IReadOnlyDictionary<string, obj>)  =
        match value with
        // TODO: Use FSharp.Collection.Immutable
        | VariableName variableName ->
            match variables.TryGetValue variableName with
            | true, value -> Ok value
            // The request omits the variable, which has no entry then, so it gives no value
            | false, _ -> Ok null
        | v -> other v

    /// GraphQL type of int
    let IntType : ScalarDefinition<int> =
        { Name = "Int"
          Description =
              ValueSome
                  "The `Int` scalar type represents non-fractional signed whole numeric values. Int can represent values between -(2^31) and 2^31 - 1."
          CoerceInput = coerceIntInput
          CoerceOutput = coerceIntValue
          AcceptedLiterals = InputLiteralKinds.Int }

    /// GraphQL type of long
    let LongType : ScalarDefinition<int64> =
        { Name = "Long"
          Description =
              ValueSome
                  "The `Long` scalar type represents non-fractional signed whole numeric values. Long can represent values between -(2^63) and 2^63 - 1."
          CoerceInput = coerceLongInput
          CoerceOutput = coerceLongValue
          AcceptedLiterals = InputLiteralKinds.Int }

    /// GraphQL type of boolean
    let BooleanType : ScalarDefinition<bool> =
        { Name = "Boolean"
          Description = ValueSome "The `Boolean` scalar type represents `true` or `false`."
          CoerceInput = coerceBoolInput
          CoerceOutput = coerceBoolValue
          AcceptedLiterals = InputLiteralKinds.Boolean }

    /// GraphQL type of float
    let FloatType : ScalarDefinition<double> =
        { Name = "Float"
          Description =
              ValueSome
                  "The `Float` scalar type represents signed double-precision fractional values as specified by [IEEE 754](http://en.wikipedia.org/wiki/IEEE_floating_point)."
          CoerceInput = coerceFloatInput
          CoerceOutput = coerceFloatValue
          AcceptedLiterals = InputLiteralKinds.Int ||| InputLiteralKinds.Float }

    /// GraphQL type of string
    let StringType : ScalarDefinition<string> =
        { Name = "String"
          Description =
              ValueSome
                  "The `String` scalar type represents textual data, represented as UTF-8 character sequences. The `String` type is most often used by GraphQL to represent free-form human-readable text."
          CoerceInput = coerceStringInput
          CoerceOutput = coerceStringValue
          AcceptedLiterals = InputLiteralKinds.String }

    /// GraphQL type for custom identifier
    let IDType : ScalarDefinition<string> =
        { Name = "ID"
          Description =
              ValueSome
                  "The `ID` scalar type represents a unique identifier, often used to refetch an object or as key for a cache. The `ID` type appears in a JSON response as a String; however, it is not intended to be human-readable. When expected as an input type, any string (such as `\"4\"`) or integer (such as `4`) input value will be accepted as an ID."
          CoerceInput = coerceIdInput
          CoerceOutput = coerceIdValue
          AcceptedLiterals = InputLiteralKinds.String ||| InputLiteralKinds.Int }

    let ObjType : ScalarDefinition<obj> = {
            Name = "Object"
            Description =
               ValueSome
                  "The `Object` scalar type represents textual data, represented as UTF-8 character sequences. The `String` type is most often used by GraphQL to represent free-form human-readable text."
            CoerceInput = (fun o -> Ok (o))
            CoerceOutput = (fun o -> Some (o))
            AcceptedLiterals = InputLiteralKinds.Any
        }

    /// GraphQL type for System.Uri
    let UriType : ScalarDefinition<Uri> =
        { Name = "URI"
          Description =
              ValueSome
                  "The `URI` scalar type represents a string resource identifier compatible with URI standard. The `URI` type appears in a JSON response as a String."
          CoerceInput = coerceUriInput
          CoerceOutput = coerceUriValue
          AcceptedLiterals = InputLiteralKinds.String }

    /// GraphQL type for System.DateTimeOffset
    let DateTimeOffsetType : ScalarDefinition<DateTimeOffset> =
        { Name = "DateTimeOffset"
          Description =
              ValueSome
                  "The `DateTimeOffset` scalar type represents a Date value with Time component. The `DateTimeOffset` type appears in a JSON response as a String representation compatible with ISO-8601 format."
          CoerceInput = coerceDateTimeOffsetInput
          CoerceOutput = coerceDateTimeOffsetValue
          AcceptedLiterals = InputLiteralKinds.String }

    /// GraphQL type for System.DateOnly
    let DateOnlyType : ScalarDefinition<DateOnly> =
        { Name = "DateOnly"
          Description =
              ValueSome
                  "The `DateOnly` scalar type represents a Date value without Time component. The `DateOnly` type appears in a JSON response as a `String` representation of full-date value as specified by [IETF 3339](https://www.ietf.org/rfc/rfc3339.txt)."
          CoerceInput = coerceDateOnlyInput
          CoerceOutput = coerceDateOnlyValue
          AcceptedLiterals = InputLiteralKinds.String }

    /// GraphQL type for System.TimeOnly
    let TimeOnlyType : ScalarDefinition<TimeOnly> =
        { Name = "TimeOnly"
          Description =
              ValueSome
                  "The `TimeOnly` scalar type represents a Time value without Date component. The `TimeOnly` type appears in a JSON response as a `String` representation of full-time value as specified by [IETF 3339](https://www.ietf.org/rfc/rfc3339.txt)."
          CoerceInput = coerceTimeOnlyInput
          CoerceOutput = coerceTimeOnlyValue
          AcceptedLiterals = InputLiteralKinds.String }

    /// GraphQL type for System.Guid
    let GuidType : ScalarDefinition<Guid> =
        { Name = "Guid"
          Description =
              ValueSome
                  "The `Guid` scalar type represents a Globally Unique Identifier value. It's a 128-bit long byte key, that can be serialized to string."
          CoerceInput = coerceGuidInput
          CoerceOutput = coerceGuidValue
          AcceptedLiterals = InputLiteralKinds.String }

    /// Defines a file that is uploaded with a request
    let FileType : InputCustomDefinition<FileData> = {
        Name = "File"
        Description =
            ValueSome
                "The `File` type represents a file on one or more fields of an object in an object list. The filter is represented by a JSON object where the fields are the complemented by specific suffixes to represent a query."
        CoerceInput =
            (fun inputContext input variables ->
                let getFileData fileKey =
                    let inputExecutionContext = inputContext()
                    let fileData = inputExecutionContext.GetFile fileKey
                    match fileData with
                    | Ok data -> Ok data
                    | Error errorMessage -> IGQLError.createResultErrorList errorMessage

                match input with
                | InlineConstant c ->
                    match c with
                    | StringValue strValue -> getFileData strValue
                    | VariableName varName ->
                        let fileData : FileData | null =
                            match variables.TryGetValue varName with
                            | true, null -> null
                            | true, value -> value :?> FileData
                            | false, _ -> null
                        Ok fileData
                    | _ -> IGQLError.createResultErrorList "Only a string value or a variable with a string value can be used as a file name."
                | Variable json ->
                    match (json |> InputValue.OfJsonElement) with
                    | StringValue str -> getFileData str
                    | _ -> IGQLError.createResultErrorList "Only a variable with a string value can be used as a file name.")
        AcceptedLiterals = InputLiteralKinds.String
    }

    /// <summary>
    /// GraphQL <c>@include</c> directive.
    /// </summary>
    let IncludeDirective : DirectiveDef =
        { Name = "include"
          Description =
              ValueSome "Directs the executor to include this field or fragment only when the `if` argument is true."
          Locations =
              DirectiveLocation.FIELD ||| DirectiveLocation.FRAGMENT_SPREAD ||| DirectiveLocation.INLINE_FRAGMENT
          Args =
              [| { InputFieldDefinition.Name = "if"
                   Description = ValueSome "Included when true."
                   IsSkippable = false
                   TypeDef = BooleanType
                   DefaultValue = ValueNone
                   ExecuteInput = variableOrElse (InlineConstant >> coerceBoolInput >> Result.map box) } |] }

    /// <summary>
    /// GraphQL <c>@skip</c> directive.
    /// </summary>
    let SkipDirective : DirectiveDef =
        { Name = "skip"
          Description = ValueSome "Directs the executor to skip this field or fragment when the `if` argument is true."
          Locations =
              DirectiveLocation.FIELD ||| DirectiveLocation.FRAGMENT_SPREAD ||| DirectiveLocation.INLINE_FRAGMENT
          Args =
              [| { InputFieldDefinition.Name = "if"
                   Description = ValueSome "Skipped when true."
                   IsSkippable = false
                   TypeDef = BooleanType
                   DefaultValue = ValueNone
                   ExecuteInput = variableOrElse (InlineConstant >> coerceBoolInput >> Result.map box) } |] }

    /// <summary>
    /// The <c>if</c> argument of the <c>@defer</c> and <c>@stream</c> directives: the directive applies only when it is true.
    /// </summary>
    let private incrementalIfArgument =
        { InputFieldDefinition.Name = "if"
          Description = ValueSome "Deferred or streamed only when true."
          IsSkippable = false
          TypeDef = BooleanType
          DefaultValue = ValueSome true
          ExecuteInput = variableOrElse (InlineConstant >> coerceBoolInput >> Result.map box) }

    /// <summary>
    /// The <c>label</c> argument of the <c>@defer</c> and <c>@stream</c> directives, carried by the pending entry that announces the payload.
    /// </summary>
    let private incrementalLabelArgument =
        { InputFieldDefinition.Name = "label"
          Description = ValueSome "An optional label identifying the deferred or streamed payload."
          IsSkippable = false
          TypeDef = Nullable StringType
          DefaultValue = ValueNone
          ExecuteInput = variableOrElse (InlineConstant >> coerceStringInput >> Result.map box) }

    /// <summary>
    /// GraphQL <c>@defer</c> directive.
    /// </summary>
    /// <remarks>
    /// The <see href="https://github.com/graphql/graphql-spec/blob/main/rfcs/DeferStream.md">incremental delivery specification</see>
    /// allows it on fragment spreads and inline fragments; applying it to a single field is an extension of this library.
    /// </remarks>
    let DeferDirective : DirectiveDef =
        { Name = "defer"
          Description = ValueSome "Defers the resolution of this field or fragment"
          Locations = DirectiveLocation.FIELD ||| DirectiveLocation.FRAGMENT_SPREAD ||| DirectiveLocation.INLINE_FRAGMENT
          Args = [| incrementalIfArgument; incrementalLabelArgument |] }

    /// <summary>
    /// GraphQL <c>@stream</c> directive, as the
    /// <see href="https://github.com/graphql/graphql-spec/blob/main/rfcs/DeferStream.md">incremental delivery specification</see>
    /// defines it: on list fields only.
    /// </summary>
    let StreamDirective : DirectiveDef =
        { Name = "stream"
          Description = ValueSome "Streams the resolution of this field or fragment"
          Locations = DirectiveLocation.FIELD
          Args =
              [| incrementalIfArgument
                 incrementalLabelArgument
                 { InputFieldDefinition.Name = "initialCount"
                   Description = ValueSome "The number of list items delivered with the initial payload; the rest is streamed."
                   IsSkippable = false
                   TypeDef = Nullable IntType
                   DefaultValue = ValueSome (Some 0)
                   ExecuteInput = variableOrElse (InlineConstant >> coerceIntInput >> Result.map box) } |] }

    /// <summary>
    /// GraphQL <c>@live</c> directive.
    /// </summary>
    let LiveDirective : DirectiveDef =
        { Name = "live"
          Description = ValueSome "Subscribes for live updates of this field or fragment"
          Locations =
            DirectiveLocation.FIELD ||| DirectiveLocation.FRAGMENT_SPREAD ||| DirectiveLocation.INLINE_FRAGMENT ||| DirectiveLocation.FRAGMENT_DEFINITION
          Args = [||] }

    let inline internal strip (fn : 'In -> 'Out) : obj -> obj = fun i -> upcast fn (i :?> 'In)

    /// Common space for all definition helper methods.
    [<AbstractClass; Sealed>]
    type Define =

        /// <summary>
        /// Creates GraphQL type definition for user defined scalar.
        /// </summary>
        /// <param name="name">Type name. Must be unique in scope of the current schema.</param>
        /// <param name="coerceInput">Function used to resolve .NET object from GraphQL query AST or variable.</param>
        /// <param name="coerceOutput">Function used to cross cast to .NET types.</param>
        /// <param name="description">Optional scalar description. Usefull for generating documentation.</param>
        /// <param name="acceptedLiterals">
        /// Kinds of literals that <paramref name="coerceInput"/> can accept. The validation rejects a document with a literal of
        /// another kind, before anything is executed. By default a literal of any kind is left to <paramref name="coerceInput"/>.
        /// </param>
        static member Scalar(name : string, coerceInput : InputParameterValue -> Result<'T, string>,
                             coerceOutput : obj -> 'T option, [<Struct>] ?description : string,
                             [<Struct>] ?acceptedLiterals : InputLiteralKinds) : ScalarDefinition<'T> =
            { Name = name
              Description = description
              CoerceInput = coerceInput >> Result.mapError (fun msg -> { new IGQLError with member _.Message = msg } |> List.singleton)
              CoerceOutput = coerceOutput
              AcceptedLiterals = defaultValueArg acceptedLiterals InputLiteralKinds.Any }

        /// <summary>
        /// Creates GraphQL type definition for user defined scalar.
        /// </summary>
        /// <param name="name">Type name. Must be unique in scope of the current schema.</param>
        /// <param name="coerceInput">Function used to resolve .NET object from GraphQL query AST or variable.</param>
        /// <param name="coerceOutput">Function used to cross cast to .NET types.</param>
        /// <param name="description">Optional scalar description. Usefull for generating documentation.</param>
        /// <param name="acceptedLiterals">
        /// Kinds of literals that <paramref name="coerceInput"/> can accept. The validation rejects a document with a literal of
        /// another kind, before anything is executed. By default a literal of any kind is left to <paramref name="coerceInput"/>.
        /// </param>
        static member Scalar(name : string, coerceInput : InputParameterValue -> Result<'T, string list>,
                             coerceOutput : obj -> 'T option, [<Struct>] ?description : string,
                             [<Struct>] ?acceptedLiterals : InputLiteralKinds) : ScalarDefinition<'T> =
            { Name = name
              Description = description
              CoerceInput = coerceInput >> Result.mapError (List.map (fun msg -> { new IGQLError with member _.Message = msg }))
              CoerceOutput = coerceOutput
              AcceptedLiterals = defaultValueArg acceptedLiterals InputLiteralKinds.Any }

        /// <summary>
        /// Creates GraphQL type definition for user defined scalar.
        /// </summary>
        /// <param name="name">Type name. Must be unique in scope of the current schema.</param>
        /// <param name="coerceInput">Function used to resolve .NET object from GraphQL query AST or variable.</param>
        /// <param name="coerceOutput">Function used to cross cast to .NET types.</param>
        /// <param name="description">Optional scalar description. Usefull for generating documentation.</param>
        /// <param name="acceptedLiterals">
        /// Kinds of literals that <paramref name="coerceInput"/> can accept. The validation rejects a document with a literal of
        /// another kind, before anything is executed. By default a literal of any kind is left to <paramref name="coerceInput"/>.
        /// </param>
        static member Scalar(name : string, coerceInput : InputParameterValue -> Result<'T, IGQLError>,
                             coerceOutput : obj -> 'T option, [<Struct>] ?description : string,
                             [<Struct>] ?acceptedLiterals : InputLiteralKinds) : ScalarDefinition<'T> =
            { Name = name
              Description = description
              CoerceInput = coerceInput >> Result.mapError List.singleton
              CoerceOutput = coerceOutput
              AcceptedLiterals = defaultValueArg acceptedLiterals InputLiteralKinds.Any }

        /// <summary>
        /// Creates GraphQL type definition for user defined scalar.
        /// </summary>
        /// <param name="name">Type name. Must be unique in scope of the current schema.</param>
        /// <param name="coerceInput">Function used to resolve .NET object from GraphQL query AST or variable.</param>
        /// <param name="coerceOutput">Function used to cross cast to .NET types.</param>
        /// <param name="description">Optional scalar description. Usefull for generating documentation.</param>
        /// <param name="acceptedLiterals">
        /// Kinds of literals that <paramref name="coerceInput"/> can accept. The validation rejects a document with a literal of
        /// another kind, before anything is executed. By default a literal of any kind is left to <paramref name="coerceInput"/>.
        /// </param>
        static member Scalar(name : string, coerceInput : InputParameterValue -> Result<'T, IGQLError list>,
                             coerceOutput : obj -> 'T option, [<Struct>] ?description : string,
                             [<Struct>] ?acceptedLiterals : InputLiteralKinds) : ScalarDefinition<'T> =
            { Name = name
              Description = description
              CoerceInput = coerceInput
              CoerceOutput = coerceOutput
              AcceptedLiterals = defaultValueArg acceptedLiterals InputLiteralKinds.Any }

        /// <summary>
        /// Creates GraphQL type definition for user defined wrapped scalar.
        /// </summary>
        /// <param name="name">Type name. Must be unique in scope of the current schema.</param>
        /// <param name="coerceInput">Function used to resolve .NET object from GraphQL query AST or variable.</param>
        /// <param name="coerceOutput">Function used to cross cast to .NET types.</param>
        /// <param name="description">Optional scalar description. Usefull for generating documentation.</param>
        /// <param name="acceptedLiterals">
        /// Kinds of literals that <paramref name="coerceInput"/> can accept. The validation rejects a document with a literal of
        /// another kind, before anything is executed. By default a literal of any kind is left to <paramref name="coerceInput"/>.
        /// </param>
        static member WrappedScalar(name : string, coerceInput : InputParameterValue -> Result<'Wrapper, string>,
                                    coerceOutput : obj -> 'Primitive option, [<Struct>] ?description : string,
                                    [<Struct>] ?acceptedLiterals : InputLiteralKinds) : ScalarDefinition<'Primitive, 'Wrapper> =
            { Name = name
              Description = description
              CoerceInput = coerceInput >> Result.mapError (fun msg -> { new IGQLError with member _.Message = msg } |> List.singleton)
              CoerceOutput = coerceOutput
              AcceptedLiterals = defaultValueArg acceptedLiterals InputLiteralKinds.Any }

        /// <summary>
        /// Creates GraphQL type definition for user defined wrapped scalar.
        /// </summary>
        /// <param name="name">Type name. Must be unique in scope of the current schema.</param>
        /// <param name="coerceInput">Function used to resolve .NET object from GraphQL query AST or variable.</param>
        /// <param name="coerceOutput">Function used to cross cast to .NET types.</param>
        /// <param name="description">Optional scalar description. Usefull for generating documentation.</param>
        /// <param name="acceptedLiterals">
        /// Kinds of literals that <paramref name="coerceInput"/> can accept. The validation rejects a document with a literal of
        /// another kind, before anything is executed. By default a literal of any kind is left to <paramref name="coerceInput"/>.
        /// </param>
        static member WrappedScalar(name : string, coerceInput : InputParameterValue -> Result<'Wrapper, string list>,
                                    coerceOutput : obj -> 'Primitive option, [<Struct>] ?description : string,
                                    [<Struct>] ?acceptedLiterals : InputLiteralKinds) : ScalarDefinition<'Primitive, 'Wrapper> =
            { Name = name
              Description = description
              CoerceInput = coerceInput >> Result.mapError (List.map (fun msg -> { new IGQLError with member _.Message = msg }))
              CoerceOutput = coerceOutput
              AcceptedLiterals = defaultValueArg acceptedLiterals InputLiteralKinds.Any }

        /// <summary>
        /// Creates GraphQL type definition for user defined wrapped scalar.
        /// </summary>
        /// <param name="name">Type name. Must be unique in scope of the current schema.</param>
        /// <param name="coerceInput">Function used to resolve .NET object from GraphQL query AST or variable.</param>
        /// <param name="coerceOutput">Function used to cross cast to .NET types.</param>
        /// <param name="description">Optional scalar description. Usefull for generating documentation.</param>
        /// <param name="acceptedLiterals">
        /// Kinds of literals that <paramref name="coerceInput"/> can accept. The validation rejects a document with a literal of
        /// another kind, before anything is executed. By default a literal of any kind is left to <paramref name="coerceInput"/>.
        /// </param>
        static member WrappedScalar(name : string, coerceInput : InputParameterValue -> Result<'Wrapper, IGQLError>,
                                    coerceOutput : obj -> 'Primitive option, [<Struct>] ?description : string,
                                    [<Struct>] ?acceptedLiterals : InputLiteralKinds) : ScalarDefinition<'Primitive, 'Wrapper> =
            { Name = name
              Description = description
              CoerceInput = coerceInput >> Result.mapError List.singleton
              CoerceOutput = coerceOutput
              AcceptedLiterals = defaultValueArg acceptedLiterals InputLiteralKinds.Any }

        /// <summary>
        /// Creates GraphQL type definition for user defined wrapped scalar.
        /// </summary>
        /// <param name="name">Type name. Must be unique in scope of the current schema.</param>
        /// <param name="coerceInput">Function used to resolve .NET object from GraphQL query AST or variable.</param>
        /// <param name="coerceOutput">Function used to cross cast to .NET types.</param>
        /// <param name="description">Optional scalar description. Usefull for generating documentation.</param>
        /// <param name="acceptedLiterals">
        /// Kinds of literals that <paramref name="coerceInput"/> can accept. The validation rejects a document with a literal of
        /// another kind, before anything is executed. By default a literal of any kind is left to <paramref name="coerceInput"/>.
        /// </param>
        static member WrappedScalar(name : string, coerceInput : InputParameterValue -> Result<'Wrapper, IGQLError list>,
                                    coerceOutput : obj -> 'Primitive option, [<Struct>] ?description : string,
                                    [<Struct>] ?acceptedLiterals : InputLiteralKinds) : ScalarDefinition<'Primitive, 'Wrapper> =
            { Name = name
              Description = description
              CoerceInput = coerceInput
              CoerceOutput = coerceOutput
              AcceptedLiterals = defaultValueArg acceptedLiterals InputLiteralKinds.Any }

        /// <summary>
        /// Creates GraphQL type definition for user defined enums.
        /// </summary>
        /// <param name="name">Type name. Must be unique in scope of the current schema.</param>
        /// <param name="options">List of enum value cases.</param>
        /// <param name="description">Optional enum description. Usefull for generating documentation.</param>
        static member Enum(name : string, options : EnumValue<'Val> list, [<Struct>] ?description : string) : EnumDef<'Val> =
            upcast { EnumDefinition.Name = name
                     Description = description
                     Options = options |> List.toArray }

        /// <summary>
        /// Creates a single enum option to be used as argument in <see cref="Schema.Enum"/>.
        /// </summary>
        /// <param name="name">Enum value name. Must be unique in scope of the defining enum.</param>
        /// <param name="value">
        /// .NET value associated with target enum value. All enum values are represented as strings in GraphQL type system.
        /// Enum value will be stringified using 'ToString()' method when passing to a client.
        /// </param>
        /// <param name="description">Optional enum value description. Usefull for generating documentation.</param>
        /// <param name="deprecationReason">If set, marks an enum value as deprecated.</param>
        static member EnumValue(name : string, value : 'Val, [<Struct>] ?description : string, [<Struct>] ?deprecationReason : string) : EnumValue<'Val> =
            { Name = name
              Description = description
              Value = value
              DeprecationReason = deprecationReason }

        /// <summary>
        /// Creates GraphQL custom output object type. It can be used as a valid output but not an input object
        /// (see <see cref="InputObject"/> for more details).
        /// </summary>
        /// <param name="name">Type name. Must be unique in scope of the current schema.</param>
        /// <param name="fields">List of fields defined by the current object. </param>
        /// <param name="description">Optional object description. Usefull for generating documentation.</param>
        /// <param name="interfaces">
        /// List of implemented interfaces. Object must explicitly define all fields from all interfaces it implements.
        /// </param>
        /// <param name="isTypeOf">
        /// Optional function used to determine if provided .NET object instance matches current object definition.
        /// </param>
        static member Object(name : string, fields : FieldDef<'Val> list, [<Struct>] ?description : string,
                             [<Struct>] ?interfaces : InterfaceDef list, [<Struct>] ?isTypeOf : obj -> bool) : ObjectDef<'Val> =
            upcast { ObjectDefinition.Name = name
                     Description = description
                     FieldsFn =
                         lazy (fields
                               |> List.map (fun f -> f.Name, f)
                               |> Map.ofList)
                     Implements = defaultValueArg (ValueOption.map List.toArray interfaces) [||]
                     IsTypeOf = isTypeOf }

        /// <summary>
        /// Creates a custom GraphQL input object type. Unlike GraphQL objects, input objects are valid input types,
        /// that can be included in GraphQL query strings. Input object maps to a .NET type, which can be standard
        /// .NET class or struct, or a F# record.
        /// </summary>
        /// <param name="name">Type name. Must be unique in scope of the current schema.</param>
        /// <param name="fields">List of input fields defined by the current input object. </param>
        /// <param name="description">Optional input object description. Useful for generating documentation.</param>
        static member InputObject(name : string, fields : InputFieldDef list, [<Struct>] ?description : string) : InputObjectDefinition<'Out> =
            { Name = name
              Description = description
              Fields = lazy (fields |> List.toArray)
              Validator = GQLValidator.empty
              ExecuteInput = Unchecked.defaultof<_> }

        /// <summary>
        /// Creates a custom GraphQL input object type. Unlike GraphQL objects, input objects are valid input types,
        /// that can be included in GraphQL query strings. Input object maps to a .NET type, which can be standard
        /// .NET class or struct, or a F# record.
        /// </summary>
        /// <param name="name">Type name. Must be unique in scope of the current schema.</param>
        /// <param name="fields">List of input fields defined by the current input object. </param>
        /// <param name="validator">Object validator.</param>
        /// <param name="description">Optional input object description. Useful for generating documentation.</param>
        static member InputObject(name : string, fields : InputFieldDef list, validator: GQLValidator<'Out>, [<Struct>] ?description : string) : InputObjectDefinition<'Out> =
            { Name = name
              Description = description
              Fields = lazy (fields |> List.toArray)
              Validator = validator
              ExecuteInput = Unchecked.defaultof<_> }

        /// <summary>
        /// Creates the top level subscription object that holds all of the possible subscriptions as fields.
        /// </summary>
        /// <param name="name">Top level name. Must be unique in scope of the current schema.</param>
        /// <param name="fields">List of subscription fields to be defined for the schema. </param>
        /// <param name="description">Optional description. Usefull for generating documentation.</param>
        static member SubscriptionObject<'Val>(name: string, fields: SubscriptionFieldDef<'Val> list, [<Struct>] ?description: string):SubscriptionObjectDefinition<'Val> =
            { Name = name
              Fields = (fields |> List.map (fun f -> f.Name, f) |> Map.ofList)
              Description = description }

        /// <summary>
        /// Creates field defined inside object types with automatically generated field resolve function.
        /// Field name must match object's property or field.
        /// </summary>
        /// <param name="name">Field name. Must be unique in scope of the defining object.</param>
        /// <param name="typedef">GraphQL type definition of the current field's type.</param>
        /// <param name="description">Optional field description. Usefull for generating documentation.</param>
        /// <param name="args">Optional list of arguments used to parametrize field resolution.</param>
        /// <param name="deprecationReason">If set, marks current field as deprecated.</param>
        static member AutoField(name : string, typedef : #OutputDef<'Res>, [<Struct>] ?description: string, [<Struct>] ?args: InputFieldDef list, [<Struct>] ?deprecationReason: string) : FieldDef<'Val, 'Res> =
            upcast { FieldDefinition.Name = name
                     Description = description
                     TypeDef = typedef
                     Resolve = Resolve.defaultResolve<'Val, 'Res> name
                     Args = defaultValueArg args [] |> Array.ofList
                     DeprecationReason = deprecationReason
                     Metadata = Metadata.Empty }

        /// <summary>
        /// Creates field defined inside interfaces. When used for objects may cause runtime exceptions due to
        /// lack of resolve function supplied. To use auto generated resolvers use <see cref="AutoField"/>.
        /// </summary>
        /// <param name="name">Field name. Must be unique in scope of the defining object.</param>
        /// <param name="typedef">GraphQL type definition of the current field's type.</param>
        /// <param name="deprecationReason">Deprecation reason.</param>
        static member Field(name : string, typedef : #OutputDef<'Res>, [<Struct>] ?deprecationReason : string) : FieldDef<'Val, 'Res> =
            upcast { FieldDefinition.Name = name
                     Description = ValueNone
                     TypeDef = typedef
                     Resolve = Undefined
                     Args = [||]
                     DeprecationReason = deprecationReason
                     Metadata = Metadata.Empty }

        /// <summary>
        /// Creates field defined inside object type.
        /// </summary>
        /// <param name="name">Field name. Must be unique in scope of the defining object.</param>
        /// <param name="typedef">GraphQL type definition of the current field's type.</param>
        /// <param name="resolve">Expression used to resolve value from defining object.</param>
        /// <param name="deprecationReason">Deprecation reason.</param>
        static member Field(name : string, typedef : #OutputDef<'Res>,
                            [<ReflectedDefinition(true)>] resolve : Expr<ResolveFieldContext -> 'Val -> 'Res>,
                            [<Struct>] ?deprecationReason : string) : FieldDef<'Val, 'Res> =
            upcast { FieldDefinition.Name = name
                     Description = ValueNone
                     TypeDef = typedef
                     Resolve = Sync(typeof<'Val>, typeof<'Res>, resolve)
                     Args = [||]
                     DeprecationReason = deprecationReason
                     Metadata = Metadata.Empty }

        /// <summary>
        /// Creates field defined inside object type.
        /// </summary>
        /// <param name="name">Field name. Must be unique in scope of the defining object.</param>
        /// <param name="typedef">GraphQL type definition of the current field's type.</param>
        /// <param name="description">Optional field description. Usefull for generating documentation.</param>
        /// <param name="resolve">Expression used to resolve value from defining object.</param>
        /// <param name="deprecationReason">Deprecation reason.</param>
        static member Field(name : string, typedef : #OutputDef<'Res>, description : string,
                            [<ReflectedDefinition(true)>] resolve : Expr<ResolveFieldContext -> 'Val -> 'Res>,
                            [<Struct>] ?deprecationReason : string) : FieldDef<'Val, 'Res> =

            upcast { FieldDefinition.Name = name
                     Description = ValueSome description
                     TypeDef = typedef
                     Resolve = Sync(typeof<'Val>, typeof<'Res>, resolve)
                     Args = [||]
                     DeprecationReason = deprecationReason
                     Metadata = Metadata.Empty }

        /// <summary>
        /// Creates field defined inside object type.
        /// </summary>
        /// <param name="name">Field name. Must be unique in scope of the defining object.</param>
        /// <param name="typedef">GraphQL type definition of the current field's type.</param>
        /// <param name="args">List of field arguments used to parametrize resolve expression output.</param>
        /// <param name="resolve">Expression used to resolve value from defining object.</param>
        /// <param name="deprecationReason">Deprecation reason.</param>
        static member Field(name : string, typedef : #OutputDef<'Res>, args : InputFieldDef list,
                            [<ReflectedDefinition(true)>] resolve : Expr<ResolveFieldContext -> 'Val -> 'Res>,
                            [<Struct>] ?deprecationReason : string) : FieldDef<'Val, 'Res> =
            upcast { FieldDefinition.Name = name
                     Description = ValueNone
                     TypeDef = typedef
                     Resolve = Sync(typeof<'Val>, typeof<'Res>, resolve)
                     Args = args |> List.toArray
                     DeprecationReason = deprecationReason
                     Metadata = Metadata.Empty }

        /// <summary>
        /// Creates field defined inside object type.
        /// </summary>
        /// <param name="name">Field name. Must be unique in scope of the defining object.</param>
        /// <param name="typedef">GraphQL type definition of the current field's type.</param>
        /// <param name="description">Optional field description. Usefull for generating documentation.</param>
        /// <param name="args">List of field arguments used to parametrize resolve expression output.</param>
        /// <param name="resolve">Expression used to resolve value from defining object.</param>
        static member Field(name : string, typedef : #OutputDef<'Res>, description : string, args : InputFieldDef list,
                            [<ReflectedDefinition(true)>] resolve : Expr<ResolveFieldContext -> 'Val -> 'Res>,
                            [<Struct>] ?deprecationReason : string) : FieldDef<'Val, 'Res> =
            upcast { FieldDefinition.Name = name
                     Description = ValueSome description
                     TypeDef = typedef
                     Resolve = Sync(typeof<'Val>, typeof<'Res>, resolve)
                     Args = args |> List.toArray
                     DeprecationReason = deprecationReason
                     Metadata = Metadata.Empty }

        /// <summary>
        /// Creates field defined inside object type with asynchronously resolved value.
        /// </summary>
        /// <param name="name">Field name. Must be unique in scope of the defining object.</param>
        /// <param name="typedef">GraphQL type definition of the current field's type.</param>
        /// <param name="resolve">Expression used to resolve value from defining object.</param>
        /// <param name="deprecationReason">Deprecation reason.</param>
        static member AsyncField(name : string, typedef : #OutputDef<'Res>,
                                 [<ReflectedDefinition(true)>] resolve : Expr<ResolveFieldContext -> 'Val -> Async<'Res>>,
                                 [<Struct>] ?deprecationReason : string) : FieldDef<'Val, 'Res> =
            upcast { FieldDefinition.Name = name
                     Description = ValueNone
                     TypeDef = typedef
                     Resolve = Async(typeof<'Val>, typeof<'Res>, resolve)
                     Args = [||]
                     DeprecationReason = deprecationReason
                     Metadata = Metadata.Empty }

        /// <summary>
        /// Creates field defined inside object type with asynchronously resolved value.
        /// </summary>
        /// <param name="name">Field name. Must be unique in scope of the defining object.</param>
        /// <param name="typedef">GraphQL type definition of the current field's type.</param>
        /// <param name="description">Optional field description. Usefull for generating documentation.</param>
        /// <param name="resolve">Expression used to resolve value from defining object.</param>
        /// <param name="deprecationReason">Deprecation reason.</param>
        static member AsyncField(name : string, typedef : #OutputDef<'Res>, description : string,
                                 [<ReflectedDefinition(true)>] resolve : Expr<ResolveFieldContext -> 'Val -> Async<'Res>>,
                                 [<Struct>] ?deprecationReason : string) : FieldDef<'Val, 'Res> =
            upcast { FieldDefinition.Name = name
                     Description = ValueSome description
                     TypeDef = typedef
                     Resolve = Async(typeof<'Val>, typeof<'Res>, resolve)
                     Args = [||]
                     DeprecationReason = deprecationReason
                     Metadata = Metadata.Empty }

        /// <summary>
        /// Creates field defined inside object type with asynchronously resolved value.
        /// </summary>
        /// <param name="name">Field name. Must be unique in scope of the defining object.</param>
        /// <param name="typedef">GraphQL type definition of the current field's type.</param>
        /// <param name="args">List of field arguments used to parametrize resolve expression output.</param>
        /// <param name="resolve">Expression used to resolve value from defining object.</param>
        /// <param name="deprecationReason">Deprecation reason.</param>
        static member AsyncField(name : string, typedef : #OutputDef<'Res>, args : InputFieldDef list,
                                 [<ReflectedDefinition(true)>] resolve : Expr<ResolveFieldContext -> 'Val -> Async<'Res>>,
                                 [<Struct>] ?deprecationReason : string) : FieldDef<'Val, 'Res> =
            upcast { FieldDefinition.Name = name
                     Description = ValueNone
                     TypeDef = typedef
                     Resolve = Async(typeof<'Val>, typeof<'Res>, resolve)
                     Args = args |> List.toArray
                     DeprecationReason = deprecationReason
                     Metadata = Metadata.Empty }

        /// <summary>
        /// Creates field defined inside object type with asynchronously resolved value. Fields is marked as deprecated.
        /// </summary>
        /// <param name="name">Field name. Must be unique in scope of the defining object.</param>
        /// <param name="typedef">GraphQL type definition of the current field's type.</param>
        /// <param name="description">Optional field description. Usefull for generating documentation.</param>
        /// <param name="args">List of field arguments used to parametrize resolve expression output.</param>
        /// <param name="resolve">Expression used to resolve value from defining object.</param>
        /// <param name="deprecationReason">Deprecation reason.</param>
        static member AsyncField(name : string, typedef : #OutputDef<'Res>, description : string,
                                 args : InputFieldDef list,
                                 [<ReflectedDefinition(true)>] resolve : Expr<ResolveFieldContext -> 'Val -> Async<'Res>>,
                                 [<Struct>] ?deprecationReason : string) : FieldDef<'Val, 'Res> =
            upcast { FieldDefinition.Name = name
                     Description = ValueSome description
                     TypeDef = typedef
                     Resolve = Async(typeof<'Val>, typeof<'Res>, resolve)
                     Args = args |> List.toArray
                     DeprecationReason = deprecationReason
                     Metadata = Metadata.Empty }

        /// <summary>
        /// Creates a list field defined inside object type, which items are produced by an asynchronous sequence.
        /// </summary>
        /// <remarks>
        /// <para>
        /// Without directives the sequence is enumerated completely and returned as a list.
        /// With the <c>@stream</c> directive each item is delivered as soon as the sequence produces it,
        /// grouped into batches by <paramref name="batching"/> unless the directive specifies <c>preferredBatchSize</c>.
        /// </para>
        /// <para>
        /// The resolver is captured as a quotation, so a <see langword="taskSeq"/> block that uses
        /// <see langword="let!"/> or <see langword="yield!"/> must be defined in a separate function called from
        /// the resolver.
        /// </para>
        /// </remarks>
        /// <param name="name">Field name. Must be unique in scope of the defining object.</param>
        /// <param name="typedef">GraphQL type definition of the current field's type.</param>
        /// <param name="resolve">Expression used to resolve the asynchronous sequence from defining object.</param>
        /// <param name="batching">Optional grouping of streamed items into batches.</param>
        /// <param name="maxConcurrency">
        /// Maximum number of items resolved, and pulled from the sequence, at the same time when the field is
        /// streamed. Defaults to <see cref="Environment.ProcessorCount"/>. Not applied outside <c>@stream</c>.
        /// </param>
        /// <param name="deprecationReason">Deprecation reason.</param>
        static member TaskSeqField(name : string, typedef : #OutputDef<'Item seq>,
                                   [<ReflectedDefinition(true)>] resolve : Expr<ResolveFieldContext -> 'Val -> IAsyncEnumerable<'Item>>,
                                   [<Struct>] ?batching : StreamBatching<'Item>,
                                   [<Struct>] ?maxConcurrency : int,
                                   [<Struct>] ?deprecationReason : string) : FieldDef<'Val, 'Item seq> =
            upcast { FieldDefinition.Name = name
                     Description = ValueNone
                     TypeDef = typedef
                     Resolve = TaskSeq(typeof<'Val>, typeof<'Item>, resolve, StreamBatching<'Item>.ToStreamingOptions (batching, maxConcurrency))
                     Args = [||]
                     DeprecationReason = deprecationReason
                     Metadata = Metadata.Empty }

        /// <summary>
        /// Creates a list field defined inside object type, which items are produced by an asynchronous sequence.
        /// </summary>
        /// <remarks>
        /// <para>
        /// Without directives the sequence is enumerated completely and returned as a list.
        /// With the <c>@stream</c> directive each item is delivered as soon as the sequence produces it,
        /// grouped into batches by <paramref name="batching"/> unless the directive specifies <c>preferredBatchSize</c>.
        /// </para>
        /// <para>
        /// The resolver is captured as a quotation, so a <see langword="taskSeq"/> block that uses
        /// <see langword="let!"/> or <see langword="yield!"/> must be defined in a separate function called from
        /// the resolver.
        /// </para>
        /// </remarks>
        /// <param name="name">Field name. Must be unique in scope of the defining object.</param>
        /// <param name="typedef">GraphQL type definition of the current field's type.</param>
        /// <param name="description">Field description. Useful for generating documentation.</param>
        /// <param name="resolve">Expression used to resolve the asynchronous sequence from defining object.</param>
        /// <param name="batching">Optional grouping of streamed items into batches.</param>
        /// <param name="maxConcurrency">
        /// Maximum number of items resolved, and pulled from the sequence, at the same time when the field is
        /// streamed. Defaults to <see cref="Environment.ProcessorCount"/>. Not applied outside <c>@stream</c>.
        /// </param>
        /// <param name="deprecationReason">Deprecation reason.</param>
        static member TaskSeqField(name : string, typedef : #OutputDef<'Item seq>, description : string,
                                   [<ReflectedDefinition(true)>] resolve : Expr<ResolveFieldContext -> 'Val -> IAsyncEnumerable<'Item>>,
                                   [<Struct>] ?batching : StreamBatching<'Item>,
                                   [<Struct>] ?maxConcurrency : int,
                                   [<Struct>] ?deprecationReason : string) : FieldDef<'Val, 'Item seq> =
            upcast { FieldDefinition.Name = name
                     Description = ValueSome description
                     TypeDef = typedef
                     Resolve = TaskSeq(typeof<'Val>, typeof<'Item>, resolve, StreamBatching<'Item>.ToStreamingOptions (batching, maxConcurrency))
                     Args = [||]
                     DeprecationReason = deprecationReason
                     Metadata = Metadata.Empty }

        /// <summary>
        /// Creates a list field defined inside object type, which items are produced by an asynchronous sequence.
        /// </summary>
        /// <remarks>
        /// <para>
        /// Without directives the sequence is enumerated completely and returned as a list.
        /// With the <c>@stream</c> directive each item is delivered as soon as the sequence produces it,
        /// grouped into batches by <paramref name="batching"/> unless the directive specifies <c>preferredBatchSize</c>.
        /// </para>
        /// <para>
        /// The resolver is captured as a quotation, so a <see langword="taskSeq"/> block that uses
        /// <see langword="let!"/> or <see langword="yield!"/> must be defined in a separate function called from
        /// the resolver.
        /// </para>
        /// </remarks>
        /// <param name="name">Field name. Must be unique in scope of the defining object.</param>
        /// <param name="typedef">GraphQL type definition of the current field's type.</param>
        /// <param name="args">List of field arguments used to parametrize resolve expression output.</param>
        /// <param name="resolve">Expression used to resolve the asynchronous sequence from defining object.</param>
        /// <param name="batching">Optional grouping of streamed items into batches.</param>
        /// <param name="maxConcurrency">
        /// Maximum number of items resolved, and pulled from the sequence, at the same time when the field is
        /// streamed. Defaults to <see cref="Environment.ProcessorCount"/>. Not applied outside <c>@stream</c>.
        /// </param>
        /// <param name="deprecationReason">Deprecation reason.</param>
        static member TaskSeqField(name : string, typedef : #OutputDef<'Item seq>, args : InputFieldDef list,
                                   [<ReflectedDefinition(true)>] resolve : Expr<ResolveFieldContext -> 'Val -> IAsyncEnumerable<'Item>>,
                                   [<Struct>] ?batching : StreamBatching<'Item>,
                                   [<Struct>] ?maxConcurrency : int,
                                   [<Struct>] ?deprecationReason : string) : FieldDef<'Val, 'Item seq> =
            upcast { FieldDefinition.Name = name
                     Description = ValueNone
                     TypeDef = typedef
                     Resolve = TaskSeq(typeof<'Val>, typeof<'Item>, resolve, StreamBatching<'Item>.ToStreamingOptions (batching, maxConcurrency))
                     Args = args |> List.toArray
                     DeprecationReason = deprecationReason
                     Metadata = Metadata.Empty }

        /// <summary>
        /// Creates a list field defined inside object type, which items are produced by an asynchronous sequence.
        /// </summary>
        /// <remarks>
        /// <para>
        /// Without directives the sequence is enumerated completely and returned as a list.
        /// With the <c>@stream</c> directive each item is delivered as soon as the sequence produces it,
        /// grouped into batches by <paramref name="batching"/> unless the directive specifies <c>preferredBatchSize</c>.
        /// </para>
        /// <para>
        /// The resolver is captured as a quotation, so a <see langword="taskSeq"/> block that uses
        /// <see langword="let!"/> or <see langword="yield!"/> must be defined in a separate function called from
        /// the resolver.
        /// </para>
        /// </remarks>
        /// <param name="name">Field name. Must be unique in scope of the defining object.</param>
        /// <param name="typedef">GraphQL type definition of the current field's type.</param>
        /// <param name="description">Field description. Useful for generating documentation.</param>
        /// <param name="args">List of field arguments used to parametrize resolve expression output.</param>
        /// <param name="resolve">Expression used to resolve the asynchronous sequence from defining object.</param>
        /// <param name="batching">Optional grouping of streamed items into batches.</param>
        /// <param name="maxConcurrency">
        /// Maximum number of items resolved, and pulled from the sequence, at the same time when the field is
        /// streamed. Defaults to <see cref="Environment.ProcessorCount"/>. Not applied outside <c>@stream</c>.
        /// </param>
        /// <param name="deprecationReason">Deprecation reason.</param>
        static member TaskSeqField(name : string, typedef : #OutputDef<'Item seq>, description : string, args : InputFieldDef list,
                                   [<ReflectedDefinition(true)>] resolve : Expr<ResolveFieldContext -> 'Val -> IAsyncEnumerable<'Item>>,
                                   [<Struct>] ?batching : StreamBatching<'Item>,
                                   [<Struct>] ?maxConcurrency : int,
                                   [<Struct>] ?deprecationReason : string) : FieldDef<'Val, 'Item seq> =
            upcast { FieldDefinition.Name = name
                     Description = ValueSome description
                     TypeDef = typedef
                     Resolve = TaskSeq(typeof<'Val>, typeof<'Item>, resolve, StreamBatching<'Item>.ToStreamingOptions (batching, maxConcurrency))
                     Args = args |> List.toArray
                     DeprecationReason = deprecationReason
                     Metadata = Metadata.Empty }

        /// <summary>
        /// Creates a nullable list field defined inside object type, which items are produced by an asynchronous sequence.
        /// </summary>
        /// <remarks>
        /// <para>
        /// Without directives the sequence is enumerated completely and returned as a list.
        /// With the <c>@stream</c> directive each item is delivered as soon as the sequence produces it,
        /// grouped into batches by <paramref name="batching"/> unless the directive specifies <c>preferredBatchSize</c>.
        /// </para>
        /// <para>
        /// The resolver is captured as a quotation, so a <see langword="taskSeq"/> block that uses
        /// <see langword="let!"/> or <see langword="yield!"/> must be defined in a separate function called from
        /// the resolver.
        /// </para>
        /// </remarks>
        /// <param name="name">Field name. Must be unique in scope of the defining object.</param>
        /// <param name="typedef">GraphQL type definition of the current field's type.</param>
        /// <param name="resolve">Expression used to resolve the asynchronous sequence from defining object.</param>
        /// <param name="batching">Optional grouping of streamed items into batches.</param>
        /// <param name="maxConcurrency">
        /// Maximum number of items resolved, and pulled from the sequence, at the same time when the field is
        /// streamed. Defaults to <see cref="Environment.ProcessorCount"/>. Not applied outside <c>@stream</c>.
        /// </param>
        /// <param name="deprecationReason">Deprecation reason.</param>
        static member TaskSeqField(name : string, typedef : #OutputDef<'Item seq option>,
                                   [<ReflectedDefinition(true)>] resolve : Expr<ResolveFieldContext -> 'Val -> IAsyncEnumerable<'Item> option>,
                                   [<Struct>] ?batching : StreamBatching<'Item>,
                                   [<Struct>] ?maxConcurrency : int,
                                   [<Struct>] ?deprecationReason : string) : FieldDef<'Val, 'Item seq option> =
            upcast { FieldDefinition.Name = name
                     Description = ValueNone
                     TypeDef = typedef
                     Resolve = TaskSeq(typeof<'Val>, typeof<'Item>, resolve, StreamBatching<'Item>.ToStreamingOptions (batching, maxConcurrency))
                     Args = [||]
                     DeprecationReason = deprecationReason
                     Metadata = Metadata.Empty }

        /// <summary>
        /// Creates a nullable list field defined inside object type, which items are produced by an asynchronous sequence.
        /// </summary>
        /// <remarks>
        /// <para>
        /// Without directives the sequence is enumerated completely and returned as a list.
        /// With the <c>@stream</c> directive each item is delivered as soon as the sequence produces it,
        /// grouped into batches by <paramref name="batching"/> unless the directive specifies <c>preferredBatchSize</c>.
        /// </para>
        /// <para>
        /// The resolver is captured as a quotation, so a <see langword="taskSeq"/> block that uses
        /// <see langword="let!"/> or <see langword="yield!"/> must be defined in a separate function called from
        /// the resolver.
        /// </para>
        /// </remarks>
        /// <param name="name">Field name. Must be unique in scope of the defining object.</param>
        /// <param name="typedef">GraphQL type definition of the current field's type.</param>
        /// <param name="description">Field description. Useful for generating documentation.</param>
        /// <param name="resolve">Expression used to resolve the asynchronous sequence from defining object.</param>
        /// <param name="batching">Optional grouping of streamed items into batches.</param>
        /// <param name="maxConcurrency">
        /// Maximum number of items resolved, and pulled from the sequence, at the same time when the field is
        /// streamed. Defaults to <see cref="Environment.ProcessorCount"/>. Not applied outside <c>@stream</c>.
        /// </param>
        /// <param name="deprecationReason">Deprecation reason.</param>
        static member TaskSeqField(name : string, typedef : #OutputDef<'Item seq option>, description : string,
                                   [<ReflectedDefinition(true)>] resolve : Expr<ResolveFieldContext -> 'Val -> IAsyncEnumerable<'Item> option>,
                                   [<Struct>] ?batching : StreamBatching<'Item>,
                                   [<Struct>] ?maxConcurrency : int,
                                   [<Struct>] ?deprecationReason : string) : FieldDef<'Val, 'Item seq option> =
            upcast { FieldDefinition.Name = name
                     Description = ValueSome description
                     TypeDef = typedef
                     Resolve = TaskSeq(typeof<'Val>, typeof<'Item>, resolve, StreamBatching<'Item>.ToStreamingOptions (batching, maxConcurrency))
                     Args = [||]
                     DeprecationReason = deprecationReason
                     Metadata = Metadata.Empty }

        /// <summary>
        /// Creates a nullable list field defined inside object type, which items are produced by an asynchronous sequence.
        /// </summary>
        /// <remarks>
        /// <para>
        /// Without directives the sequence is enumerated completely and returned as a list.
        /// With the <c>@stream</c> directive each item is delivered as soon as the sequence produces it,
        /// grouped into batches by <paramref name="batching"/> unless the directive specifies <c>preferredBatchSize</c>.
        /// </para>
        /// <para>
        /// The resolver is captured as a quotation, so a <see langword="taskSeq"/> block that uses
        /// <see langword="let!"/> or <see langword="yield!"/> must be defined in a separate function called from
        /// the resolver.
        /// </para>
        /// </remarks>
        /// <param name="name">Field name. Must be unique in scope of the defining object.</param>
        /// <param name="typedef">GraphQL type definition of the current field's type.</param>
        /// <param name="args">List of field arguments used to parametrize resolve expression output.</param>
        /// <param name="resolve">Expression used to resolve the asynchronous sequence from defining object.</param>
        /// <param name="batching">Optional grouping of streamed items into batches.</param>
        /// <param name="maxConcurrency">
        /// Maximum number of items resolved, and pulled from the sequence, at the same time when the field is
        /// streamed. Defaults to <see cref="Environment.ProcessorCount"/>. Not applied outside <c>@stream</c>.
        /// </param>
        /// <param name="deprecationReason">Deprecation reason.</param>
        static member TaskSeqField(name : string, typedef : #OutputDef<'Item seq option>, args : InputFieldDef list,
                                   [<ReflectedDefinition(true)>] resolve : Expr<ResolveFieldContext -> 'Val -> IAsyncEnumerable<'Item> option>,
                                   [<Struct>] ?batching : StreamBatching<'Item>,
                                   [<Struct>] ?maxConcurrency : int,
                                   [<Struct>] ?deprecationReason : string) : FieldDef<'Val, 'Item seq option> =
            upcast { FieldDefinition.Name = name
                     Description = ValueNone
                     TypeDef = typedef
                     Resolve = TaskSeq(typeof<'Val>, typeof<'Item>, resolve, StreamBatching<'Item>.ToStreamingOptions (batching, maxConcurrency))
                     Args = args |> List.toArray
                     DeprecationReason = deprecationReason
                     Metadata = Metadata.Empty }

        /// <summary>
        /// Creates a nullable list field defined inside object type, which items are produced by an asynchronous sequence.
        /// </summary>
        /// <remarks>
        /// <para>
        /// Without directives the sequence is enumerated completely and returned as a list.
        /// With the <c>@stream</c> directive each item is delivered as soon as the sequence produces it,
        /// grouped into batches by <paramref name="batching"/> unless the directive specifies <c>preferredBatchSize</c>.
        /// </para>
        /// <para>
        /// The resolver is captured as a quotation, so a <see langword="taskSeq"/> block that uses
        /// <see langword="let!"/> or <see langword="yield!"/> must be defined in a separate function called from
        /// the resolver.
        /// </para>
        /// </remarks>
        /// <param name="name">Field name. Must be unique in scope of the defining object.</param>
        /// <param name="typedef">GraphQL type definition of the current field's type.</param>
        /// <param name="description">Field description. Useful for generating documentation.</param>
        /// <param name="args">List of field arguments used to parametrize resolve expression output.</param>
        /// <param name="resolve">Expression used to resolve the asynchronous sequence from defining object.</param>
        /// <param name="batching">Optional grouping of streamed items into batches.</param>
        /// <param name="maxConcurrency">
        /// Maximum number of items resolved, and pulled from the sequence, at the same time when the field is
        /// streamed. Defaults to <see cref="Environment.ProcessorCount"/>. Not applied outside <c>@stream</c>.
        /// </param>
        /// <param name="deprecationReason">Deprecation reason.</param>
        static member TaskSeqField(name : string, typedef : #OutputDef<'Item seq option>, description : string, args : InputFieldDef list,
                                   [<ReflectedDefinition(true)>] resolve : Expr<ResolveFieldContext -> 'Val -> IAsyncEnumerable<'Item> option>,
                                   [<Struct>] ?batching : StreamBatching<'Item>,
                                   [<Struct>] ?maxConcurrency : int,
                                   [<Struct>] ?deprecationReason : string) : FieldDef<'Val, 'Item seq option> =
            upcast { FieldDefinition.Name = name
                     Description = ValueSome description
                     TypeDef = typedef
                     Resolve = TaskSeq(typeof<'Val>, typeof<'Item>, resolve, StreamBatching<'Item>.ToStreamingOptions (batching, maxConcurrency))
                     Args = args |> List.toArray
                     DeprecationReason = deprecationReason
                     Metadata = Metadata.Empty }

        /// <summary>
        /// Creates a struct nullable list field defined inside object type, which items are produced by an asynchronous sequence.
        /// </summary>
        /// <remarks>
        /// <para>
        /// Without directives the sequence is enumerated completely and returned as a list.
        /// With the <c>@stream</c> directive each item is delivered as soon as the sequence produces it,
        /// grouped into batches by <paramref name="batching"/> unless the directive specifies <c>preferredBatchSize</c>.
        /// </para>
        /// <para>
        /// The resolver is captured as a quotation, so a <see langword="taskSeq"/> block that uses
        /// <see langword="let!"/> or <see langword="yield!"/> must be defined in a separate function called from
        /// the resolver.
        /// </para>
        /// </remarks>
        /// <param name="name">Field name. Must be unique in scope of the defining object.</param>
        /// <param name="typedef">GraphQL type definition of the current field's type.</param>
        /// <param name="resolve">Expression used to resolve the asynchronous sequence from defining object.</param>
        /// <param name="batching">Optional grouping of streamed items into batches.</param>
        /// <param name="maxConcurrency">
        /// Maximum number of items resolved, and pulled from the sequence, at the same time when the field is
        /// streamed. Defaults to <see cref="Environment.ProcessorCount"/>. Not applied outside <c>@stream</c>.
        /// </param>
        /// <param name="deprecationReason">Deprecation reason.</param>
        static member TaskSeqField(name : string, typedef : #OutputDef<'Item seq voption>,
                                   [<ReflectedDefinition(true)>] resolve : Expr<ResolveFieldContext -> 'Val -> IAsyncEnumerable<'Item> voption>,
                                   [<Struct>] ?batching : StreamBatching<'Item>,
                                   [<Struct>] ?maxConcurrency : int,
                                   [<Struct>] ?deprecationReason : string) : FieldDef<'Val, 'Item seq voption> =
            upcast { FieldDefinition.Name = name
                     Description = ValueNone
                     TypeDef = typedef
                     Resolve = TaskSeq(typeof<'Val>, typeof<'Item>, resolve, StreamBatching<'Item>.ToStreamingOptions (batching, maxConcurrency))
                     Args = [||]
                     DeprecationReason = deprecationReason
                     Metadata = Metadata.Empty }

        /// <summary>
        /// Creates a struct nullable list field defined inside object type, which items are produced by an asynchronous sequence.
        /// </summary>
        /// <remarks>
        /// <para>
        /// Without directives the sequence is enumerated completely and returned as a list.
        /// With the <c>@stream</c> directive each item is delivered as soon as the sequence produces it,
        /// grouped into batches by <paramref name="batching"/> unless the directive specifies <c>preferredBatchSize</c>.
        /// </para>
        /// <para>
        /// The resolver is captured as a quotation, so a <see langword="taskSeq"/> block that uses
        /// <see langword="let!"/> or <see langword="yield!"/> must be defined in a separate function called from
        /// the resolver.
        /// </para>
        /// </remarks>
        /// <param name="name">Field name. Must be unique in scope of the defining object.</param>
        /// <param name="typedef">GraphQL type definition of the current field's type.</param>
        /// <param name="description">Field description. Useful for generating documentation.</param>
        /// <param name="resolve">Expression used to resolve the asynchronous sequence from defining object.</param>
        /// <param name="batching">Optional grouping of streamed items into batches.</param>
        /// <param name="maxConcurrency">
        /// Maximum number of items resolved, and pulled from the sequence, at the same time when the field is
        /// streamed. Defaults to <see cref="Environment.ProcessorCount"/>. Not applied outside <c>@stream</c>.
        /// </param>
        /// <param name="deprecationReason">Deprecation reason.</param>
        static member TaskSeqField(name : string, typedef : #OutputDef<'Item seq voption>, description : string,
                                   [<ReflectedDefinition(true)>] resolve : Expr<ResolveFieldContext -> 'Val -> IAsyncEnumerable<'Item> voption>,
                                   [<Struct>] ?batching : StreamBatching<'Item>,
                                   [<Struct>] ?maxConcurrency : int,
                                   [<Struct>] ?deprecationReason : string) : FieldDef<'Val, 'Item seq voption> =
            upcast { FieldDefinition.Name = name
                     Description = ValueSome description
                     TypeDef = typedef
                     Resolve = TaskSeq(typeof<'Val>, typeof<'Item>, resolve, StreamBatching<'Item>.ToStreamingOptions (batching, maxConcurrency))
                     Args = [||]
                     DeprecationReason = deprecationReason
                     Metadata = Metadata.Empty }

        /// <summary>
        /// Creates a struct nullable list field defined inside object type, which items are produced by an asynchronous sequence.
        /// </summary>
        /// <remarks>
        /// <para>
        /// Without directives the sequence is enumerated completely and returned as a list.
        /// With the <c>@stream</c> directive each item is delivered as soon as the sequence produces it,
        /// grouped into batches by <paramref name="batching"/> unless the directive specifies <c>preferredBatchSize</c>.
        /// </para>
        /// <para>
        /// The resolver is captured as a quotation, so a <see langword="taskSeq"/> block that uses
        /// <see langword="let!"/> or <see langword="yield!"/> must be defined in a separate function called from
        /// the resolver.
        /// </para>
        /// </remarks>
        /// <param name="name">Field name. Must be unique in scope of the defining object.</param>
        /// <param name="typedef">GraphQL type definition of the current field's type.</param>
        /// <param name="args">List of field arguments used to parametrize resolve expression output.</param>
        /// <param name="resolve">Expression used to resolve the asynchronous sequence from defining object.</param>
        /// <param name="batching">Optional grouping of streamed items into batches.</param>
        /// <param name="maxConcurrency">
        /// Maximum number of items resolved, and pulled from the sequence, at the same time when the field is
        /// streamed. Defaults to <see cref="Environment.ProcessorCount"/>. Not applied outside <c>@stream</c>.
        /// </param>
        /// <param name="deprecationReason">Deprecation reason.</param>
        static member TaskSeqField(name : string, typedef : #OutputDef<'Item seq voption>, args : InputFieldDef list,
                                   [<ReflectedDefinition(true)>] resolve : Expr<ResolveFieldContext -> 'Val -> IAsyncEnumerable<'Item> voption>,
                                   [<Struct>] ?batching : StreamBatching<'Item>,
                                   [<Struct>] ?maxConcurrency : int,
                                   [<Struct>] ?deprecationReason : string) : FieldDef<'Val, 'Item seq voption> =
            upcast { FieldDefinition.Name = name
                     Description = ValueNone
                     TypeDef = typedef
                     Resolve = TaskSeq(typeof<'Val>, typeof<'Item>, resolve, StreamBatching<'Item>.ToStreamingOptions (batching, maxConcurrency))
                     Args = args |> List.toArray
                     DeprecationReason = deprecationReason
                     Metadata = Metadata.Empty }

        /// <summary>
        /// Creates a struct nullable list field defined inside object type, which items are produced by an asynchronous sequence.
        /// </summary>
        /// <remarks>
        /// <para>
        /// Without directives the sequence is enumerated completely and returned as a list.
        /// With the <c>@stream</c> directive each item is delivered as soon as the sequence produces it,
        /// grouped into batches by <paramref name="batching"/> unless the directive specifies <c>preferredBatchSize</c>.
        /// </para>
        /// <para>
        /// The resolver is captured as a quotation, so a <see langword="taskSeq"/> block that uses
        /// <see langword="let!"/> or <see langword="yield!"/> must be defined in a separate function called from
        /// the resolver.
        /// </para>
        /// </remarks>
        /// <param name="name">Field name. Must be unique in scope of the defining object.</param>
        /// <param name="typedef">GraphQL type definition of the current field's type.</param>
        /// <param name="description">Field description. Useful for generating documentation.</param>
        /// <param name="args">List of field arguments used to parametrize resolve expression output.</param>
        /// <param name="resolve">Expression used to resolve the asynchronous sequence from defining object.</param>
        /// <param name="batching">Optional grouping of streamed items into batches.</param>
        /// <param name="maxConcurrency">
        /// Maximum number of items resolved, and pulled from the sequence, at the same time when the field is
        /// streamed. Defaults to <see cref="Environment.ProcessorCount"/>. Not applied outside <c>@stream</c>.
        /// </param>
        /// <param name="deprecationReason">Deprecation reason.</param>
        static member TaskSeqField(name : string, typedef : #OutputDef<'Item seq voption>, description : string, args : InputFieldDef list,
                                   [<ReflectedDefinition(true)>] resolve : Expr<ResolveFieldContext -> 'Val -> IAsyncEnumerable<'Item> voption>,
                                   [<Struct>] ?batching : StreamBatching<'Item>,
                                   [<Struct>] ?maxConcurrency : int,
                                   [<Struct>] ?deprecationReason : string) : FieldDef<'Val, 'Item seq voption> =
            upcast { FieldDefinition.Name = name
                     Description = ValueSome description
                     TypeDef = typedef
                     Resolve = TaskSeq(typeof<'Val>, typeof<'Item>, resolve, StreamBatching<'Item>.ToStreamingOptions (batching, maxConcurrency))
                     Args = args |> List.toArray
                     DeprecationReason = deprecationReason
                     Metadata = Metadata.Empty }

        /// <summary>
        /// Creates a custom defined field using a custom field execution function.
        /// </summary>
        /// <param name="name">Field name. Must be unique in scope of the defining object.</param>
        /// <param name="execField">Expression used to execute the field.</param>
        static member CustomField(name : string, [<ReflectedDefinition(true)>] execField : Expr<ExecuteField>) : FieldDef<'Val, obj> =
            upcast { FieldDefinition.Name = name
                     Description = ValueNone
                     TypeDef = ObjType
                     Resolve = ResolveExpr(execField)
                     Args = [||]
                     DeprecationReason = ValueNone
                     Metadata = Metadata.Empty }

        /// <summary>
        /// Creates a subscription field inside object type.
        /// </summary>
        /// <param name="name">Field name. Must be unique in scope of the defining object.</param>
        /// <param name="rootdef">GraphQL type definition of the root field's type.</param>
        /// <param name="outputdef">GraphQL type definition of the current field's type.</param>
        /// <param name="filter">A filter function which decides if the field should be published to clients or not, by returning it as Some or None.</param>
        static member SubscriptionField(name: string, rootdef: #OutputDef<'Root>, outputdef: #OutputDef<'Output>,
                                        [<ReflectedDefinition(true)>] filter: Expr<ResolveFieldContext -> 'Root -> 'Input -> 'Output option>): SubscriptionFieldDef<'Root, 'Input, 'Output> =
            upcast { Name = name
                     Description = ValueNone
                     RootTypeDef = rootdef
                     OutputTypeDef = outputdef
                     DeprecationReason = ValueNone
                     Args = [||]
                     Filter = Resolve.Filter(typeof<'Root>, typeof<'Input>, typeof<'Output>, filter)
                     Metadata = Metadata.Empty
                     TagsResolver = fun _ -> Seq.empty }

        /// <summary>
        /// Creates a subscription field inside object type.
        /// </summary>
        /// <param name="name">Field name. Must be unique in scope of the defining object.</param>
        /// <param name="rootdef">GraphQL type definition of the root field's type.</param>
        /// <param name="outputdef">GraphQL type definition of the current field's type.</param>
        /// <param name="filter">A filter function which decides if the field should be published to clients or not, by returning it as Some or None.</param>
        /// <param name="tagsResolver">A function that resolves subscription tags, used to choose which filter functions will be used when publishing to subscribers.</param>
        static member SubscriptionField(name: string, rootdef: #OutputDef<'Root>, outputdef: #OutputDef<'Output>,
                                        [<ReflectedDefinition(true)>] filter: Expr<ResolveFieldContext -> 'Root -> 'Input -> 'Output option>,
                                        tagsResolver : TagsResolver): SubscriptionFieldDef<'Root, 'Input, 'Output> =
            upcast { Name = name
                     Description = ValueNone
                     RootTypeDef = rootdef
                     OutputTypeDef = outputdef
                     DeprecationReason = ValueNone
                     Args = [||]
                     Filter = Resolve.Filter(typeof<'Root>, typeof<'Input>, typeof<'Output>, filter)
                     Metadata = Metadata.Empty
                     TagsResolver = tagsResolver }

        /// <summary>
        /// Creates a subscription field inside object type.
        /// </summary>
        /// <param name="name">Field name. Must be unique in scope of the defining object.</param>
        /// <param name="rootdef">GraphQL type definition of the root field's type.</param>
        /// <param name="outputdef">GraphQL type definition of the current field's type.</param>
        /// <param name="description">Optional field description. Usefull for generating documentation.</param>
        /// <param name="filter">A filter function which decides if the field should be published to clients or not, by returning it as Some or None.</param>
        static member SubscriptionField(name: string, rootdef: #OutputDef<'Root>, outputdef: #OutputDef<'Output>,
                                        description: string,
                                        [<ReflectedDefinition(true)>] filter: Expr<ResolveFieldContext -> 'Root -> 'Input -> 'Output option>): SubscriptionFieldDef<'Root, 'Input, 'Output> =
            upcast { Name = name
                     Description = ValueSome description
                     RootTypeDef = rootdef
                     OutputTypeDef = outputdef
                     DeprecationReason = ValueNone
                     Args = [||]
                     Filter = Resolve.Filter(typeof<'Root>, typeof<'Input>, typeof<'Output>, filter)
                     Metadata = Metadata.Empty
                     TagsResolver = fun _ -> Seq.empty }

        /// <summary>
        /// Creates a subscription field inside object type.
        /// </summary>
        /// <param name="name">Field name. Must be unique in scope of the defining object.</param>
        /// <param name="rootdef">GraphQL type definition of the root field's type.</param>
        /// <param name="outputdef">GraphQL type definition of the current field's type.</param>
        /// <param name="description">Optional field description. Usefull for generating documentation.</param>
        /// <param name="filter">A filter function which decides if the field should be published to clients or not, by returning it as Some or None.</param>
        /// <param name="tagsResolver">A function that resolves subscription tags, used to choose which filter functions will be used when publishing to subscribers.</param>
        static member SubscriptionField(name: string, rootdef: #OutputDef<'Root>, outputdef: #OutputDef<'Output>,
                                        description: string,
                                        [<ReflectedDefinition(true)>] filter: Expr<ResolveFieldContext -> 'Root -> 'Input -> 'Output option>,
                                        tagsResolver : TagsResolver): SubscriptionFieldDef<'Root, 'Input, 'Output> =
            upcast { Name = name
                     Description = ValueSome description
                     RootTypeDef = rootdef
                     OutputTypeDef = outputdef
                     DeprecationReason = ValueNone
                     Args = [||]
                     Filter = Resolve.Filter(typeof<'Root>, typeof<'Input>, typeof<'Output>, filter)
                     Metadata = Metadata.Empty
                     TagsResolver = tagsResolver }

        /// <summary>
        /// Creates a subscription field inside object type.
        /// </summary>
        /// <param name="name">Field name. Must be unique in scope of the defining object.</param>
        /// <param name="rootdef">GraphQL type definition of the root field's type.</param>
        /// <param name="outputdef">GraphQL type definition of the current field's type.</param>
        /// <param name="description">Optional field description. Usefull for generating documentation.</param>
        /// <param name="args">List of field arguments used to parametrize resolve expression output.</param>
        /// <param name="filter">A filter function which decides if the field should be published to clients or not, by returning it as Some or None.</param>
        static member SubscriptionField(name: string, rootdef: #OutputDef<'Root>, outputdef: #OutputDef<'Output>,
                                        description: string,
                                        args: InputFieldDef list,
                                        [<ReflectedDefinition(true)>] filter: Expr<ResolveFieldContext -> 'Root -> 'Input -> 'Output option>): SubscriptionFieldDef<'Root, 'Input, 'Output> =
            upcast { Name = name
                     Description = ValueSome description
                     RootTypeDef = rootdef
                     OutputTypeDef = outputdef
                     DeprecationReason = ValueNone
                     Args = args |> List.toArray
                     Filter = Resolve.Filter(typeof<'Root>, typeof<'Input>, typeof<'Output>, filter)
                     Metadata = Metadata.Empty
                     TagsResolver = fun _ -> Seq.empty }

        /// <summary>
        /// Creates a subscription field inside object type.
        /// </summary>
        /// <param name="name">Field name. Must be unique in scope of the defining object.</param>
        /// <param name="rootdef">GraphQL type definition of the root field's type.</param>
        /// <param name="outputdef">GraphQL type definition of the current field's type.</param>
        /// <param name="description">Optional field description. Usefull for generating documentation.</param>
        /// <param name="args">List of field arguments used to parametrize resolve expression output.</param>
        /// <param name="filter">A filter function which decides if the field should be published to clients or not, by returning it as Some or None.</param>
        /// <param name="tagsResolver">A function that resolves subscription tags, used to choose which filter functions will be used when publishing to subscribers.</param>
        static member SubscriptionField(name: string, rootdef: #OutputDef<'Root>, outputdef: #OutputDef<'Output>,
                                        description: string,
                                        args: InputFieldDef list,
                                        [<ReflectedDefinition(true)>] filter: Expr<ResolveFieldContext -> 'Root -> 'Input -> 'Output option>,
                                        tagsResolver : TagsResolver): SubscriptionFieldDef<'Root, 'Input, 'Output> =
            upcast { Name = name
                     Description = ValueSome description
                     RootTypeDef = rootdef
                     OutputTypeDef = outputdef
                     DeprecationReason = ValueNone
                     Args = args |> List.toArray
                     Filter = Resolve.Filter(typeof<'Root>, typeof<'Input>, typeof<'Output>, filter)
                     Metadata = Metadata.Empty
                     TagsResolver = tagsResolver }

        /// <summary>
        /// Creates a subscription field inside object type. Field is marked as deprecated.
        /// </summary>
        /// <param name="name">Field name. Must be unique in scope of the defining object.</param>
        /// <param name="rootdef">GraphQL type definition of the root field's type.</param>
        /// <param name="outputdef">GraphQL type definition of the current field's type.</param>
        /// <param name="description">Optional field description. Usefull for generating documentation.</param>
        /// <param name="args">List of field arguments used to parametrize resolve expression output.</param>
        /// <param name="filter">A filter function which decides if the field should be published to clients or not, by returning it as Some or None.</param>
        /// <param name="deprecationReason">Deprecation reason.</param>
        static member SubscriptionField(name: string, rootdef: #OutputDef<'Root>, outputdef: #OutputDef<'Output>,
                                        description: string,
                                        args: InputFieldDef list,
                                        [<ReflectedDefinition(true)>] filter: Expr<ResolveFieldContext -> 'Root -> 'Input -> 'Output option>,
                                        deprecationReason : string): SubscriptionFieldDef<'Root, 'Input, 'Output> =
            upcast { Name = name
                     Description = ValueSome description
                     RootTypeDef = rootdef
                     OutputTypeDef = outputdef
                     DeprecationReason = ValueSome deprecationReason
                     Args = args |> List.toArray
                     Filter = Resolve.Filter(typeof<'Root>, typeof<'Input>, typeof<'Output>, filter)
                     Metadata = Metadata.Empty
                     TagsResolver = fun _ -> Seq.empty }

        /// <summary>
        /// Creates a subscription field inside object type.
        /// </summary>
        /// <param name="name">Field name. Must be unique in scope of the defining object.</param>
        /// <param name="rootdef">GraphQL type definition of the root field's type.</param>
        /// <param name="outputdef">GraphQL type definition of the current field's type.</param>
        /// <param name="description">Optional field description. Usefull for generating documentation.</param>
        /// <param name="args">List of field arguments used to parametrize resolve expression output.</param>
        /// <param name="filter">A filter function which decides if the field should be published to clients or not, by returning it as Some or None.</param>
        /// <param name="tagsResolver">A function that resolves subscription tags, used to choose which filter functions will be used when publishing to subscribers.</param>
        /// <param name="deprecationReason">Deprecation reason.</param>
        static member SubscriptionField(name: string, rootdef: #OutputDef<'Root>, outputdef: #OutputDef<'Output>,
                                        description: string,
                                        args: InputFieldDef list,
                                        [<ReflectedDefinition(true)>] filter: Expr<ResolveFieldContext -> 'Root -> 'Input -> 'Output option>,
                                        tagsResolver : TagsResolver,
                                        deprecationReason : string): SubscriptionFieldDef<'Root, 'Input, 'Output> =
            upcast { Name = name
                     Description = ValueSome description
                     RootTypeDef = rootdef
                     OutputTypeDef = outputdef
                     DeprecationReason = ValueSome deprecationReason
                     Args = args |> List.toArray
                     Filter = Resolve.Filter(typeof<'Root>, typeof<'Input>, typeof<'Output>, filter)
                     Metadata = Metadata.Empty
                     TagsResolver = tagsResolver }

        /// <summary>
        /// Creates a subscription field inside object type, with asynchronously resolved value.
        /// </summary>
        /// <param name="name">Field name. Must be unique in scope of the defining object.</param>
        /// <param name="rootdef">GraphQL type definition of the root field's type.</param>
        /// <param name="outputdef">GraphQL type definition of the current field's type.</param>
        /// <param name="filter">A filter function which decides if the field should be published to clients or not, by returning it as Some or None.</param>
        static member AsyncSubscriptionField(name: string, rootdef: #OutputDef<'Root>, outputdef: #OutputDef<'Output>,
                                             [<ReflectedDefinition(true)>] filter: Expr<ResolveFieldContext -> 'Root -> 'Input -> Async<'Output option>>): SubscriptionFieldDef<'Root, 'Input, 'Output> =
            upcast { Name = name
                     Description = ValueNone
                     RootTypeDef = rootdef
                     OutputTypeDef = outputdef
                     DeprecationReason = ValueNone
                     Args = [||]
                     Filter = Resolve.AsyncFilter(typeof<'Root>, typeof<'Input>, typeof<'Output>, filter)
                     Metadata = Metadata.Empty
                     TagsResolver = fun _ -> Seq.empty }

        /// <summary>
        /// Creates a subscription field inside object type, with asynchronously resolved value.
        /// </summary>
        /// <param name="name">Field name. Must be unique in scope of the defining object.</param>
        /// <param name="rootdef">GraphQL type definition of the root field's type.</param>
        /// <param name="outputdef">GraphQL type definition of the current field's type.</param>
        /// <param name="filter">A filter function which decides if the field should be published to clients or not, by returning it as Some or None.</param>
        /// <param name="tagsResolver">A function that resolves subscription tags, used to choose which filter functions will be used when publishing to subscribers.</param>
        static member AsyncSubscriptionField(name: string, rootdef: #OutputDef<'Root>, outputdef: #OutputDef<'Output>,
                                             [<ReflectedDefinition(true)>] filter: Expr<ResolveFieldContext -> 'Root -> 'Input -> Async<'Output option>>,
                                             tagsResolver : TagsResolver): SubscriptionFieldDef<'Root, 'Input, 'Output> =
            upcast { Name = name
                     Description = ValueNone
                     RootTypeDef = rootdef
                     OutputTypeDef = outputdef
                     DeprecationReason = ValueNone
                     Args = [||]
                     Filter = Resolve.AsyncFilter(typeof<'Root>, typeof<'Input>, typeof<'Output>, filter)
                     Metadata = Metadata.Empty
                     TagsResolver = tagsResolver }

        /// <summary>
        /// Creates a subscription field inside object type, with asynchronously resolved value.
        /// </summary>
        /// <param name="name">Field name. Must be unique in scope of the defining object.</param>
        /// <param name="rootdef">GraphQL type definition of the root field's type.</param>
        /// <param name="outputdef">GraphQL type definition of the current field's type.</param>
        /// <param name="description">Optional field description. Usefull for generating documentation.</param>
        /// <param name="filter">A filter function which decides if the field should be published to clients or not, by returning it as Some or None.</param>
        static member AsyncSubscriptionField(name: string, rootdef: #OutputDef<'Root>, outputdef: #OutputDef<'Output>,
                                             description: string,
                                             [<ReflectedDefinition(true)>] filter: Expr<ResolveFieldContext -> 'Root -> 'Input -> Async<'Output option>>): SubscriptionFieldDef<'Root, 'Input, 'Output> =
            upcast { Name = name
                     Description = ValueSome description
                     RootTypeDef = rootdef
                     OutputTypeDef = outputdef
                     DeprecationReason = ValueNone
                     Args = [||]
                     Filter = Resolve.AsyncFilter(typeof<'Root>, typeof<'Input>, typeof<'Output>, filter)
                     Metadata = Metadata.Empty
                     TagsResolver = fun _ -> Seq.empty }

        /// <summary>
        /// Creates a subscription field inside object type, with asynchronously resolved value.
        /// </summary>
        /// <param name="name">Field name. Must be unique in scope of the defining object.</param>
        /// <param name="rootdef">GraphQL type definition of the root field's type.</param>
        /// <param name="outputdef">GraphQL type definition of the current field's type.</param>
        /// <param name="description">Optional field description. Usefull for generating documentation.</param>
        /// <param name="filter">A filter function which decides if the field should be published to clients or not, by returning it as Some or None.</param>
        /// <param name="tagsResolver">A function that resolves subscription tags, used to choose which filter functions will be used when publishing to subscribers.</param>
        static member AsyncSubscriptionField(name: string, rootdef: #OutputDef<'Root>, outputdef: #OutputDef<'Output>,
                                             description: string,
                                             [<ReflectedDefinition(true)>] filter: Expr<ResolveFieldContext -> 'Root -> 'Input -> Async<'Output option>>,
                                             tagsResolver : TagsResolver): SubscriptionFieldDef<'Root, 'Input, 'Output> =
            upcast { Name = name
                     Description = ValueSome description
                     RootTypeDef = rootdef
                     OutputTypeDef = outputdef
                     DeprecationReason = ValueNone
                     Args = [||]
                     Filter = Resolve.AsyncFilter(typeof<'Root>, typeof<'Input>, typeof<'Output>, filter)
                     Metadata = Metadata.Empty
                     TagsResolver = tagsResolver }

        /// <summary>
        /// Creates a subscription field inside object type, with asynchronously resolved value.
        /// </summary>
        /// <param name="name">Field name. Must be unique in scope of the defining object.</param>
        /// <param name="rootdef">GraphQL type definition of the root field's type.</param>
        /// <param name="outputdef">GraphQL type definition of the current field's type.</param>
        /// <param name="description">Optional field description. Usefull for generating documentation.</param>
        /// <param name="args">List of field arguments used to parametrize resolve expression output.</param>
        /// <param name="filter">A filter function which decides if the field should be published to clients or not, by returning it as Some or None.</param>
        static member AsyncSubscriptionField(name: string, rootdef: #OutputDef<'Root>, outputdef: #OutputDef<'Output>,
                                             description: string,
                                             args: InputFieldDef list,
                                             [<ReflectedDefinition(true)>] filter: Expr<ResolveFieldContext -> 'Root -> 'Input -> Async<'Output option>>): SubscriptionFieldDef<'Root, 'Input, 'Output> =
            upcast { Name = name
                     Description = ValueSome description
                     RootTypeDef = rootdef
                     OutputTypeDef = outputdef
                     DeprecationReason = ValueNone
                     Args = args |> List.toArray
                     Filter = Resolve.AsyncFilter(typeof<'Root>, typeof<'Input>, typeof<'Output>, filter)
                     Metadata = Metadata.Empty
                     TagsResolver = fun _ -> Seq.empty }

        /// <summary>
        /// Creates a subscription field inside object type, with asynchronously resolved value.
        /// </summary>
        /// <param name="name">Field name. Must be unique in scope of the defining object.</param>
        /// <param name="rootdef">GraphQL type definition of the root field's type.</param>
        /// <param name="outputdef">GraphQL type definition of the current field's type.</param>
        /// <param name="description">Optional field description. Usefull for generating documentation.</param>
        /// <param name="args">List of field arguments used to parametrize resolve expression output.</param>
        /// <param name="filter">A filter function which decides if the field should be published to clients or not, by returning it as Some or None.</param>
        /// <param name="tagsResolver">A function that resolves subscription tags, used to choose which filter functions will be used when publishing to subscribers.</param>
        static member AsyncSubscriptionField(name: string, rootdef: #OutputDef<'Root>, outputdef: #OutputDef<'Output>,
                                             description: string,
                                             args: InputFieldDef list,
                                             [<ReflectedDefinition(true)>] filter: Expr<ResolveFieldContext -> 'Root -> 'Input -> Async<'Output option>>,
                                             tagsResolver : TagsResolver): SubscriptionFieldDef<'Root, 'Input, 'Output> =
            upcast { Name = name
                     Description = ValueSome description
                     RootTypeDef = rootdef
                     OutputTypeDef = outputdef
                     DeprecationReason = ValueNone
                     Args = args |> List.toArray
                     Filter = Resolve.AsyncFilter(typeof<'Root>, typeof<'Input>, typeof<'Output>, filter)
                     Metadata = Metadata.Empty
                     TagsResolver = tagsResolver }

        /// <summary>
        /// Creates a subscription field inside object type, with asynchronously resolved value. Field is marked as deprecated.
        /// </summary>
        /// <param name="name">Field name. Must be unique in scope of the defining object.</param>
        /// <param name="rootdef">GraphQL type definition of the root field's type.</param>
        /// <param name="outputdef">GraphQL type definition of the current field's type.</param>
        /// <param name="description">Optional field description. Usefull for generating documentation.</param>
        /// <param name="args">List of field arguments used to parametrize resolve expression output.</param>
        /// <param name="filter">A filter function which decides if the field should be published to clients or not, by returning it as Some or None.</param>
        /// <param name="deprecationReason">Deprecation reason.</param>
        static member AsyncSubscriptionField(name: string, rootdef: #OutputDef<'Root>, outputdef: #OutputDef<'Output>,
                                             description: string,
                                             args: InputFieldDef list,
                                             [<ReflectedDefinition(true)>] filter: Expr<ResolveFieldContext -> 'Root -> 'Input -> Async<'Output option>>,
                                             deprecationReason : string): SubscriptionFieldDef<'Root, 'Input, 'Output> =
            upcast { Name = name
                     Description = ValueSome description
                     RootTypeDef = rootdef
                     OutputTypeDef = outputdef
                     DeprecationReason = ValueSome deprecationReason
                     Args = args |> List.toArray
                     Filter = Resolve.AsyncFilter(typeof<'Root>, typeof<'Input>, typeof<'Output>, filter)
                     Metadata = Metadata.Empty
                     TagsResolver = fun _ -> Seq.empty }

        /// <summary>
        /// Creates a subscription field inside object type, with asynchronously resolved value.
        /// </summary>
        /// <param name="name">Field name. Must be unique in scope of the defining object.</param>
        /// <param name="rootdef">GraphQL type definition of the root field's type.</param>
        /// <param name="outputdef">GraphQL type definition of the current field's type.</param>
        /// <param name="description">Optional field description. Usefull for generating documentation.</param>
        /// <param name="args">List of field arguments used to parametrize resolve expression output.</param>
        /// <param name="filter">A filter function which decides if the field should be published to clients or not, by returning it as Some or None.</param>
        /// <param name="tagsResolver">A function that resolves subscription tags, used to choose which filter functions will be used when publishing to subscribers.</param>
        /// <param name="deprecationReason">Deprecation reason.</param>
        static member AsyncSubscriptionField(name: string, rootdef: #OutputDef<'Root>, outputdef: #OutputDef<'Output>,
                                             description: string,
                                             args: InputFieldDef list,
                                             [<ReflectedDefinition(true)>] filter: Expr<ResolveFieldContext -> 'Root -> 'Input -> Async<'Output option>>,
                                             tagsResolver : TagsResolver,
                                             deprecationReason : string): SubscriptionFieldDef<'Root, 'Input, 'Output> =
            upcast { Name = name
                     Description = ValueSome description
                     RootTypeDef = rootdef
                     OutputTypeDef = outputdef
                     DeprecationReason = ValueSome deprecationReason
                     Args = args |> List.toArray
                     Filter = Resolve.AsyncFilter(typeof<'Root>, typeof<'Input>, typeof<'Output>, filter)
                     Metadata = Metadata.Empty
                     TagsResolver = tagsResolver }


        /// <summary>
        /// Creates an input field. Input fields are used like ordinary fileds in case of <see cref="InputObject"/>s,
        /// and can be used to define arguments to objects and interfaces fields.
        /// </summary>
        /// <param name="name">
        /// Field name. Must be unique in scope of the defining input object or withing field's argument list.
        /// </param>
        /// <param name="typedef">GraphQL type definition of the current input type</param>
        /// <param name="defaultValue">If defined, this value will be used when no matching input has been provided by the requester.</param>
        /// <param name="description">Optional input description. Usefull for generating documentation.</param>
        static member Input(name : string, typedef : #InputDef<'In>, [<Struct>] ?defaultValue : 'In, [<Struct>] ?description : string) : InputFieldDef =
            upcast { InputFieldDefinition.Name = name
                     Description = description
                     IsSkippable = false
                     TypeDef = typedef
                     DefaultValue = defaultValue
                     ExecuteInput = Unchecked.defaultof<ExecuteInput> }

        /// <summary>
        /// Creates an input field. Input fields are used like ordinary fileds in case of <see cref="InputObject"/>s,
        /// and can be used to define arguments to objects and interfaces fields.
        /// </summary>
        /// <param name="name">
        /// Field name. Must be unique in scope of the defining input object or withing field's argument list.
        /// </param>
        /// <param name="typedef">GraphQL type definition of the current input type</param>
        /// <param name="defaultValue">If defined, this value will be used when no matching input has been provided by the requester.</param>
        /// <param name="description">Optional input description. Usefull for generating documentation.</param>
        static member SkippableInput(name : string, typedef : #InputDef<'In>, [<Struct>] ?description : string) : InputFieldDef =
            let typedef : InputDef<'In> = upcast typedef
            upcast { InputFieldDefinition.Name = name
                     Description = description |> ValueOption.map (fun s -> s + " Skip this field if you want to avoid saving it")
                     IsSkippable = true
                     TypeDef =
                         match (box typedef) with
                         | :? NullableDef<'In> as n -> (n :> InputDef<'In option>)
                         | _ -> Nullable typedef
                     DefaultValue = ValueNone
                     ExecuteInput = Unchecked.defaultof<ExecuteInput> }

        /// <summary>
        /// Creates a custom GraphQL interface type. It's needs to be implemented by object types and should not be used alone.
        /// </summary>
        /// <param name="name">Type name. Must be unique in scope of the current schema.</param>
        /// <param name="fields">List of fields defined by the current interface.</param>
        /// <param name="description">Optional input description. Usefull for generating documentation.</param>
        /// <param name="resolveType">Optional function used to resolve actual Object definition of the .NET object provided as an input.</param>
        static member Interface(name : string, fields : FieldDef<'Val> list, [<Struct>] ?description : string,
                                [<Struct>] ?resolveType : obj -> ObjectDef) : InterfaceDef<'Val> =
            upcast { InterfaceDefinition.Name = name
                     Description = description
                     FieldsFn = fun () -> fields |> List.toArray
                     ResolveType = resolveType }

        /// <summary>
        /// Creates a custom GraphQL union type, materialized as one of the types defined. It can be used as interface/object type field.
        /// In order to work with F# discriminated unions, <paramref name="resolveValue"/> function may be used to unwrap objects
        /// nested as discriminated union cases.
        /// </summary>
        /// <param name="name">Type name. Must be unique in scope of the current schema.</param>
        /// <param name="options">Interfaces or objects used as union cases.</param>
        /// <param name="resolveValue">Given F# discriminated union as input, returns .NET object valid with one of the defined GraphQL union cases.</param>
        /// <param name="resolveType">Resolves an Object definition of one of possible types, give input object.</param>
        /// <param name="description">Optional union description. Usefull for generating documentation.</param>
        static member Union(name : string, options : ObjectDef list, resolveValue : 'In -> 'Out,
                            [<Struct>] ?resolveType : 'In -> ObjectDef, [<Struct>] ?description : string) : UnionDef<'In> =
            upcast { UnionDefinition.Name = name
                     Description = description
                     Options = options |> List.toArray
                     ResolveType = resolveType
                     ResolveValue = resolveValue }

    /// Common space for all definition helper that use the other definitions and must access them lazily.
    [<AbstractClass; Sealed>]
    type DefineRec =

        /// <summary>
        /// Creates a GraphQL custom output object type that has a field of a type that references this object type recursively.
        /// It can be used as a valid output but not as an input object
        /// (see <see cref="InputObject"/> for more details).
        /// </summary>
        /// <param name="name">Type name. Must be unique in scope of the current schema.</param>
        /// <param name="fieldsFn">
        /// Function which generates a list of fields defined by the current object. Usefull, when object defines recursive dependencies.
        /// </param>
        /// <param name="description">Optional object description. Usefull for generating documentation.</param>
        /// <param name="interfaces">
        /// List of implemented interfaces. Object must explicitly define all fields from all interfaces it implements.
        /// </param>
        /// <param name="isTypeOf">
        /// Optional function used to determine if provided .NET object instance matches current object definition.
        /// </param>
        static member Object(name : string, fieldsFn : unit -> FieldDef<'Val> list, [<Struct>] ?description : string,
                             [<Struct>] ?interfaces : InterfaceDef list, [<Struct>] ?isTypeOf : obj -> bool) : ObjectDef<'Val> =
            upcast { ObjectDefinition.Name = name
                     Description = description
                     FieldsFn =
                         lazy (fieldsFn()
                               |> List.map (fun f -> f.Name, f)
                               |> Map.ofList)
                     Implements = defaultValueArg (ValueOption.map List.toArray interfaces) [||]
                     IsTypeOf = isTypeOf }

        /// <summary>
        /// Creates a custom GraphQL input object type. Unlike GraphQL objects, input objects are valid input types,
        /// that can be included in GraphQL query strings. Input object maps to a .NET type, which can be standard
        /// .NET class or struct, or a F# record.
        /// </summary>
        /// <param name="name">Type name. Must be unique in scope of the current schema.</param>
        /// <param name="fieldsFn">
        /// Function which generates a list of input fields defined by the current input object. Useful, when object defines recursive dependencies.
        /// </param>
        /// <param name="description">Optional input object description. Useful for generating documentation.</param>
        static member InputObject(name : string, fieldsFn : unit -> InputFieldDef list, [<Struct>] ?description : string) : InputObjectDefinition<'Out> =
            { Name = name
              Fields = lazy (fieldsFn () |> List.toArray)
              Description = description
              Validator = GQLValidator.empty
              ExecuteInput = Unchecked.defaultof<_> }

        /// <summary>
        /// Creates a custom GraphQL input object type. Unlike GraphQL objects, input objects are valid input types,
        /// that can be included in GraphQL query strings. Input object maps to a .NET type, which can be standard
        /// .NET class or struct, or a F# record.
        /// </summary>
        /// <param name="name">Type name. Must be unique in scope of the current schema.</param>
        /// <param name="fieldsFn">
        /// Function which generates a list of input fields defined by the current input object. Useful, when object defines recursive dependencies.
        /// </param>
        /// <param name="validator">Object validator.</param>
        /// <param name="description">Optional input object description. Useful for generating documentation.</param>
        static member InputObject(name : string, fieldsFn : unit -> InputFieldDef list, validator: GQLValidator<'Out>, [<Struct>] ?description : string) : InputObjectDefinition<'Out> =
            { Name = name
              Fields = lazy (fieldsFn () |> List.toArray)
              Description = description
              Validator = validator
              ExecuteInput = Unchecked.defaultof<_> }

        /// <summary>
        /// Creates a custom GraphQL interface type that has a field of type that refernces this interface type recurively.
        /// It's needs to be implemented by object types and should not be used alone.
        /// </summary>
        /// <param name="name">Type name. Must be unique in scope of the current schema.</param>
        /// <param name="fieldsFn">
        /// Function which generates a list of fields defined by the current interface. Usefull, when object defines recursive dependencies.
        /// </param>
        /// <param name="description">Optional input description. Usefull for generating documentation.</param>
        /// <param name="resolveType">Optional function used to resolve actual Object definition of the .NET object provided as an input.</param>
        static member Interface(name : string, fieldsFn : unit -> FieldDef<'Val> list, [<Struct>] ?description : string,
                                [<Struct>] ?resolveType : obj -> ObjectDef) : InterfaceDef<'Val> =
            upcast { InterfaceDefinition.Name = name
                     Description = description
                     FieldsFn = fun () -> fieldsFn() |> List.toArray
                     ResolveType = resolveType }
