// The MIT License (MIT)
// Copyright (c) 2016 Bazinga Technologies Inc

namespace FSharp.Data.GraphQL.Client

open System
open System.Collections.Concurrent
open System.Collections.Generic
open System.Collections.ObjectModel
open System.Diagnostics
open System.Globalization
open System.Reflection
open System.Text.Json
open Microsoft.FSharp.Reflection
open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Client.ReflectionPatterns

/// <summary>
/// The values of the properties of a provided record, which are sent under the names the schema declares. GraphQL names are
/// case-sensitive, and the name of a property starts with an upper case letter whatever the schema declares, so a name like
/// <c>ID</c> cannot be rebuilt from it.
/// </summary>
/// <remarks>
/// The dictionary is read-only. A name that a caller added, such as <c>name</c> next to the property <c>Name</c>, would be sent as
/// the name of another value, and the names of the values of a record are not checked for that.
/// </remarks>
type internal DeclaredNameValues
    /// <param name="values">The values by the names of the properties.</param>
    /// <param name="schemaNames">The names of the properties in the schema, empty when they are unknown.</param>
    (values : struct (string * obj) seq, schemaNames : string[]) =
    inherit ReadOnlyDictionary<string, obj> (DeclaredNameValues.Collect (values, schemaNames.Length))

    // The property of a field has the name of the field with the first letter in upper case. The names are compared, as an input
    // object has few fields and a dictionary of them would be made for every object
    let isPropertyOf (propertyName : string) (schemaName : string) =
        schemaName.Length = propertyName.Length
        && Char.ToUpperInvariant schemaName[0] = propertyName[0]
        && String.CompareOrdinal (schemaName, 1, propertyName, 1, schemaName.Length) = 0

    // The base class only wraps a dictionary, which nothing can add to afterwards, so it is filled before it is passed
    static member private Collect (values : struct (string * obj) seq, capacity : int) : Dictionary<string, obj> =
        let dictionary = Dictionary<string, obj> (capacity, StringComparer.Ordinal)
        for struct (propertyName, value) in values do
            dictionary[propertyName] <- value
        dictionary

    /// Gets the name of a property in the schema. An unknown one most likely starts with a lower case letter, as names such as
    /// name and uRL do, and is the same otherwise.
    member _.GetDeclaredName (propertyName : string) =
        schemaNames
        |> Array.vtryFind (isPropertyOf propertyName)
        |> ValueOption.defaultWith propertyName.FirstCharLower

// TODO: Remove and use FSharp.SystemTextJson
module Serialization =
    let private makeOption t (value : obj) =
        let otype = typedefof<_ option>
        let cases = FSharpType.GetUnionCases(otype.MakeGenericType([|t|]))
        match value with
        | null -> FSharpValue.MakeUnion(cases.[0], [||])
        | _ -> FSharpValue.MakeUnion(cases.[1], [|value|])

    let private downcastNone<'T> t =
        match t with
        | Option t -> downcast (makeOption t null)
        | ValueOption t -> downcast (makeValueOption t null)
        | _ -> failwith $"Error parsing JSON value: %O{t} is not an option value."

    let private downcastType (t : Type) x =
        match t with
        | Option t -> downcast (makeOption t (Convert.ChangeType(x, t)))
        | ValueOption t -> downcast (makeValueOption t (Convert.ChangeType(x, t)))
        | _ -> downcast (Convert.ChangeType(x, t))

    let private isStringType = isType typeof<string>
    let private isDateTimeType = isType typeof<DateTime>
    let private isDateTimeOffsetType = isType typeof<DateTimeOffset>
    let private isUriType = isType typeof<Uri>
    let private isGuidType = isType typeof<Guid>
    let private isBooleanType = isType typeof<bool>
    let private isEnumType = function (Option t | ValueOption t | t) when t.IsEnum -> true | _ -> false

    let private downcastString (t : Type) (s : string) =
        match t with
        | t when isStringType t -> downcastType t s
        | t when isUriType t ->
            match Uri.TryCreate(s, UriKind.RelativeOrAbsolute) with
            | (true, uri) -> downcastType t uri
            | _ -> failwith $"Error parsing JSON value: %O{t} is an URI type, but parsing of value \"%s{s}\" failed."
        | t when isDateTimeType t ->
            match DateTime.TryParse(s, CultureInfo.InvariantCulture, DateTimeStyles.None) with
            | (true, d) -> downcastType t d
            | _ -> failwith $"Error parsing JSON value: %O{t} is a date type, but parsing of value \"%s{s}\" failed."
        | t when isDateTimeOffsetType t ->
            match DateTimeOffset.TryParse(s, CultureInfo.InvariantCulture, DateTimeStyles.None) with
            | (true, d) -> downcastType t d
            | _ -> failwith $"Error parsing JSON value: %O{t} is a date time offset type, but parsing of value \"%s{s}\" failed."
        | t when isGuidType t ->
            match Guid.TryParse(s) with
            | (true, g) -> downcastType t g
            | _ -> failwith $"Error parsing JSON value: %O{t} is a Guid type, but parsing of value \"%s{s}\" failed."
        | t when isEnumType t ->
            match t with
            | (Option et | ValueOption et | et) ->
                try Enum.Parse(et, s) |> downcastType t
                with _ -> failwith $"Error parsing JSON value: %O{t} is a Enum type, but parsing of value \"%s{s}\" failed."
        | _ -> failwith $"Error parsing JSON value: %O{t} is not a string type."

    let private downcastBoolean (t : Type) b =
        match t with
        | t when isBooleanType t -> downcastType t b
        | _ -> failwith $"Error parsing JSON value: %O{t} is not a boolean type."

    let rec private getArrayValue (t : Type) (converter : Type -> JsonValue -> obj) (items : JsonValue []) =
        let castArray itemType (items : obj []) : obj =
            let arr = Array.CreateInstance(itemType, items.Length)
            items |> Array.iteri (fun ix i -> arr.SetValue(i, ix))
            upcast arr
        let castList itemType (items : obj list) =
            let tlist = typedefof<_ list>.MakeGenericType([|itemType|])
            let empty =
                let uc =
                    Reflection.FSharpType.GetUnionCases(tlist)
                    |> Seq.filter (fun uc -> uc.Name = "Empty")
                    |> Seq.exactlyOne
                Reflection.FSharpValue.MakeUnion(uc, [||])
            let rec helper items =
                match items with
                | [] -> empty
                | [x] -> Activator.CreateInstance(tlist, [|x; empty|])
                | x :: xs -> Activator.CreateInstance(tlist, [|x; helper xs|])
            helper items
        Tracer.runAndMeasureExecutionTime "Converted Array JsonValue to CLR array" (fun _ ->
            match t with
            | Option t -> getArrayValue t converter items |> makeOption t
            | ValueOption t -> getArrayValue t converter items |> makeValueOption t
            | Array itype | Seq itype -> items |> Array.map (converter itype) |> castArray itype
            | List itype -> items |> Seq.map (converter itype) |> Seq.toList |> castList itype
            | _ -> failwith $"Error parsing JSON value: %O{t} is not an array type.")

    let private downcastNumber (t : Type) n =
        match t with
        | t when isNumericType t -> downcastType t n
        | _ -> failwith $"Error parsing JSON value: %O{t} is not a numeric type."

    let rec private convert t parsed : obj =
        Tracer.runAndMeasureExecutionTime $"Converted JsonValue to %O{t} type." (fun _ ->
            match parsed with
            | JsonValue.Null -> downcastNone t
            | JsonValue.String s -> downcastString t s
            | JsonValue.Float n -> downcastNumber t n
            | JsonValue.Integer n -> downcastNumber t n
            | JsonValue.Record jprops ->
                let jprops =
                    jprops
                    |> Seq.map (fun (n, v) -> n.ToLowerInvariant(), v)
                    |> Map.ofSeq
                let tprops t =
                    FSharpType.GetRecordFields(t, true)
                    |> Array.map (fun p -> p.Name.ToLowerInvariant(), p.PropertyType)
                let vals t =
                    tprops t
                    |> Array.map (fun (n, t) ->
                        match Map.tryFind n jprops with
                        | Some p -> n, convert t p
                        | None ->
                            match t with
                            | ValueOption vt -> n, makeValueOption vt null
                            | _ -> n, makeOption t null)
                let rcrd =
                    let t = match t with Option t | ValueOption t -> t | _ -> t
                    let vals = vals t
                    if isMap t
                    then Map.ofArray vals |> box
                    else FSharpValue.MakeRecord(t, Array.map snd vals, true)
                downcastType t rcrd
            | JsonValue.Array items -> items |> getArrayValue t convert
            | JsonValue.Boolean b -> downcastBoolean t b)

    let deserializeRecord<'T> (json : string) : 'T =
        let t = typeof<'T>
        Tracer.runAndMeasureExecutionTime $"Deserialized JSON string to record type %O{t}." (fun _ ->
        downcast (JsonValue.Parse(json) |> convert t))

    let deserializeMap values =
        let rec helper (values : (string * JsonValue) []) =
            values
            |> Array.map (fun (name, value) ->
                match value with
                | JsonValue.Record fields -> name, (fields |> helper |> Map.ofArray |> box)
                | JsonValue.Null -> name, null
                | JsonValue.String s -> name, box s
                | JsonValue.Integer n -> name, box n
                | JsonValue.Float f -> name, box f
                | JsonValue.Array items -> name, (items |> Array.map (fun item -> null, item) |> helper |> Array.map snd |> box)
                | JsonValue.Boolean b -> name, box b)
        Tracer.runAndMeasureExecutionTime "Deserialized JSON Record into FSharp Map" (fun _ ->
            helper values |> Map.ofArray)

    let private isoDateFormat = "yyyy-MM-dd"
    let private isoDateTimeFormat = "O"

    /// The name a value of a dictionary is sent under
    let internal getFieldName (values : IDictionary<string, obj>) (key : string) =
        match values with
        | :? DeclaredNameValues as values -> values.GetDeclaredName key
        | _ -> JsonNamingPolicy.CamelCase.ConvertName key

    /// Whether the naming policy gives another name to a member. Only such a member can get the name of another one.
    let private isRenamed (name : string) =
        not (String.Equals (name, JsonNamingPolicy.CamelCase.ConvertName name, StringComparison.Ordinal))

    /// Ensures that the naming policy has given different names to the members of an input object. Members that differ in case only,
    /// such as URL and Url, get the same one, and the server would take the last of them without a word about the others.
    let private ensureDistinct (names : string seq) =
        let distinctNames = HashSet<string> (StringComparer.Ordinal)
        for name in names do
            if not (distinctNames.Add name) then
                raise (ArgumentException $"Several members of an input object would be sent as '%s{name}', because their names differ in case only.")

    /// The properties of the types that are sent as input objects, with the names that they are sent under
    let private namedProperties = ConcurrentDictionary<Type, struct (string * PropertyInfo)[]> ()

    let private nameProperties =
        Func<Type, struct (string * PropertyInfo)[]> (fun t ->
            let properties =
                t.GetProperties (BindingFlags.Public ||| BindingFlags.Instance)
                // A property that the type hides in its base class comes after the one that hides it
                |> Seq.distinctBy _.Name
                |> Seq.map (fun property -> struct (JsonNamingPolicy.CamelCase.ConvertName property.Name, property))
                |> Seq.toArray
            properties |> Seq.map (fun struct (name, _) -> name) |> ensureDistinct
            properties
        )

    let rec toJsonValue (x : obj) : JsonValue =
        if isNull x
        then JsonValue.Null
        else
            let t = x.GetType()
            Tracer.runAndMeasureExecutionTime $"Converted object type %O{t} to JsonValue" (fun _ ->
                match x with
                | null -> JsonValue.Null
                | OptionValue ValueNone -> JsonValue.Null
                | :? int as x -> JsonValue.Integer (int x)
                | :? float as x -> JsonValue.Float x
                | :? string as x -> JsonValue.String x
                | :? Guid as x -> JsonValue.String (x.ToString())
                | :? DateTime as x when x.Date = x -> JsonValue.String (x.ToString(isoDateFormat))
                | :? DateTime as x -> JsonValue.String (x.ToString(isoDateTimeFormat))
                | :? DateTimeOffset as x -> JsonValue.String (x.ToString(isoDateTimeFormat))
                | :? bool as x -> JsonValue.Boolean x
                | :? Uri as x -> JsonValue.String (x.ToString())
                | :? Upload as u -> JsonValue.String u.Name
                | :? IDictionary<string, obj> as items ->
                    let fields =
                        items
                        |> Seq.map (fun (KeyValue (k, v)) -> getFieldName items k, toJsonValue v)
                        |> Seq.toArray
                    if not (items :? DeclaredNameValues) && items.Keys |> Seq.exists isRenamed then
                        fields |> Seq.map fst |> ensureDistinct
                    JsonValue.Record fields
                | EnumerableValue items ->
                    items
                    |> Array.map toJsonValue
                    |> JsonValue.Array
                | OptionValue (ValueSome x) -> toJsonValue x
                | EnumValue x -> JsonValue.String x
                | _ ->
                    namedProperties.GetOrAdd (t, nameProperties)
                    |> Array.map (fun struct (name, property) -> name, toJsonValue (property.GetValue x))
                    |> JsonValue.Record)

    let serializeRecord (x : obj) =
        Tracer.runAndMeasureExecutionTime $"Serialized object type %O{x.GetType()} to a JSON string" (fun _ ->
            (toJsonValue x).ToString())

    let deserializeSchema (json : string) =
        Tracer.runAndMeasureExecutionTime "Deserialized schema" (fun _ ->
            let result = deserializeRecord<GraphQLResponse<IntrospectionResult>> json
            match result.Errors with
            | None -> result.Data.__schema
            | Some errors -> String.concat "\n" errors |> failwithf "%s")
