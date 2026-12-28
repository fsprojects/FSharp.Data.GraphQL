module FSharp.Data.GraphQL.Tests.ValueLiteralsTests

open System
open System.Text.Json
open System.Text.Json.Serialization
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Server.Middleware
open FSharp.Data.GraphQL.Tests.ParserTests.Common
open FSharp.Data.GraphQL.Types

[<RequireQualifiedAccess>]
type AttendanceMode =
    | Local
    | Remote
    /// Not a value of the GraphQL enum
    | Hybrid

type Attendee = { UserId : string; Nickname : string option; Modes : AttendanceMode list }

type Meeting = { Title : string; Host : Attendee }

type Draft = { Title : string; Note : string Skippable }

/// A field of it can be skipped or set to null
type Update = { Mode : AttendanceMode option Skippable; Count : int voption Skippable }

/// Its flag is the CLR type of an enum, not an option around it
type Toggle = { Flag : int voption }

/// Its members are the CLR types of their enums, which map a name to a missing value too
type Switch = { Position : int voption Skippable; Level : int option }

/// Holds a value of a scalar whose values are any objects, as it is and as an optional one
type Release = { Version : obj; Previous : obj option }

/// Holds a value of any input type, without telling its type
type Holder = { Value : obj }

/// Receives the user ID through its constructor, but exposes it under another name
type Anonymous (userId : string) =
    member _.Id = userId

type Node = { mutable Next : Node option }

// The input object type refers to itself from the function that defines its fields, which runs after its definition
#nowarn "40"

let rec private nodeType : InputObjectDefinition<Node> =
    DefineRec.InputObject<Node>("Node", fun () -> [ Define.Input ("next", Nullable nodeType) ])

#warnon "40"

let private attendanceModeType =
    Define.Enum<AttendanceMode>(
        "AttendanceMode",
        [
            Define.EnumValue ("LOCAL", AttendanceMode.Local)
            Define.EnumValue ("REMOTE", AttendanceMode.Remote)
        ]
    )

let private dayType = Define.Enum<DayOfWeek>("Day", [ Define.EnumValue ("MONDAY", DayOfWeek.Monday) ])

let private attendeeType =
    Define.InputObject<Attendee>(
        "Attendee",
        [
            Define.Input ("userId", StringType)
            Define.Input ("nickname", Nullable StringType)
            Define.Input ("modes", ListOf attendanceModeType)
        ]
    )

let private meetingType =
    Define.InputObject<Meeting>("Meeting", [ Define.Input ("title", StringType); Define.Input ("host", attendeeType) ])

let private draftType =
    Define.InputObject<Draft>("Draft", [ Define.Input ("title", StringType); Define.SkippableInput ("note", StringType) ])

/// The types of its skippable fields are nullable already
let private updateType =
    Define.InputObject<Update>(
        "Update",
        [
            Define.SkippableInput ("mode", Nullable attendanceModeType)
            Define.SkippableInput ("count", StructNullable IntType)
        ]
    )

let private anonymousType =
    Define.InputObject<Anonymous>("Anonymous", [ Define.Input ("userId", StringType) ])

/// Its optional nickname is a field that is not nullable
let private strictAttendeeType =
    Define.InputObject<Attendee>(
        "StrictAttendee",
        [
            Define.Input ("userId", StringType)
            Define.Input ("nickname", StringType)
            Define.Input ("modes", ListOf attendanceModeType)
        ]
    )

/// The JSON options of the default schema config
let private jsonOptions = JsonFSharpOptions.Default().ToJsonSerializerOptions()

let private print (typeDef : #InputDef) (value : obj) = ValueLiterals.tryPrint jsonOptions typeDef value

[<Fact>]
let ``Built-in scalars must be printed as GraphQL literals`` () =
    print IntType 42 |> equals (ValueSome "42")
    print IntType (-7) |> equals (ValueSome "-7")
    print LongType 9007199254740993L
    |> equals (ValueSome "9007199254740993")
    print FloatType 1.5 |> equals (ValueSome "1.5")
    print FloatType 2.0 |> equals (ValueSome "2")
    print FloatType 1e-7 |> equals (ValueSome "1E-07")
    print BooleanType false |> equals (ValueSome "false")
    print IDType "42" |> equals (ValueSome "\"42\"")
    print StringType "text" |> equals (ValueSome "\"text\"")

[<Fact>]
let ``Scalars without literals of their own must be printed as the strings they serialize to`` () =
    print DateTimeOffsetType (DateTimeOffset (2024, 1, 2, 3, 4, 5, TimeSpan.Zero))
    |> equals (ValueSome "\"2024-01-02T03:04:05+00:00\"")
    print DateOnlyType (DateOnly (2024, 1, 2))
    |> equals (ValueSome "\"2024-01-02\"")
    print GuidType (Guid "6e8bc430-9c3a-11d9-9669-0800200c9a66")
    |> equals (ValueSome "\"6e8bc430-9c3a-11d9-9669-0800200c9a66\"")
    print UriType (Uri "https://example.com/path?query=1")
    |> equals (ValueSome "\"https://example.com/path?query=1\"")

[<Fact>]
let ``Strings must be escaped and parse back to the same text`` () =
    // The line separator and the noncharacter are built from their codes, as Fantomas writes their escape sequences out
    // unescaped. The parser takes the noncharacter for the end of the document when it is not escaped
    let text =
        "\"quoted\" \\ / \b \f \n \r \t \u0001 \u007F "
        + string (char 0x2028)
        + string (char 0xFFFF)
        + " é 😀"
    let literal = print StringType text |> wantValueSome
    literal
    |> equals "\"\\\"quoted\\\" \\\\ / \\b \\f \\n \\r \\t \\u0001 \\u007F \\u2028\\uFFFF é 😀\""
    $"{{ field(argument: %s{literal}) }}"
    |> test (doc1 (queryWithSelection (fieldWithNameAndArgs "field" [ argString "argument" text ])))

/// The text of the UTF-16 code units, which are given by their hexadecimal codes: a string literal of an attribute cannot hold
/// half of a surrogate pair
let private textOf (codes : string) =
    codes.Split ' '
    |> Array.map (fun code -> char (Convert.ToInt32 (code, 16)))
    |> String

[<Theory>]
[<InlineData("D83D")>]
[<InlineData("DE00")>]
[<InlineData("61 D83D 62")>]
[<InlineData("DE00 D83D")>]
[<InlineData("D83D D83D DE00")>]
[<InlineData("D83D DE00 DE00")>]
let ``Text with half of a surrogate pair must have no literal wherever it is`` (codes : string) =
    let text = textOf codes
    let textType : ScalarDefinition<string> =
        Define.Scalar ("Text", (fun _ -> Error "Not used"), (fun value -> Some (value :?> string)))

    print StringType text |> equals ValueNone
    print IDType text |> equals ValueNone
    print textType text |> equals ValueNone
    print (ListOf StringType) [| "text"; text |]
    |> equals ValueNone
    print draftType { Title = "Draft"; Note = Include text }
    |> equals ValueNone

[<Fact>]
let ``Character that is half of a surrogate pair must have no literal`` () =
    let characterType : ScalarDefinition<char> =
        Define.Scalar ("Character", (fun _ -> Error "Not used"), (fun value -> Some (value :?> char)))

    print characterType (char 0xD83D) |> equals ValueNone
    print characterType 'a' |> equals (ValueSome "\"a\"")

[<Fact>]
let ``Text with half of a surrogate pair in the JSON of a custom scalar must have no literal`` () =
    let labelsType : ScalarDefinition<Map<string, string>> =
        Define.Scalar ("Labels", (fun _ -> Error "Not used"), (fun value -> Some (value :?> Map<string, string>)))
    let jsonType : ScalarDefinition<JsonElement> =
        Define.Scalar ("Json", (fun _ -> Error "Not used"), (fun value -> Some (value :?> JsonElement)))

    print labelsType (Map [ "name", textOf "D83D" ])
    |> equals ValueNone
    print jsonType (JsonElement.Parse "\"\\uD83D\"")
    |> equals ValueNone
    print labelsType (Map [ "name", textOf "D83D DE00" ])
    |> equals (ValueSome "{name: \"😀\"}")

[<Fact>]
let ``Floats that are not numbers must have no literal`` () =
    print FloatType nan |> equals ValueNone
    print FloatType infinity |> equals ValueNone

[<Fact>]
let ``Enum values must be printed as their names`` () =
    print attendanceModeType AttendanceMode.Remote
    |> equals (ValueSome "REMOTE")
    print dayType DayOfWeek.Monday
    |> equals (ValueSome "MONDAY")

[<Fact>]
let ``Values outside of the enum must have no literal`` () =
    print attendanceModeType AttendanceMode.Hybrid
    |> equals ValueNone
    print dayType DayOfWeek.Sunday |> equals ValueNone

[<Fact>]
let ``Reference values of an enum must be matched the way execution serializes them`` () =
    let first = [| 1 |]
    let versionType = Define.Enum<int[]>("Version", [ Define.EnumValue ("FIRST", first) ])
    print versionType first |> equals (ValueSome "FIRST")
    // Execution does not recognize an equal array that is not the mapped one
    print versionType [| 1 |] |> equals ValueNone

[<Fact>]
let ``Enum values that are options themselves must be matched as they are`` () =
    let versionType = Define.Enum<int option>("OptionalVersion", [ Define.EnumValue ("FIRST", Some 1) ])
    print versionType (Some 1) |> equals (ValueSome "FIRST")
    print versionType (Some 2) |> equals ValueNone
    let flagType =
        Define.Enum<int voption>("Flag", [ Define.EnumValue ("UNSET", ValueNone); Define.EnumValue ("SET", ValueSome 1) ])
    // A missing value is a value of the enum too, not a null
    print flagType (ValueNone : int voption)
    |> equals (ValueSome "UNSET")
    print flagType (ValueSome 1) |> equals (ValueSome "SET")

[<Fact>]
let ``Values of an enum of options that it does not map must have no literal`` () =
    let setType = Define.Enum<int voption>("SetOnly", [ Define.EnumValue ("SET", ValueSome 1) ])
    print setType (ValueNone : int voption) |> equals ValueNone
    // The nullable input holds an option around the value of the enum, which has no name, and is not a missing value
    print (Nullable setType) (Some (ValueNone : int voption))
    |> equals ValueNone
    // While the options that the nullable input wraps a mapped value in, or that are empty, are told from it
    print (Nullable setType) (Some (ValueSome 1))
    |> equals (ValueSome "SET")
    print (Nullable setType) (None : int voption option)
    |> equals (ValueSome "null")

[<Fact>]
let ``Options that an enum of objects maps to names must be matched as they are`` () =
    let versionType =
        Define.Enum<obj>("Version", [ Define.EnumValue ("FIRST", box (Some 1)); Define.EnumValue ("SECOND", box 2) ])
    print versionType (Some 1) |> equals (ValueSome "FIRST")
    print (Nullable versionType) (Some 1) |> equals (ValueSome "FIRST")
    print (Nullable versionType) (Some (box (Some 1)))
    |> equals (ValueSome "FIRST")
    // Any other option is a value of the CLR type of the enum, which is object, so the enum maps no name to it
    print versionType (Some 2) |> equals ValueNone
    // Unless the input is nullable: it holds an option, which wraps a value of the enum
    print (Nullable versionType) (Some 2) |> equals (ValueSome "SECOND")

[<Fact>]
let ``Option of a nullable input must not be matched as an option that an enum of objects maps to a name`` () =
    let versionType =
        Define.Enum<obj>(
            "Version",
            [
                Define.EnumValue ("NUMBER", box 1)
                Define.EnumValue ("OPTION", box (Some (box 1)))
                Define.EnumValue ("EMPTY", box (ValueNone : obj voption))
            ]
        )
    print (Nullable versionType) (Some (box 1))
    |> equals (ValueSome "NUMBER")
    print (Nullable versionType) (Some (box (Some (box 1))))
    |> equals (ValueSome "OPTION")
    print (StructNullable versionType) (ValueNone : obj voption)
    |> equals (ValueSome "null")
    // The input that is not nullable has no option around its value
    print versionType (Some (box 1))
    |> equals (ValueSome "OPTION")
    print versionType (ValueNone : obj voption)
    |> equals (ValueSome "EMPTY")

[<Fact>]
let ``Skippable values that an enum of objects maps to names must be matched as they are`` () =
    let stateType =
        Define.Enum<obj>(
            "State",
            [
                Define.EnumValue ("UNSET", box (Skip : int Skippable))
                Define.EnumValue ("SET", box (Include 1))
            ]
        )
    let holderType = Define.InputObject<Holder>("Holder", [ Define.Input ("value", stateType) ])
    // The member is not declared as a skippable one, so its value is never skipped
    print holderType { Value = box (Skip : int Skippable) }
    |> equals (ValueSome "{value: UNSET}")
    print holderType { Value = box (Include 1) }
    |> equals (ValueSome "{value: SET}")

[<Fact>]
let ``Enum values that are options must be matched in nullable input object fields`` () =
    let flagType =
        Define.Enum<int voption>("Flag", [ Define.EnumValue ("UNSET", ValueNone); Define.EnumValue ("SET", ValueSome 1) ])
    let toggleType = Define.InputObject<Toggle>("Toggle", [ Define.Input ("flag", Nullable flagType) ])
    print toggleType { Flag = ValueSome 1 }
    |> equals (ValueSome "{flag: SET}")
    print toggleType { Flag = ValueNone }
    |> equals (ValueSome "{flag: UNSET}")

[<Fact>]
let ``Enum values that are options must be matched in skippable fields of nullable types`` () =
    let positionType =
        Define.Enum<int voption>("Position", [ Define.EnumValue ("UNSET", ValueNone); Define.EnumValue ("SET", ValueSome 1) ])
    let levelType = Define.Enum<int option>("Level", [ Define.EnumValue ("NONE", None); Define.EnumValue ("LOW", Some 1) ])
    let switchType =
        Define.InputObject<Switch>(
            "Switch",
            [
                Define.SkippableInput ("position", Nullable positionType)
                Define.Input ("level", Nullable levelType)
            ]
        )
    print switchType { Position = Include (ValueSome 1); Level = Some 1 }
    |> equals (ValueSome "{position: SET, level: LOW}")
    print switchType { Position = Include ValueNone; Level = None }
    |> equals (ValueSome "{position: UNSET, level: NONE}")
    print switchType { Position = Skip; Level = Some 1 }
    |> equals (ValueSome "{level: LOW}")
    print switchType { Position = Include (ValueSome 2); Level = None }
    |> equals ValueNone

[<Fact>]
let ``Enum values that are null must be printed as their names`` () =
    let versionType =
        Define.Enum<int option>("OptionalVersion", [ Define.EnumValue ("UNSET", None); Define.EnumValue ("FIRST", Some 1) ])
    print versionType (None : int option)
    |> equals (ValueSome "UNSET")
    // A present option with nothing in it wraps the null that the enum maps to a value
    print (Nullable versionType) (Some (None : int option))
    |> equals (ValueSome "UNSET")
    print (Nullable versionType) (Some (Some 1))
    |> equals (ValueSome "FIRST")
    // While a missing option is a null itself
    print (Nullable versionType) (None : int option option)
    |> equals (ValueSome "null")

[<Fact>]
let ``Scalar values that serialize to null must have no literal`` () =
    let emptyType : ScalarDefinition<int option> =
        Define.Scalar ("Empty", (fun _ -> Error "Not used"), (fun _ -> Some None))
    print emptyType (Some 1) |> equals ValueNone
    print (ListOf emptyType) [ Some 1 ] |> equals ValueNone
    // The JSON converters of F# write an empty value option as a null
    let convertedType : ScalarDefinition<int voption> =
        Define.Scalar ("Converted", (fun _ -> Error "Not used"), (fun _ -> Some ValueNone))
    print convertedType (ValueSome 1) |> equals ValueNone

[<Fact>]
let ``Scalar values that are options themselves must be serialized as they are`` () =
    let optionalIntType : ScalarDefinition<int option> =
        Define.Scalar (
            "OptionalInt",
            (fun _ -> Error "Not used"),
            (fun value ->
                match value with
                | :? (int option) as optionalValue -> Some optionalValue
                | _ -> None
            )
        )
    print optionalIntType (Some 1) |> equals (ValueSome "1")
    // The member does not tell the type of its value
    let holderType = Define.InputObject<Holder>("Holder", [ Define.Input ("value", optionalIntType) ])
    print holderType { Value = box (Some 1) }
    |> equals (ValueSome "{value: 1}")
    let nullableHolderType = Define.InputObject<Holder>("NullableHolder", [ Define.Input ("value", Nullable optionalIntType) ])
    print nullableHolderType { Value = box (Some (Some 1)) }
    |> equals (ValueSome "{value: 1}")

[<Fact>]
let ``Options that are values of a scalar of objects must be serialized as they are`` () =
    let versionType : ScalarDefinition<obj> =
        Define.Scalar (
            "Version",
            (fun _ -> Error "Not used"),
            (fun value ->
                match value with
                | :? (int option) as version -> Some (box $"v%i{version.Value}")
                | _ -> None
            )
        )
    let first = box (Some 1)
    print versionType first |> equals (ValueSome "\"v1\"")
    // While the option of a nullable type is not a part of the value
    print (Nullable versionType) (Some first)
    |> equals (ValueSome "\"v1\"")
    print (Nullable versionType) (None : obj option)
    |> equals (ValueSome "null")
    print (ListOf versionType) [ first; box (Some 2) ]
    |> equals (ValueSome "[\"v1\", \"v2\"]")
    let releaseType =
        Define.InputObject<Release>(
            "Release",
            [
                Define.Input ("version", versionType)
                Define.Input ("previous", Nullable versionType)
            ]
        )
    print releaseType { Version = box (Some 2); Previous = Some first }
    |> equals (ValueSome "{version: \"v2\", previous: \"v1\"}")
    print releaseType { Version = first; Previous = None }
    |> equals (ValueSome "{version: \"v1\", previous: null}")

/// A chain of input objects, each the next one of the previous
let private chain (length : int) =
    Seq.fold (fun next _ -> { Next = Some next }) { Next = None } (seq { 2 .. length })

[<Fact>]
let ``Value nested deeper than the limit must have no literal`` () =
    // The limit is the default nesting limit of System.Text.Json
    let limit = 64
    (print nodeType (chain limit)).IsSome |> equals true
    print nodeType (chain (limit + 1)) |> equals ValueNone

[<Fact>]
let ``Value that references itself must have no literal`` () =
    let node = { Next = None }
    node.Next <- Some node
    print nodeType node |> equals ValueNone

[<Fact>]
let ``Nullable values must be unwrapped, and missing ones printed as null`` () =
    print (Nullable StringType) (Some "text")
    |> equals (ValueSome "\"text\"")
    print (Nullable StringType) None
    |> equals (ValueSome "null")
    print (StructNullable IntType) (ValueSome 1)
    |> equals (ValueSome "1")
    print (StructNullable IntType) ValueNone
    |> equals (ValueSome "null")
    print (Nullable attendanceModeType) (Some AttendanceMode.Local)
    |> equals (ValueSome "LOCAL")

[<Fact>]
let ``Missing value of an input object field that is not nullable must have no literal`` () =
    let attendee = { UserId = "1"; Nickname = None; Modes = [ AttendanceMode.Remote ] }
    // The member is optional, but a field that is not nullable has no null to print
    print strictAttendeeType attendee |> equals ValueNone
    print strictAttendeeType { attendee with Nickname = Some "Bob" }
    |> equals (ValueSome "{userId: \"1\", nickname: \"Bob\", modes: [REMOTE]}")

[<Fact>]
let ``Missing item of a list with items that are not nullable must have no literal`` () =
    print (ListOf IntType) [| Some 1; None |] |> equals ValueNone
    print (ListOf IntType) [| Some 1; Some 2 |]
    |> equals (ValueSome "[1, 2]")

[<Fact>]
let ``Lists must be printed with their items`` () =
    print (ListOf attendanceModeType) [ AttendanceMode.Local; AttendanceMode.Remote ]
    |> equals (ValueSome "[LOCAL, REMOTE]")
    print (ListOf (Nullable IntType)) [| Some 1; None |]
    |> equals (ValueSome "[1, null]")
    print (ListOf (ListOf IntType)) [ [ 1; 2 ]; [] ]
    |> equals (ValueSome "[[1, 2], []]")
    print (ListOf StringType) "single"
    |> equals (ValueSome "\"single\"")

[<Fact>]
let ``List with an item without a literal must have no literal`` () =
    print (ListOf attendanceModeType) [ AttendanceMode.Local; AttendanceMode.Hybrid ]
    |> equals ValueNone

[<Fact>]
let ``Input objects must be printed with the GraphQL names of their fields`` () =
    let host = { UserId = "1"; Nickname = None; Modes = [ AttendanceMode.Remote ] }
    print meetingType { Title = "Daily"; Host = host }
    |> equals (ValueSome "{title: \"Daily\", host: {userId: \"1\", nickname: null, modes: [REMOTE]}}")

[<Fact>]
let ``Skipped fields must be absent from input objects`` () =
    print draftType { Title = "Draft"; Note = Skip }
    |> equals (ValueSome "{title: \"Draft\"}")
    print draftType { Title = "Draft"; Note = Include "Note" }
    |> equals (ValueSome "{title: \"Draft\", note: \"Note\"}")

[<Fact>]
let ``Skippable fields of nullable types must be printed by those types`` () =
    print updateType { Mode = Include (Some AttendanceMode.Remote); Count = Include (ValueSome 1) }
    |> equals (ValueSome "{mode: REMOTE, count: 1}")
    print updateType { Mode = Include None; Count = Include ValueNone }
    |> equals (ValueSome "{mode: null, count: null}")
    print updateType { Mode = Skip; Count = Include (ValueSome 1) }
    |> equals (ValueSome "{count: 1}")
    print updateType { Mode = Include (Some AttendanceMode.Hybrid); Count = Skip }
    |> equals ValueNone

[<Fact>]
let ``Input object without a property for a field must have no literal`` () = print anonymousType (Anonymous "1") |> equals ValueNone

[<Fact>]
let ``Object list filter must have no literal`` () =
    // The JSON of the union is not the input object that the filter is read from
    let filter = ObjectListFilter.Equals ({ FieldName = "name"; Value = "Bob" }, null)
    print ObjectListFilterType filter |> equals ValueNone
    print (Nullable ObjectListFilterType) (Some filter)
    |> equals ValueNone

[<Fact>]
let ``Custom scalars must be printed as the JSON they serialize to`` () =
    let pointType : ScalarDefinition<Map<string, int>> =
        Define.Scalar ("Point", (fun _ -> Error "Not used"), (fun value -> Some (value :?> Map<string, int>)))
    print pointType (Map [ "x", 1; "y", -2 ])
    |> equals (ValueSome "{x: 1, y: -2}")
    // A JSON key that is not a GraphQL name cannot name an input object field
    print pointType (Map [ "not a name", 1 ])
    |> equals ValueNone

[<Fact>]
let ``Scalar that fails to serialize a value must leave it without a literal`` () =
    let failingType : ScalarDefinition<string> =
        Define.Scalar ("Failing", (fun _ -> Error "Not used"), (fun _ -> raise (InvalidOperationException "Cannot serialize")))
    print failingType "value" |> equals ValueNone
    let refusingType : ScalarDefinition<string> =
        Define.Scalar ("Refusing", (fun _ -> Error "Not used"), (fun _ -> None))
    print refusingType "value" |> equals ValueNone
