/// The errors of the lists whose collection types fail to take the items: the ones that refuse them, and the ones that fail
/// unexpectedly, whose exceptions the errors have to keep for the server
module FSharp.Data.GraphQL.Tests.InputCollectionTests.CollectionFailureTests

open System
open System.Collections.Generic
open System.Reflection
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Types
open ErrorHelpers

/// An exception that declares a message for clients other than its own
type DeclaredRefusal (clientMessage : string, detail : string) =
    inherit Exception (detail)
    interface IGQLError with
        member _.Message = clientMessage

let private backendFailure : exn = InvalidOperationException "The backend of the words has failed"

/// An aggregate that has an unexpected exception next to a refusal
let private partlyUnexpectedFailure : exn =
    AggregateException ("The words have failed", GQLMessageException "The word is reserved", backendFailure)

/// The exception as a collection that calls another method through reflection, which does the same, gets it
let private viaReflection (failure : exn) : exn = TargetInvocationException (TargetInvocationException failure)

/// Fails in the way that the word names, and takes any other word
let private check (word : string) =
    match word with
    | "backend" -> raise backendFailure
    | "reflected backend" -> raise (viaReflection backendFailure)
    | "partly backend" -> raise partlyUnexpectedFailure
    | "unknown" -> raise (ArgumentException "The word is not known")
    | "reserved" -> raise (GQLMessageException "The word is reserved")
    | "secret" -> raise (DeclaredRefusal ("The word is not public", "The word is on the list of the backend"))
    | "reflected unknown" -> raise (viaReflection (ArgumentException "The word is not known"))
    | "reflected reserved" -> raise (viaReflection (GQLMessageException "The word is reserved"))
    | "reserved and secret" ->
        AggregateException (
            "The backend has two reasons",
            GQLMessageException "The word is reserved",
            DeclaredRefusal ("The word is not public", "The word is on the list of the backend")
        )
        |> raise
    | _ -> ()

/// Words that are checked by the constructor of the collection
type ConstructedWords (words : IEnumerable<string>) =
    inherit TestCollection<string> (words)
    do words |> Seq.iter check

/// Words that are checked one by one as they are added to the collection
type AddedWords private (words : ResizeArray<string>) =
    inherit TestCollection<string> (words)
    new () = AddedWords (ResizeArray ())
    member _.Add (word : string) =
        check word
        words.Add word

/// The list of the first field has the collection type of the parameter, and the one of the second field is copied into it
type Words = { Declared : ConstructedWords; Copied : AddedWords }

let private wordsType =
    Define.InputObject<Words>(
        "Words",
        [
            Define.Input ("declared", (ListOf StringType : ListOfDef<string, ConstructedWords>))
            Define.Input ("copied", (ListOf StringType : ListOfDef<string, list<string>>))
        ]
    )

let private wordsField<'Words when 'Words :> seq<string>> (name : string) =
    Define.Field (
        name,
        StringType,
        "",
        [ Define.Input ("words", (ListOf StringType : ListOfDef<string, 'Words>)) ],
        fun ctx _ -> describe (ctx.Arg<'Words> "words")
    )

// Lazy so that a collection that cannot be built fails the tests instead of the initialization of the module
let private schema =
    lazy
        createSchema [
            wordsField<ConstructedWords> "constructed"
            wordsField<AddedWords> "added"
            Define.Field (
                "input",
                StringType,
                "",
                [ Define.Input ("input", wordsType) ],
                fun ctx _ ->
                    let input = ctx.Arg<Words> "input"
                    $"%s{describe input.Declared} | %s{describe input.Copied}"
            )
        ]

let private execute (query : string) (variables : string) = executeOn schema.Value query variables

/// Passes the word in a list in every way that a request can, and checks the only error of each request, which gets the place of
/// that list
let private ensureErrors (word : string) (check : ErrorSource -> FieldPath -> GQLProblemDetails -> unit) =
    let words = $"""["a", "%s{word}"]"""
    let requests = [|
        struct ($"{{ constructed(words: %s{words}) }}", "{}", Argument "words", [])
        struct ($"{{ added(words: %s{words}) }}", "{}", Argument "words", [])
        // A variable has the list as an F# list, which is converted into the collection type of the argument
        struct ("query Q($words: [String!]!) { constructed(words: $words) }", $"""{{ "words": %s{words} }}""", Argument "words", [])
        struct ("query Q($words: [String!]!) { added(words: $words) }", $"""{{ "words": %s{words} }}""", Argument "words", [])
        struct ($"{{ input(input: {{ declared: %s{words}, copied: [] }}) }}", "{}", Argument "input", [ box "declared" ])
        struct ($"{{ input(input: {{ declared: [], copied: %s{words} }}) }}", "{}", Argument "input", [ box "copied" ])
        struct ("query Q($input: Words!) { input(input: $input) }",
                $"""{{ "input": {{ "declared": %s{words}, "copied": [] }} }}""",
                Variable "input",
                [ box "declared" ])
        struct ("query Q($input: Words!) { input(input: $input) }",
                $"""{{ "input": {{ "declared": [], "copied": %s{words} }} }}""",
                Variable "input",
                [ box "copied" ])
    |]
    for struct (query, variables, source, path) in requests do
        ensureRequestError (execute query variables)
        <| fun errors -> Assert.Single errors |> check source path

[<Fact>]
let ``Collection whose items are all taken must be passed to the resolver`` () =
    let query = """{ constructed(words: ["b", "a"]) added(words: ["b", "a"]) input(input: { declared: ["b"], copied: ["a"] }) }"""
    let expected =
        NameValueLookup.ofList [
            "constructed", upcast "ConstructedWords: b, a"
            "added", upcast "AddedWords: b, a"
            "input", upcast "ConstructedWords: b | AddedWords: a"
        ]
    execute query "{}" |> ensureData expected

[<Theory>]
[<InlineData("backend")>]
[<InlineData("reflected backend")>]
let ``Unexpected exception of a collection must be kept by the error of its list`` (word : string) =
    ensureErrors word
    <| fun source path error ->
        ensureCoercionErrorAt source path "The items of the list cannot be collected: The backend of the words has failed" error
        Assert.Same (backendFailure, wantValueSome error.Exception)

[<Fact>]
let ``Aggregate of a collection with an unexpected exception must be kept by the error of its list`` () =
    ensureErrors "partly backend"
    <| fun source path error ->
        ensureCoercionErrorAt source path $"The items of the list cannot be collected: %s{partlyUnexpectedFailure.Message}" error
        Assert.Same (partlyUnexpectedFailure, wantValueSome error.Exception)

[<Theory>]
[<InlineData("unknown", "The word is not known")>]
[<InlineData("reserved", "The word is reserved")>]
[<InlineData("secret", "The word is not public")>]
[<InlineData("reflected unknown", "The word is not known")>]
[<InlineData("reflected reserved", "The word is reserved")>]
[<InlineData("reserved and secret", "The word is reserved; The word is not public")>]
let ``Collection that refuses its items must be reported with the reason and without an exception`` (word : string, reason : string) =
    ensureErrors word
    <| fun source path error ->
        ensureCoercionErrorAt source path $"The items of the list cannot be collected: %s{reason}" error
        Assert.Equal (ValueNone, error.Exception)