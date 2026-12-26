/// Documents that nest too deeply for the parser, or that only seem to
module FSharp.Data.GraphQL.Tests.ParserTests.LimitsTests

open System
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Ast

let private parseIsolated (query : string) = runIsolated (fun () -> Parser.tryParse query)

let private assertNestedTooDeeply (message : string) =
    Assert.Contains (
        $"The document is nested deeper than %i{DocumentLimitsDefaults.MaxNestingDepth} braces, brackets and parentheses.",
        message,
        StringComparison.Ordinal
    )

let private variableType (document : Document) =
    match document.Definitions with
    | [ OperationDefinition operation ] -> operation.VariableDefinitions.Head.Type
    | definitions ->
        fail $"Expected a single operation, but got %A{definitions}"
        Unchecked.defaultof<_>

let rec private listTypeDepth =
    function
    | ListType inner -> 1 + listTypeDepth inner
    | NonNullType inner -> listTypeDepth inner
    | NamedType _ -> 0

/// Selection sets nested to the given depth: "{ a { a … } }"
let private nestedSelections (depth : int) =
    let opening = String.replicate depth "{ a "
    let closing = String.replicate depth "}"
    $"%s{opening}%s{closing}"

[<Fact>]
let ``List type nested 100 deep parses in linear time`` () =
    let opening = String.replicate 100 "["
    let closing = String.replicate 100 "]"
    let inputType = $"%s{opening}Int%s{closing}"
    let document =
        parseIsolated $"query ($v: %s{inputType}) {{ a }}"
        |> wantDocument
    document |> variableType |> listTypeDepth |> equals 100

[<Fact>]
let ``Non-null list type nested 100 deep parses in linear time`` () =
    let opening = String.replicate 100 "["
    let closing = String.replicate 100 "]!"
    let inputType = $"%s{opening}Int!%s{closing}"
    let document =
        parseIsolated $"query ($v: %s{inputType}) {{ a }}"
        |> wantDocument
    let actual = variableType document
    actual |> listTypeDepth |> equals 100
    match actual with
    | NonNullType (ListType _) -> ()
    | other -> fail $"Expected a non-null list type, but got %A{other}"

[<Fact>]
let ``Selection sets nested to the limit parse`` () =
    parseIsolated (nestedSelections DocumentLimitsDefaults.MaxNestingDepth)
    |> wantDocument
    |> ignore

[<Fact>]
let ``Values, types and inline fragments nested to the limit parse`` () =
    // The braces and parentheses around them count as two levels
    let depth = DocumentLimitsDefaults.MaxNestingDepth - 2
    let openingBrackets = String.replicate depth "["
    let closingBrackets = String.replicate depth "]"
    let listValue = $"%s{openingBrackets}1%s{closingBrackets}"
    let openingBraces = String.replicate depth "{ b: "
    let closingBraces = String.replicate depth " }"
    let objectValue = $"%s{openingBraces}1%s{closingBraces}"
    let openingListTypes = String.replicate (depth + 1) "["
    let closingListTypes = String.replicate (depth + 1) "]!"
    let inputType = $"%s{openingListTypes}Int!%s{closingListTypes}"
    // "{ ... on Query { ... on Query { a } } }": each inline fragment opens one more selection set
    let fragmentDepth = DocumentLimitsDefaults.MaxNestingDepth - 1
    let openingFragments = String.replicate fragmentDepth "{ ... on Query "
    let closingFragments = String.replicate fragmentDepth " }"
    let inlineFragments = $"%s{openingFragments}{{ a }}%s{closingFragments}"
    for document in
        [
            $"{{ f(a: %s{listValue}) }}"
            $"{{ f(a: %s{objectValue}) }}"
            $"query ($v: %s{inputType}) {{ a }}"
            inlineFragments
        ] do
        parseIsolated document |> wantDocument |> ignore

[<Theory>]
[<InlineData(129)>]
[<InlineData(1000)>]
[<InlineData(5000)>]
[<InlineData(20000)>]
let ``Selection sets nested past the limit are rejected`` (depth : int) =
    parseIsolated (nestedSelections depth)
    |> wantError
    |> assertNestedTooDeeply

[<Fact>]
let ``List value nested 1000 deep is rejected`` () =
    let opening = String.replicate 1000 "["
    let closing = String.replicate 1000 "]"
    let value = $"%s{opening}1%s{closing}"
    parseIsolated $"{{ f(a: %s{value}) }}"
    |> wantError
    |> assertNestedTooDeeply

[<Fact>]
let ``Object value nested 1000 deep is rejected`` () =
    let opening = String.replicate 1000 "{ b: "
    let closing = String.replicate 1000 " }"
    let value = $"%s{opening}1%s{closing}"
    parseIsolated $"{{ f(a: %s{value}) }}"
    |> wantError
    |> assertNestedTooDeeply

[<Fact>]
let ``Twenty thousand unclosed selection sets are rejected`` () =
    parseIsolated (String.replicate 20000 "{")
    |> wantError
    |> assertNestedTooDeeply

[<Fact>]
let ``Nesting beyond the limit throws a FormatException from parse`` () =
    throws<FormatException>(fun () -> Parser.parse (nestedSelections 129) |> ignore)
    |> _.Message
    |> assertNestedTooDeeply

[<Fact>]
let ``Brackets in strings do not count as nesting`` () =
    let brackets = String.replicate 200 "["
    parseIsolated $"{{ f(a: \"%s{brackets}\") }}"
    |> wantDocument
    |> ignore
    parseIsolated $"{{ f(a: \"\\\"%s{brackets}\") }}"
    |> wantDocument
    |> ignore

[<Fact>]
let ``Brackets in comments do not count as nesting`` () =
    let braces = String.replicate 200 "{"
    parseIsolated $"# %s{braces}\n{{ a }}"
    |> wantDocument
    |> ignore

[<Theory>]
[<InlineData "\"\" \"\"">]
// An empty block string, and one that an empty string follows
[<InlineData "\"\"\"\"\"\"">]
[<InlineData "\"\"\"\"\"\"\"\"">]
// Escaped quotes do not end a block string, and the backslash before them is not escaped by another one
[<InlineData "\"\"\"\\\"\"\"\"\"\"">]
[<InlineData "\"\"\"\\\\\"\"\"\"\"\"">]
// A backslash and a number sign are text in a block string
[<InlineData "\"\"\"\\ # \"\"\"">]
let ``Runs of quotes do not hide nesting`` (strings : string) =
    let opening = String.replicate 140 "["
    let closing = String.replicate 140 "]"
    let value = $"%s{opening}1%s{closing}"
    parseIsolated $"{{ f(a: [%s{strings} %s{value} %s{strings}]) }}"
    |> wantError
    |> assertNestedTooDeeply
    // The grammar reads the same strings
    parseIsolated $"{{ f(a: [%s{strings} 1 %s{strings}]) }}"
    |> wantDocument
    |> ignore

[<Fact>]
let ``Brackets in block strings do not count as nesting`` () =
    let brackets = String.replicate 200 "["
    for text in [| brackets; $"\n\"%s{brackets}\"\n"; $"\\\"\"\"%s{brackets}"; $"\\\\\"\"\"%s{brackets}"; $"# %s{brackets}" |] do
        parseIsolated $"{{ f(a: \"\"\"%s{text}\"\"\") }}"
        |> wantDocument
        |> ignore

[<Theory>]
[<InlineData(0x2028)>]
[<InlineData(0x2029)>]
let ``Brackets after a Unicode line or paragraph separator in a comment or a string do not count as nesting`` (separator : int) =
    // These separators do not end a line in GraphQL, so what follows them still belongs to the comment or the string.
    // The separator is built from its code because Fantomas would write an escape of it out as the raw character.
    let separator = char separator
    parseIsolated $"# c%c{separator}%s{nestedSelections 200}\n{{ a }}"
    |> wantDocument
    |> ignore
    let brackets = String.replicate 200 "["
    parseIsolated $"{{ f(a: \"s%c{separator}%s{brackets}\") }}"
    |> wantDocument
    |> ignore

[<Theory>]
[<InlineData(0x2028)>]
[<InlineData(0x2029)>]
let ``A string with a Unicode line or paragraph separator does not hide the nesting after it`` (separator : int) =
    let opening = String.replicate 200 "["
    let closing = String.replicate 200 "]"
    parseIsolated $"{{ f(a: [\"s%c{char separator}\", %s{opening}1%s{closing}]) }}"
    |> wantError
    |> assertNestedTooDeeply

[<Fact>]
let ``A quote in a comment does not hide brackets`` () =
    let braces = String.replicate 200 "{"
    parseIsolated $"# \"\n%s{braces}"
    |> wantError
    |> assertNestedTooDeeply

[<Fact>]
let ``Nesting violation reports its line and column`` () =
    Parser.tryFindNestingViolation 2 "{ a { b { c } } }"
    |> equals (ValueSome (struct (1, 9)))
    Parser.tryFindNestingViolation 2 "{\r\n {\r\n  {"
    |> equals (ValueSome (struct (3, 3)))
    Parser.tryFindNestingViolation 2 "{\n{\r{"
    |> equals (ValueSome (struct (3, 1)))
    Parser.tryFindNestingViolation 2 "{ a }\n{ b }\n{ c }"
    |> equals ValueNone

[<Fact>]
let ``A line terminator after a backslash in a string starts a new line`` () =
    Parser.tryFindNestingViolation 2 "\"\\\n{{{"
    |> equals (ValueSome (struct (2, 3)))

/// <summary>
/// <see cref="Parser.tryFindNestingViolation"/> returns the line and the column of the first bracket that is nested too deep.
/// It skips strings, but it has to count the ends of the lines inside a block string, or the error names a wrong line.
/// </summary>
/// <remarks>
/// The limit is 2 here, so the third bracket is reported. The string before it holds the ends of three lines, LF, CR and CRLF,
/// so the bracket is on the fourth line.
/// </remarks>
[<Fact>]
let ``The lines of a block string count for the position of a nesting violation`` () =
    Parser.tryFindNestingViolation 2 "\"\"\"a\nb\rc\r\n\"\"\" {{{"
    |> equals (ValueSome (struct (4, 7)))
