// The MIT License (MIT)
/// Copyright (c) 2015-Mar 2016 Kevin Thompson @kthompson
// Copyright (c) 2016 Bazinga Technologies Inc

module FSharp.Data.GraphQL.Parser

open System
open System.Collections.Generic
open System.Globalization
open System.Text
open System.Text.Json.Serialization
open FParsec
open FSharp.Data.GraphQL.Ast
open FsToolkit.ErrorHandling

[<AutoOpen>]
module internal Internal =

    // 2.1.3 LineTerminator
    //   New Line (U+000A)
    //   Carriage Return (U+000D)New Line (U+000A) | (U+000D)New Line (U+000A)
    // Nothing else ends a line, see https://spec.graphql.org/September2025/#sec-Line-Terminators: the Unicode line (U+2028)
    // and paragraph (U+2029) separators are ordinary characters of a comment or a string and an error outside of them.
    // tryFindNestingViolation must split comments and strings exactly as the grammar does, so both use this set.
    let lineTerminatorChars = [| '\u000A'; '\u000D' |]

    // 2.1.7 Ignored tokens
    let ignored =
        // 2.1.2 WhiteSpace
        //    Horizontal Tab (U+0009) | Space (U+0020)
        let whiteSpace = skipAnyOf [| '\u0009'; '\u000B'; '\u000C'; '\u0020'; '\u00A0' |]

        let lineTerminators = skipAnyOf lineTerminatorChars

        // 2.1.4 CommentChar
        //  SourceCharacter but not LineTerminator
        let comments = pchar '#' >>. skipManyTill anyChar (lineTerminators <|> eof)

        // 2.1.5 Comma (Insignificant)
        let comma = skipChar ','

        whiteSpace <|> lineTerminators <|> comments <|> comma
        <?> "Ignored"

    // ignore zero or more whitespaces
    let whitespaces = skipMany ignored


    // lexical token are indivisible terminal symbols
    let token p = p .>> notFollowedBy (letter <|> digit <|> pchar '_')
    let stoken = pstring >> token
    let token_ws p = token p .>> whitespaces
    let stoken_ws = pstring >> token_ws
    let ctoken_ws = pchar >> token_ws

    // helpers to format parser results
    let someOrEmpty =
        function
        | Some lst -> lst
        | None -> []

    // parse one items between two char punctuators
    let betweenChars left right p =
        (pchar left .>> whitespaces) >>. p
        .>> (whitespaces .>> pchar right)

    // parse one or more items ignoring inconsequential whitespace
    let betweenCharsMany1 left right p = between (pchar left .>> whitespaces) (pchar right) (sepEndBy1 p whitespaces)

    // parse zero or more items ignoring inconsequential whitespace
    let betweenCharsMany left right p = between (pchar left .>> whitespaces) (pchar right) (sepEndBy p whitespaces)

    // run the key, seperator, then value parsers while ignoring inconsequential whitespaces
    let pairBetween seperator key value =
        (key .>> whitespaces)
        .>>. ((pchar seperator .>> whitespaces) >>. value)


    // 2.9 Input Values
    // forward ref since value is recursive in the case of lists and objects
    let inputValue, inputValueRef = createParserForwardedToRef ()


    // 2.1.9 Names (ASCII only)
    //   /[_A-Za-z][_0-9A-Za-z]*/
    let name =
        let isIdentifierFirstChar c = isAsciiLetter c || c = '_'
        let isIdentifierChar c = isAsciiLetter c || isDigit c || c = '_'
        many1Satisfy2 isIdentifierFirstChar isIdentifierChar

    /// The quotes around a block string. tryFindNestingViolation looks for them as well.
    [<Literal>]
    let BlockStringQuotes = "\"\"\""

    /// The length of the indentation of a line of a block string, where only these two are white space, unlike between the tokens
    let indentOf (line : ReadOnlySpan<char>) = line.Length - line.TrimStart(" \t".AsSpan ()).Length

    /// <summary>
    /// The value of a block string by the characters between its quotes, see
    /// <see href="https://spec.graphql.org/September2025/#BlockStringValue()">BlockStringValue</see>: without the indentation that
    /// all the lines have in common and without the blank lines at the beginning and at the end.
    /// </summary>
    /// <param name="rawValue">The characters between the quotes, in which every line ends with a line feed.</param>
    let blockStringValue (rawValue : string) =
        let endOfLine (start : int) =
            match rawValue.IndexOf ('\n', start) with
            | -1 -> rawValue.Length
            | index -> index
        let mutable commonIndent = Int32.MaxValue
        // Where the first line that has a text starts and where the last one ends
        let mutable textStart = -1
        let mutable textEnd = -1
        let mutable lineStart = 0
        while lineStart <= rawValue.Length do
            let lineEnd = endOfLine lineStart
            let length = lineEnd - lineStart
            let indent = indentOf (rawValue.AsSpan (lineStart, length))
            if indent < length then
                if textStart < 0 then
                    textStart <- lineStart
                textEnd <- lineEnd
                // The text of the first line starts right after the quotes, so its white space is not an indentation
                if lineStart > 0 then
                    commonIndent <- min commonIndent indent
            lineStart <- lineEnd + 1
        if textStart < 0 then
            ""
        else
            let value = StringBuilder (textEnd - textStart)
            lineStart <- textStart
            while lineStart <= textEnd do
                let lineEnd = endOfLine lineStart
                let length = lineEnd - lineStart
                // A blank line may be shorter than the indentation
                let indent = if lineStart = 0 then 0 else min commonIndent length
                if lineStart > textStart then
                    value.Append '\n' |> ignore
                value.Append (rawValue, lineStart + indent, length - indent) |> ignore
                lineStart <- lineEnd + 1
            value.ToString ()

    // 2.9.4 StringValue
    let stringValue =
        let escapedCharacter =
            let escaped =
                anyOf [| '"'; '\\'; '/'; 'b'; 'f'; 'n'; 'r'; 't' |]
                |>> function
                    | 'b' -> "\b"
                    | 'f' -> "\u000C"
                    | 'n' -> "\n"
                    | 'r' -> "\r"
                    | 't' -> "\t"
                    | c -> string c

            // An escape must describe a Unicode scalar value, which a surrogate is not
            let scalarValue (digits : string) =
                match Int32.TryParse (digits, NumberStyles.AllowHexSpecifier, CultureInfo.InvariantCulture) with
                | true, value when (value >= 0 && value < 0xD800) || (value > 0xDFFF && value <= 0x10FFFF) ->
                    preturn (Char.ConvertFromUtf32 value)
                | _ -> fail "The escape sequence does not describe a Unicode character."

            // { HexDigit+ }
            let variableWidth =
                between (pchar '{') (pchar '}') (many1SatisfyL isHex "hexadecimal digit")
                >>= scalarValue

            // HexDigit HexDigit HexDigit HexDigit
            let fixedWidth =
                let digits = manyMinMaxSatisfyL 4 4 isHex "hexadecimal digit"
                let codeUnit (digits : string) = Convert.ToUInt16 (digits, 16) |> char
                digits
                >>= fun leading ->
                    // A character above U+FFFF may be written as the two escapes of its surrogate pair
                    if Char.IsHighSurrogate (codeUnit leading) then
                        pstring "\\u" >>. digits
                        >>= fun trailing ->
                            if Char.IsLowSurrogate (codeUnit trailing) then
                                preturn (String [| codeUnit leading; codeUnit trailing |])
                            else
                                fail "The two escape sequences are not a surrogate pair."
                    else
                        scalarValue leading

            pchar '\\'
            >>. (escaped <|> (pchar 'u' >>. (variableWidth <|> fixedWidth)))

        let normalCharacters = many1Satisfy (isNoneOf [| yield! lineTerminatorChars; '"'; '\\' |])
        let quote = pchar '"'

        // BlockString
        //   """ BlockStringCharacter* """
        let blockString =
            let quotes = skipString BlockStringQuotes
            let blockStringCharacters =
                choice [|
                    // FParsec turns every line terminator of the specification into a line feed
                    many1Satisfy (isNoneOf [| '"'; '\\' |])
                    // The only escape sequence of a block string
                    stringReturn ("\\" + BlockStringQuotes) BlockStringQuotes
                    pstring "\\"
                    notFollowedByString BlockStringQuotes >>. pstring "\""
                |]
            between quotes quotes (manyStrings blockStringCharacters)
            |>> blockStringValue

        // Three quotes always begin a block string, never an empty string that is followed by another one
        blockString
        <|> between quote quote (manyStrings (escapedCharacter <|> normalCharacters))


    // 2.9.3 Boolean value
    //  one of true false
    let booleanValue = choice [ stoken "true" >>% true; stoken "false" >>% false ]


    // Integer Part
    //   (NegativeSign opt) 0
    //   (NegativeSign opt) NonZeroDigit (Digit list opt)
    // The parsers of the parts of a number skip them, and the text of the number is taken from the document once as a whole
    let integerPart =
        let nonZeroDigit = anyOf [| '1'; '2'; '3'; '4'; '5'; '6'; '7'; '8'; '9' |]
        optional (skipChar '-')
        >>. (skipChar '0' <|> (nonZeroDigit >>. skipMany digit))


    // 2.9.1 IntValue
    //   IntegerPart
    let integerValue =
        // A conversion that throws would escape tryParse as an unhandled exception
        skipped integerPart
        >>= fun text ->
            match Int64.TryParse (text, NumberStyles.AllowLeadingSign, CultureInfo.InvariantCulture) with
            | true, value -> preturn value
            | false, _ -> fail $"The integer %s{text} is out of the range of 64-bit integers."


    // 2.9.2 FloatValue
    //    IntegerPart FractionalPart ExponentPart
    //    IntegerPart FractionalPart
    //    IntegerPart ExponentPart
    let floatValue =
        let exponentPart =
            let sign = skipChar '+' <|> skipChar '-'
            let exponentIndicator = skipChar 'e' <|> skipChar 'E'
            exponentIndicator >>. optional sign >>. skipMany1 digit

        let fractionPart = skipChar '.' >>. skipMany1 digit

        // Only the text of an integer may be given back to the next parser.
        // A float out of the range must fail here, otherwise its integer part is parsed and the error hides the reason.
        attempt (skipped (integerPart >>. ((fractionPart >>. optional exponentPart) <|> exponentPart)))
        >>= fun text ->
            // .NET Framework refuses a float out of the range, the later versions of .NET return infinity for it
            match Double.TryParse (text, NumberStyles.Float, CultureInfo.InvariantCulture) with
            | true, value when not (Double.IsInfinity value) -> preturn value
            | _ -> fail $"The float %s{text} is out of the range of 64-bit floating-point numbers."

    // 2.9.5 Null Value
    let nullValue = stoken "null" >>% NullValue

    // 2.9.6 Enum Value
    //   Name but not true or false or null
    //   (boolean parser is run first)
    let enumValue = name


    // 2.10 Variable
    //   $ Name
    let variable = pchar '$' >>. name


    // 2.9.8 Input Object Values
    //   A map keeps only the last one of the fields with the same name, so validation would see neither the others nor the
    //   variables that they use: a field given twice is an error already here
    let inputObject =
        betweenCharsMany '{' '}' (pairBetween ':' name inputValue <?> "ObjectField")
        >>= fun fields ->
            let map = Map.ofList fields
            // The map has one entry for each name, so it has fewer of them than the list only when a name is given twice
            if map.Count = fields.Length then
                preturn map
            else
                let names = HashSet.ordinalNames map.Count
                let name, _ = fields |> List.find (fun (name, _) -> not (names.Add name))
                fail $"There can be only one input field named '%s{name}'."

    // 2.9.7 List Value
    let listValue = betweenCharsMany '[' ']' (token_ws inputValue <?> "Value")


    // 2.9 Value
    //   Variable|IntValue|FloatValue|StringValue|
    //   BooleanValue|NullValue|EnumValue|ListValue|ObjectValue
    inputValueRef.Value <-
        choice [
            variable |>> VariableName <?> "Variable"
            floatValue |>> FloatValue <?> "Float"
            integerValue |>> IntValue <?> "Integer"
            stringValue |>> StringValue <?> "String"
            (attempt booleanValue) |>> BooleanValue <?> "Boolean"
            nullValue
            enumValue |>> EnumValue <?> "Enum"
            inputObject |>> ObjectValue <?> "InputObject"
            listValue |>> ListValue <?> "ListValue"
        ]


    // 2.6 Arguments
    //   Argument list
    let arguments =
        // Argument
        //   Name:Value
        let argument =
            pairBetween ':' name inputValue
            |>> fun (name, value) -> { Argument.Name = name; Value = value }
            <?> "Argument"
        betweenCharsMany '(' ')' argument <?> "Arguments"


    // 2.1.2 Directives
    //   Directive list
    let directives =
        // Directive
        //    @ Name (Arguments opt)
        let directive =
            pchar '@' >>. (name .>> whitespaces) .>>. (opt arguments)
            |>> fun (name, args) -> { Directive.Name = name; Arguments = someOrEmpty args }
            <?> "Directive"
        sepEndBy directive whitespaces <?> "Directives"


    // 2.11 Type
    //   |NamedType|ListType|NonNullType
    let inputType, inputTypeRef = createParserForwardedToRef ()
    let namedType = name |>> NamedType <?> "NamedType"
    let listType = betweenChars '[' ']' inputType |>> ListType <?> "ListType"
    // Parses the type once and then looks for '!': trying a non-null type first and backtracking to a nullable one
    // parsed every nested list type twice, which took exponential time in the nesting depth
    inputTypeRef.Value <-
        pipe2 (listType <|> namedType) ((skipChar '!' >>% true) <|>% false) (fun inputType isNonNull ->
            if isNonNull then NonNullType inputType else inputType
        )


    // 2.4 Selection Sets
    //  Selection list
    let selection, selectionRef = createParserForwardedToRef ()
    let selectionSet, selectionSetRef = createParserForwardedToRef ()


    // 2.5 Fields
    //   (Alias opt) Name (Arguments opt) (Directives opt) (SelectionSet opt)
    let field =
        let alias = token_ws name .>> pchar ':' .>> whitespaces
        pipe5
            (opt (attempt alias))
            (token_ws name)
            (opt (token_ws arguments))
            (opt directives)
            (opt selectionSet)
            (fun oalias name oargs directives oselection ->
                (Field {
                    Alias = oalias |> ValueOption.ofOption
                    Name = name
                    Arguments = someOrEmpty oargs
                    Directives = someOrEmpty directives
                    SelectionSet =
                        match oselection with
                        | None -> []
                        | Some s -> s
                }))
        <?> "Field"


    // 2.8 Fragments
    //  FragmentSpread|FragmentDefinition|FragmentName
    let selectionFragment =
        let inlineFragment =
            pipe3 (opt (stoken_ws "on" >>. token_ws name)) (opt (token_ws directives)) selectionSet (fun typeCondition directives selectionSet -> {
                FragmentDefinition.Name = ValueNone
                Directives = someOrEmpty directives
                SelectionSet = selectionSet
                TypeCondition = typeCondition |> ValueOption.ofOption
            })
            |>> InlineFragment
            <?> "InlineFragment"

        let fragmentSpread =
            token_ws name .>>. opt directives
            |>> fun (name, directives) -> { FragmentSpread.Name = name; Directives = someOrEmpty directives }
            |>> FragmentSpread
            <?> "FragmentSpread"

        pstring "..." .>> whitespaces
        >>. (inlineFragment <|> fragmentSpread)
        <?> "Fragment"

    selectionRef.Value <- field <|> selectionFragment <?> "Selection"

    selectionSetRef.Value <- betweenCharsMany1 '{' '}' selection <?> "SelectionSet"


    // 2.3 Operations
    //    OperationDefinition List
    let definitions =
        let operationType =
            (stoken_ws "query" >>% Query)
            <|> (stoken_ws "mutation" >>% Mutation)
            <|> (stoken_ws "subscription" >>% Subscription)

        let operationDefinition =
            let variableDefinition =
                pipe2
                    (pairBetween ':' variable inputType)
                    (whitespaces >>. opt ((ctoken_ws '=') >>. inputValue))
                    (fun (variableName, variableType) defaultVal -> { VariableName = variableName; Type = variableType; DefaultValue = defaultVal })
            let variableDefinitions = betweenCharsMany '(' ')' variableDefinition

            pipe5
                operationType
                (opt (token_ws name))
                (opt (token_ws variableDefinitions))
                (opt (token_ws directives))
                // '}' is a punctuator; token_ws would reject `}fragment` / `}query` (no whitespace).
                (selectionSet .>> whitespaces)
                (fun otype name ovars directives selection -> {
                    OperationType = otype
                    Name = name |> ValueOption.ofOption
                    SelectionSet = selection
                    VariableDefinitions = someOrEmpty ovars
                    Directives = someOrEmpty directives
                })

        // Short hand format where operation defaults to a Query
        let shortHandQueryDefinition =
            selectionSet
            |>> (fun selectionSet -> {
                OperationType = Query
                SelectionSet = selectionSet
                VariableDefinitions = []
                Directives = []
                Name = ValueNone
            })

        // SelectionSet |
        // (OperationType (Name opt) (VariableDefinitions opt) (Directives opt) SelectionSet)
        let operationDefinition =
            shortHandQueryDefinition <|> operationDefinition
            |>> OperationDefinition

        let fragmentDefinition =
            pipe4
                ((stoken_ws "fragment") >>. token_ws name
                 .>> (stoken_ws "on"))
                (token_ws name)
                directives
                selectionSet
                (fun name typeCond directives selSet ->
                    FragmentDefinition {
                        Name = ValueSome name
                        Directives = directives
                        SelectionSet = selSet
                        TypeCondition = typeCond |> ValueOption.ofObj |> ValueOption.filter (not << String.IsNullOrEmpty)
                    })

        // GraphQL documents can contain zero definitions
        sepEndBy (operationDefinition <|> fragmentDefinition) whitespaces


    // 2.2 Document
    //   Definitionlist
    // The definitions end at the first text that starts none, so without eof the rest of the document would be dropped silently.
    // The ignored tokens after the last definition are already skipped by the definitions.
    let documents =
        whitespaces >>. definitions .>> eof
        |>> (fun definitions -> { Document.Definitions = definitions })


/// <summary>
/// The line and column of the first brace, bracket or parenthesis nested deeper than <paramref name="maxDepth"/>,
/// skipping comments and strings.
/// </summary>
/// <remarks>
/// <para>
/// The parser recurses once per nesting level, so a deeply nested document overflows the stack, which terminates the process.
/// This linear scan rejects such a document before it is parsed.
/// </para>
/// <para>
/// It must split comments and strings exactly as the grammar does: a bracket the scan takes for comment or string text,
/// but the grammar parses, escapes the limit. Comments and strings therefore end at the same line terminators as in the
/// grammar, and three quotes always begin a block string, in which only three quotes after a backslash are escaped.
/// </para>
/// <para>
/// Lines and columns are 1-based and columns count UTF-16 code units. As in FParsec error positions,
/// <c>\r\n</c>, <c>\r</c> and <c>\n</c> each start a new line.
/// </para>
/// </remarks>
let internal tryFindNestingViolation (maxDepth : int) (query : string) : struct (int * int) voption =
    let length = query.Length
    let isLineTerminator (c : char) = Array.contains c lineTerminatorChars
    let hasBlockStringQuotes (start : int) = String.CompareOrdinal (query, start, BlockStringQuotes, 0, BlockStringQuotes.Length) = 0
    let mutable inBlockString = false
    let mutable depth = 0
    let mutable line = 1
    let mutable lineStart = 0
    let mutable index = 0
    let mutable violation = ValueNone
    while violation.IsNone && index < length do
        match query[index] with
        | '"' when hasBlockStringQuotes index ->
            index <- index + BlockStringQuotes.Length
            inBlockString <- not inBlockString
        | '\\' when inBlockString && hasBlockStringQuotes (index + 1) -> index <- index + 1 + BlockStringQuotes.Length
        | '\r' ->
            if index + 1 < length && query[index + 1] = '\n' then
                index <- index + 1
            index <- index + 1
            line <- line + 1
            lineStart <- index
        | '\n' ->
            index <- index + 1
            line <- line + 1
            lineStart <- index
        // The rest of a block string is text
        | _ when inBlockString -> index <- index + 1
        | '#' ->
            // A comment runs to the line terminator, which the next iteration handles
            while index < length && not (isLineTerminator query[index]) do
                index <- index + 1
        | '"' ->
            index <- index + 1
            let mutable closed = false
            while not closed && index < length do
                match query[index] with
                // A line terminator after a backslash is left to the next iteration, which counts the line
                | '\\' when index + 1 < length && isLineTerminator query[index + 1] -> index <- index + 1
                | '\\' -> index <- index + 2
                | '"' ->
                    index <- index + 1
                    closed <- true
                // A string cannot contain a line terminator, which the next iteration handles
                | c when isLineTerminator c -> closed <- true
                | _ -> index <- index + 1
        | '{'
        | '['
        | '(' ->
            depth <- depth + 1
            if depth > maxDepth then
                violation <- ValueSome (struct (line, index - lineStart + 1))
            index <- index + 1
        | '}'
        | ']'
        | ')' ->
            if depth > 0 then
                depth <- depth - 1
            index <- index + 1
        | _ -> index <- index + 1
    violation

/// The request error of a document that is not valid GraphQL, with the place that the message names
let private syntaxError (message : string) (line : int) (column : int) = {
    GQLProblemDetails.CreateWithKind (message, ErrorKind.Syntax) with
        Locations = Include [ { Line = line; Column = column } ]
}

/// Formats the nesting violation the way FParsec formats a syntax error
let private nestingError (struct (line : int, column : int)) =
    let message =
        $"Error in Ln: %i{line} Col: %i{column}\nThe document is nested deeper than %i{DocumentLimitsDefaults.MaxNestingDepth} braces, brackets and parentheses."
    syntaxError message line column

/// <summary>
/// Parses a GraphQL document, returning the request error to answer the client with when the document is not valid GraphQL
/// or is nested too deeply.
/// </summary>
/// <remarks>
/// The executor and the HTTP handler answer with this error, and <see cref="parse"/> and <see cref="tryParse"/> report its
/// message, so that a syntax error is the same wherever it is reported.
/// </remarks>
/// <param name="query">The text of the document.</param>
let internal tryParseOrRequestError (query : string) : Result<Document, GQLProblemDetails> =
    match tryFindNestingViolation DocumentLimitsDefaults.MaxNestingDepth query with
    | ValueSome position -> Result.Error (nestingError position)
    | ValueNone ->
        match run documents query with
        | Success (document, _, _) -> Result.Ok document
        | Failure (message, error, _) ->
            Result.Error (syntaxError message (int error.Position.Line) (int error.Position.Column))

/// <summary>Parses a GraphQL Document. Throws exception on invalid formats.</summary>
/// <exception cref="T:System.FormatException">The document is not valid GraphQL or is nested too deeply.</exception>
let parse query =
    match tryParseOrRequestError query with
    | Result.Ok document -> document
    | Result.Error error -> raise (FormatException error.Message)

/// Parses a GraphQL Document, returning the error message when the document is not valid GraphQL or is nested too deeply.
let tryParse query = tryParseOrRequestError query |> Result.mapError _.Message
