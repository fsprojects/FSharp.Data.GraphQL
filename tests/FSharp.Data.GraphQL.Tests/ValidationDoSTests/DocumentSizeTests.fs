// Some of the documents below are ported from the tests of Hot Chocolate
// (MIT License, Copyright (c) 2018 - present ChilliCream Inc.)
// and of Apollo Server (MIT License, Copyright (c) 2016-2020 Apollo Graph, Inc.).
/// The limits of the selections and of the nesting of a document, which count its fragments wherever they are spread
module FSharp.Data.GraphQL.Tests.ValidationDoSTests.DocumentSizeTests

open System
open System.Text
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Ast
open FSharp.Data.GraphQL.Validation
open FSharp.Data.GraphQL.Validation.Ast

let private tooManySelectionsMessage limit = $"The document recursively requests too many selections (more than %i{limit})."

let private nestedTooDeeplyMessage limit =
    $"The document is nested too deeply once fragment spreads are inlined (more than %i{limit} levels)."

/// The operation, followed by the fragments F0 to F(levels - 1) that each spread the next fragment twice, and F(levels)
let private fragmentBomb (operation : string) (levels : int) =
    // A fragment takes about 50 characters
    let document = StringBuilder (operation.Length + (levels + 1) * 50)
    document.AppendLine operation |> ignore
    for i in 0 .. levels - 1 do
        document.AppendLine $"fragment F%i{i} on Query {{ ...F%i{i + 1} ...F%i{i + 1} }}"
        |> ignore
    document.AppendLine $"fragment F%i{levels} on Query {{ a }}"
    |> ignore
    document.ToString ()

/// The operation, followed by the fragments F0 to F(length - 1) that each spread the next fragment once, and F(length)
let private fragmentChain (operation : string) (length : int) =
    // A fragment takes about 40 characters
    let document = StringBuilder (operation.Length + (length + 1) * 40)
    document.AppendLine operation |> ignore
    for i in 0 .. length - 1 do
        document.AppendLine $"fragment F%i{i} on Query {{ ...F%i{i + 1} }}"
        |> ignore
    document.AppendLine $"fragment F%i{length} on Query {{ a }}"
    |> ignore
    document.ToString ()

[<Fact>]
let ``Document size counts all the fragments for every operation that reaches a cycle`` () =
    let document =
        "query A { ...X } query B { ...C } query D { a } \
         fragment X on Query { a ...C } fragment C on Query { b ...C } fragment Y on Query { c d e }"
    let struct (selections, _) = measureDocument Int64.MaxValue (Parser.parse document)
    // The fragments have two, two and three selections, seven in all. A spreads the two of X, and reaches the cycle through
    // it, so it counts the seven as well; B spreads the cycle itself, and D has one selection
    selections |> equals (int64 ((1 + 2 + 7) + (1 + 7) + 1 + 7))

[<Theory>]
[<InlineData("subscription { ...C }", "a")>]
[<InlineData("query($v: Int) { ...C }", "list(x: [$v])")>]
let ``Many operations spreading a cycle of many selections are rejected`` (operation : string) (field : string) =
    // The spreads of a cycle are not inlined, yet some rules follow them for every operation
    let operations = String.Join (" ", Seq.replicate 12_000 operation)
    let spreads = String.Join (" ", Seq.replicate 12_000 "...C")
    let document = Parser.parse $"%s{operations} fragment C on Query {{ %s{field} %s{spreads} }}"
    runIsolated (fun () -> validateDocument introspectionSchema document |> errorMessages)
    |> equals [| tooManySelectionsMessage DocumentLimitsDefaults.MaxRecursiveSelections |]

let private apolloQuery =
    """query {
  user {
    id
    name
    ...UserDetails
  }
}

fragment UserDetails on User {
  email
  age
  ...MoreDetails
}

fragment MoreDetails on User {
  address
  phone
}"""

let private apolloBiggerQuery =
    """query {
  user {
    email
    age
    address
    phone
    ...UserDetails
  }
}

fragment UserDetails on User {
  id
  name
  email
  age
  ...MoreDetails
}

fragment MoreDetails on User {
  id
  name
  address
  phone
}"""

[<Fact>]
let ``Document size counts every definition with its fragment spreads inlined`` () =
    // Apollo Server counts 9 and 15 selections for the operations alone; the fragment definitions add 5 + 2 and 9 + 4
    let struct (querySelections, _) = measureDocument Int64.MaxValue (Parser.parse apolloQuery)
    let struct (biggerQuerySelections, _) = measureDocument Int64.MaxValue (Parser.parse apolloBiggerQuery)
    querySelections |> equals 16L
    biggerQuerySelections |> equals 28L

[<Fact>]
let ``Selection limit accepts a document at the limit and rejects a bigger one`` () =
    let validateWithLimit =
        Parser.parse
        >> validateDocumentWithLimits 16 128 DocumentLimitsDefaults.MaxValidationErrors introspectionSchema

    validateWithLimit apolloQuery |> equals Success
    validateWithLimit apolloBiggerQuery
    |> errorMessages
    |> equals [| tooManySelectionsMessage 16 |]

[<Fact>]
let ``Fragment bomb is rejected quickly`` () =
    let errors =
        runIsolated (fun () ->
            validate (fragmentBomb "query Q { ...F0 }" 20)
            |> errorMessages
        )
    errors
    |> equals [| tooManySelectionsMessage DocumentLimitsDefaults.MaxRecursiveSelections |]

[<Fact>]
let ``Unused fragment bomb is rejected quickly`` () =
    let errors = runIsolated (fun () -> validate (fragmentBomb "{ a }" 20) |> errorMessages)
    errors
    |> equals [| tooManySelectionsMessage DocumentLimitsDefaults.MaxRecursiveSelections |]

[<Fact>]
let ``Many operations spreading a large fragment are rejected`` () =
    let operations = 200
    let fields = 1000
    // An operation takes about 25 characters, and an aliased field about 10
    let document = StringBuilder (operations * 25 + fields * 10)
    for i in 0 .. operations - 1 do
        document.AppendLine $"query Q%i{i} {{ ...Big }}" |> ignore
    document.Append "fragment Big on Query {" |> ignore
    for i in 0 .. fields - 1 do
        document.Append $" a%i{i}: a" |> ignore
    document.AppendLine " }" |> ignore
    let errors = runIsolated (fun () -> validate (document.ToString ()) |> errorMessages)
    errors
    |> equals [| tooManySelectionsMessage DocumentLimitsDefaults.MaxRecursiveSelections |]

/// <summary>
/// Ported from the test <c>Fragment_Traversal_Bomb_Should_Complete_Quickly</c> of
/// <see href="https://github.com/ChilliCream/graphql-platform">Hot Chocolate</see>,
/// which cites <see href="https://nvd.nist.gov/vuln/detail/CVE-2025-32032">CVE-2025-32032</see> (Apollo Router).
/// Hot Chocolate accepts this document, which inlines 50^9 selections, so here the selection limit rejects it.
/// </summary>
[<Fact>]
let ``Fragment traversal bomb is rejected quickly`` () =
    let names = "ABCDEFGHIJ"
    let spreadsPerFragment = 50
    // A spread takes 5 characters, and the rest of a fragment about 30
    let document = StringBuilder (names.Length * (spreadsPerFragment * 5 + 30))
    document.AppendLine "{...A}" |> ignore
    for i in 0 .. names.Length - 2 do
        let spreads = String.replicate spreadsPerFragment $" ...%c{names[i + 1]}"
        document.AppendLine $"fragment %c{names[i]} on Query {{%s{spreads} }}"
        |> ignore
    document.AppendLine $"fragment %c{names[names.Length - 1]} on Query {{ __typename }}"
    |> ignore
    let errors = runIsolated (fun () -> validate (document.ToString ()) |> errorMessages)
    errors
    |> equals [| tooManySelectionsMessage DocumentLimitsDefaults.MaxRecursiveSelections |]

/// <summary>
/// Ported from the test <c>Fragment_Expansion_Bomb_Should_Complete_Quickly</c> of
/// <see href="https://github.com/ChilliCream/graphql-platform">Hot Chocolate</see>,
/// which cites <see href="https://nvd.nist.gov/vuln/detail/CVE-2025-32032">CVE-2025-32032</see> (Apollo Router).
/// Hot Chocolate accepts this document, which inlines 2^20 field selections, so here the selection limit rejects it.
/// </summary>
[<Fact>]
let ``Fragment expansion bomb is rejected quickly`` () =
    let depth = 20
    // A fragment takes about 80 characters
    let document = StringBuilder ((depth + 1) * 80)
    document.AppendLine "{ field { ...F0 } }" |> ignore
    for i in 0 .. depth - 1 do
        document.AppendLine $"fragment F%i{i} on Query {{ fa: field {{ ...F%i{i + 1} }} fb: field {{ ...F%i{i + 1} }} }}"
        |> ignore
    document.AppendLine $"fragment F%i{depth} on Query {{ __typename }}"
    |> ignore
    let errors = runIsolated (fun () -> validate (document.ToString ()) |> errorMessages)
    errors
    |> equals [| tooManySelectionsMessage DocumentLimitsDefaults.MaxRecursiveSelections |]

/// <summary>
/// Ported from the test <c>Deep_Fragment_Expansion</c> of
/// <see href="https://github.com/ChilliCream/graphql-platform">Hot Chocolate</see>.
/// </summary>
[<Fact>]
let ``Deep fragment expansion is valid`` () =
    let depth = 10
    // A fragment takes about 80 characters
    let document = StringBuilder ((depth + 1) * 80)
    document.AppendLine "query { me { ...F0 } }" |> ignore
    for i in 0 .. depth - 1 do
        document.AppendLine $"fragment F%i{i} on User {{ a: friend {{ ...F%i{i + 1} }} b: friend {{ ...F%i{i + 1} }} }}"
        |> ignore
    document.AppendLine $"fragment F%i{depth} on User {{ a: id b: id }}"
    |> ignore
    let actual = runIsolated (fun () -> validate (document.ToString ()))
    actual |> equals Success

/// <summary>
/// Ported from the test <c>Inline_Fragment_TypeName_Amplification_Should_Be_Rejected_By_Parser</c> of
/// <see href="https://github.com/ChilliCream/graphql-platform">Hot Chocolate</see>,
/// which cites <see href="https://nvd.nist.gov/vuln/detail/CVE-2023-26144">CVE-2023-26144</see> (graphql-js).
/// </summary>
[<Fact>]
let ``Inline fragments with many aliased typename fields validate quickly`` () =
    let fragments = 10
    let fields = 500
    // An aliased field takes about 18 characters, and the rest of an inline fragment about 24
    let document = StringBuilder (fragments * (fields * 18 + 24))
    document.AppendLine "{" |> ignore
    for _ in 1..fragments do
        document.Append "  ... on Query {" |> ignore
        for j in 0 .. fields - 1 do
            document.Append $" f%i{j}: __typename" |> ignore
        document.AppendLine " }" |> ignore
    document.AppendLine "}" |> ignore
    let actual = runIsolated (fun () -> validate (document.ToString ()))
    actual |> equals Success

[<Fact>]
let ``Long fragment chain is rejected without overflowing the stack`` () =
    let errors = runIsolated (fun () -> validate (fragmentChain "{ ...F0 }" 10_000) |> errorMessages)
    errors
    |> equals [| tooManySelectionsMessage DocumentLimitsDefaults.MaxRecursiveSelections |]

[<Fact>]
let ``Fragment chain deeper than the nesting limit is rejected`` () =
    let errors = runIsolated (fun () -> validate (fragmentChain "{ ...F0 }" 200) |> errorMessages)
    errors
    |> equals [| nestedTooDeeplyMessage DocumentLimitsDefaults.MaxNestingDepth |]

[<Fact>]
let ``Document size counts the directives of selections and their arguments`` () =
    let document =
        "{ a @include(if: true) @skip(if: false) ... @include(if: true) { b } ...F @include(if: true) } \
         fragment F on Query { c @include(if: true) }"
    let struct (selections, _) = measureDocument Int64.MaxValue (Parser.parse document)
    // The operation: a with two directives, the inline fragment with one and its b, the spread with one and the c with one
    // that it inlines, each directive with an argument. The fragment definition: c with one directive and its argument
    selections |> equals 18L

let nestingDepths : TheoryData<string, int> =
    TheoryData<string, int> [|
        // The selection set of the field adds a level, and the list in it three more
        struct ("{ field { list(x: [[[1]]]) } }", 5)
        struct ("{ list(x: { a: [{ b: [] }] }) }", 5)
        struct ("{ a @include(if: [[true]]) }", 3)
        struct ("{ ... @include(if: [[true]]) { a } }", 3)
        // The spread adds a level to those of the argument in the fragment
        struct ("{ ...F } fragment F on Query { list(x: [[1]]) }", 4)
        struct ("query @include(if: [[[true]]]) { a }", 3)
        struct ("fragment F on Query @include(if: [[[true]]]) { a }", 3)
        // The arguments of the directives of a fragment are read wherever it is spread, below the level of the spread, which
        // is the second one here
        struct ("{ field { ...F } } fragment F on Query @include(if: [[[true]]]) { a }", 5)
        struct ("query($a: Int = [[[1]]]) { a }", 3)
        // Two lists, each of them and their items not null
        struct ("query($a: [[Int!]!]!) { a }", 5)
    |]

[<Theory>]
[<MemberData(nameof nestingDepths)>]
let ``Document nesting counts everything that nests`` (document : string) (expected : int) =
    let struct (_, depth) = measureDocument Int64.MaxValue (Parser.parse document)
    depth |> equals expected

[<Fact>]
let ``Directive arguments of a fragment are nested below every spread of it`` () =
    // This list is within the limit where the fragment is defined, but validation reads it again below each spread, which is
    // at the second level here
    let opening = String.replicate 127 "["
    let closing = String.replicate 127 "]"
    let list = $"%s{opening}true%s{closing}"
    let errors =
        runIsolated (fun () ->
            validate $"{{ field {{ ...F }} }} fragment F on Query @include(if: %s{list}) {{ a }}"
            |> errorMessages
        )
    errors
    |> equals [| nestedTooDeeplyMessage DocumentLimitsDefaults.MaxNestingDepth |]

[<Fact>]
let ``Directives of a fragment spread many times are rejected`` () =
    // Validation reports duplicate directives once, yet expands those of a fragment once for each spread of it
    let directives = String.replicate 1_000 " @defer"
    let spreads = String.Join (" ", Seq.replicate 5_000 "...F")
    let document = Parser.parse $"{{ %s{spreads} }} fragment F on Query {{ ... on Query%s{directives} {{ a }} }}"
    runIsolated (fun () -> validateDocument introspectionSchema document |> errorMessages)
    |> equals [| tooManySelectionsMessage DocumentLimitsDefaults.MaxRecursiveSelections |]

[<Theory>]
[<InlineData "a @nope(%s)">]
[<InlineData "... @defer(%s) { a }">]
let ``Directive arguments of a fragment spread many times are rejected`` (selection : string) =
    let arguments = String.Join (" ", Seq.init 10_000 (fun i -> $"a%i{i}: 1"))
    let spreads = String.Join (" ", Seq.replicate 1_000 "...F")
    let selection = selection.Replace ("%s", arguments, StringComparison.Ordinal)
    let document = Parser.parse $"{{ %s{spreads} }} fragment F on Query {{ %s{selection} }}"
    runIsolated (fun () -> validateDocument introspectionSchema document |> errorMessages)
    |> equals [| tooManySelectionsMessage DocumentLimitsDefaults.MaxRecursiveSelections |]

[<Fact>]
let ``Executor rejects a document with two hundred thousand fields`` () =
    let fields = String.Join (" ", Seq.replicate 200_000 "a")
    let query = $"{{ %s{fields} }}"
    let executor = Executor (schema)
    let result = runIsolated (fun () -> executor.CreateExecutionPlan query)
    match result with
    | Ok _ -> fail "Expected the execution plan to be rejected."
    | Error (struct (_, errors)) ->
        [| for error in errors -> error.Message |]
        |> equals [| tooManySelectionsMessage DocumentLimitsDefaults.MaxRecursiveSelections |]

[<Fact>]
let ``Document size saturates at the cap instead of overflowing`` () =
    // Seventy fragments that each spread the next one twice inline more selections than a 64-bit integer holds
    let document = Parser.parse (fragmentBomb "{ ...F0 }" 70)
    let struct (selections, _) = measureDocument Int64.MaxValue document
    selections |> equals Int64.MaxValue

/// A document of one query that has the selections
let private queryOf (selections : Selection list) = {
    Definitions = [
        OperationDefinition {
            OperationType = Query
            Name = ValueNone
            VariableDefinitions = []
            Directives = []
            SelectionSet = selections
        }
    ]
}

/// <summary>
/// A field of each of the levels that selects the field of the level below it twice, which makes two to the power of the
/// levels of selections.
/// </summary>
/// <remarks>
/// The parser creates a node for each occurrence in the text, so only a document that is built in code can share the nodes.
/// </remarks>
let private sharedFields (levels : int) =
    let field name selectionSet =
        Field {
            Name = name
            Alias = ValueNone
            Arguments = []
            Directives = []
            SelectionSet = selectionSet
        }

    let mutable level = field "a" []
    for _ in 1..levels do
        level <- field "field" [ level; level ]
    [ level ]

/// A query of the selections of <see cref="sharedFields"/>
let private sharedFieldDocument (levels : int) = queryOf (sharedFields levels)

[<Fact>]
let ``Document that selects shared fields many times is rejected quickly`` () =
    // Visiting the selections once for each path to them takes two billion steps, yet the first 25,001 of them are enough
    runIsolated (fun () ->
        validateDocument introspectionSchema (sharedFieldDocument 30)
        |> errorMessages
    )
    |> equals [| tooManySelectionsMessage DocumentLimitsDefaults.MaxRecursiveSelections |]

[<Theory>]
[<InlineData "fragments">]
[<InlineData "operations">]
let ``Document with many definitions that share their selections is rejected quickly`` (kind : string) =
    // Each of the 100,000 definitions holds the same selections, so going through them for each definition takes billions of
    // steps, yet the selections of the first one are enough to reject the document
    let selectionSet = sharedFields 30
    let definition index =
        if kind = "fragments" then
            FragmentDefinition {
                Name = ValueSome $"F%i{index}"
                TypeCondition = ValueSome "Query"
                Directives = []
                SelectionSet = selectionSet
            }
        else
            OperationDefinition {
                OperationType = Query
                Name = ValueSome $"Q%i{index}"
                VariableDefinitions = []
                Directives = []
                SelectionSet = selectionSet
            }
    let document = { Definitions = List.init 100_000 definition }
    runIsolated (fun () -> validateDocument introspectionSchema document |> errorMessages)
    |> equals [| tooManySelectionsMessage DocumentLimitsDefaults.MaxRecursiveSelections |]

[<Fact>]
let ``Document that spreads a fragment with many directives many times is rejected for its selections`` () =
    // Validation reads the directives of a fragment wherever it is spread, so they count along with its selections: here
    // 100 operations read 200 directives each
    let operations = String.init 100 (fun index -> $"query Q%i{index} {{ ...F }} ")
    let directives = String.replicate 200 "@include(if: true) "
    validate $"%s{operations} fragment F on Query %s{directives}{{ hello }}"
    |> errorMessages
    |> equals [| tooManySelectionsMessage DocumentLimitsDefaults.MaxRecursiveSelections |]

/// A list that holds the value twice
let private shareList (value : InputValue) = ListValue [ value; value ]

/// An object that holds the value twice, in two fields
let private shareObject (value : InputValue) = ObjectValue (Map [ "a", value; "b", value ])

/// <summary>
/// The innermost value, which the function wraps once for each of the levels. The wrappers of <see cref="shareList"/> and
/// <see cref="shareObject"/> hold the one below them twice, so there are two to the power of the levels of paths to the
/// innermost value, yet only one wrapper for each level.
/// </summary>
let private nest (wrap : InputValue -> InputValue) (levels : int) =
    let mutable value = IntValue 1L
    for _ in 1..levels do
        value <- wrap value
    value

/// <summary>
/// A field that takes the value as its argument.
/// </summary>
/// <remarks>
/// The parser creates a node for each occurrence in the text, so only a document that is built in code can share the nodes.
/// </remarks>
let private fieldWithArgument (value : InputValue) =
    Field {
        Alias = ValueNone
        Name = "list"
        Arguments = [ { Name = "x"; Value = value } ]
        Directives = []
        SelectionSet = []
    }

[<Theory>]
[<InlineData 10>]
[<InlineData 5_000>]
let ``Document nesting counts a value alike when it is small and when it is too big to be walked for each path`` (items : int) =
    // Each item is a list of a list, so the value has three levels. A value of 10 items is walked as it is. A value of 5,000
    // items is bigger than a walk may visit, so its lists are measured by the walk that remembers each of them, which has to
    // find the same depth
    let value = ListValue [ for _ in 1..items -> ListValue [ ListValue [ IntValue 1L ] ] ]
    let struct (_, depth) = measureDocument Int64.MaxValue (queryOf [ fieldWithArgument value ])
    // The selection set of the query and the three levels of the value
    depth |> equals 4

[<Fact>]
let ``Document with a list that holds the same list many times is measured quickly`` () =
    // Walking each path to the innermost list takes two to the power of 40 steps, yet the document has only 40 lists
    let document = queryOf [ fieldWithArgument (nest shareList 40) ]
    let struct (selections, depth) = runIsolated (fun () -> measureDocument Int64.MaxValue document)
    selections |> equals 1L
    // The selection set of the query and the 40 lists of the argument
    depth |> equals 41

[<Fact>]
let ``Document with an object that holds the same object many times is measured quickly`` () =
    let document = queryOf [ fieldWithArgument (nest shareObject 40) ]
    let struct (selections, depth) = runIsolated (fun () -> measureDocument Int64.MaxValue document)
    selections |> equals 1L
    // The selection set of the query and the 40 objects of the argument
    depth |> equals 41

[<Fact>]
let ``Document with lists and objects that hold each other many times is measured quickly`` () =
    let mutable value = IntValue 1L
    for level in 1..40 do
        value <-
            if level % 2 = 0 then
                shareList value
            else
                shareObject value
    let document = queryOf [ fieldWithArgument value ]
    let struct (_, depth) = runIsolated (fun () -> measureDocument Int64.MaxValue document)
    depth |> equals 41

[<Fact>]
let ``Document with a shared value deeper than the limit is rejected quickly`` () =
    let levels = DocumentLimitsDefaults.MaxNestingDepth + 72
    let document = queryOf [ fieldWithArgument (nest shareList levels) ]
    runIsolated (fun () -> validateDocument introspectionSchema document |> errorMessages)
    |> equals [| nestedTooDeeplyMessage DocumentLimitsDefaults.MaxNestingDepth |]

[<Fact>]
let ``Document with many arguments that share a deep value measures the value once`` () =
    // Each of the 20,000 fields takes the same value as its argument, so measuring it again for each of them takes 20,000 times
    // 50,000 steps
    let levels = 50_000
    let value = nest (fun value -> ListValue [ value ]) levels
    let document = queryOf (List.replicate 20_000 (fieldWithArgument value))
    let struct (selections, depth) = runIsolated (fun () -> measureDocument Int64.MaxValue document)
    selections |> equals 20_000L
    depth |> equals (1 + levels)

/// The items of a list of a million numbers, which takes a node of the list for each of them, yet only one number
let private wideItems () = List.replicate 1_000_000 (IntValue 1L)

/// The fields of an object of two hundred thousand fields, which takes a node of the map for each of them, yet only one number
let private wideFields () =
    let number = IntValue 1L
    Map [ for field in 1..200_000 -> $"field%i{field}", number ]

/// A list of a million numbers
let private wideList () = ListValue (wideItems ())

/// An object of two hundred thousand fields
let private wideObject () = ObjectValue (wideFields ())

/// A query with one field more than the limit of the selections allows, each of which takes the argument that the function returns
let private queryOverSelectionLimit (argumentOf : unit -> InputValue) =
    queryOf [ for _ in 0 .. DocumentLimitsDefaults.MaxRecursiveSelections -> fieldWithArgument (argumentOf ()) ]

[<Theory>]
[<InlineData("list", false)>]
[<InlineData("object", false)>]
[<InlineData("list", true)>]
[<InlineData("object", true)>]
let ``Document with many arguments that take the same wide value is rejected quickly`` (kind : string) (isHeld : bool) =
    // Each of the 25,001 fields takes the same list of a million numbers, or the same object of two hundred thousand fields, so
    // walking it for each of them takes billions of steps. The value of a field that holds it in a list of its own is not the
    // value of another field, so what is measured once for them all is the wide value that they hold
    let wide = if kind = "list" then wideList () else wideObject ()
    let document = queryOverSelectionLimit (fun () -> if isHeld then ListValue [ wide; IntValue 1L ] else wide)
    runIsolated (fun () -> validateDocument introspectionSchema document |> errorMessages)
    |> equals [| tooManySelectionsMessage DocumentLimitsDefaults.MaxRecursiveSelections |]

[<Theory>]
[<InlineData "list">]
[<InlineData "object">]
let ``Document with many values that hold the same wide list or map is rejected quickly`` (kind : string) =
    // Each of the 25,001 fields takes a value of its own, yet all of them hold one list of a million numbers, or one map of two
    // hundred thousand fields, which is measured once for them all
    let argumentOf : unit -> InputValue =
        if kind = "list" then
            let items = wideItems ()
            fun () -> ListValue items
        else
            let fields = wideFields ()
            fun () -> ObjectValue fields
    let document = queryOverSelectionLimit argumentOf
    runIsolated (fun () -> validateDocument introspectionSchema document |> errorMessages)
    |> equals [| tooManySelectionsMessage DocumentLimitsDefaults.MaxRecursiveSelections |]

[<Theory>]
[<InlineData("list", 10)>]
[<InlineData("list", 1_016)>]
[<InlineData("list", 1_017)>]
[<InlineData("list", 5_000)>]
[<InlineData("object", 10)>]
[<InlineData("object", 1_016)>]
[<InlineData("object", 1_017)>]
[<InlineData("object", 5_000)>]
let ``Document nesting finds a list that comes after more items than a walk may visit`` (kind : string) (numbers : int) =
    // The value, the numbers, the last item and the three lists that it holds are 1,024 visits when there are 1,016 numbers,
    // which is as many as a walk may make. A walk that gives up before it reaches the lists must not report the depth of what
    // it has seen
    let deepest = nest (fun value -> ListValue [ value ]) 3
    let value =
        if kind = "list" then
            ListValue [ yield! List.replicate numbers (IntValue 1L); deepest ]
        else
            // The fields of a map are in the order of their names
            Map.add "zlast" deepest (Map [ for field in 1..numbers -> $"field%i{field}", IntValue 1L ])
            |> ObjectValue
    let struct (_, depth) = measureDocument Int64.MaxValue (queryOf [ fieldWithArgument value ])
    // The selection set of the query, the list or the object, and the three lists
    depth |> equals 5

[<Theory>]
[<InlineData "list">]
[<InlineData "object">]
let ``Document nesting counts a value that was measured with the list or the object that holds it`` (holder : string) =
    // The list of the first field is too big to be walked, so its three levels are measured. The second field takes a value that
    // holds it, which is walked up to the list, whose levels are not walked again but counted as they were measured
    let wide = ListValue [ yield! List.replicate 2_000 (IntValue 1L); nest (fun value -> ListValue [ value ]) 2 ]
    let holding = if holder = "list" then ListValue [ wide ] else ObjectValue (Map [ "a", wide ])
    let struct (_, depth) = measureDocument Int64.MaxValue (queryOf [ fieldWithArgument wide; fieldWithArgument holding ])
    // The selection set of the query, the list or the object that holds the wide list, and its three levels
    depth |> equals 5

[<Fact>]
let ``Document with many lists that share the rest of their items is measured quickly`` () =
    // Each of the 20,000 lists starts with an item of its own and goes on with the same 100,000, so walking every list to
    // its end takes two billion steps
    let shared = List.replicate 100_000 (IntValue 1L)
    let lists = [ for item in 1..20_000 -> ListValue (IntValue (int64 item) :: shared) ]
    let document = queryOf [ fieldWithArgument (ListValue lists) ]
    let struct (_, depth) = runIsolated (fun () -> measureDocument Int64.MaxValue document)
    // The selection set of the query, the list of the lists and each of them
    depth |> equals 3

[<Theory>]
[<InlineData 0>]
[<InlineData 1>]
[<InlineData 63>]
[<InlineData 64>]
[<InlineData 200>]
let ``Document nesting counts what a list has beyond the rest that another list shares with it`` (ownItems : int) =
    // The deepest item is near the end of the items that the two lists share, so the second list has it from the depth that
    // is remembered for the rest of the first one, wherever in the list the shared items begin
    let deepest = nest (fun value -> ListValue [ value ]) 3
    let shared = [ yield! List.replicate 2_000 (IntValue 1L); deepest; IntValue 1L ]
    let first = ListValue (IntValue 1L :: shared)
    let second = ListValue [ yield! List.replicate ownItems (IntValue 2L); yield! shared ]
    // The second list is held one level deeper than the first one, so the depth of the document is that of the second
    let struct (_, depth) =
        measureDocument Int64.MaxValue (queryOf [ fieldWithArgument (ListValue [ ListValue [ second ]; first ]) ])
    // The selection set of the query, the two lists around the second list, the second list and the three lists in it
    depth |> equals 7

[<Fact>]
let ``Document size counts the directives of a fragment that has the name of an earlier one`` () =
    let document = "{ a } fragment F on Query { b } fragment F on Query @include(if: true) { c }"
    let struct (selections, _) = measureDocument Int64.MaxValue (Parser.parse document)
    // a, b, c and the directive of the second fragment with its argument
    selections |> equals 5L

[<Fact>]
let ``Deeply nested default values are rejected without overflowing the stack`` () =
    // A list around the previous one a hundred thousand times, which is a lot deeper than the limit. Walking such a value by
    // recursion overflows the stack, which terminates the whole process, so the depth of the value has to be measured
    // without recursion and reported as too deep
    let mutable value = IntValue 1L
    for _ in 1..100_000 do
        value <- ListValue [ value ]
    let document =
        match (Parser.parse "query($a: Int) { hello }").Definitions with
        | [ OperationDefinition operation ] ->
            let variables = [ for variable in operation.VariableDefinitions -> { variable with DefaultValue = Some value } ]
            { Definitions = [ OperationDefinition { operation with VariableDefinitions = variables } ] }
        | _ -> failwith "Unexpected document"
    runIsolated (fun () -> validateDocument introspectionSchema document |> errorMessages)
    |> equals [| nestedTooDeeplyMessage DocumentLimitsDefaults.MaxNestingDepth |]
