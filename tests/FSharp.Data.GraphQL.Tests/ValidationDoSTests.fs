// Some of the documents below are ported from the tests of Hot Chocolate
// (MIT License, Copyright (c) 2018 - present ChilliCream Inc.)
// and of Apollo Server (MIT License, Copyright (c) 2016-2020 Apollo Graph, Inc.).
module FSharp.Data.GraphQL.Tests.ValidationDoSTests

open System
open System.Text
open System.Text.Json.Serialization
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Ast
open FSharp.Data.GraphQL.Types
open FSharp.Data.GraphQL.Validation
open FSharp.Data.GraphQL.Validation.Ast

type Item = { Name : string }

let private ItemType = Define.InputObject<Item> ("Item", [ Define.Input ("name", StringType) ])

#nowarn "40"

let rec UserType : ObjectDef<obj> =
    DefineRec.Object<obj>(
        "User",
        fieldsFn =
            fun () -> [
                Define.Field ("id", StringType, (fun _ _ -> ""))
                Define.Field ("name", StringType, (fun _ _ -> ""))
                Define.Field ("email", StringType, (fun _ _ -> ""))
                Define.Field ("age", IntType, (fun _ _ -> 0))
                Define.Field ("address", StringType, (fun _ _ -> ""))
                Define.Field ("phone", StringType, (fun _ _ -> ""))
                Define.Field ("friend", UserType, (fun _ user -> user))
            ]
    )

and QueryType : ObjectDef<obj> =
    DefineRec.Object<obj>(
        "Query",
        fieldsFn =
            fun () -> [
                Define.Field ("hello", StringType, (fun _ _ -> ""))
                Define.Field ("field", QueryType, (fun _ root -> root))
                Define.Field ("me", UserType, (fun _ root -> root))
                Define.Field ("user", UserType, (fun _ root -> root))
                for name in [ "a"; "b"; "c"; "d"; "e" ] do
                    Define.Field (name, StringType, (fun _ _ -> ""))
                Define.Field ("list", StringType, [ Define.Input ("x", ListOf IntType) ], (fun _ _ -> ""))
                Define.Field ("items", StringType, [ Define.Input ("x", ListOf ItemType) ], (fun _ _ -> ""))
                Define.Field (
                    "values",
                    StringType,
                    [
                        Define.Input ("list", Nullable (ListOf (Nullable IntType)))
                        Define.Input ("v", Nullable IntType)
                    ],
                    (fun _ _ -> "")
                )
            ]
    )

#warnon "40"

let private schema = Schema (QueryType)

let private introspectionSchema = (schema :> ISchema).Introspected

let private schemaInfo = SchemaInfo.FromIntrospectionSchema introspectionSchema

let private getContext = Parser.parse >> getValidationContext schemaInfo

let private validate = Parser.parse >> validateDocument introspectionSchema

/// Generous enough for slow CI machines, yet far below the minutes or hours that an exponential validation takes
let private timeout = TimeSpan.FromSeconds 10.0

/// For a rule whose quadratic code allocates too little in Release for the allocation budget to tell it from the linear
/// one: with the largest document the limits allow, the quadratic code needs two seconds, the linear code a fifth of one
let private quickTimeout = TimeSpan.FromSeconds 1.0

let private runIsolated (f : unit -> 'T) : 'T = runOnSmallStack timeout f

let private errorMessages (result : ValidationResult<GQLProblemDetails>) =
    match result with
    | ValidationError errors -> errors |> List.map _.Message
    | Success ->
        fail "Expected validation errors, but the document is valid."
        []

let private tooManySelections limit = $"The document recursively requests too many selections (more than %i{limit})."

let private nestedTooDeeply limit =
    $"The document is nested too deeply once fragment spreads are inlined (more than %i{limit} levels)."

let private cyclicReference name = $"Fragment '%s{name}' is making a cyclic reference."

/// The operation, followed by the fragments F0 to F(levels - 1) that each spread the next fragment twice, and F(levels)
let private fragmentBomb (operation : string) (levels : int) =
    let document = StringBuilder ()
    document.AppendLine operation |> ignore
    for i in 0 .. levels - 1 do
        document.AppendLine $"fragment F%i{i} on Query {{ ...F%i{i + 1} ...F%i{i + 1} }}"
        |> ignore
    document.AppendLine $"fragment F%i{levels} on Query {{ a }}"
    |> ignore
    document.ToString ()

/// The operation, followed by the fragments F0 to F(length - 1) that each spread the next fragment once, and F(length)
let private fragmentChain (operation : string) (length : int) =
    let document = StringBuilder ()
    document.AppendLine operation |> ignore
    for i in 0 .. length - 1 do
        document.AppendLine $"fragment F%i{i} on Query {{ ...F%i{i + 1} }}"
        |> ignore
    document.AppendLine $"fragment F%i{length} on Query {{ a }}"
    |> ignore
    document.ToString ()

/// <summary>
/// The operation, followed by a ring of the fragments F0 to F(size - 1) on the type, each wrapping the spread of the next
/// fragment, and the last one that of the first, in inline fragments nested as deep as <paramref name="nesting"/>.
/// </summary>
/// <remarks>
/// The size of a document is measured without the spreads of fragment cycles, so each fragment is only as deep as its own
/// wrapping and the ring is within the document limits, yet following its spreads reaches size * nesting levels.
/// </remarks>
let private fragmentRing (operation : string) (typeName : string) (size : int) (nesting : int) =
    let document = StringBuilder ()
    document.AppendLine operation |> ignore
    for i in 0 .. size - 1 do
        document.Append $"fragment F%i{i} on %s{typeName} {{ " |> ignore
        for _ in 1..nesting do
            document.Append $"... on %s{typeName} {{ " |> ignore
        document.Append $"...F%i{(i + 1) % size} " |> ignore
        for _ in 1..nesting do
            document.Append "} " |> ignore
        document.AppendLine "}" |> ignore
    document.ToString ()

/// The bytes the current thread allocates while the function runs
let private allocatedBy (f : unit -> 'T) : struct ('T * int64) =
    let before = GC.GetAllocatedBytesForCurrentThread ()
    let result = f ()
    struct (result, GC.GetAllocatedBytesForCurrentThread () - before)

/// What a rule may allocate for the documents of these tests, far less than the gigabytes that the quadratic ones allocate
let private allocationBudget = 64L * 1024L * 1024L

/// The validation context of the document in the schema
let private getContextIn (schema : ISchema) (document : string) =
    getValidationContext (SchemaInfo.FromIntrospectionSchema schema.Introspected) (Parser.parse document)

[<Fact>]
let ``Subscription root field rule terminates on a fragment that spreads itself`` () =
    let actual =
        runIsolated (fun () ->
            AstValidationTests.getContext "subscription S { ...F } fragment F on Subscription { ...F }"
            |> validateSubscriptionSingleRootField)
    actual |> equals Success

[<Fact>]
let ``Subscription root field rule terminates on fragments that spread each other through an inline fragment`` () =
    let actual =
        runIsolated (fun () ->
            AstValidationTests.getContext
                """subscription S { ... on Subscription { ...A } }
fragment A on Subscription { ping ...B }
fragment B on Subscription { ...A }"""
            |> validateSubscriptionSingleRootField)
    actual |> equals Success

[<Fact>]
let ``Subscription root field rule counts fields selected before a fragment spread`` () =
    let actual =
        AstValidationTests.getContext "subscription S { first: ping ...F } fragment F on Subscription { second: ping }"
        |> validateSubscriptionSingleRootField
    actual
    |> errorMessages
    |> equals [
        "Subscription operations should have only one root field. Operation 'S' has 2 fields (second, first)."
    ]

[<Fact>]
let ``Subscription root field rule collects a fragment spread twice only once`` () =
    let actual =
        AstValidationTests.getContext "subscription S { ...F ...F } fragment F on Subscription { ping }"
        |> validateSubscriptionSingleRootField
    actual |> equals Success

[<Fact>]
let ``Rules that follow fragment spreads do not overflow the stack on a ring of deeply nested fragments`` () =
    // The ring is as large as can be without the cycle errors alone exceeding the error limit, which would end validation
    // before the rules that follow the spreads, and as deeply nested as the document limits allow
    let size = DocumentLimitsDefaults.MaxValidationErrors - 1
    let nesting = DocumentLimitsDefaults.MaxNestingDepth - 1
    let cyclicReferences = [ for i in 0 .. size - 1 -> cyclicReference $"F%i{i}" ]
    let validateRing operation typeName =
        runIsolated (fun () ->
            fragmentRing operation typeName size nesting
            |> Parser.parse
            |> validateDocument AstValidationTests.schema.Introspected
            |> errorMessages)
    // The subscription root field rule follows the spreads of the operation even when the cycle makes it invalid
    validateRing "subscription S { ...F0 }" AstValidationTests.Subscription.Name
    |> equals cyclicReferences
    // The unused variable rule searches the fragments the operation spreads
    validateRing "query Q($unused: Int) { ...F0 }" AstValidationTests.Query.Name
    |> equals [
        yield! cyclicReferences
        "A variable '$unused' is not used in operation 'Q'. Every variable must be used."
    ]

[<Fact>]
let ``Executor rejects a cyclic fragment in an unselected subscription instead of crashing`` () =
    let executor = Executor (schema)
    let result =
        runIsolated (fun () ->
            executor.CreateExecutionPlan ("query Q { hello } subscription S { ...F } fragment F on Query { ...F }", operationName = "Q"))
    match result with
    | Ok _ -> fail "Expected the execution plan to be rejected."
    | Error (struct (_, errors)) -> errors |> hasError (cyclicReference "F")

[<Fact>]
let ``Fragment cycle rule reports only the fragments of the cycle`` () =
    let actual =
        getContext "{ a } fragment X on Query { ...A } fragment A on Query { ...A }"
        |> validateFragmentsMustNotFormCycles
    actual |> errorMessages |> equals [ cyclicReference "A" ]

[<Fact>]
let ``Validation of a cyclic fragment bomb completes quickly`` () =
    let document = StringBuilder ()
    document.AppendLine "{ ...F0 }" |> ignore
    for i in 0..29 do
        let next = (i + 1) % 30
        document.AppendLine $"fragment F%i{i} on Query {{ ...F%i{next} ...F%i{next} }}"
        |> ignore
    let errors = runIsolated (fun () -> validate (document.ToString ()) |> errorMessages)
    errors
    |> List.filter (fun message -> message.EndsWith ("is making a cyclic reference.", StringComparison.Ordinal))
    |> List.length
    |> equals 30

[<Fact>]
let ``Validation of fragments that all spread each other completes quickly`` () =
    // Following the spreads per path visits every ordering of the fragments: 11! paths
    let names = [ for i in 0..11 -> $"F%i{i}" ]
    let document = StringBuilder ()
    document.AppendLine "query Q($unused: Int) { ...F0 }"
    |> ignore
    for name in names do
        let spreads =
            names
            |> List.filter (fun other -> other <> name)
            |> List.map (fun other -> $"...%s{other} @defer")
            |> String.concat " "
        document.AppendLine $"fragment %s{name} on Query {{ a %s{spreads} }}"
        |> ignore
    let errors = runIsolated (fun () -> validate (document.ToString ()) |> errorMessages)
    errors |> contains (cyclicReference "F11") |> ignore
    errors
    |> contains "A variable '$unused' is not used in operation 'Q'. Every variable must be used."
    |> ignore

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
        >> validateDocumentWithLimits 16 128 100 introspectionSchema
    validateWithLimit apolloQuery |> equals Success
    validateWithLimit apolloBiggerQuery
    |> errorMessages
    |> equals [ tooManySelections 16 ]

[<Fact>]
let ``Fragment bomb is rejected quickly`` () =
    let errors =
        runIsolated (fun () ->
            validate (fragmentBomb "query Q { ...F0 }" 20)
            |> errorMessages)
    errors
    |> equals [ tooManySelections DocumentLimitsDefaults.MaxRecursiveSelections ]

[<Fact>]
let ``Unused fragment bomb is rejected quickly`` () =
    let errors = runIsolated (fun () -> validate (fragmentBomb "{ a }" 20) |> errorMessages)
    errors
    |> equals [ tooManySelections DocumentLimitsDefaults.MaxRecursiveSelections ]

[<Fact>]
let ``Many operations spreading a large fragment are rejected`` () =
    let document = StringBuilder ()
    for i in 0..199 do
        document.AppendLine $"query Q%i{i} {{ ...Big }}" |> ignore
    document.Append "fragment Big on Query {" |> ignore
    for i in 0..999 do
        document.Append $" a%i{i}: a" |> ignore
    document.AppendLine " }" |> ignore
    let errors = runIsolated (fun () -> validate (document.ToString ()) |> errorMessages)
    errors
    |> equals [ tooManySelections DocumentLimitsDefaults.MaxRecursiveSelections ]

[<Fact>]
let ``Recursive fragments fail`` () =
    // Hot Chocolate: Ensure_Recursive_Fragments_Fail
    let errors = runIsolated (fun () -> validate "fragment f on Query{...f} {...f}" |> errorMessages)
    errors |> contains (cyclicReference "f") |> ignore

[<Fact>]
let ``Recursive fragments nested in fields fail`` () =
    // Hot Chocolate: Ensure_Recursive_Fragments_Fail_2
    let document =
        """fragment f on Query {
  ...f
  field {
    ...f
    field {
      ...f
    }
  }
}

{...f}"""
    let errors = runIsolated (fun () -> validate document |> errorMessages)
    errors |> contains (cyclicReference "f") |> ignore

[<Fact>]
let ``Fragment traversal bomb is rejected quickly`` () =
    // Hot Chocolate: Fragment_Traversal_Bomb_Should_Complete_Quickly (CVE-2025-32032).
    // Hot Chocolate accepts this document; it inlines 50^9 selections here, so the selection limit rejects it.
    let names = "ABCDEFGHIJ"
    let document = StringBuilder ()
    document.AppendLine "{...A}" |> ignore
    for i in 0 .. names.Length - 2 do
        let spreads = String.replicate 50 $" ...%c{names[i + 1]}"
        document.AppendLine $"fragment %c{names[i]} on Query {{%s{spreads} }}"
        |> ignore
    document.AppendLine $"fragment %c{names[names.Length - 1]} on Query {{ __typename }}"
    |> ignore
    let errors = runIsolated (fun () -> validate (document.ToString ()) |> errorMessages)
    errors
    |> equals [ tooManySelections DocumentLimitsDefaults.MaxRecursiveSelections ]

[<Fact>]
let ``Fragment expansion bomb is rejected quickly`` () =
    // Hot Chocolate: Fragment_Expansion_Bomb_Should_Complete_Quickly (CVE-2025-32032).
    // Hot Chocolate accepts this document; it inlines 2^20 field selections here, so the selection limit rejects it.
    let depth = 20
    let document = StringBuilder ()
    document.AppendLine "{ field { ...F0 } }" |> ignore
    for i in 0 .. depth - 1 do
        document.AppendLine $"fragment F%i{i} on Query {{ fa: field {{ ...F%i{i + 1} }} fb: field {{ ...F%i{i + 1} }} }}"
        |> ignore
    document.AppendLine $"fragment F%i{depth} on Query {{ __typename }}"
    |> ignore
    let errors = runIsolated (fun () -> validate (document.ToString ()) |> errorMessages)
    errors
    |> equals [ tooManySelections DocumentLimitsDefaults.MaxRecursiveSelections ]

[<Fact>]
let ``Deep fragment expansion is valid`` () =
    // Hot Chocolate: Deep_Fragment_Expansion
    let document = StringBuilder ()
    document.AppendLine "query { me { ...F0 } }" |> ignore
    for i in 0..9 do
        document.AppendLine $"fragment F%i{i} on User {{ a: friend {{ ...F%i{i + 1} }} b: friend {{ ...F%i{i + 1} }} }}"
        |> ignore
    document.AppendLine "fragment F10 on User { a: id b: id }"
    |> ignore
    let actual = runIsolated (fun () -> validate (document.ToString ()))
    actual |> equals Success

[<Fact>]
let ``Inline fragments with many aliased typename fields validate quickly`` () =
    // Hot Chocolate: Inline_Fragment_TypeName_Amplification_Should_Be_Rejected_By_Parser (CVE-2023-26144)
    let document = StringBuilder ()
    document.AppendLine "{" |> ignore
    for _ in 0..9 do
        document.Append "  ... on Query {" |> ignore
        for j in 0..499 do
            document.Append $" f%i{j}: __typename" |> ignore
        document.AppendLine " }" |> ignore
    document.AppendLine "}" |> ignore
    let actual = runIsolated (fun () -> validate (document.ToString ()))
    actual |> equals Success

[<Fact>]
let ``Long fragment chain is rejected without overflowing the stack`` () =
    let errors = runIsolated (fun () -> validate (fragmentChain "{ ...F0 }" 10_000) |> errorMessages)
    errors
    |> equals [ tooManySelections DocumentLimitsDefaults.MaxRecursiveSelections ]

[<Fact>]
let ``Fragment chain deeper than the nesting limit is rejected`` () =
    let errors = runIsolated (fun () -> validate (fragmentChain "{ ...F0 }" 200) |> errorMessages)
    errors
    |> equals [ nestedTooDeeply DocumentLimitsDefaults.MaxNestingDepth ]

[<Fact>]
let ``Validation errors are capped`` () =
    let fields = [ for i in 0..499 -> $"zz%i{i}" ] |> String.concat " "
    let errors = validate $"{{ %s{fields} }}" |> errorMessages
    errors
    |> List.length
    |> equals (DocumentLimitsDefaults.MaxValidationErrors + 1)
    errors
    |> List.last
    |> equals "Too many validation errors, error limit reached. Validation aborted."

[<Fact>]
let ``Collecting validation errors stops once the limit is exceeded`` () =
    let called = ref 0
    use _ = ErrorLimit.within 3
    let result =
        [ 1..1_000 ]
        |> ValidationResult.collect (fun i ->
            called.Value <- called.Value + 1
            AstError.AsResult $"error %i{i}")
    result
    |> errorMessages
    |> equals [ "error 1"; "error 2"; "error 3"; "error 4" ]
    // One error beyond the limit is enough to know that validation reports too many
    called.Value |> equals 4

[<Fact>]
let ``Error limit is restored when its scope ends`` () =
    let inner () =
        use _ = ErrorLimit.within 7
        ErrorLimit.current () |> equals 7
    let outer () =
        use _ = ErrorLimit.within 3
        inner ()
        ErrorLimit.current () |> equals 3
    ErrorLimit.current () |> equals Int32.MaxValue
    outer ()
    ErrorLimit.current () |> equals Int32.MaxValue

[<Fact>]
let ``Validation of many unknown arguments selected by many fragment spreads does not build all their errors`` () =
    // The two million errors of this document take seconds and gigabytes to build, for the hundred that are reported
    let arguments = String.Join (", ", Seq.init 1_000 (fun i -> $"x%i{i}: 1"))
    let spreads = String.Join (" ", Seq.replicate 2_000 "...F")
    let document = Parser.parse $"{{ %s{spreads} }} fragment F on Query {{ a(%s{arguments}) }}"
    let struct (errors, allocated) =
        runIsolated (fun () ->
            allocatedBy (fun () ->
                validateDocument introspectionSchema document
                |> errorMessages))
    errors
    |> List.length
    |> equals (DocumentLimitsDefaults.MaxValidationErrors + 1)
    errors
    |> List.last
    |> equals "Too many validation errors, error limit reached. Validation aborted."
    Assert.InRange (allocated, 0L, allocationBudget)

[<Fact>]
let ``Validation of a list argument selected by many fragment spreads checks its items once`` () =
    // Checking the five million items of the inlined document built an error for each of them, gigabytes in all
    let items = String.Join (", ", Seq.replicate 5_000 "1")
    let spreads = String.Join (" ", Seq.replicate 1_000 "...F")
    let document = Parser.parse $"{{ %s{spreads} }} fragment F on Query {{ list(x: [%s{items}]) }}"
    let struct (result, allocated) =
        runIsolated (fun () -> allocatedBy (fun () -> validateDocument introspectionSchema document))
    result |> equals Success
    Assert.InRange (allocated, 0L, 64L * 1024L * 1024L)

[<Fact>]
let ``Validation of duplicate arguments selected by many fragment spreads stays within the error limit`` () =
    let arguments = String.Join (", ", Seq.replicate 5_000 "x: [1]")
    let spreads = String.Join (" ", Seq.replicate 1_000 "...F")
    let document = Parser.parse $"{{ %s{spreads} }} fragment F on Query {{ list(%s{arguments}) }}"
    let struct (errors, allocated) =
        runIsolated (fun () ->
            allocatedBy (fun () ->
                validateDocument introspectionSchema document
                |> errorMessages))
    errors
    |> List.length
    |> equals (DocumentLimitsDefaults.MaxValidationErrors + 1)
    Assert.InRange (allocated, 0L, 64L * 1024L * 1024L)

[<Fact>]
let ``Validation reports a failing field for every selection of it`` () =
    // One selection for each spread, and one in the definition of the fragment
    validate "{ ...F ...F ...F } fragment F on Query { zz }"
    |> errorMessages
    |> equals (List.replicate 4 "Field 'zz' is not defined in schema type 'Query'.")

let private canNotCoerce name =
    $"Argument field or value named '%s{name}' can not be coerced. It does not match a valid literal representation for the type."

[<Fact>]
let ``Validation checks the field of a fragment against the variables of each operation spreading it`` () =
    validate """query A($v: Int) { ...F } query B($v: Int = "text") { ...F } fragment F on Query { list(x: [$v]) }"""
    |> errorMessages
    |> equals [ canNotCoerce "x" ]

[<Fact>]
let ``Validation of a list argument selected by many operations checks its literals once`` () =
    // Checking the items again in each of the operations builds the fields of the input type for each of a million items
    let items = String.Join (", ", Seq.replicate 1_000 """{ name: "x" }""")
    let operations = String.Join (" ", Seq.init 1_000 (fun i -> $"query Q%i{i} {{ ...F }}"))
    let document = Parser.parse $"%s{operations} fragment F on Query {{ items(x: [%s{items}]) }}"
    let struct (result, allocated) =
        runIsolated (fun () -> allocatedBy (fun () -> validateDocument introspectionSchema document))
    result |> equals Success
    Assert.InRange (allocated, 0L, 64L * 1024L * 1024L)

[<Theory>]
[<InlineData("query($a: Int = $a) { list(x: [$a]) }", "a")>]
[<InlineData("query($a: Int = $b, $b: Int = $a) { list(x: [$a, $b]) }", "a,b")>]
let ``Validation of a variable default that refers to a variable terminates`` (document : string) (variableNames : string) =
    runIsolated (fun () -> validate document |> errorMessages)
    |> equals [
        for name in variableNames.Split ',' -> $"The default value of variable '$%s{name}' uses a variable. Default values must be constants."
    ]

[<Fact>]
let ``Validation checks a field that a document built in code reuses on another type`` () =
    let document =
        match (Parser.parse "{ me { id } }").Definitions with
        | [ OperationDefinition ({ SelectionSet = [ Field me ] } as operation) ] ->
            // The selection of `id` is one object, selected on the type of `me` and again on the query type
            { Definitions = [ OperationDefinition { operation with SelectionSet = [ Field me; yield! me.SelectionSet ] } ] }
        | _ -> failwith "Unexpected document"
    validateDocument introspectionSchema document
    |> errorMessages
    |> equals [ "Field 'id' is not defined in schema type 'Query'." ]

[<Fact>]
let ``Document size counts the directives of selections`` () =
    let document =
        "{ a @include(if: true) @skip(if: false) ... @include(if: true) { b } ...F @include(if: true) } \
         fragment F on Query { c @include(if: true) }"
    let struct (selections, _) = measureDocument Int64.MaxValue (Parser.parse document)
    // The operation: a with two directives, the inline fragment with one and its b, the spread with one and the c with one
    // that it inlines. The fragment definition: c with one directive
    selections |> equals 12L

[<Fact>]
let ``Directives of a fragment spread many times are rejected`` () =
    // Validation reports duplicate directives once, yet expands those of a fragment once for each spread of it
    let directives = String.replicate 1_000 " @defer"
    let spreads = String.Join (" ", Seq.replicate 5_000 "...F")
    let document = Parser.parse $"{{ %s{spreads} }} fragment F on Query {{ ... on Query%s{directives} {{ a }} }}"
    runIsolated (fun () -> validateDocument introspectionSchema document |> errorMessages)
    |> equals [ tooManySelections DocumentLimitsDefaults.MaxRecursiveSelections ]

[<Fact>]
let ``Validation reporting fifty thousand errors completes quickly`` () =
    let fields = [ for i in 0..49_999 -> $"zz%i{i}" ] |> String.concat " "
    let document = Parser.parse $"{{ %s{fields} }}"
    let errors =
        runIsolated (fun () ->
            validateDocumentWithLimits Int32.MaxValue 128 Int32.MaxValue introspectionSchema document
            |> errorMessages)
    errors |> List.length |> equals 50_000

[<Fact>]
let ``Executor rejects a document with two hundred thousand fields`` () =
    let query = "{ " + String.Join (" ", Seq.replicate 200_000 "a") + " }"
    let executor = Executor (schema)
    let result = runIsolated (fun () -> executor.CreateExecutionPlan query)
    match result with
    | Ok _ -> fail "Expected the execution plan to be rejected."
    | Error (struct (_, errors)) ->
        errors
        |> List.map _.Message
        |> equals [ tooManySelections DocumentLimitsDefaults.MaxRecursiveSelections ]

[<Fact>]
let ``Field merging compares the same pair of fields once however many spreads lead to it`` () =
    // Each level selects one field twice and spreads the next fragment twice in it, so the paths to the leaf double
    // with every level while the document stays under the selection limit
    let document = StringBuilder "{ ...F0 ...F0 }"
    for i in 0 .. 9 do
        document.Append $" fragment F%i{i} on Query {{ field {{ ...F%i{i + 1} ...F%i{i + 1} }} }}"
        |> ignore
    document.Append " fragment F10 on Query { a }" |> ignore
    let document = Parser.parse (document.ToString ())
    let struct (result, allocated) =
        runIsolated (fun () -> allocatedBy (fun () -> validateDocument introspectionSchema document))
    result |> equals Success
    Assert.InRange (allocated, 0L, 64L * 1024L * 1024L)

[<Fact>]
let ``Invalid defaults of variables are not searched for a field that references none`` () =
    let definitions = String.Join (", ", Seq.init 10_000 (fun i -> $"$v%i{i}: Int = \"x\""))
    let fields = String.Join (" ", Seq.init 10_000 (fun i -> $"f%i{i}: a"))
    runIsolated (fun () ->
        getContext $"query(%s{definitions}) {{ ...F }} fragment F on Query {{ %s{fields} }}"
        |> validateInputValues)
    |> equals Success

[<Fact>]
let ``Invalid variable defaults do not check the literals of a shared field again`` () =
    let items = String.Join (", ", Seq.replicate 1_000 """{ name: "x" }""")
    let operations =
        String.Join (" ", Seq.init 1_000 (fun i -> $"query Q%i{i}($v: Item = {{ name: 1 }}) {{ ...F }}"))
    let context = getContext $"%s{operations} fragment F on Query {{ items(x: [%s{items}, $v]) }}"
    let struct (result, allocated) =
        runIsolated (fun () -> allocatedBy (fun () -> validateInputValues context))
    result |> errorMessages |> List.length |> equals 1_000
    Assert.InRange (allocated, 0L, 64L * 1024L * 1024L)

[<Fact>]
let ``Unused variable rule completes quickly for many variables and values`` () =
    // Searching the whole document once per variable takes twenty thousand passes over a hundred thousand values
    let variables =
        [ for i in 0..19_999 -> $"$v%i{i}: Int" ]
        |> String.concat " "
    let values = [ for i in 0..99_999 -> string i ] |> String.concat ", "
    let context = getContext $"query Q(%s{variables}) {{ a(list: [%s{values}]) }}"
    let errors = runIsolated (fun () -> validateAllVariablesUsed context |> errorMessages)
    errors |> List.length |> equals 20_000
    errors
    |> List.head
    |> equals "A variable '$v0' is not used in operation 'Q'. Every variable must be used."

[<Fact>]
let ``Unused variable rule finds variables in nested values and fragments`` () =
    let actual =
        getContext
            """query Q($inList: Int, $inObject: Int, $inFragment: Int, $unused: Int) {
  a(list: [1, [$inList]], object: { nested: { value: $inObject } })
  ...F
}
fragment F on Query { b(value: $inFragment) ...F }"""
        |> validateAllVariablesUsed
    actual
    |> errorMessages
    |> equals [ "A variable '$unused' is not used in operation 'Q'. Every variable must be used." ]

[<Fact>]
let ``Document size saturates at the cap instead of overflowing`` () =
    // Seventy fragments that each spread the next one twice inline more selections than a 64-bit integer holds
    let document = Parser.parse (fragmentBomb "{ ...F0 }" 70)
    let struct (selections, _) = measureDocument Int64.MaxValue document
    selections |> equals Int64.MaxValue

[<Fact>]
let ``Deeply nested default values are rejected without overflowing the stack`` () =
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
    |> equals [ nestedTooDeeply DocumentLimitsDefaults.MaxNestingDepth ]

[<Fact>]
let ``Validation of many operations completes quickly`` () =
    // Counting every operation name against all definitions is quadratic in the number of operations
    let document = StringBuilder ()
    for i in 0..23_999 do
        document.AppendLine $"query Q%i{i} {{ a }}" |> ignore
    let actual = runIsolated (fun () -> validate (document.ToString ()))
    actual |> equals Success

[<Fact>]
let ``Operation name uniqueness ignores a fragment with the same name`` () =
    let actual = validate "query A { ...A } fragment A on Query { a }"
    actual |> equals Success

[<Fact>]
let ``Operation name uniqueness reports each duplicated name once in definition order`` () =
    let actual =
        getContext "query B { a } query A { a } query B { b } query A { c } query B { d }"
        |> validateOperationNameUniqueness
    actual
    |> errorMessages
    |> equals [
        "Operation 'B' has 3 definitions. Each operation name must be unique."
        "Operation 'A' has 2 definitions. Each operation name must be unique."
    ]

/// Two fields with the same response name at every level, each selecting the subtree one level shallower, down to the leaves
let rec private sameNameTree (depth : int) (leaf : bool -> string) (isLeft : bool) =
    if depth = 0 then
        leaf isLeft
    else
        $"field {{ %s{sameNameTree (depth - 1) leaf true} }} field {{ %s{sameNameTree (depth - 1) leaf false} }}"

[<Fact>]
let ``Field merging of nested fields with the same response name completes quickly`` () =
    // Merging the selections of both fields and comparing them again reaches the same pairs exponentially often
    let tree = sameNameTree 13 (fun _ -> "hello") true
    let document = $"{{ %s{tree} }}"
    let actual = runIsolated (fun () -> validate document)
    actual |> equals Success

/// The tree of same-named fields whose leaves select different fields under the same response name
let private conflictingTree depth =
    let tree = sameNameTree depth (fun isLeft -> if isLeft then "x: hello" else "x: a") true
    $"{{ %s{tree} }}"

let private differentFields (responseName : string) =
    $"Field name or alias '%s{responseName}' is referring to fields 'hello' and 'a', but they are different fields in the scope of the parent type."

/// The number of response names, each selecting two different fields
let private conflictingNames (count : int) =
    let selections = String.Join (" ", Seq.init count (fun i -> $"x%i{i}: hello x%i{i}: a"))
    $"{{ %s{selections} }}"

[<Fact>]
let ``Field merging rule reports a conflict of many fields selected under the same response names once`` () =
    let context = getContext (conflictingTree 13)
    let errors = runIsolated (fun () -> validateFieldSelectionMerging context |> errorMessages)
    errors |> equals [ differentFields "x" ]

[<Fact>]
let ``Field merging rule stops after the error limit`` () =
    let context = getContext (conflictingNames 300)
    let errors =
        runIsolated (fun () ->
            validateFieldSelectionMergingWithin DocumentLimitsDefaults.MaxValidationErrors context
            |> errorMessages)
    errors |> List.length |> equals (DocumentLimitsDefaults.MaxValidationErrors + 1)
    errors |> List.head |> equals (differentFields "x0")

[<Fact>]
let ``Field merging rule reports as many errors as validation is asked for`` () =
    let errors =
        Parser.parse (conflictingNames 300)
        |> validateDocumentWithLimits DocumentLimitsDefaults.MaxRecursiveSelections DocumentLimitsDefaults.MaxNestingDepth 200 introspectionSchema
        |> errorMessages
    errors |> List.length |> equals 201
    errors
    |> List.last
    |> equals "Too many validation errors, error limit reached. Validation aborted."

/// <summary>
/// The context of the document in a schema whose field items returns the interface Item, implemented by the object types
/// T0 to T5, whose field value has a type of its own each: Int, Long, Boolean, Float, String and ID.
/// </summary>
let private getValueTypesContext (document : string) =
    let itemType = Define.Interface<obj> ("Item", [ Define.Field ("id", StringType) ])
    let implementation (name : string) (value : FieldDef<obj>) =
        Define.Object<obj>(
            name,
            [ Define.Field ("id", StringType, (fun _ _ -> "")); value ],
            interfaces = [ itemType ],
            isTypeOf = (fun _ -> false)
        )
    let types = [
        implementation "T0" (Define.Field ("value", IntType, (fun _ _ -> 0)))
        implementation "T1" (Define.Field ("value", LongType, (fun _ _ -> 0L)))
        implementation "T2" (Define.Field ("value", BooleanType, (fun _ _ -> false)))
        implementation "T3" (Define.Field ("value", FloatType, (fun _ _ -> 0.0)))
        implementation "T4" (Define.Field ("value", StringType, (fun _ _ -> "")))
        implementation "T5" (Define.Field ("value", IDType, (fun _ _ -> "")))
    ]
    let queryType =
        Define.Object<obj>("Query", [ Define.Field ("items", Nullable itemType, (fun _ _ -> Option<obj>.None)) ])
    let config = { SchemaConfig.Default with Types = List.ofSeq (Seq.cast<NamedDef> types) }
    getContextIn (Schema (queryType, config = config)) document

let private differentReturnTypes (responseName : string) =
    $"Field name or alias '%s{responseName}' appears two times, but they do not have the same return types in the scope of the parent type."

[<Fact>]
let ``Field merging rule counts the errors of all the response names against the error limit`` () =
    // The six object types give each response name six types of fields, which makes five errors of their own, and the error
    // limit is five: the first response name uses the whole of it, so the second one can report one error more at most,
    // instead of the five errors that it would report alone
    let limit = 5
    let selectionsOf (responseName : string) =
        String.Join (" ", Seq.init 6 (fun i -> $"... on T%i{i} {{ %s{responseName}: value }}"))
    let first = selectionsOf "first"
    let second = selectionsOf "second"
    let context = getValueTypesContext $"fragment F on Item {{ %s{first} %s{second} }}"
    let errors =
        runIsolated (fun () -> validateFieldSelectionMergingWithin limit context |> errorMessages)
    errors
    |> equals [ yield! List.replicate limit (differentReturnTypes "first"); differentReturnTypes "second" ]

[<Fact>]
let ``Field merging of many fields with the same response name completes quickly`` () =
    // Comparing every pair of these fields would take hundreds of millions of comparisons
    let fields = String.Join (" ", Seq.replicate 24_000 "hello")
    let actual = runIsolated (fun () -> validate $"{{ %s{fields} }}")
    actual |> equals Success

[<Fact>]
let ``Field merging of many fields with the same response name under different types completes quickly`` () =
    // The two object types select different fields under one response name, so the fields have to be told apart
    // without comparing every pair of them
    let dogs = String.replicate 6_000 " ... on Dog { x: nickname }"
    let cats = String.replicate 6_000 " ... on Cat { x: name }"
    let context = AstValidationTests.getContext $"fragment F on Pet {{%s{dogs}%s{cats} }}"
    let actual = runIsolated (fun () -> validateFieldSelectionMerging context)
    actual |> equals Success

/// <summary>
/// The context of the document in a schema whose field a returns the interface I1, implemented by the object types T0 to
/// T(count - 1), whose field b returns the interface I2, implemented by the object types U0 to U(count - 1), which have
/// the field x with the argument p.
/// </summary>
let private getTwoLevelContext (count : int) (document : string) =
    let interfaceType (name : string) = Define.Interface<obj> (name, [ Define.Field ("id", StringType) ])
    let firstInterface = interfaceType "I1"
    let secondInterface = interfaceType "I2"
    let implementation (name : string) (interfaceType : InterfaceDef<obj>) (field : FieldDef<obj>) =
        Define.Object<obj>(
            name,
            [ Define.Field ("id", StringType, (fun _ _ -> "")); field ],
            interfaces = [ interfaceType ],
            isTypeOf = (fun _ -> false)
        )
    let firstLevel = [
        for i in 0 .. count - 1 ->
            implementation $"T%i{i}" firstInterface (Define.Field ("b", Nullable secondInterface, (fun _ _ -> Option<obj>.None)))
    ]
    let secondLevel = [
        for i in 0 .. count - 1 ->
            implementation $"U%i{i}" secondInterface (Define.Field ("x", IntType, [ Define.Input ("p", IntType) ], (fun _ _ -> 0)))
    ]
    let queryType =
        Define.Object<obj>("Query", [ Define.Field ("a", Nullable firstInterface, (fun _ _ -> Option<obj>.None)) ])
    let types = [ yield! Seq.cast<NamedDef> firstLevel; yield! Seq.cast<NamedDef> secondLevel ]
    getContextIn (Schema (queryType, config = { SchemaConfig.Default with Types = types })) document

[<Fact>]
let ``Field merging of many fields with other arguments under different object types completes quickly`` () =
    // The field a is selected twice, so that the fields it selects are compared. Under it, the field x is selected with
    // an argument of its own under every pair of the object types of the two levels, and fields of different object types
    // are never of the same object, so none of them conflicts with another. The document has as many of these fields as
    // the limit of 25,000 selections allows, 12,100, and comparing each with every one before it takes tens of millions of
    // comparisons: seconds in Release, and gigabytes in Debug
    let count = 110
    let selections = StringBuilder ()
    for i in 0 .. count - 1 do
        selections.Append $" ... on T%i{i} {{ b {{" |> ignore
        for j in 0 .. count - 1 do
            selections.Append $" ... on U%i{j} {{ x(p: %i{i * count + j}) }}" |> ignore
        selections.Append " } }" |> ignore
    let context = getTwoLevelContext count $"{{ a {{ id }} a {{%s{selections.ToString ()} }} }}"
    let actual = runOnSmallStack quickTimeout (fun () -> validateFieldSelectionMerging context)
    actual |> equals Success

[<Fact>]
let ``Field merging compares a field selected under an interface with the fields selected under its object types`` () =
    // A field selected under the interface can be of an object of any of its object types, so it conflicts with the
    // field that Dog selects and with the field that Cat selects, whichever of them comes first, whereas Dog and Cat
    // never conflict with each other
    let conflict = "Field name or alias 'r' is referring to fields 'name' and 'nickname', but they are different fields in the scope of the parent type."
    let interfaceFirst =
        AstValidationTests.getContext "fragment F on Pet { r: name ... on Dog { r: nickname } ... on Cat { r: nickname } }"
        |> validateFieldSelectionMerging
        |> errorMessages
    interfaceFirst |> equals [ conflict; conflict ]
    let interfaceLast =
        AstValidationTests.getContext "fragment F on Pet { ... on Dog { r: nickname } ... on Cat { r: nickname } r: name }"
        |> validateFieldSelectionMerging
        |> errorMessages
    interfaceLast
    |> equals [ "Field name or alias 'r' is referring to fields 'nickname' and 'name', but they are different fields in the scope of the parent type." ]

[<Fact>]
let ``Field merging of many differing fields with the same response name stops after the error limit quickly`` () =
    let fields = String.Join (" ", Seq.init 24_000 (fun i -> $"x: values(v: %i{i})"))
    let context = getContext $"{{ %s{fields} }}"
    let errors = runIsolated (fun () -> validateFieldSelectionMerging context |> errorMessages)
    errors |> List.length |> equals (DocumentLimitsDefaults.MaxValidationErrors + 1)

[<Fact>]
let ``Field merging rule reports a conflict between two fields once`` () =
    // The children of the two fields are compared once from each of them, in the opposite order
    let errors =
        getContext "{ field { x: hello } field { x: field { a } } }"
        |> validateFieldSelectionMerging
        |> errorMessages
    errors
    |> equals [
        differentReturnTypes "x"
        "Field name or alias 'x' is referring to fields 'hello' and 'field', but they are different fields in the scope of the parent type."
    ]

[<Fact>]
let ``Fragment spread rules look the fragments up by name`` () =
    // Searching all fragment definitions for every spread is quadratic in the number of fragments
    let document = StringBuilder ()
    document.Append "{" |> ignore
    for i in 0..39_999 do
        document.Append $" ...F%i{i}" |> ignore
    document.AppendLine " }" |> ignore
    for i in 0..39_999 do
        document.AppendLine $"fragment F%i{i} on Query {{ a }}"
        |> ignore
    let context = getContext (document.ToString ())
    let struct (spreadTargets, labels) =
        runIsolated (fun () -> struct (validateFragmentSpreadTargetDefined context, validateDeferStreamDirectiveLabels context))
    spreadTargets |> equals Success
    labels |> equals Success

[<Fact>]
let ``Rules that follow fragment spreads do not overflow the stack on a long fragment cycle`` () =
    // The subscription root field rule and the unused variable rule follow every spread, those of fragments that form a
    // cycle included, so they must not nest a call for every fragment of the cycle
    let length = 24_000
    let document = StringBuilder ()
    document.AppendLine "subscription S($v: Int) { ...F0 }"
    |> ignore
    for i in 0 .. length - 1 do
        let next = (i + 1) % length
        let selections =
            if i = length / 2 then
                $"ping(v: $v) ...F%i{next}"
            else
                $"...F%i{next}"
        document.AppendLine $"fragment F%i{i} on Subscription {{ %s{selections} }}"
        |> ignore
    let context = AstValidationTests.getContext (document.ToString ())
    let struct (rootFields, variables) =
        runIsolated (fun () -> struct (validateSubscriptionSingleRootField context, validateAllVariablesUsed context))
    rootFields |> equals Success
    variables |> equals Success

[<Fact>]
let ``Subscription root field rule counts the fields of fragments that form a cycle`` () =
    let actual =
        AstValidationTests.getContext "subscription S { ...F } fragment F on Subscription { a: ping b: ping ...F }"
        |> validateSubscriptionSingleRootField
    actual
    |> errorMessages
    |> equals [ "Subscription operations should have only one root field. Operation 'S' has 2 fields (b, a)." ]

[<Fact>]
let ``Input value rule checks the values of a fragment once for all the operations spreading it`` () =
    let items = String.Join (", ", Seq.init 4_000 string)
    let document = StringBuilder ()
    for i in 0..11_999 do
        document.AppendLine $"query Q%i{i}($v: Int) {{ ...B }}"
        |> ignore
    document.AppendLine $"fragment B on Query {{ values(list: [%s{items}], v: $v) }}"
    |> ignore
    let ast = Parser.parse (document.ToString ())
    let actual = runIsolated (fun () -> validateDocument introspectionSchema ast)
    actual |> equals Success

[<Fact>]
let ``Input value rule checks the default value of each variable used in a value once`` () =
    // Searching the variable definitions for every use of a variable is quadratic in the number of variables
    let definitions = String.Join (" ", Seq.init 40_000 (fun i -> $"$v%i{i}: Int = 1"))
    let usages = String.Join (", ", Seq.init 40_000 (fun i -> $"$v%i{i}"))
    let ast = Parser.parse $"query Q(%s{definitions}) {{ values(list: [%s{usages}]) }}"
    let actual = runIsolated (fun () -> validateDocument introspectionSchema ast)
    actual |> equals Success

[<Fact>]
let ``Input value rule checks a variable used many times in a value once for each operation`` () =
    // A variable is listed once however often a value uses it: listing every use makes each operation that spreads the
    // fragment check the same default value once for every use
    let usages = String.Join (", ", Seq.replicate 2_000 "$v")
    let document = StringBuilder ()
    for i in 0..1_999 do
        document.AppendLine $"query Q%i{i}($v: Int = 1) {{ ...B }}" |> ignore
    document.AppendLine $"fragment B on Query {{ values(list: [%s{usages}]) }}"
    |> ignore
    let context = getContext (document.ToString ())
    let struct (actual, allocated) = runIsolated (fun () -> allocatedBy (fun () -> validateInputValues context))
    actual |> equals Success
    Assert.InRange (allocated, 0L, allocationBudget)

[<Fact>]
let ``Input value rule checks only the variables an operation defines against the variables of a value`` () =
    // Every operation defines one variable, and the fragment it spreads uses a hundred and fifty thousand: looking each of
    // them up among the variables of the operation takes time proportional to their number for every operation
    let usages = String.Join (", ", Seq.init 150_000 (fun i -> $"$v%i{i}"))
    let document = StringBuilder ()
    for i in 0..9_999 do
        document.AppendLine $"query Q%i{i}($v0: Int = 1) {{ ...B }}" |> ignore
    document.AppendLine $"fragment B on Query {{ values(list: [%s{usages}]) }}"
    |> ignore
    let context = getContext (document.ToString ())
    let actual = runIsolated (fun () -> validateInputValues context)
    actual |> equals Success

[<Fact>]
let ``Input value rule looks the fields of an input object up by name`` () =
    // The object gives every field of its type, so searching all the fields of the type for each of them takes time
    // quadratic in their number
    let count = 80_000
    let inputType =
        Define.InputObject<obj> ("Big", [ for i in 0 .. count - 1 -> Define.Input ($"f%i{i}", Nullable IntType) ])
    let queryType =
        Define.Object<obj>("Query", [ Define.Field ("one", StringType, [ Define.Input ("arg", inputType) ], (fun _ _ -> "")) ])
    let fields = String.Join (", ", Seq.init count (fun i -> $"f%i{i}: 1"))
    let context = getContextIn (Schema queryType) $"{{ one(arg: {{ %s{fields} }}) }}"
    let actual = runIsolated (fun () -> validateInputValues context)
    actual |> equals Success

[<Fact>]
let ``Input value rule stops after the error limit`` () =
    // Every operation spreading the fragment would report each invalid value of it again, and the invalid values of a
    // list are the errors of one argument
    let strings = String.Join (", ", Seq.init 2_000 (fun i -> $"\"s%i{i}\""))
    let document = StringBuilder ()
    for i in 0..1_999 do
        document.AppendLine $"query Q%i{i} {{ ...B }}" |> ignore
    document.AppendLine $"fragment B on Query {{ values(list: [%s{strings}]) }}"
    |> ignore
    let context = getContext (document.ToString ())
    let errors =
        runIsolated (fun () ->
            use _ = ErrorLimit.within DocumentLimitsDefaults.MaxValidationErrors
            validateInputValues context |> errorMessages)
    // The fragment is checked first, and the invalid values of it are cut off at the limit, so no operation spreading it
    // is checked
    errors
    |> List.length
    |> equals (DocumentLimitsDefaults.MaxValidationErrors + 1)

[<Fact>]
let ``Input value rule stops after the error limit in a value using an invalid default value many times`` () =
    // Every use of the variable in the list is an error of its own
    let usages = String.Join (", ", Seq.replicate 2_000 "$v")
    let context = getContext $"query Q($v: Int = \"s\") {{ values(list: [%s{usages}]) }}"
    let errors =
        runIsolated (fun () ->
            use _ = ErrorLimit.within DocumentLimitsDefaults.MaxValidationErrors
            validateInputValues context |> errorMessages)
    errors
    |> List.length
    |> equals (DocumentLimitsDefaults.MaxValidationErrors + 1)

/// The input object that the lists of the queries of the tests below are made of: walking a value of it takes memory, so
/// that walking a list of them again and again is told from walking it once by the memory it takes
let private itemType =
    Define.InputObject<obj> ("Item", [ for name in [ "a"; "b"; "c"; "d"; "e" ] -> Define.Input (name, Nullable IntType) ])

/// A query with a field that takes a list of items, and a field that takes a hundred and fifty of them
let private itemSchema =
    let items (name : string) = Define.Input (name, Nullable (ListOf (Nullable itemType)))
    Schema (
        Define.Object<obj>(
            "Query",
            [
                Define.Field ("one", StringType, [ items "items" ], (fun _ _ -> ""))
                Define.Field ("many", StringType, [ for i in 0..149 -> items $"items%i{i}" ], (fun _ _ -> ""))
            ]
        )
    )

/// The text of the given number of valid items of a list
let private validItems (count : int) = String.Join (", ", Seq.replicate count "{ a: 1, b: 2, c: 3, d: 4, e: 5 }")

let private cannotCoerce (name : string) =
    $"Argument field or value named '%s{name}' can not be coerced. It does not match a valid literal representation for the type."

let private nullForNonNull (name : string) =
    $"Argument '%s{name}' value can not be coerced. It's type is non-nullable but the argument has a null value."

let private missingField (name : string) (typeName : string) (field : string) =
    $"Can not coerce argument '%s{name}'. Argument definition '%s{typeName}' have a required field '%s{field}', but that field does not exist in the literal value for the argument."

let private unknownField (name : string) (field : string) =
    $"Can not coerce argument '%s{name}'. The field '%s{field}' is not a valid field in the argument definition."

/// The path of an error as the names of its segments
let private errorPath (error : GQLProblemDetails) =
    match error.Path with
    | Include path -> path |> List.map string
    | Skip -> []

let private errorsOf (result : ValidationResult<GQLProblemDetails>) =
    match result with
    | ValidationError errors -> errors
    | Success ->
        fail "Expected validation errors, but the document is valid."
        []

[<Fact>]
let ``Input value rule finds what is wrong with a value of a fragment once for all the operations spreading it`` () =
    // Each operation spreading the fragment reports the invalid item at the end of the list again, up to the error limit,
    // and finding it takes walking all the valid items before it
    let document = StringBuilder ()
    for i in 0..299 do
        document.AppendLine $"query Q%i{i} {{ ...B }}" |> ignore
    document.AppendLine $"fragment B on Query {{ one(items: [%s{validItems 3_000}, \"s\"]) }}"
    |> ignore
    let context = getContextIn itemSchema (document.ToString ())
    let struct (result, allocated) =
        runIsolated (fun () ->
            use _ = ErrorLimit.within DocumentLimitsDefaults.MaxValidationErrors
            allocatedBy (fun () -> validateInputValues context))
    let errors = errorsOf result
    errors
    |> List.map _.Message
    |> equals (List.replicate (DocumentLimitsDefaults.MaxValidationErrors + 1) (cannotCoerce "items"))
    // Each is reported at the selection that uses the value: the fragment first, then the operations in order
    errors
    |> List.take 3
    |> List.map errorPath
    |> equals [ [ "B"; "one" ]; [ "Q0"; "one" ]; [ "Q1"; "one" ] ]
    Assert.InRange (allocated, 0L, allocationBudget)

[<Fact>]
let ``Input value rule finds what is wrong with a default value once however many arguments use it`` () =
    // The errors of the default value name the argument that uses the variable, but what is wrong with the value does not
    // depend on the argument: walking it again for each argument, up to the error limit, takes time and memory for each
    let uses = String.Join (", ", Seq.init 150 (fun i -> $"items%i{i}: $v"))
    let context = getContextIn itemSchema $"query Q($v: [Item] = [%s{validItems 3_000}, \"s\"]) {{ many(%s{uses}) }}"
    let struct (result, allocated) =
        runIsolated (fun () ->
            use _ = ErrorLimit.within DocumentLimitsDefaults.MaxValidationErrors
            allocatedBy (fun () -> validateInputValues context))
    result
    |> errorsOf
    |> List.map _.Message
    |> equals [ for i in 0 .. DocumentLimitsDefaults.MaxValidationErrors -> cannotCoerce $"items%i{i}" ]
    Assert.InRange (allocated, 0L, allocationBudget)

[<Fact>]
let ``Input value rule does not go through the variables of an invalid value for every operation reporting it`` () =
    // The fragment uses a hundred thousand variables and one invalid item, and each operation defines only the first
    // variable: reporting the invalid item for each of them must not go through all the variables again
    let usages = String.Join (", ", Seq.init 100_000 (fun i -> $"$v%i{i}"))
    let document = StringBuilder ()
    for i in 0..299 do
        document.AppendLine $"query Q%i{i}($v0: Int = 1) {{ ...B }}" |> ignore
    document.AppendLine $"fragment B on Query {{ values(list: [\"s\", %s{usages}]) }}"
    |> ignore
    let context = getContext (document.ToString ())
    let struct (result, allocated) =
        runIsolated (fun () ->
            use _ = ErrorLimit.within DocumentLimitsDefaults.MaxValidationErrors
            allocatedBy (fun () -> validateInputValues context))
    result
    |> errorsOf
    |> List.map _.Message
    |> equals (List.replicate (DocumentLimitsDefaults.MaxValidationErrors + 1) (cannotCoerce "list"))
    Assert.InRange (allocated, 0L, allocationBudget)

[<Fact>]
let ``Input value rule does not go through the variables of a value for every operation defining one with an invalid default value`` () =
    // The value is right, and each operation defines the first of the hundred thousand variables that it uses with a default
    // value that is not: the use of that variable is found without going through the others for each of the operations
    let usages = String.Join (", ", Seq.init 100_000 (fun i -> $"$v%i{i}"))
    let document = StringBuilder ()
    for i in 0..299 do
        document.AppendLine $"query Q%i{i}($v0: Int = \"s\") {{ ...B }}" |> ignore
    document.AppendLine $"fragment B on Query {{ values(list: [%s{usages}]) }}"
    |> ignore
    let context = getContext (document.ToString ())
    let struct (result, allocated) =
        runIsolated (fun () ->
            use _ = ErrorLimit.within DocumentLimitsDefaults.MaxValidationErrors
            allocatedBy (fun () -> validateInputValues context))
    let errors = errorsOf result
    errors
    |> List.map _.Message
    |> equals (List.replicate (DocumentLimitsDefaults.MaxValidationErrors + 1) (cannotCoerce "list"))
    // The fragment has no variables, so only the operations report the default value, each in order
    errors
    |> List.take 2
    |> List.map errorPath
    |> equals [ [ "Q0"; "values" ]; [ "Q1"; "values" ] ]
    Assert.InRange (allocated, 0L, allocationBudget)

/// A query with a field whose arguments are an input object with required and optional fields, a list of them, and a
/// number that must be given
let private shapeSchema =
    let point =
        Define.InputObject<obj> (
            "Point",
            [
                Define.Input ("x", IntType)
                Define.Input ("y", IntType)
                Define.Input ("label", Nullable StringType)
            ]
        )
    Schema (
        Define.Object<obj>(
            "Query",
            [
                Define.Field (
                    "shape",
                    StringType,
                    [
                        Define.Input ("point", Nullable point)
                        Define.Input ("points", Nullable (ListOf point))
                        Define.Input ("id", IntType)
                    ],
                    (fun _ _ -> "")
                )
            ]
        )
    )

/// The fragment is wrong in every way a value can be, and uses variables whose default values are wrong in the operations
/// in other ways
let private wrongValueDocument =
    """fragment F on Query {
  shape(point: { x: $x, label: 1, extra: 2 }, points: [{ x: 1, y: $y }, $p, null, "s", $p], id: null)
}
query Q1($x: Int = "bad", $y: Int = 1.5, $p: Point = { x: "no" }) { ...F }
query Q2($x: Int = 1, $p: Point = { x: 1, y: 2 }) { ...F }
query Q3 { ...F }
query Q4($x: Nope = 1, $y: Int = 1) { ...F }"""

[<Fact>]
let ``Input value rule reports every error of a value in order for each operation spreading it`` () =
    // The errors of each use are reported at the path of the operation that spreads the fragment, in the order of the
    // value, and the errors of a default value are reported where the variable is used
    let context = getContextIn shapeSchema wrongValueDocument
    // What is wrong with the value, apart from the variables in it
    let wrongValue = [
        missingField "point" "Point" "y"
        unknownField "point" "extra"
        cannotCoerce "label"
    ]
    let wrongItems = [ nullForNonNull "points"; cannotCoerce "points"; nullForNonNull "id" ]
    let expected = [
        // The fragment is checked without the variables of an operation
        yield! [ for message in wrongValue -> "F>shape", message ]
        yield! [ for message in wrongItems -> "F>shape", message ]
        // The default values of all the variables are wrong: the first is used in an input object, the second in an item
        // of a list, and the third twice in the list, where it is an input object whose default value lacks a field
        yield! [ for message in wrongValue -> "Q1>shape", message ]
        yield! [
            "Q1>shape", cannotCoerce "x"
            "Q1>shape", cannotCoerce "y"
            "Q1>shape", missingField "points" "Point" "y"
            "Q1>shape", cannotCoerce "x"
            "Q1>shape", nullForNonNull "points"
            "Q1>shape", cannotCoerce "points"
            "Q1>shape", missingField "points" "Point" "y"
            "Q1>shape", cannotCoerce "x"
            "Q1>shape", nullForNonNull "id"
        ]
        // The default values of the variables defined are right
        yield! [ for message in wrongValue -> "Q2>shape", message ]
        yield! [ for message in wrongItems -> "Q2>shape", message ]
        // There are no variables
        yield! [ for message in wrongValue -> "Q3>shape", message ]
        yield! [ for message in wrongItems -> "Q3>shape", message ]
        // The type of a variable that is not an input type, which no default value can match
        yield! [ for message in wrongValue -> "Q4>shape", message ]
        yield! [
            "Q4>shape", cannotCoerce "x"
            "Q4>shape", nullForNonNull "points"
            "Q4>shape", cannotCoerce "points"
            "Q4>shape", nullForNonNull "id"
        ]
    ]
    let errors = runIsolated (fun () -> validateInputValues context |> errorsOf)
    errors
    |> List.map (fun error -> String.Join (">", errorPath error), error.Message)
    |> equals expected

[<Fact>]
let ``Input value rule reports the same first errors of a value in order whatever the error limit is`` () =
    // Whichever error the limit stops at, the errors up to it are those that are reported without a limit, which keeps the
    // positions of the uses of the variables and of the errors of the values merged in order
    let context = getContextIn shapeSchema wrongValueDocument
    let reported () =
        validateInputValues context
        |> errorsOf
        |> List.map (fun error -> errorPath error, error.Message)
    let allErrors = runIsolated reported
    Assert.NotEmpty allErrors
    for limit in 0 .. allErrors.Length do
        let limited =
            runIsolated (fun () ->
                use _ = ErrorLimit.within limit
                reported ())
        // One error beyond the limit is enough to know that validation reports too many
        equals (limit, List.truncate (limit + 1) allErrors) (limit, List.truncate (limit + 1) limited)

/// The errors, up to the error limit, of a query whose variable $p has a default value with three errors, each of which
/// every use of the variable reports for the argument that uses it
let private reportedWithDefaultValueErrors (limit : int) (selection : string) =
    let context = getContextIn shapeSchema $"query Q($p: Point = {{ extra: 1 }}) {{ %s{selection} }}"
    runIsolated (fun () ->
        use _ = ErrorLimit.within limit
        validateInputValues context |> errorsOf)

[<Fact>]
let ``Input value rule stops at the error limit within the errors of the second use of a default value`` () =
    let limit = 3
    let errors = reportedWithDefaultValueErrors limit "shape(points: [$p, $p], id: 1)"
    // The first use of the variable reports its three errors, and the second one the error beyond the limit, not all three
    errors
    |> List.map _.Message
    |> equals [
        missingField "points" "Point" "x"
        missingField "points" "Point" "y"
        unknownField "points" "extra"
        missingField "points" "Point" "x"
    ]
    errors
    |> List.map errorPath
    |> equals (List.replicate (limit + 1) [ "Q"; "shape" ])

[<Fact>]
let ``Input value rule stops at the error limit within the errors of a use of a default value that follows other errors`` () =
    let limit = 3
    let errors = reportedWithDefaultValueErrors limit "shape(points: [1, 2, $p], id: 1)"
    // The two items that are not input objects are errors, so the use of the variable reports two of its three errors
    errors
    |> List.map _.Message
    |> equals [
        cannotCoerce "points"
        cannotCoerce "points"
        missingField "points" "Point" "x"
        missingField "points" "Point" "y"
    ]
    errors
    |> List.map errorPath
    |> equals (List.replicate (limit + 1) [ "Q"; "shape" ])

[<Fact>]
let ``Unused variable rule does not follow the fragments of an operation without variables`` () =
    // There is nothing to report, so collecting the variables the fragment uses for each of the operations takes
    // millions of steps for no reason
    let usages = String.Join (", ", Seq.init 10_000 (fun i -> $"$v%i{i}"))
    let document = StringBuilder ()
    for i in 0..2_999 do
        document.AppendLine $"query Q%i{i} {{ ...B }}" |> ignore
    document.AppendLine $"fragment B on Query {{ values(list: [%s{usages}]) }}"
    |> ignore
    let context = getContext (document.ToString ())
    let struct (actual, allocated) = runIsolated (fun () -> allocatedBy (fun () -> validateAllVariablesUsed context))
    actual |> equals Success
    Assert.InRange (allocated, 0L, allocationBudget)

[<Fact>]
let ``Unused variable rule asks a fragment only about the variables not found yet`` () =
    // Each operation defines one variable, which only the fragment can use, and the fragment uses thousands of variables
    let usages = String.Join (", ", Seq.init 10_000 (fun i -> $"$v%i{i}"))
    let document = StringBuilder ()
    for i in 0..2_999 do
        document.AppendLine $"query Q%i{i}($v0: Int) {{ ...B }}" |> ignore
    document.AppendLine "query Unused($unused: Int) { ...B }" |> ignore
    document.AppendLine $"fragment B on Query {{ values(list: [%s{usages}]) }}"
    |> ignore
    let context = getContext (document.ToString ())
    let struct (actual, allocated) = runIsolated (fun () -> allocatedBy (fun () -> validateAllVariablesUsed context))
    actual
    |> errorMessages
    |> equals [ "A variable '$unused' is not used in operation 'Unused'. Every variable must be used." ]
    Assert.InRange (allocated, 0L, allocationBudget)

[<Fact>]
let ``Variables whose default value uses a variable are reported instead of followed`` () =
    // The input value rule followed the default value of a variable used in an argument, and so a variable used in a
    // default value, forever: both when the default value can be coerced and when it cannot
    let coercible =
        runIsolated (fun () -> validate "query Q($a: Int = $a, $b: [Int] = [1, $a]) { values(v: $a) other: values(list: $b) }")
    coercible
    |> errorMessages
    |> equals [
        "The default value of variable '$a' in operation 'Q' uses a variable. Default values must be constants."
        "The default value of variable '$b' in operation 'Q' uses a variable. Default values must be constants."
    ]
    let invalid = runIsolated (fun () -> validate "query Q($b: [Int] = [\"s\", $b]) { values(list: $b) }")
    invalid
    |> errorMessages
    |> equals [
        "Argument field or value named 'list' can not be coerced. It does not match a valid literal representation for the type."
        "The default value of variable '$b' in operation 'Q' uses a variable. Default values must be constants."
    ]

[<Fact>]
let ``Field merging allows one alias for different composite types of one shape under different object types`` () =
    // Fields of different object types are never of the same object, so only the wrappers and the leaves of what they
    // select have to match, not the names of the composite types
    let childType (name : string) (valueType : ScalarDefinition<'Value, 'Value>) (value : 'Value) =
        Define.Object<obj>(name, [ Define.Field ("value", valueType, (fun _ _ -> value)) ])
    let itemType = Define.Interface<obj> ("Item", [ Define.Field ("id", StringType) ])
    let implementation (name : string) (child : ObjectDef<obj>) =
        Define.Object<obj>(
            name,
            [ Define.Field ("id", StringType, (fun _ _ -> "")); Define.Field ("child", child, (fun _ _ -> obj ())) ],
            interfaces = [ itemType ],
            isTypeOf = (fun _ -> false)
        )
    let types = [
        implementation "T0" (childType "C0" StringType "")
        implementation "T1" (childType "C1" StringType "")
        implementation "T2" (childType "C2" IntType 0)
    ]
    let queryType =
        Define.Object<obj>("Query", [ Define.Field ("items", Nullable itemType, (fun _ _ -> Option<obj>.None)) ])
    let schema = Schema (queryType, config = { SchemaConfig.Default with Types = List.ofSeq (Seq.cast<NamedDef> types) })
    let errorsOfSelecting (selections : string) =
        // The rule goes into the selection set of a field only when the field is selected more than once
        getContextIn schema $"{{ items {{ %s{selections} }} items {{ id }} }}"
        |> validateFieldSelectionMerging
    errorsOfSelecting "... on T0 { child { value } } ... on T1 { child { value } } ... on T0 { child { value } }"
    |> equals Success
    errorsOfSelecting "... on T0 { child { value } } ... on T2 { child { value } }"
    |> errorMessages
    |> equals [ differentReturnTypes "value" ]

[<Fact>]
let ``Collectors called by a collector share what is left of the error limit`` () =
    use _ = ErrorLimit.within 3
    let called = ref 0
    let result =
        [ 2; 10; 10 ]
        |> ValidationResult.collect (fun count ->
            [ 1..count ]
            |> ValidationResult.collect (fun i ->
                called.Value <- called.Value + 1
                AstError.AsResult $"error %i{i}"))
    result
    |> errorMessages
    |> equals [ "error 1"; "error 2"; "error 1"; "error 2" ]
    // The first collector of the items leaves one error up to the limit, so the second one stops at the one beyond it
    called.Value |> equals 4
    ErrorLimit.current () |> equals 3

[<Fact>]
let ``Input value rule finds one error more only after a field that uses up the error limit`` () =
    let limit = DocumentLimitsDefaults.MaxValidationErrors
    let usages = String.Join (", ", Seq.replicate limit "$v")
    let context =
        getContext $"query Q($v: Int = \"s\") {{ a: values(list: [%s{usages}]) b: values(list: [%s{usages}]) }}"
    let errors =
        runIsolated (fun () ->
            use _ = ErrorLimit.within limit
            validateInputValues context |> errorMessages)
    errors |> List.length |> equals (limit + 1)

[<Fact>]
let ``Input value rule takes the default value of the first definition of a variable`` () =
    validateInputValues (getContext "query Q($v: Int, $v: Int = \"s\") { values(v: $v) }")
    |> equals Success
