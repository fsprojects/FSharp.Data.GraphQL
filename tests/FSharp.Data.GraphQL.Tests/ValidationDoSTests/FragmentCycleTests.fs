// Some of the documents below are ported from the tests of Hot Chocolate
// (MIT License, Copyright (c) 2018 - present ChilliCream Inc.).
/// Fragments that spread themselves, on their own or through other fragments
module FSharp.Data.GraphQL.Tests.ValidationDoSTests.FragmentCycleTests

open System
open System.Text
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Tests
open FSharp.Data.GraphQL.Validation
open FSharp.Data.GraphQL.Validation.Ast

let private cyclicReferenceMessage name = $"Fragment '%s{name}' is making a cyclic reference."

/// <summary>
/// The operation, followed by a ring of the fragments F0 to F(size - 1) on the type, each wrapping the spread of the next
/// fragment, and the last one that of the first, in inline fragments nested as deep as <paramref name="nesting"/>.
/// </summary>
/// <remarks>
/// The size of a document is measured without the spreads of fragment cycles, so each fragment is only as deep as its own
/// wrapping and the ring is within the document limits, yet following its spreads reaches size * nesting levels.
/// </remarks>
let private fragmentRing (operation : string) (typeName : string) (size : int) (nesting : int) =
    // About the size of the document, which spares the builder the growing: the opening and the spread of a fragment, and
    // the inline fragment with its closing brace for each level of nesting
    let document = StringBuilder (operation.Length + size * (nesting * (typeName.Length + 12) + typeName.Length + 32))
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

[<Fact>]
let ``Subscription root field rule terminates on a fragment that spreads itself`` () =
    let actual =
        runIsolated (fun () ->
            AstValidationTests.getContext "subscription S { ...F } fragment F on Subscription { ...F }"
            |> validateSubscriptionSingleRootField
        )
    actual |> equals Success

[<Fact>]
let ``Subscription root field rule terminates on fragments that spread each other through an inline fragment`` () =
    let actual =
        runIsolated (fun () ->
            AstValidationTests.getContext
                """subscription S { ... on Subscription { ...A } }
fragment A on Subscription { ping ...B }
fragment B on Subscription { ...A }"""
            |> validateSubscriptionSingleRootField
        )
    actual |> equals Success

[<Fact>]
let ``Subscription root field rule counts fields selected before a fragment spread`` () =
    let actual =
        AstValidationTests.getContext "subscription S { first: ping ...F } fragment F on Subscription { second: ping }"
        |> validateSubscriptionSingleRootField
    actual
    |> errorMessages
    |> equals [|
        "Subscription operations should have only one root field. Operation 'S' has 2 fields (second, first)."
    |]

[<Fact>]
let ``Subscription root field rule collects a fragment spread twice only once`` () =
    let actual =
        AstValidationTests.getContext "subscription S { ...F ...F } fragment F on Subscription { ping }"
        |> validateSubscriptionSingleRootField
    actual |> equals Success

[<Fact>]
let ``Rules that follow fragment spreads do not overflow the stack on a ring of deeply nested fragments`` () =
    // The ring is as large as can be without the cycle errors alone exceeding the error limit, which would end validation
    // before the rules that follow the spreads, and about as deeply nested as the selection limit then allows: the fragments
    // count once as definitions and once more for the operation that follows their cycle
    let size = DocumentLimitsDefaults.MaxValidationErrors - 1
    let nesting = 97
    let cyclicReferenceMessages = [| for i in 0 .. size - 1 -> cyclicReferenceMessage $"F%i{i}" |]
    let validateRing operation typeName =
        runIsolated (fun () ->
            fragmentRing operation typeName size nesting
            |> Parser.parse
            |> validateDocument AstValidationTests.schema.Introspected
            |> errorMessages
        )
    // The subscription root field rule follows the spreads of the operation even when the cycle makes it invalid
    validateRing "subscription S { ...F0 }" AstValidationTests.Subscription.Name
    |> equals cyclicReferenceMessages
    // The unused variable rule searches the fragments the operation spreads
    validateRing "query Q($unused: Int) { ...F0 }" AstValidationTests.Query.Name
    |> equals [|
        yield! cyclicReferenceMessages
        "A variable '$unused' is not used in operation 'Q'. Every variable must be used."
    |]

[<Fact>]
let ``Variable usage rule does not overflow the stack on a ring of deeply nested fragments`` () =
    // The rule follows the spreads of an operation with variables to check the directives that take them, even when the cycle
    // makes the document invalid
    let context =
        fragmentRing "query Q($a: Boolean!) { ...F0 }" AstValidationTests.Query.Name 99 120
        |> AstValidationTests.getContext
    let actual = runIsolated (fun () -> validateVariableUsagesAllowed context)
    actual |> equals Success

[<Fact>]
let ``Variables defined rule does not overflow the stack on a ring of deeply nested fragments`` () =
    // The rule looks into each fragment where it is spread, so it goes through the whole ring
    let context =
        fragmentRing "query Q($a: Boolean!) { ...F0 }" AstValidationTests.Query.Name 99 120
        |> AstValidationTests.getContext
    let actual = runIsolated (fun () -> validateVariablesUsesDefined context)
    actual |> equals Success

[<Fact>]
let ``Validation reports no field without a selection set for one that only spreads a cycle`` () =
    // The spread of a fragment that forms a cycle is not inlined, so the inlined selection set of `me` is empty
    validate "{ me { ...F } } fragment F on User { id ...F }"
    |> errorMessages
    |> equals [| cyclicReferenceMessage "F" |]

[<Fact>]
let ``Executor rejects a cyclic fragment in an unselected subscription instead of crashing`` () =
    let executor = Executor (schema)
    let result =
        runIsolated (fun () ->
            executor.CreateExecutionPlan ("query Q { hello } subscription S { ...F } fragment F on Query { ...F }", operationName = "Q")
        )
    match result with
    | Ok _ -> fail "Expected the execution plan to be rejected."
    | Error (struct (_, errors)) -> errors |> hasError (cyclicReferenceMessage "F")

[<Fact>]
let ``Fragment cycle rule reports only the fragments of the cycle`` () =
    let actual =
        getContext "{ a } fragment X on Query { ...A } fragment A on Query { ...A }"
        |> validateFragmentsMustNotFormCycles
    actual |> errorMessages |> equals [| cyclicReferenceMessage "A" |]

[<Fact>]
let ``Validation of a cyclic fragment bomb completes quickly`` () =
    let count = 30
    // A fragment takes about 50 characters
    let document = StringBuilder (count * 50)
    document.AppendLine "{ ...F0 }" |> ignore
    for i in 0 .. count - 1 do
        let next = (i + 1) % count
        document.AppendLine $"fragment F%i{i} on Query {{ ...F%i{next} ...F%i{next} }}"
        |> ignore
    let errors = runIsolated (fun () -> validate (document.ToString ()) |> errorMessages)
    errors
    |> Seq.filter (fun message -> message.EndsWith ("is making a cyclic reference.", StringComparison.Ordinal))
    |> Seq.length
    |> equals count

[<Fact>]
let ``Validation of fragments that all spread each other completes quickly`` () =
    // Following the spreads per path visits every ordering of the fragments: 11! paths
    let names = [| for i in 0..11 -> $"F%i{i}" |]
    let operation = "query Q($unused: Int) { ...F0 }"
    // The operation, and a fragment that spreads all the others, which takes about 18 characters for each, and 40 more for its
    // own definition
    let document = StringBuilder (operation.Length + names.Length * (names.Length * 18 + 40))
    document.AppendLine operation |> ignore
    for name in names do
        let spreads =
            names
            |> Seq.filter (fun other -> other <> name)
            |> Seq.map (fun other -> $"...%s{other} @defer")
            |> String.concat " "
        document.AppendLine $"fragment %s{name} on Query {{ a %s{spreads} }}"
        |> ignore
    let errors = runIsolated (fun () -> validate (document.ToString ()) |> errorMessages)
    errors |> contains (cyclicReferenceMessage "F11") |> ignore
    errors
    |> contains "A variable '$unused' is not used in operation 'Q'. Every variable must be used."
    |> ignore

/// <summary>
/// Ported from the test <c>Ensure_Recursive_Fragments_Fail</c> of
/// <see href="https://github.com/ChilliCream/graphql-platform">Hot Chocolate</see>.
/// </summary>
[<Fact>]
let ``Recursive fragments fail`` () =
    let errors = runIsolated (fun () -> validate "fragment f on Query{...f} {...f}" |> errorMessages)
    errors |> contains (cyclicReferenceMessage "f") |> ignore

/// <summary>
/// Ported from the test <c>Ensure_Recursive_Fragments_Fail_2</c> of
/// <see href="https://github.com/ChilliCream/graphql-platform">Hot Chocolate</see>.
/// </summary>
[<Fact>]
let ``Recursive fragments nested in fields fail`` () =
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
    errors |> contains (cyclicReferenceMessage "f") |> ignore

[<Fact>]
let ``Rules that follow fragment spreads do not overflow the stack on a long fragment cycle`` () =
    // The subscription root field rule and the unused variable rule follow every spread, those of fragments that form a
    // cycle included, so they must not nest a call for every fragment of the cycle
    let length = 24_000
    let document = StringBuilder (length * 64)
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
    |> equals [| "Subscription operations should have only one root field. Operation 'S' has 2 fields (b, a)." |]
