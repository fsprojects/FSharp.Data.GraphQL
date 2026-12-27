/// The fields of a fragment, which every spread of it selects again
module FSharp.Data.GraphQL.Tests.ValidationDoSTests.SharedFieldTests

open System
open System.Text
open System.Text.Json.Serialization
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Ast
open FSharp.Data.GraphQL.Types
open FSharp.Data.GraphQL.Validation
open FSharp.Data.GraphQL.Validation.Ast

/// The messages of the errors along with the paths that they report
let private errorsWithPaths (result : ValidationResult<GQLProblemDetails>) =
    match result with
    | ValidationError errors ->
        [|
            for error in errors ->
                let path =
                    match error.Path with
                    | Include path -> [| for step in path -> string step |]
                    | Skip -> [||]
                struct (error.Message, path)
        |]
    | Success ->
        fail "Expected validation errors, but the document is valid."
        [||]

[<Fact>]
let ``Validation reports the path of every selection of a failing field`` () =
    getContext "{ ...F outer: field { ...F } } fragment F on Query { a(x: 1, x: 2) }"
    |> validateArgumentUniqueness
    |> errorsOf
    |> Array.map errorPath
    |> equals [| [| "F"; "a" |]; [| "a" |]; [| "outer"; "a" |] |]

[<Fact>]
let ``Validation reports a failing field for every selection of it`` () =
    // One selection in the definition of the fragment, which is validated first, and one for each spread
    validate "{ ...F ...F ...F } fragment F on Query { zz }"
    |> errorsWithPaths
    |> equals [|
        struct ("Field 'zz' is not defined in schema type 'Query'.", [| "F"; "zz" |])
        struct ("Field 'zz' is not defined in schema type 'Query'.", [| "zz" |])
        struct ("Field 'zz' is not defined in schema type 'Query'.", [| "zz" |])
        struct ("Field 'zz' is not defined in schema type 'Query'.", [| "zz" |])
    |]

[<Fact>]
let ``Validation reports a failing field of a fragment under the path of every selection of it`` () =
    // The fragment is spread at two different paths, and by two operations
    validate "query A { me { ...F } friend: me { ...F } } query B { me { ...F } } fragment F on User { zz }"
    |> errorsWithPaths
    |> equals [|
        struct ("Field 'zz' is not defined in schema type 'User'.", [| "F"; "zz" |])
        struct ("Field 'zz' is not defined in schema type 'User'.", [| "A"; "me"; "zz" |])
        struct ("Field 'zz' is not defined in schema type 'User'.", [| "A"; "friend"; "zz" |])
        struct ("Field 'zz' is not defined in schema type 'User'.", [| "B"; "me"; "zz" |])
    |]

[<Fact>]
let ``Validation checks a field that a document built in code reuses on another type`` () =
    // The fragment makes validation remember the fields that pass a check, which it does not do without fragments
    let document =
        match (Parser.parse "{ me { id } ...F } fragment F on Query { hello }").Definitions with
        | [ OperationDefinition ({ SelectionSet = [ Field me; spread ] } as operation); fragment ] ->
            // The selection of `id` is one object, selected on the type of `me` and again on the query type
            let selections = [ Field me; yield! me.SelectionSet; spread ]
            { Definitions = [ OperationDefinition { operation with SelectionSet = selections }; fragment ] }
        | _ -> failwith "Unexpected document"

    validateDocument introspectionSchema document
    |> errorMessages
    |> equals [| "Field 'id' is not defined in schema type 'Query'." |]

[<Fact>]
let ``Validation names each of the fragments that share a field of a document built in code`` () =
    // One selection of `__typename` held by two fragments on a scalar, which each report it under their own name
    let document =
        match
            (Parser.parse "{ ...F ...G } fragment F on Int { __typename } fragment G on Int { __typename }").Definitions
        with
        | [ operation; FragmentDefinition ({ SelectionSet = [ typeName ] } as first); FragmentDefinition second ] ->
            { Definitions = [ operation; FragmentDefinition first; FragmentDefinition { second with SelectionSet = [ typeName ] } ] }
        | _ -> failwith "Unexpected document"

    let messages = validateDocument introspectionSchema document |> errorMessages

    let onScalar name =
        $"Fragment '%s{name}' has type kind SCALAR, but fragments can only be defined in UNION, OBJECT or INTERFACE types."
    Assert.Contains (onScalar "F", messages)
    Assert.Contains (onScalar "G", messages)

[<Fact>]
let ``Validation checks a failing field once however many spreads select it`` () =
    // Only the last argument is unknown, so each check of the field goes through all the others
    let arguments = String.Join (", ", Seq.replicate 50_000 "x: []")
    // As many spreads as the errors that validation reports, so with the error of the definition the limit is exceeded
    let spreads = String.Join (" ", Seq.replicate DocumentLimitsDefaults.MaxValidationErrors "...F")
    let document = Parser.parse $"{{ %s{spreads} }} fragment F on Query {{ list(%s{arguments}, unknown: 1) }}"

    let struct (errors, allocated) =
        runIsolated (fun () ->
            allocatedBy (fun () ->
                validateDocument introspectionSchema document
                |> errorsWithPaths
            )
        )

    // The definition of the fragment is validated first, then each of the spreads gets the same error under its own path
    let unknownArgument = "Field 'list' of type 'Query' does not have an input named 'unknown' in its definition."
    errors
    |> equals [|
        struct (unknownArgument, [| "F"; "list" |])
        yield! Array.replicate (DocumentLimitsDefaults.MaxValidationErrors - 1) (struct (unknownArgument, [| "list" |]))
        struct ("Too many validation errors, error limit reached. Validation aborted.", [||])
    |]
    Assert.InRange (allocated, 0L, allocationBudget)

[<Fact>]
let ``Validation does not go through the name of a fragment for each of the fields that it brings`` () =
    // The name is as long as half of the document, so going through it for every selection of every field takes minutes
    let name = String ('n', 1_000_000)
    let fields = String.Join (" ", Seq.init 4_000 (fun i -> $"f%i{i}: hello"))
    // The fields are inlined for the definition of the fragment, for that of `B` and for the operation
    let document =
        Parser.parse $"{{ ...B }} fragment B on Query {{ ...%s{name} }} fragment %s{name} on Query {{ %s{fields} }}"

    runIsolated (fun () -> validateDocument introspectionSchema document)
    |> equals Success

[<Fact>]
let ``Field merging compares the same pair of fields once however many spreads lead to it`` () =
    // Each level selects one field twice and spreads the next fragment twice in it, so the paths to the leaf double
    // with every level while the document stays under the selection limit
    let depth = 10
    // A fragment takes about 60 characters
    let document = StringBuilder ("{ ...F0 ...F0 }", (depth + 1) * 60)
    for i in 0 .. depth - 1 do
        document.Append $" fragment F%i{i} on Query {{ field {{ ...F%i{i + 1} ...F%i{i + 1} }} }}"
        |> ignore
    document.Append $" fragment F%i{depth} on Query {{ a }}" |> ignore
    let document = Parser.parse (document.ToString ())

    let struct (result, allocated) =
        runIsolated (fun () -> allocatedBy (fun () -> validateDocument introspectionSchema document))

    result |> equals Success
    Assert.InRange (allocated, 0L, allocationBudget)

/// Listing the three thousand object types that a selection on the interface can be of, again for each of the fragments in
/// it or for each of the types that the fragments are on, takes hundreds of megabytes
[<Fact>]
let ``Fragment type condition rule lists the object types of an interface once`` () =
    let typeCount = 3_000
    let field : FieldDef<obj> = Define.Field ("value", IntType, (fun _ _ -> 0))
    let fragments = String.Join (" ", Seq.init typeCount (fun i -> $"... on T%i{i} {{ id }}"))
    let context = getItemsContext (Seq.replicate typeCount field) $"fragment F on Item {{ %s{fragments} }}"

    let struct (result, allocated) =
        runIsolated (fun () -> allocatedBy (fun () -> validateFragmentSpreadIsPossible context))

    result |> equals Success
    Assert.InRange (allocated, 0L, allocationBudget)

/// The interfaces have twenty thousand object types each and share the last one only, so comparing them goes through all of
/// them: doing it again for each of the fragments takes hundreds of millions of lookups
[<Fact>]
let ``Fragment type condition rule compares the object types of two interfaces once`` () =
    let interfaceType (name : string) =
        let objectType (objectName : string) =
            Introspection.IntrospectionTypeRef.Named (Introspection.IntrospectionType.Object (objectName, ValueNone, [||], [||]))
        let possibleTypes = [|
            for i in 1..20_000 do
                objectType $"%s{name}%i{i}"
            objectType "Both"
        |]
        Introspection.IntrospectionType.Interface (name, ValueNone, [||], possibleTypes)

    let schemaInfo = {
        SchemaTypes = Map [ for name in [| "First"; "Second" |] -> name, interfaceType name ]
        QueryType = ValueNone
        SubscriptionType = ValueNone
        MutationType = ValueNone
        Directives = [||]
        TypeMap = ValueNone
    }

    let fragments = String.Join (" ", Seq.replicate 20_000 "... on Second { __typename }")
    let context = getValidationContext schemaInfo (Parser.parse $"fragment F on First {{ %s{fragments} }}")

    let actual = runOnSmallStack quickTimeout (fun () -> validateFragmentSpreadIsPossible context)

    actual |> equals Success

/// Searching all fragment definitions for every spread is quadratic in the number of fragments
[<Fact>]
let ``Fragment spread rules look the fragments up by name`` () =
    let document = StringBuilder (40_000 * 48)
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
let ``Field merging reports a conflicting pair of fields for every selection set that brings it`` () =
    // Two operations spread the fragment, which is validated for itself as well, so each of the three has the same two
    // conflicting pairs: one at the top of the fragment, and one inside the merged selections of the two `x` fields
    validate "query A { ...F } query B { ...F } fragment F on Query { x: field { z: a } x: field { z: b } w: a w: b }"
    |> errorsWithPaths
    |> equals [|
        struct (
            "Field name or alias 'z' is referring to fields 'a' and 'b', but they are different fields in the scope of the parent type.",
            [| "F"; "x"; "z" |]
        )
        struct (
            "Field name or alias 'w' is referring to fields 'a' and 'b', but they are different fields in the scope of the parent type.",
            [| "F"; "w" |]
        )
        struct (
            "Field name or alias 'z' is referring to fields 'a' and 'b', but they are different fields in the scope of the parent type.",
            [| "A"; "x"; "z" |]
        )
        struct (
            "Field name or alias 'w' is referring to fields 'a' and 'b', but they are different fields in the scope of the parent type.",
            [| "A"; "w" |]
        )
        struct (
            "Field name or alias 'z' is referring to fields 'a' and 'b', but they are different fields in the scope of the parent type.",
            [| "B"; "x"; "z" |]
        )
        struct (
            "Field name or alias 'w' is referring to fields 'a' and 'b', but they are different fields in the scope of the parent type.",
            [| "B"; "w" |]
        )
    |]

[<Fact>]
let ``Field merging compares the fields under a pair of fields that a larger group compared without them`` () =
    // In the operation `A` the two `x` fields of the fragment are compared in a group of three, which checks the fields
    // selected under the whole group and leaves them out of each pair. In the operation `B` the same pair is a group of its own
    validate "query A { x: field { a } ...F } query B { ...F } fragment F on Query { x: field { z: a } x: field { z: b } }"
    |> errorsWithPaths
    |> equals [|
        for definition in [| "F"; "A"; "B" |] do
            struct (
                "Field name or alias 'z' is referring to fields 'a' and 'b', but they are different fields in the scope of the parent type.",
                [| definition; "x"; "z" |]
            )
    |]
