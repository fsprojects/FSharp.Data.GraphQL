/// The rule that the fields with the same response name can be merged
module FSharp.Data.GraphQL.Tests.ValidationDoSTests.FieldMergingTests

open System
open System.Text
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Tests
open FSharp.Data.GraphQL.Types
open FSharp.Data.GraphQL.Validation
open FSharp.Data.GraphQL.Validation.Ast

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
    Assert.InRange (allocated, 0L, allocationBudget)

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

let private differentFieldsMessage (responseName : string) =
    $"Field name or alias '%s{responseName}' is referring to fields 'hello' and 'a', but they are different fields in the scope of the parent type."

/// The number of response names, each selecting two different fields
let private conflictingNames (count : int) =
    let selections = String.Join (" ", Seq.init count (fun i -> $"x%i{i}: hello x%i{i}: a"))
    $"{{ %s{selections} }}"

[<Fact>]
let ``Field merging rule reports a conflict of many fields selected under the same response names once`` () =
    let context = getContext (conflictingTree 13)
    let errors = runIsolated (fun () -> validateFieldSelectionMerging context |> errorMessages)
    errors |> equals [| differentFieldsMessage "x" |]

[<Fact>]
let ``Field merging rule stops after the error limit`` () =
    let context = getContext (conflictingNames 300)
    let errors =
        runIsolated (fun () ->
            validateFieldSelectionMergingWithin DocumentLimitsDefaults.MaxValidationErrors context
            |> errorMessages
        )
    errors |> Array.length |> equals (DocumentLimitsDefaults.MaxValidationErrors + 1)
    errors |> Array.head |> equals (differentFieldsMessage "x0")

[<Fact>]
let ``Field merging rule reports as many errors as validation is asked for`` () =
    let errors =
        Parser.parse (conflictingNames 300)
        |> validateDocumentWithLimits DocumentLimitsDefaults.MaxRecursiveSelections DocumentLimitsDefaults.MaxNestingDepth 200 introspectionSchema
        |> errorMessages
    errors |> Array.length |> equals 201
    errors
    |> Array.last
    |> equals "Too many validation errors, error limit reached. Validation aborted."

/// <summary>
/// The context of the document in a schema whose field items returns an interface implemented by the object types T0 to T5,
/// whose field value has a type of its own each: Int, Long, Boolean, Float, String and ID.
/// </summary>
let private getValueTypesContext =
    getItemsContext [|
        Define.Field ("value", IntType, (fun _ _ -> 0))
        Define.Field ("value", LongType, (fun _ _ -> 0L))
        Define.Field ("value", BooleanType, (fun _ _ -> false))
        Define.Field ("value", FloatType, (fun _ _ -> 0.0))
        Define.Field ("value", StringType, (fun _ _ -> ""))
        Define.Field ("value", IDType, (fun _ _ -> ""))
    |]

let private differentReturnTypesMessage (responseName : string) =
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
    |> equals [| yield! Array.replicate limit (differentReturnTypesMessage "first"); differentReturnTypesMessage "second" |]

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
    let implementation (name : string) (interfaceType : InterfaceDef<obj>) (field : FieldDef<obj>) : NamedDef =
        Define.Object<obj>(
            name,
            [ Define.Field ("id", StringType, (fun _ _ -> "")); field ],
            interfaces = [ interfaceType ],
            isTypeOf = (fun _ -> false)
        )
    let types = [
        for i in 0 .. count - 1 do
            implementation $"T%i{i}" firstInterface (Define.Field ("b", Nullable secondInterface, (fun _ _ -> Option<obj>.None)))
        for i in 0 .. count - 1 do
            implementation $"U%i{i}" secondInterface (Define.Field ("x", IntType, [ Define.Input ("p", IntType) ], (fun _ _ -> 0)))
    ]
    let queryType =
        Define.Object<obj>("Query", [ Define.Field ("a", Nullable firstInterface, (fun _ _ -> Option<obj>.None)) ])
    getContextIn (Schema (queryType, config = { SchemaConfig.Default with Types = types })) document

[<Fact>]
let ``Field merging of many fields with other arguments under different object types completes quickly`` () =
    // The field a is selected twice, so that the fields it selects are compared. Under it, the field x is selected with
    // an argument of its own under every pair of the object types of the two levels, and fields of different object types
    // are never of the same object, so none of them conflicts with another. The document has as many of these fields as
    // the limit of 25,000 selections allows, 12,100, and comparing each with every one before it takes tens of millions of
    // comparisons: seconds in Release, and gigabytes in Debug
    let count = 110
    let selections = StringBuilder (count * count * 32)
    for i in 0 .. count - 1 do
        selections.Append $" ... on T%i{i} {{ b {{" |> ignore
        for j in 0 .. count - 1 do
            selections.Append $" ... on U%i{j} {{ x(p: %i{i * count + j}) }}" |> ignore
        selections.Append " } }" |> ignore
    let context = getTwoLevelContext count $"{{ a {{ id }} a {{%s{selections.ToString ()} }} }}"
    let actual = runOnSmallStack quickTimeout (fun () -> validateFieldSelectionMerging context)
    actual |> equals Success

#nowarn "40"

/// <summary>
/// The context of the document in a schema whose field node returns the interface Node, implemented by the object types A, B
/// and C, whose field child returns another node.
/// </summary>
let private getNodeContext (document : string) =
    let rec nodeType : InterfaceDef<obj> =
        DefineRec.Interface<obj> (
            "Node",
            fun () -> [
                Define.Field ("id", StringType)
                Define.Field ("name", StringType)
                Define.Field ("child", Nullable nodeType)
            ]
        )
    let types = [
        for name in [| "A"; "B"; "C" |] do
            Define.Object<obj>(
                name,
                [
                    Define.Field ("id", StringType, (fun _ _ -> ""))
                    Define.Field ("name", StringType, (fun _ _ -> ""))
                    Define.Field ("child", Nullable nodeType, (fun _ _ -> Option<obj>.None))
                ],
                interfaces = [ nodeType ],
                isTypeOf = (fun _ -> false)
            )
            :> NamedDef
    ]
    let queryType =
        Define.Object<obj>("Query", [ Define.Field ("node", Nullable nodeType, (fun _ _ -> Option<obj>.None)) ])
    getContextIn (Schema (queryType, config = { SchemaConfig.Default with Types = types })) document

#warnon "40"

[<Fact>]
let ``Field merging of fields deep under many combinations of object types completes quickly`` () =
    // The fields id are under every combination of the object types at the innermost seven levels, and the fields name under
    // every combination at the six levels above the innermost seven. The types of node tell them apart at the outermost
    // level, so an index of the fields by their object types has to start there: one that starts at the innermost level
    // has the levels above it once for every combination, and each of the fields name visits all of them
    let chain (depth : int) (bottom : string) =
        let opening = String.replicate depth "child { "
        let closing = String.replicate depth " }"
        $"%s{opening}%s{bottom}%s{closing}"

    let rec underTypes (levels : int) (bottom : string) =
        let selection =
            if levels = 1 then
                bottom
            else
                $"child {{ %s{underTypes (levels - 1) bottom} }}"
        String.Join (" ", [| for name in [| "A"; "B"; "C" |] -> $"... on %s{name} {{ %s{selection} }}" |])
    let ids = chain 111 (underTypes 7 "x: id")
    let names = chain 105 (underTypes 6 (chain 7 "x: name"))
    let context =
        getNodeContext $"{{ node {{ ... on A {{ %s{ids} }} }} node {{ ... on B {{ %s{names} }} }} }}"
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
    interfaceFirst |> equals [| conflict; conflict |]
    let interfaceLast =
        AstValidationTests.getContext "fragment F on Pet { ... on Dog { r: nickname } ... on Cat { r: nickname } r: name }"
        |> validateFieldSelectionMerging
        |> errorMessages
    interfaceLast
    |> equals [| "Field name or alias 'r' is referring to fields 'nickname' and 'name', but they are different fields in the scope of the parent type." |]

[<Fact>]
let ``Field merging of many differing fields with the same response name stops after the error limit quickly`` () =
    let fields = String.Join (" ", Seq.init 24_000 (fun i -> $"x: values(v: %i{i})"))
    let context = getContext $"{{ %s{fields} }}"
    let errors = runIsolated (fun () -> validateFieldSelectionMerging context |> errorMessages)
    errors |> Array.length |> equals (DocumentLimitsDefaults.MaxValidationErrors + 1)

[<Fact>]
let ``Field merging rule reports a conflict between two fields once`` () =
    // The children of the two fields are compared once from each of them, in the opposite order
    let errors =
        getContext "{ field { x: hello } field { x: field { a } } }"
        |> validateFieldSelectionMerging
        |> errorMessages
    errors
    |> equals [|
        differentReturnTypesMessage "x"
        "Field name or alias 'x' is referring to fields 'hello' and 'field', but they are different fields in the scope of the parent type."
    |]

[<Fact>]
let ``Field merging allows one alias for different composite types of one shape under different object types`` () =
    // Fields of different object types are never of the same object, so only the wrappers and the leaves of what they
    // select have to match, not the names of the composite types
    let child (typeName : string) (valueType : ScalarDefinition<'Value, 'Value>) (value : 'Value) =
        let childType = Define.Object<obj>(typeName, [ Define.Field ("value", valueType, (fun _ _ -> value)) ])
        Define.Field ("child", childType, (fun _ _ -> obj ()))

    let errorsOfSelecting (selections : string) =
        // The rule goes into the selection set of a field only when the field is selected more than once
        getItemsContext
            [| child "C0" StringType ""; child "C1" StringType ""; child "C2" IntType 0 |]
            $"{{ items {{ %s{selections} }} items {{ id }} }}"
        |> validateFieldSelectionMerging
    errorsOfSelecting "... on T0 { child { value } } ... on T1 { child { value } } ... on T0 { child { value } }"
    |> equals Success
    errorsOfSelecting "... on T0 { child { value } } ... on T2 { child { value } }"
    |> errorMessages
    |> equals [| differentReturnTypesMessage "value" |]

[<Fact>]
let ``Field merging checks the fields under a field selected once below an alias of different composite types`` () =
    // An alias of fields that return different composite types was an error in itself, whatever is selected below it. Since
    // it is not any more, a conflict anywhere below it must not go unnoticed, even under a field that is selected only once
    let textType =
        Define.Object<obj>(
            "Text",
            [ Define.Field ("hello", StringType, (fun _ _ -> "")); Define.Field ("a", StringType, (fun _ _ -> "")) ]
        )
    let holderType = Define.Object<obj>("Holder", [ Define.Field ("only", textType, (fun _ _ -> obj ())) ])
    let fields : FieldDef<obj>[] = [|
        Define.Field ("child", holderType, (fun _ _ -> obj ()))
        Define.Field ("child", textType, (fun _ _ -> obj ()))
    |]
    let errorsOfSelecting (selections : string) =
        getItemsContext
            fields
            $"{{ items {{ ... on T0 {{ child {{ only {{ %s{selections} }} }} }} ... on T1 {{ child {{ hello }} }} }} items {{ id }} }}"
        |> validateFieldSelectionMerging
    errorsOfSelecting "x: hello x: a"
    |> errorMessages
    |> equals [| differentFieldsMessage "x" |]
    errorsOfSelecting "x: hello y: a" |> equals Success
