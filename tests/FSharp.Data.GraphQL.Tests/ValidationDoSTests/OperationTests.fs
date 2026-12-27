/// The names of operations and the variables that they define
module FSharp.Data.GraphQL.Tests.ValidationDoSTests.OperationTests

open System
open System.Collections.Generic
open System.Text
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Ast
open FSharp.Data.GraphQL.Validation
open FSharp.Data.GraphQL.Validation.Ast

[<Fact>]
let ``Validation of many operations completes quickly`` () =
    // Counting every operation name against all definitions is quadratic in the number of operations
    let count = 24_000
    let operation (index : int) = $"query Q%i{index} {{ a }}"
    // The last operation has the longest name, so the builder never grows
    let document = StringBuilder (count * ((operation (count - 1)).Length + Environment.NewLine.Length))
    for i in 0 .. count - 1 do
        document.AppendLine (operation i) |> ignore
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
    |> equals [|
        "Operation 'B' has 3 definitions. Each operation name must be unique."
        "Operation 'A' has 2 definitions. Each operation name must be unique."
    |]

[<Fact>]
let ``Variable uniqueness compares the names of variables and not their types and default values`` () =
    getContext "query($a: Int, $b: Int, $a: String, $a: Int = 1) { hello }"
    |> validateVariableUniqueness
    |> errorMessages
    |> equals [| "A variable '$a' is declared 3 times in the operation. Variables must be unique in their operations." |]

[<Fact>]
let ``Variable uniqueness of many variables with the same hash code completes quickly`` () =
    // The hash code of a list forgets its first item after thirty-two more of them
    let tail = String.Join (", ", Seq.replicate 32 "1")
    let definitions = String.Join (", ", Seq.init 10_000 (fun i -> $"$v: [Int] = [%i{i}, %s{tail}]"))
    let context = getContext $"query(%s{definitions}) {{ list(x: $v) }}"
    runIsolated (fun () -> validateVariableUniqueness context |> errorMessages)
    |> equals [| "A variable '$v' is declared 10000 times in the operation. Variables must be unique in their operations." |]

[<Fact>]
let ``Unused variable rule completes quickly for many variables and values`` () =
    // Searching the whole document once per variable takes twenty thousand passes over a hundred thousand values
    let variables = String.Join (" ", Seq.init 20_000 (fun i -> $"$v%i{i}: Int"))
    let values = String.Join (", ", Seq.init 100_000 string)
    let context = getContext $"query Q(%s{variables}) {{ a(list: [%s{values}]) }}"
    let errors = runIsolated (fun () -> validateAllVariablesUsed context |> errorMessages)
    errors |> Array.length |> equals 20_000
    errors
    |> Array.head
    |> equals "A variable '$v0' is not used in operation 'Q'. Every variable must be used."

[<Fact>]
let ``Unused variable rule keeps one set of the names of the variables that nested lists hold`` () =
    // A set of the names at each level takes the names times the levels: hundreds of megabytes for a request of a few hundred
    // kilobytes
    let variables = String.Join (" ", Seq.init 20_000 (fun i -> $"$v%i{i}: Int"))
    let values = String.Join (" ", Seq.init 20_000 (fun i -> $"$v%i{i}"))
    let nested = String ('[', 120) + values + String (']', 120)
    let context = getContext $"query Q(%s{variables}) {{ a(list: %s{nested}) }}"
    let struct (result, allocated) = runIsolated (fun () -> allocatedBy (fun () -> validateAllVariablesUsed context))
    result |> equals Success
    Assert.InRange (allocated, 0L, allocationBudget)

[<Fact>]
let ``Unused variable rule completes quickly for many fragments when the operation uses most variables itself`` () =
    // A set keeps the slots of the items removed from it: passing two hundred thousand empty slots for each of a hundred thousand
    // fragments takes far longer than the timeout
    let variables = String.Join (" ", Seq.init 200_000 (fun i -> $"$v%i{i}: Int"))
    let values = String.Join (" ", Seq.init 199_999 (fun i -> $"$v%i{i}"))
    let spreads = String.Join (" ", Seq.init 100_000 (fun i -> $"...F%i{i}"))
    let fragments = String.Join (" ", Seq.init 100_000 (fun i -> $"fragment F%i{i} on Query {{ list(x: $v0) }}"))
    let context = getContext $"query Q(%s{variables}) {{ list(x: [%s{values}]) %s{spreads} }} %s{fragments}"
    runIsolated (fun () -> validateAllVariablesUsed context |> errorMessages)
    |> equals [| "A variable '$v199999' is not used in operation 'Q'. Every variable must be used." |]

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
    |> equals [| "A variable '$unused' is not used in operation 'Q'. Every variable must be used." |]

/// There is nothing to report, so collecting the variables the fragment uses for each of the operations takes
/// millions of steps for no reason
[<Fact>]
let ``Unused variable rule does not follow the fragments of an operation without variables`` () =
    let usages = String.Join (", ", Seq.init 10_000 (fun i -> $"$v%i{i}"))
    let document = StringBuilder (3_000 * 24 + usages.Length + 50)
    for i in 0..2_999 do
        document.AppendLine $"query Q%i{i} {{ ...B }}" |> ignore
    document.AppendLine $"fragment B on Query {{ values(list: [%s{usages}]) }}"
    |> ignore

    let context = getContext (document.ToString ())

    let struct (actual, allocated) = runIsolated (fun () -> allocatedBy (fun () -> validateAllVariablesUsed context))

    actual |> equals Success
    Assert.InRange (allocated, 0L, allocationBudget)

/// Each operation defines one variable, which only the fragment can use, and the fragment uses thousands of variables
[<Fact>]
let ``Unused variable rule asks a fragment only about the variables not found yet`` () =
    let usages = String.Join (", ", Seq.init 10_000 (fun i -> $"$v%i{i}"))
    let document = StringBuilder (3_000 * 32 + usages.Length + 50)
    for i in 0..2_999 do
        document.AppendLine $"query Q%i{i}($v0: Int) {{ ...B }}" |> ignore
    document.AppendLine "query Unused($unused: Int) { ...B }" |> ignore
    document.AppendLine $"fragment B on Query {{ values(list: [%s{usages}]) }}"
    |> ignore

    let context = getContext (document.ToString ())

    let struct (actual, allocated) = runIsolated (fun () -> allocatedBy (fun () -> validateAllVariablesUsed context))

    actual
    |> errorMessages
    |> equals [| "A variable '$unused' is not used in operation 'Unused'. Every variable must be used." |]
    Assert.InRange (allocated, 0L, allocationBudget)

[<Fact>]
let ``Unused variable rule counts the variables of the directives of the operation`` () =
    // Another rule reports that the schema does not define the directive: this one tells which variables are used
    let actual =
        getContext
            """query Q($direct: Boolean, $nested: Int, $unused: Int) @dir(if: $direct, values: [{ item: [$nested] }]) { a }"""
        |> validateAllVariablesUsed
    actual
    |> errorMessages
    |> equals [| "A variable '$unused' is not used in operation 'Q'. Every variable must be used." |]

[<Fact>]
let ``Unused variable rule walks lists that are held over and over once each`` () =
    // Forty levels of lists that each hold the one below twice have a billion paths to the variable at the bottom
    let document =
        match (Parser.parse "query($v: Int) { hello }").Definitions with
        | [ OperationDefinition operation ] ->
            let argument = { Name = "value"; Value = sharedLists 40 (VariableName "v") }
            let directives = [ { Name = "dir"; Arguments = [ argument ] } ]
            { Definitions = [ OperationDefinition { operation with Directives = directives } ] }
        | _ -> failwith "Unexpected document"
    let context = getValidationContext schemaInfo document
    runIsolated (fun () -> validateAllVariablesUsed context)
    |> equals Success

[<Fact>]
let ``Defined variable rule walks lists and objects that are held over and over once each`` () =
    // Forty levels of lists and objects that each hold the one below twice have a billion paths to the variable at the bottom,
    // which the operation does not define, so it is reported once
    let value =
        Seq.fold
            (fun (value : InputValue) level ->
                if level % 2 = 0 then
                    ListValue [ value; value ]
                else
                    ObjectValue (Map [ "a", value; "b", value ])
            )
            (ListValue [ VariableName "w" ])
            (seq { 1..40 })
    let document =
        match (Parser.parse "query($v: Int) { list(x: $v) }").Definitions with
        | [ OperationDefinition ({ SelectionSet = [ Field field ] } as operation) ] ->
            let selectionSet = [ Field { field with Arguments = [ { Name = "x"; Value = value } ] } ]
            { Definitions = [ OperationDefinition { operation with SelectionSet = selectionSet } ] }
        | _ -> failwith "Unexpected document"
    let context = getValidationContext schemaInfo document
    runIsolated (fun () -> validateVariablesUsesDefined context |> errorMessages)
    |> equals [| "A variable '$w' is referenced in argument 'x' of field with alias or name 'list', but that variable is not defined in the operation." |]

[<Fact>]
let ``Unused variable rule walks a big value that many operations share once`` () =
    // Walking the hundred thousand items again for each of the twenty thousand operations takes two billion steps
    let document =
        match (Parser.parse "query($v: Int) { list(x: [$v]) }").Definitions with
        | [ OperationDefinition ({ SelectionSet = [ Field field ] } as operation) ] ->
            let items = ListValue (VariableName "v" :: List.init 100_000 (fun i -> IntValue (int64 i)))
            let shared = [ Field { field with Arguments = [ { Name = "x"; Value = items } ] } ]
            {
                Definitions = [
                    for i in 1 .. 20_000 -> OperationDefinition { operation with Name = ValueSome $"Q%i{i}"; SelectionSet = shared }
                ]
            }
        | _ -> failwith "Unexpected document"
    let context = getValidationContext schemaInfo document
    runIsolated (fun () -> validateAllVariablesUsed context)
    |> equals Success

[<Fact>]
let ``Unused variable rule adds the names of a list that another list holds many times over once`` () =
    // Adding the names of the hundred thousand variables again for each of the twenty thousand times that the list is held takes
    // two billion insertions
    let document =
        match (Parser.parse "query($v0: Int) { list(x: $v0) }").Definitions with
        | [ OperationDefinition ({ SelectionSet = [ Field field ] } as operation) ] ->
            let variables = ListValue (List.init 100_000 (fun i -> VariableName $"v%i{i}"))
            let argument = { Name = "x"; Value = ListValue (List.replicate 20_000 variables) }
            let selectionSet = [ Field { field with Arguments = [ argument ] } ]
            { Definitions = [ OperationDefinition { operation with SelectionSet = selectionSet } ] }
        | _ -> failwith "Unexpected document"
    let context = getValidationContext schemaInfo document
    runIsolated (fun () -> validateAllVariablesUsed context)
    |> equals Success

[<Fact>]
let ``Unused variable rule tells the variables of operations that spread the same fragments from each other`` () =
    // The operations spread the same two fragments in both orders, so the variables of the fragments are remembered for the two
    // lists once some of the operations walked them. Each operation uses a variable of its own, and none of them uses $c
    let operationCount = 40
    let operation (index : int) =
        let spreads = if index % 2 = 0 then "...F ...G" else "...G ...F"
        $"query Q%i{index}($a: Int, $b: Int, $c: Int, $own%i{index}: Int) {{ list(x: [$own%i{index}]) %s{spreads} }}"
    let operations = String.Join (" ", Seq.init operationCount operation)
    let context = getContext $"%s{operations} fragment F on Query {{ list(x: [$a]) ...F }} fragment G on Query {{ list(x: [$b]) }}"
    validateAllVariablesUsed context
    |> errorMessages
    |> equals [|
        for index in 0 .. operationCount - 1 -> $"A variable '$c' is not used in operation 'Q%i{index}'. Every variable must be used."
    |]

/// The names that are made of the prefix and each of the numbers from zero up to the count
let private namesOf (prefix : string) (count : int) = [| for i in 0 .. count - 1 -> $"%s{prefix}%i{i}" |]

/// The fragments of a document by name, each with the variables that it uses itself and the fragments that it spreads
type private Fragments = Dictionary<string, struct (string[] * string[])>

let private fragmentsOf (definitions : struct (string * string[] * string[])[]) =
    let fragments = Fragments (StringComparer.Ordinal)
    for struct (name, used, spreads) in definitions do
        fragments[name] <- struct (used, spreads)
    fragments

let private usagesOf (fragments : Fragments) =
    FragmentVariableUsages (fun name ->
        match fragments.TryGetValue name with
        | true, struct (used, spreads) ->
            ValueSome (struct (HashSet<string> (used, StringComparer.Ordinal), ResizeArray<string> (spreads)))
        | false, _ -> ValueNone
    )

/// The variables of an operation that are not used after the fragments of the list are asked for, when none was used before
let private removeUsedBy (usages : FragmentVariableUsages) (unused : string[]) (spreads : string[]) =
    let remaining = HashSet<string> (unused, StringComparer.Ordinal)
    usages.RemoveUsed (remaining, ResizeArray<string> (spreads))
    remaining

/// The variables that the fragments of the list use together, found by following each fragment once with nothing remembered
let private variablesUsedBy (fragments : Fragments) (spreads : string[]) =
    let used = HashSet<string> (StringComparer.Ordinal)
    let followed = HashSet<string> (StringComparer.Ordinal)
    let pending = Stack<string> (spreads)
    while pending.Count > 0 do
        let name = pending.Pop ()
        if followed.Add name then
            match fragments.TryGetValue name with
            | true, struct (variables, nested) ->
                used.UnionWith variables
                for spread in nested do
                    pending.Push spread
            | false, _ -> ()
    used

[<Fact>]
let ``Variables of the fragments of a list that many operations spread are collected once`` () =
    let fragmentNames = namesOf "F" 10
    let used = namesOf "a" 100
    let fragments = fragmentsOf [| for name in fragmentNames -> struct (name, used, [||]) |]
    // Each operation lacks the variables of the fragments and as many others that nothing uses
    let others = namesOf "b" 100
    let unused = [| yield! used; yield! others |]
    let usagesAfter (operationCount : int) =
        let usages = usagesOf fragments
        for _ in 1 .. operationCount - 1 do
            removeUsedBy usages unused fragmentNames |> ignore
        struct (usages, removeUsedBy usages unused fragmentNames)
    let struct (oneOperation, _) = usagesAfter 1
    let struct (hundredOperations, remaining) = usagesAfter 100
    // Walking the fragments again for each of the hundred operations would take a hundred times the steps of one of them, and the
    // walks and the collecting of the variables before the operations that remember them are no more than twenty
    Assert.InRange (hundredOperations.Steps, 0L, 20L * oneOperation.Steps)
    remaining |> Seq.sort |> Seq.toArray |> equals (Array.sort others)

[<Fact>]
let ``Variables of the fragments of a list that few operations spread are not collected`` () =
    // Each walk takes as many steps as collecting the variables would, which is not worth it for a list that is spread three times
    let fragmentNames = namesOf "F" 10
    let fragments = fragmentsOf [| for name in fragmentNames -> struct (name, namesOf "a" 100, [||]) |]
    let usages = usagesOf fragments
    for _ in 1 .. 3 do
        removeUsedBy usages (namesOf "a" 200) fragmentNames |> ignore
    usages.RememberedNames |> equals 0
    usages.KnownLists |> equals 1

[<Fact>]
let ``Variables of the fragments of a list are not collected for operations that have few variables to find`` () =
    // A walk takes six steps for each fragment, and collecting a thousand and one: the 500 walks take 300,000 steps, which is
    // less than the 400,400 that collecting is worth, as it takes 100,100 steps and each of them is worth four of a walk
    let fragmentNames = namesOf "F" 100
    let used = namesOf "a" 1_000
    let fragments = fragmentsOf [| for name in fragmentNames -> struct (name, used, [||]) |]
    let usages = usagesOf fragments
    let unused = namesOf "x" 5
    for _ in 1 .. 500 do
        removeUsedBy usages unused fragmentNames |> ignore
    usages.RememberedNames |> equals 0

[<Fact>]
let ``Variables of the fragments of a list are collected once walking them has cost enough`` () =
    // An operation looks for one variable that no fragment uses, which takes two steps for a fragment, while collecting the
    // variables of a fragment takes a step for each of them and one more
    let fragmentCount = 10
    let variablesPerFragment = 1_000
    let stepsOfWalk = 2L * int64 fragmentCount
    let stepsOfCollecting = int64 fragmentCount * (int64 variablesPerFragment + 1L)
    let fragmentNames = namesOf "F" fragmentCount
    let used = namesOf "a" variablesPerFragment
    let fragments = fragmentsOf [| for name in fragmentNames -> struct (name, used, [||]) |]
    let usages = usagesOf fragments
    let ask () = removeUsedBy usages [| "unused" |] fragmentNames |> ignore
    // The walks have cost enough as soon as they took the steps that collecting is worth, and the operation after them collects
    let walksBeforeCollecting = int ((CollectedNameSteps * stepsOfCollecting + stepsOfWalk - 1L) / stepsOfWalk)
    for _ in 1 .. walksBeforeCollecting do
        ask ()
    usages.RememberedNames |> equals 0
    ask ()
    usages.RememberedNames |> equals variablesPerFragment

[<Fact>]
let ``Lists of spread fragments that are known are limited`` () =
    let fragmentNames = namesOf "F" (MaxRememberedLists + 44)
    let fragments = fragmentsOf [| for name in fragmentNames -> struct (name, [| "a" |], [||]) |]
    let usages = usagesOf fragments
    // Each operation spreads one fragment of its own, so that each of them has a list of its own
    let remaining = [| for name in fragmentNames -> removeUsedBy usages [| "a"; "b" |] [| name |] |> Seq.toArray |]
    usages.KnownLists |> equals MaxRememberedLists
    // The operations with the lists that are not known find what their fragments use as well
    remaining |> Array.distinct |> equals [| [| "b" |] |]

[<Fact>]
let ``Variables that are remembered are no more than those that the fragments use`` () =
    let fragmentCount = 10
    let variablesPerFragment = 100
    let fragmentNames = namesOf "G" fragmentCount
    let variablesOf (fragment : string) = namesOf $"%s{fragment}v" variablesPerFragment
    let fragments = fragmentsOf [| for name in fragmentNames -> struct (name, variablesOf name, [||]) |]
    let unused = [| for name in fragmentNames do yield! variablesOf name; yield "unused" |]
    // Twenty lists of the same fragments in different orders: the variables of each of them are those that all the fragments use
    let lists = [|
        for shift in 0 .. fragmentCount - 1 do
            let rotated = [| for index in 0 .. fragmentCount - 1 -> fragmentNames[(index + shift) % fragmentCount] |]
            yield rotated
            yield Array.rev rotated
    |]
    let usages = usagesOf fragments
    // Each list is spread by enough operations for the variables of its fragments to be collected and answered from
    let operationsPerList = int CollectedNameSteps + 2
    for list in lists do
        for _ in 1 .. operationsPerList do
            removeUsedBy usages unused list |> ignore
    usages.RememberedNames |> equals (fragmentCount * variablesPerFragment)
    // The lists that did not fit are not collected again by every operation that spreads them: they take about the steps of
    // walking, which is a step for each variable of each fragment and one more for each fragment
    let stepsOfWalking = int64 (lists.Length * operationsPerList * fragmentCount * (variablesPerFragment + 1))
    Assert.InRange (usages.Steps, 0L, stepsOfWalking * 11L / 10L)

[<Fact>]
let ``Variables of lists that did not fit are remembered once the fragments use more of them`` () =
    let fragmentCount = 10
    let variablesPerFragment = 100
    let variablesOf (fragment : string) = namesOf $"%s{fragment}v" variablesPerFragment
    let first = namesOf "G" fragmentCount
    let others = namesOf "H" fragmentCount
    let reversed = Array.rev first
    let names = [| yield! first; yield! others |]
    let fragments = fragmentsOf [| for name in names -> struct (name, variablesOf name, [||]) |]
    let usages = usagesOf fragments
    let unused = [| for name in names do yield! variablesOf name; yield "unused" |]
    let askRepeatedly (spreads : string[]) =
        for _ in 1 .. int CollectedNameSteps + 2 do
            removeUsedBy usages unused spreads |> ignore
    askRepeatedly first
    askRepeatedly reversed
    // The variables of the ten fragments are remembered for the first list, and those of the second one do not fit
    usages.RememberedNames |> equals (fragmentCount * variablesPerFragment)
    // One walk of a list of other fragments, which is not collected, makes the fragments use more variables
    removeUsedBy usages unused others |> ignore
    askRepeatedly reversed
    usages.RememberedNames |> equals (2 * fragmentCount * variablesPerFragment)

[<Fact>]
let ``Variables of a list that did not fit are not collected again until they would`` () =
    let fragmentCount = 10
    let variablesPerFragment = 100
    let variablesOf (fragment : string) = namesOf $"%s{fragment}v" variablesPerFragment
    let all = namesOf "G" fragmentCount
    let half = Array.take (fragmentCount / 2) all
    let fragments = fragmentsOf [| for name in all -> struct (name, variablesOf name, [||]) |]
    let usages = usagesOf fragments
    let unused = [| for name in all do yield! variablesOf name; yield "unused" |]
    let operationsPerList = 100
    // Half of the variables are remembered first. The other list has all of them, which do not fit, though those of its
    // biggest fragment would: that is known once the list is collected
    let ask (spreads : string[]) =
        for _ in 1 .. operationsPerList do
            removeUsedBy usages unused spreads |> ignore
    ask half
    let stepsOfHalf = usages.Steps
    ask all
    usages.RememberedNames |> equals (fragmentCount / 2 * variablesPerFragment)
    // Collecting the list again for each of its operations would double the steps of walking it
    let stepsOfWalking = int64 (operationsPerList * fragmentCount * (variablesPerFragment + 1))
    Assert.InRange (usages.Steps - stepsOfHalf, 0L, stepsOfWalking * 11L / 10L)

[<Fact>]
let ``Remembered variables of a list are those that walking its fragments finds`` () =
    let seed = 2_026
    let random = Random seed
    let variables = namesOf "v" 30
    let fragmentCount = 40
    // Two of the names that the fragments spread are those of fragments that the document does not define, and the fragments that
    // spread each other at random form cycles
    let anyFragmentName () = $"F%i{random.Next (fragmentCount + 2)}"
    let fragments =
        fragmentsOf [|
            for index in 0 .. fragmentCount - 1 ->
                struct (
                    $"F%i{index}",
                    [| for _ in 1 .. random.Next 7 -> variables[random.Next variables.Length] |],
                    [| for _ in 1 .. random.Next 4 -> anyFragmentName () |]
                )
        |]
    let lists = [| for _ in 1 .. 8 -> [| for _ in 1 .. 1 + random.Next 5 -> anyFragmentName () |] |]
    // No fragment uses the last one, so that the walks never end before the last fragment is reached
    let allVariables = [| yield! variables; yield "unused" |]
    let warmingUpOperations = lists.Length * 10
    let usages = usagesOf fragments
    for operation in 1 .. 300 do
        // The first operations spread every list in turn and use none of the variables, so that walking costs as much as collecting
        // and the variables of the lists are remembered early
        let warmingUp = operation <= warmingUpOperations
        let spreads = if warmingUp then lists[operation % lists.Length] else lists[random.Next lists.Length]
        let unused =
            if warmingUp then
                allVariables
            else
                [| for variable in allVariables do
                       if random.Next 2 = 0 then
                           variable |]
        let used = variablesUsedBy fragments spreads
        let expected = unused |> Array.filter (fun variable -> not (used.Contains variable))
        let actual = removeUsedBy usages unused spreads
        let describe (leftOver : seq<string>) =
            let spreadNames = String.Join (' ', spreads)
            let unusedNames = String.Join (' ', unused)
            let leftOverNames = String.Join (' ', Seq.sort leftOver)
            $"operation %i{operation} spreads %s{spreadNames}, has not used %s{unusedNames} itself and is left with %s{leftOverNames}"
        describe actual |> equals (describe expected)
    Assert.InRange (usages.RememberedNames, 1, Int32.MaxValue)

/// <summary>
/// A document of operations that spread the same fragments, which use the same variables.
/// </summary>
/// <remarks>
/// Each operation defines all those variables and one more that no fragment uses. The operations and the fragments share their
/// nodes, as a document that is built in code may, so that the document stays small however much work the rule has to do.
/// </remarks>
let private operationsSpreadingSameFragments (operationCount : int) (fragmentCount : int) (variableCount : int) =
    let aNames = namesOf "a" variableCount
    let bNames = namesOf "b" variableCount
    let definition (name : string) : VariableDefinition = { VariableName = name; Type = NamedType "Int"; DefaultValue = None }
    let definitions = [
        yield! Seq.map definition aNames
        yield! Seq.map definition bNames
        yield definition "unused"
    ]
    let fragment (name : string) (variables : string[]) =
        let argument : Argument = { Name = "x"; Value = ListValue [ for variable in variables -> VariableName variable ] }
        FragmentDefinition {
            Name = ValueSome name
            TypeCondition = ValueSome "Query"
            Directives = []
            SelectionSet = [
                Field {
                    Alias = ValueNone
                    Name = "list"
                    Arguments = [ argument ]
                    Directives = []
                    SelectionSet = []
                }
            ]
        }
    let fragmentNames = [ for index in 1 .. fragmentCount -> $"FA%i{index}" ]
    // The fragment of the b variables is spread first, so that the walk reaches it last
    let spreads = [ for name in "FB" :: fragmentNames -> FragmentSpread { Name = name; Directives = [] } ]
    {
        Definitions = [
            for index in 0 .. operationCount - 1 ->
                OperationDefinition {
                    OperationType = Query
                    Name = ValueSome $"Q%i{index}"
                    VariableDefinitions = definitions
                    Directives = []
                    SelectionSet = spreads
                }
            yield fragment "FB" bNames
            for name in fragmentNames do
                yield fragment name aNames
        ]
    }

[<Fact>]
let ``Unused variable rule completes quickly for many operations that spread the same many fragments`` () =
    // Each operation takes a step for each variable of each fragment when the fragments are walked again for it, which is more than
    // eight hundred million steps here, and about eight million when the variables of the fragments are remembered
    let operationCount = 1_000
    let document = operationsSpreadingSameFragments operationCount 400 2_000
    // The rule reads only the document of the context, so the document that is built in code replaces that of a small query:
    // the text of it would take longer to parse than the rule takes to check it
    let context = { getContext "{ hello }" with Document = document }
    runIsolated (fun () -> validateAllVariablesUsed context |> errorMessages)
    |> equals [|
        for index in 0 .. operationCount - 1 -> $"A variable '$unused' is not used in operation 'Q%i{index}'. Every variable must be used."
    |]

[<Fact>]
let ``Defined variable rule reports the variables that the directives of the operation use without defining them`` () =
    // Another rule reports that the schema does not define the directive: this one tells which variables are defined
    let actual =
        getContext """query Q($direct: Boolean) @dir(if: $direct, value: $undefined) { a }"""
        |> validateVariablesUsesDefined
    actual
    |> errorMessages
    |> equals [|
        "A variable '$undefined' is referenced in an argument 'value' of directive 'dir' on operation 'Q', but that variable is not defined in the operation."
    |]

[<Fact>]
let ``Defined variable rule reports the variables that lists and objects of the directives of the operation use without defining them`` () =
    let actual =
        getContext """query Q($first: Boolean) @dir(values: [$first, $second], filter: { name: $third }) { a }"""
        |> validateVariablesUsesDefined
    actual
    |> errorMessages
    |> equals [|
        "A variable '$second' is referenced in an argument 'values' of directive 'dir' on operation 'Q', but that variable is not defined in the operation."
        "A variable '$third' is referenced in an argument 'filter' of directive 'dir' on operation 'Q', but that variable is not defined in the operation."
    |]

[<Fact>]
let ``Defined variable rule reports the variables that the directives of an anonymous operation use without defining them`` () =
    let actual =
        getContext """query @dir(value: $undefined) { a }"""
        |> validateVariablesUsesDefined
    actual
    |> errorMessages
    |> equals [|
        "A variable '$undefined' is referenced in an argument 'value' of directive 'dir' on the operation, but that variable is not defined in the operation."
    |]

[<Fact>]
let ``Defined variable rule reports the variables of the directives of the operation before those of its selection set`` () =
    let actual =
        getContext """query Q @dir(value: $first) { a(arg: $second) }"""
        |> validateVariablesUsesDefined
    actual
    |> errorMessages
    |> equals [|
        "A variable '$first' is referenced in an argument 'value' of directive 'dir' on operation 'Q', but that variable is not defined in the operation."
        "A variable '$second' is referenced in argument 'arg' of field with alias or name 'a', but that variable is not defined in the operation."
    |]

[<Fact>]
let ``Defined variable rule and unused variable rule agree on a variable that only a directive of the operation uses`` () =
    let context = getContext """query Q($value: Int) @dir(value: $value) { a }"""
    context |> validateVariablesUsesDefined |> equals Success
    context |> validateAllVariablesUsed |> equals Success
