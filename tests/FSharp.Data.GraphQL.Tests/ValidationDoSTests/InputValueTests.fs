/// The literals and the variables of arguments, and the default values of variables
module FSharp.Data.GraphQL.Tests.ValidationDoSTests.InputValueTests

open System
open System.Text
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Ast
open FSharp.Data.GraphQL.Types
open FSharp.Data.GraphQL.Validation
open FSharp.Data.GraphQL.Validation.Ast

[<Fact>]
let ``Validation of a list argument selected by many fragment spreads checks its items once`` () =
    // Checking the five million items of the inlined document built an error for each of them, gigabytes in all
    let items = String.Join (", ", Seq.replicate 5_000 "1")
    let spreads = String.Join (" ", Seq.replicate 1_000 "...F")
    let document = Parser.parse $"{{ %s{spreads} }} fragment F on Query {{ list(x: [%s{items}]) }}"
    let struct (result, allocated) =
        runIsolated (fun () -> allocatedBy (fun () -> validateDocument introspectionSchema document))
    result |> equals Success
    Assert.InRange (allocated, 0L, allocationBudget)

let private canNotCoerceMessage name =
    $"Argument field or value named '%s{name}' can not be coerced. It does not match a valid literal representation for the type."

[<Fact>]
let ``Validation checks the field of a fragment against the variables of each operation spreading it`` () =
    validate """query A($v: Int!) { ...F } query B($v: Int = "text") { ...F } fragment F on Query { list(x: [$v]) }"""
    |> errorMessages
    |> equals [| canNotCoerceMessage "x" |]

[<Fact>]
let ``Validation of a list argument selected by many operations checks its literals once`` () =
    // Checking the items again in each of the operations goes through two and a half million items
    let items = String.Join (", ", Seq.replicate 1_000 """{ name: "x" }""")
    let operations = String.Join (" ", Seq.init 2_500 (fun i -> $"query Q%i{i} {{ ...F }}"))
    let document = Parser.parse $"%s{operations} fragment F on Query {{ items(x: [%s{items}]) }}"
    let struct (result, allocated) =
        runIsolated (fun () -> allocatedBy (fun () -> validateDocument introspectionSchema document))
    result |> equals Success
    Assert.InRange (allocated, 0L, allocationBudget)

[<Fact>]
let ``Variables defined rule walks the values of a field selected by many operations once`` () =
    // Each of the operations has to define the variable that follows a thousand literals in the list
    let items = String.Join (", ", Seq.replicate 1_000 """{ name: "x" }""")
    let operations = String.Join (" ", Seq.init 1_000 (fun i -> $"query Q%i{i}($v: Item) {{ ...F }}"))
    let context = getContext $"%s{operations} fragment F on Query {{ items(x: [%s{items}, $v]) }}"
    let struct (result, allocated) =
        runIsolated (fun () -> allocatedBy (fun () -> validateVariablesUsesDefined context))
    result |> equals Success
    Assert.InRange (allocated, 0L, allocationBudget)

[<Fact>]
let ``Variables defined rule reports the references of a shared field in each operation that lacks the variable`` () =
    // What the field refers to is found once, while each of the operations has variables of its own
    let message =
        "A variable '$v' is referenced in argument 'x' of field with alias or name 'list', but that variable is not defined in the operation."
    getContext "query A($v: Int) { ...F } query B { ...F } query C($v: Int) { ...F } fragment F on Query { list(x: [$v, 1, $v]) }"
    |> validateVariablesUsesDefined
    |> errorMessages
    |> equals [| message; message |]

let private nonConstantDefaultMessage (variable : string) =
    $"A variable '$%s{variable}' has a default value that refers to a variable. A default value must be a constant."

let private nonConstantDefaultInMessage (operation : string) (variable : string) =
    $"A variable '$%s{variable}' in operation '%s{operation}' has a default value that refers to a variable. A default value must be a constant."

[<Fact>]
let ``Validation of a variable default that refers to its own variable terminates`` () =
    runIsolated (fun () -> validate "query($a: Int = $a) { list(x: [$a]) }" |> errorMessages)
    |> equals [| nonConstantDefaultMessage "a" |]

[<Fact>]
let ``Validation of variable defaults that refer to each other terminates`` () =
    runIsolated (fun () -> validate "query($a: Int = $b, $b: Int = $a) { list(x: [$a, $b]) }" |> errorMessages)
    |> equals [| nonConstantDefaultMessage "a"; nonConstantDefaultMessage "b" |]

[<Theory>]
// Only a directive uses the variable, which no field argument takes, so nothing but its definition can reveal the default
[<InlineData("query($a: Boolean = $a) { hello @include(if: $a) }", "A variable '$a' has a default value that refers to a variable. A default value must be a constant.")>]
[<InlineData("query Q($a: Int!, $b: [Int!] = [1, $a]) { list(x: $b) other: list(x: [$a]) }", "A variable '$b' in operation 'Q' has a default value that refers to a variable. A default value must be a constant.")>]
[<InlineData("query($a: String!, $i: Item = { name: $a }) { items(x: [$i]) other: items(x: [{ name: $a }]) }", "A variable '$i' has a default value that refers to a variable. A default value must be a constant.")>]
let ``Validation rejects the default of a variable that refers to a variable however it is used`` (document : string) (message : string) =
    validate document |> errorMessages |> equals [| message |]


/// The context of the document with the type and the default value of its first variable replaced, as a document built in code may have them
let private withFirstVariable (inputType : InputType) (defaultValue : InputValue) (query : string) =
    let document = Parser.parse query
    let definitions =
        document.Definitions
        |> List.map (
            function
            | OperationDefinition ({ VariableDefinitions = first :: rest } as operation) ->
                let variable = { first with Type = inputType; DefaultValue = Some defaultValue }
                OperationDefinition { operation with VariableDefinitions = variable :: rest }
            | definition -> definition
        )
    getValidationContext schemaInfo { document with Definitions = definitions }

[<Fact>]
let ``Validation of a default that holds the same lists over and over checks each of them once`` () =
    // Forty levels of lists that each hold the one below twice have a billion paths to the innermost list
    let listType = Seq.fold (fun (inputType : InputType) _ -> ListType inputType) (NamedType "Int") (seq { 1..40 })
    let context = withFirstVariable listType (sharedLists 40 (IntValue 1L)) "query($v: Int) { list(x: [$v]) }"
    runIsolated (fun () -> validateInputValues context)
    |> equals Success

[<Fact>]
let ``Validation of a default that holds the same lists over and over looks for variables in each of them once`` () =
    let context = withFirstVariable (NamedType "Boolean") (sharedLists 40 (BooleanValue true)) "query($v: Int) { hello @include(if: $v) }"
    runIsolated (fun () -> validateVariableDefaultsAreConstant context)
    |> equals Success

[<Fact>]
let ``Validation finds the variable inside lists that are held over and over`` () =
    let context = withFirstVariable (NamedType "Boolean") (sharedLists 40 (VariableName "v")) "query($v: Int) { hello @include(if: $v) }"
    runIsolated (fun () -> validateVariableDefaultsAreConstant context |> errorMessages)
    |> equals [| nonConstantDefaultMessage "v" |]

[<Fact>]
let ``Errors of invalid variable defaults keep their places among those of the literals in each operation`` () =
    let errors =
        getContext
            """query A($v: Item = 1, $w: Item = { name: 2 }) { ...F } query B($v: Item = 1, $w: Item = { name: 2 }) { ...F }
               fragment F on Query { items(x: [{ name: 1 }, $v, $w, { name: "x", other: "y" }, $v]) }"""
        |> validateInputValues
    let otherField = "Can not coerce argument 'x'. The field 'other' is not a valid field in the argument definition."
    // The definition of the fragment has no variables, so it reports only the errors of its literals
    let errorsOf (operation : string) = [
        AstError.Create (canNotCoerceMessage "name", [ box "items"; box operation ])
        AstError.Create (canNotCoerceMessage "x", [ box "items"; box operation ])
        AstError.Create (canNotCoerceMessage "name", [ box "items"; box operation ])
        AstError.Create (otherField, [ box "items"; box operation ])
        AstError.Create (canNotCoerceMessage "x", [ box "items"; box operation ])
    ]
    errors
    |> equals (
        ValidationError [
            AstError.Create (canNotCoerceMessage "name", [ box "items"; box "F" ])
            AstError.Create (otherField, [ box "items"; box "F" ])
            yield! errorsOf "A"
            yield! errorsOf "B"
        ]
    )

[<Fact>]
let ``Invalid defaults of variables are searched among the references of the invalid variables only`` () =
    // Each of the operations reports the one variable that has an invalid default, without going through the references to the others
    let values = String.Join (", ", Seq.replicate 200_000 "$good")
    let operations = String.Join (" ", Seq.init 4_000 (fun i -> $"query Q%i{i}($good: Int, $bad: Int = \"x\") {{ ...F }}"))
    let context = getContext $"%s{operations} fragment F on Query {{ list(x: [%s{values}, $bad]) }}"
    let struct (result, allocated) =
        runIsolated (fun () -> allocatedBy (fun () -> validateInputValues context))
    result |> errorMessages |> Array.length |> equals 4_000
    Assert.InRange (allocated, 0L, allocationBudget)

[<Fact>]
let ``Validation of a failing list argument selected by many operations checks its literals once`` () =
    // Checking the literals again in each of the operations builds the fields of the input type for each of twenty million objects
    let items = String.Join (", ", Seq.replicate 20_000 """{ name: "x" }""")
    let operations = String.Join (" ", Seq.init 1_000 (fun i -> $"query Q%i{i} {{ ...F }}"))
    let context = getContext $"%s{operations} fragment F on Query {{ items(x: [%s{items}, {{ name: 1 }}]) }}"
    let struct (result, allocated) =
        runIsolated (fun () -> allocatedBy (fun () -> validateInputValues context))
    // One error for the definition of the fragment and one for each operation
    let errors = result |> errorMessages
    errors |> Array.length |> equals 1_001
    errors |> Array.distinct |> equals [| canNotCoerceMessage "name" |]
    Assert.InRange (allocated, 0L, allocationBudget)

[<Fact>]
let ``Validation reports the errors of a variable default that has more of them than the limit`` () =
    // Telling the default from a valid one used up the limit of the document, so the errors of the default were left out
    let items = String.Join (", ", Seq.replicate (DocumentLimitsDefaults.MaxValidationErrors + 50) "\"x\"")
    let errors = validate $"query($v: [Int!] = [%s{items}]) {{ list(x: $v) }}" |> errorMessages
    errors
    |> Array.length
    |> equals (DocumentLimitsDefaults.MaxValidationErrors + 1)
    errors |> Array.head |> equals (canNotCoerceMessage "x")
    errors
    |> Array.last
    |> equals "Too many validation errors, error limit reached. Validation aborted."

[<Fact>]
let ``Validation reports the errors of the literals of a field that has more of them than the limit`` () =
    // Telling the field from a valid one used up the limit of the document, so the errors of the field were left out
    let items = String.Join (", ", Seq.replicate (DocumentLimitsDefaults.MaxValidationErrors + 50) "\"x\"")
    let errors = validate $"{{ list(x: [%s{items}]) }}" |> errorMessages
    errors
    |> Array.length
    |> equals (DocumentLimitsDefaults.MaxValidationErrors + 1)
    errors |> Array.head |> equals (canNotCoerceMessage "x")
    errors
    |> Array.last
    |> equals "Too many validation errors, error limit reached. Validation aborted."

[<Fact>]
let ``Validation counts each error of the default of a variable once`` () =
    // An error of a default is found inside its check, so counting it again as an error of the argument would reach the limit
    // with half of the errors that it allows
    let definitions = String.Join (", ", Seq.init 10 (fun i -> $"$v%i{i}: [Int!] = [\"x\"]"))
    let fields = String.Join (" ", Seq.init 10 (fun i -> $"f%i{i}: list(x: $v%i{i})"))
    validateDocumentWithMaxErrors 5 introspectionSchema (Parser.parse $"query(%s{definitions}) {{ %s{fields} }}")
    |> errorMessages
    |> equals [|
        yield! Array.replicate 5 (canNotCoerceMessage "x")
        yield ErrorLimit.AbortedMessage
    |]

[<Fact>]
let ``Invalid defaults of variables are told from the valid ones by their first error`` () =
    // The document has 2 000 variables, each with a default of one more invalid item than the limit of the reported errors, and
    // a field that takes it. Validation has to tell the variables with an invalid default from the others, and the first error
    // of a default is enough for that: collecting all the errors of the 2 000 defaults to throw them away would build 202 000
    // of them. The test checks that the errors are still reported up to the limit and that the allocations stay within the budget
    let items = String.Join (", ", Seq.replicate (DocumentLimitsDefaults.MaxValidationErrors + 1) "\"x\"")
    let definitions = String.Join (", ", Seq.init 2_000 (fun i -> $"$v%i{i}: [Int!] = [%s{items}]"))
    let fields = String.Join (" ", Seq.init 2_000 (fun i -> $"f%i{i}: list(x: $v%i{i})"))
    let document = Parser.parse $"query(%s{definitions}) {{ %s{fields} }}"
    let struct (result, allocated) =
        runIsolated (fun () -> allocatedBy (fun () -> validateDocument introspectionSchema document))
    result
    |> errorMessages
    |> Array.length
    |> equals (DocumentLimitsDefaults.MaxValidationErrors + 1)
    Assert.InRange (allocated, 0L, allocationBudget)

[<Fact>]
let ``Invalid default of a variable is checked once however many fields take the variable`` () =
    // The default holds twenty thousand valid objects before the invalid one, and each of the hundred fields reports it
    let objects = String.Join (", ", Seq.replicate 20_000 """{ name: "x" }""")
    let fields = String.Join (" ", Seq.init 100 (fun i -> $"f%i{i}: items(x: $v)"))
    let document = Parser.parse $"query($v: [Item!] = [%s{objects}, {{ name: 1 }}]) {{ %s{fields} }}"
    let struct (result, allocated) =
        runIsolated (fun () -> allocatedBy (fun () -> validateDocument introspectionSchema document))
    result |> errorMessages |> Array.distinct |> equals [| canNotCoerceMessage "name" |]
    // Each field reports the error under its own path
    match result with
    | ValidationError errors -> errors |> Seq.map _.Path |> Seq.distinct |> Seq.length |> equals 100
    | Success -> fail "Expected validation errors, but the document is valid."
    Assert.InRange (allocated, 0L, allocationBudget)

[<Fact>]
let ``Invalid default of a variable is reported under the name of each argument that takes the variable`` () =
    // The second field takes the variable under another name, and the third one under the name of the first
    getContext """query($v: Int = "x") { a: list(x: [$v]) b: items(x: [{ name: $v }]) c: list(x: [$v]) }"""
    |> validateInputValues
    |> equals (
        ValidationError [
            AstError.Create (canNotCoerceMessage "x", [ box "a" ])
            AstError.Create (canNotCoerceMessage "name", [ box "b" ])
            AstError.Create (canNotCoerceMessage "x", [ box "c" ])
        ]
    )

[<Fact>]
let ``Invalid defaults of variables are not searched for a field that references none`` () =
    let definitions = String.Join (", ", Seq.init 10_000 (fun i -> $"$v%i{i}: Int = \"x\""))
    let fields = String.Join (" ", Seq.init 10_000 (fun i -> $"f%i{i}: a"))
    runIsolated (fun () ->
        getContext $"query(%s{definitions}) {{ ...F }} fragment F on Query {{ %s{fields} }}"
        |> validateInputValues
    )
    |> equals Success

[<Fact>]
let ``Invalid variable defaults do not check the literals of a shared field again`` () =
    let items = String.Join (", ", Seq.replicate 1_000 """{ name: "x" }""")
    let operations =
        String.Join (" ", Seq.init 2_500 (fun i -> $"query Q%i{i}($v: Item = {{ name: 1 }}) {{ ...F }}"))
    let context = getContext $"%s{operations} fragment F on Query {{ items(x: [%s{items}, $v]) }}"
    let struct (result, allocated) =
        runIsolated (fun () -> allocatedBy (fun () -> validateInputValues context))
    result |> errorMessages |> Array.length |> equals 2_500
    Assert.InRange (allocated, 0L, allocationBudget)

[<Fact>]
let ``Invalid defaults of variables are searched once for a field that many spreads select`` () =
    // The smaller of the two sets is searched, and both are large: the variables with an invalid default and those used
    let definitions = String.Join (", ", Seq.init 20_000 (fun i -> $"$w%i{i}: Int = \"x\""))
    let values = String.Join (", ", Seq.init 20_000 (fun i -> $"$v%i{i}"))
    let spreads = String.Join (" ", Seq.replicate 24_000 "...F")
    let context = getContext $"query(%s{definitions}) {{ %s{spreads} }} fragment F on Query {{ list(x: [%s{values}]) }}"
    runIsolated (fun () -> validateInputValues context)
    |> equals Success

[<Fact>]
let ``Input value rule checks the values of a fragment once for all the operations spreading it`` () =
    let items = String.Join (", ", Seq.init 4_000 string)
    let document = StringBuilder (12_000 * 32 + items.Length)
    for i in 0..11_999 do
        document.AppendLine $"query Q%i{i}($v: Int) {{ ...B }}"
        |> ignore
    document.AppendLine $"fragment B on Query {{ values(list: [%s{items}], v: $v) }}"
    |> ignore

    let ast = Parser.parse (document.ToString ())

    let actual = runIsolated (fun () -> validateDocument introspectionSchema ast)

    actual |> equals Success

/// Searching the variable definitions for every use of a variable is quadratic in the number of variables
[<Fact>]
let ``Input value rule checks the default value of each variable used in a value once`` () =
    let definitions = String.Join (" ", Seq.init 40_000 (fun i -> $"$v%i{i}: Int = 1"))
    let usages = String.Join (", ", Seq.init 40_000 (fun i -> $"$v%i{i}"))
    let ast = Parser.parse $"query Q(%s{definitions}) {{ values(list: [%s{usages}]) }}"

    let actual = runIsolated (fun () -> validateDocument introspectionSchema ast)

    actual |> equals Success

/// A variable is listed once however often a value uses it: listing every use makes each operation that spreads the
/// fragment check the same default value once for every use
[<Fact>]
let ``Input value rule checks a variable used many times in a value once for each operation`` () =
    let usages = String.Join (", ", Seq.replicate 2_000 "$v")
    let document = StringBuilder (2_000 * 32 + usages.Length + 50)
    for i in 0..1_999 do
        document.AppendLine $"query Q%i{i}($v: Int = 1) {{ ...B }}" |> ignore
    document.AppendLine $"fragment B on Query {{ values(list: [%s{usages}]) }}"
    |> ignore

    let context = getContext (document.ToString ())

    let struct (actual, allocated) = runIsolated (fun () -> allocatedBy (fun () -> validateInputValues context))

    actual |> equals Success
    Assert.InRange (allocated, 0L, allocationBudget)

/// Going through the arguments again takes gigabytes, both for the operations that define the variable without a default
/// value and for those that define it with a right one
[<Fact>]
let ``Input value rule checks a variable that many arguments use once for each operation`` () =
    let arguments = String.Join (", ", Seq.replicate 4_000 "v: $v")
    let document = StringBuilder (2_000 * 64 + arguments.Length + 50)
    for i in 0..1_999 do
        document.AppendLine $"query Q%i{i}($v: Int) {{ ...B }} query R%i{i}($v: Int = 1) {{ ...B }}"
        |> ignore
    document.AppendLine $"fragment B on Query {{ values(%s{arguments}) }}"
    |> ignore

    let context = getContext (document.ToString ())

    let struct (actual, allocated) = runIsolated (fun () -> allocatedBy (fun () -> validateInputValues context))

    actual |> equals Success
    Assert.InRange (allocated, 0L, allocationBudget)

/// Every operation defines one variable, and the fragment it spreads uses a hundred and fifty thousand: looking each of
/// them up among the variables of the operation takes time proportional to their number for every operation
[<Fact>]
let ``Input value rule checks only the variables an operation defines against the variables of a value`` () =
    let usages = String.Join (", ", Seq.init 150_000 (fun i -> $"$v%i{i}"))
    let document = StringBuilder (10_000 * 40 + usages.Length + 50)
    for i in 0..9_999 do
        document.AppendLine $"query Q%i{i}($v0: Int = 1) {{ ...B }}" |> ignore
    document.AppendLine $"fragment B on Query {{ values(list: [%s{usages}]) }}"
    |> ignore

    let context = getContext (document.ToString ())

    let actual = runIsolated (fun () -> validateInputValues context)

    actual |> equals Success

/// The object gives every field of its type, so searching all the fields of the type for each of them takes time
/// quadratic in their number
[<Fact>]
let ``Input value rule looks the fields of an input object up by name`` () =
    let count = 80_000
    let inputType =
        Define.InputObject<obj> ("Big", [ for i in 0 .. count - 1 -> Define.Input ($"f%i{i}", Nullable IntType) ])
    let queryType =
        Define.Object<obj>("Query", [ Define.Field ("one", StringType, [ Define.Input ("arg", inputType) ], (fun _ _ -> "")) ])
    let fields = String.Join (", ", Seq.init count (fun i -> $"f%i{i}: 1"))

    let context = getContextIn (Schema queryType) $"{{ one(arg: {{ %s{fields} }}) }}"

    let actual = runIsolated (fun () -> validateInputValues context)

    actual |> equals Success

/// Every operation spreading the fragment would report each invalid value of it again, and the invalid values of a
/// list are the errors of one argument
[<Fact>]
let ``Input value rule stops after the error limit`` () =
    let strings = String.Join (", ", Seq.init 2_000 (fun i -> $"\"s%i{i}\""))
    let document = StringBuilder (2_000 * 26 + strings.Length + 50)
    for i in 0..1_999 do
        document.AppendLine $"query Q%i{i} {{ ...B }}" |> ignore
    document.AppendLine $"fragment B on Query {{ values(list: [%s{strings}]) }}"
    |> ignore

    let context = getContext (document.ToString ())

    let errors =
        runIsolated (fun () ->
            use _ = ErrorLimit.within DocumentLimitsDefaults.MaxValidationErrors
            validateInputValues context |> errorMessages
        )

    // The fragment is checked first, and the invalid values of it are cut off at the limit, so no operation spreading it
    // is checked
    errors
    |> Array.length
    |> equals (DocumentLimitsDefaults.MaxValidationErrors + 1)

/// Every use of the variable in the list is an error of its own
[<Fact>]
let ``Input value rule stops after the error limit in a value using an invalid default value many times`` () =
    let usages = String.Join (", ", Seq.replicate 2_000 "$v")
    let context = getContext $"query Q($v: Int = \"s\") {{ values(list: [%s{usages}]) }}"

    let errors =
        runIsolated (fun () ->
            use _ = ErrorLimit.within DocumentLimitsDefaults.MaxValidationErrors
            validateInputValues context |> errorMessages
        )

    errors
    |> Array.length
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

let private nullForNonNullMessage (name : string) =
    $"Argument '%s{name}' value can not be coerced. It's type is non-nullable but the argument has a null value."

let private missingFieldMessage (name : string) (typeName : string) (field : string) =
    $"Can not coerce argument '%s{name}'. Argument definition '%s{typeName}' have a required field '%s{field}', but that field does not exist in the literal value for the argument."

let private unknownFieldMessage (name : string) (field : string) =
    $"Can not coerce argument '%s{name}'. The field '%s{field}' is not a valid field in the argument definition."

/// Each operation spreading the fragment reports the invalid item at the end of the list again, up to the error limit,
/// and finding it takes walking all the valid items before it
[<Fact>]
let ``Input value rule finds what is wrong with a value of a fragment once for all the operations spreading it`` () =
    let items = validItems 3_000
    let document = StringBuilder (300 * 32 + items.Length + 64)
    for i in 0..299 do
        document.AppendLine $"query Q%i{i} {{ ...B }}" |> ignore
    document.AppendLine $"fragment B on Query {{ one(items: [%s{items}, \"s\"]) }}"
    |> ignore

    let context = getContextIn itemSchema (document.ToString ())

    let struct (result, allocated) =
        runIsolated (fun () ->
            use _ = ErrorLimit.within DocumentLimitsDefaults.MaxValidationErrors
            allocatedBy (fun () -> validateInputValues context)
        )

    let errors = errorsOf result

    errors
    |> Array.map _.Message
    |> equals (Array.replicate (DocumentLimitsDefaults.MaxValidationErrors + 1) (canNotCoerceMessage "items"))

    // Each is reported at the selection that uses the value: the fragment first, then the operations in order
    errors
    |> Array.take 3
    |> Array.map errorPath
    |> equals [| [| "B"; "one" |]; [| "Q0"; "one" |]; [| "Q1"; "one" |] |]
    Assert.InRange (allocated, 0L, allocationBudget)

/// The errors of the default value name the argument that uses the variable, but what is wrong with the value does not
/// depend on the argument: walking it again for each argument, up to the error limit, takes time and memory for each
[<Fact>]
let ``Input value rule finds what is wrong with a default value once however many arguments use it`` () =
    let uses = String.Join (", ", Seq.init 150 (fun i -> $"items%i{i}: $v"))
    let context = getContextIn itemSchema $"query Q($v: [Item] = [%s{validItems 3_000}, \"s\"]) {{ many(%s{uses}) }}"

    let struct (result, allocated) =
        runIsolated (fun () ->
            use _ = ErrorLimit.within DocumentLimitsDefaults.MaxValidationErrors
            allocatedBy (fun () -> validateInputValues context)
        )

    result
    |> errorsOf
    |> Array.map _.Message
    |> equals [| for i in 0 .. DocumentLimitsDefaults.MaxValidationErrors -> canNotCoerceMessage $"items%i{i}" |]
    Assert.InRange (allocated, 0L, allocationBudget)

/// The fragment uses a hundred thousand variables and one invalid item, and each operation defines only the first
/// variable: reporting the invalid item for each of them must not go through all the variables again
[<Fact>]
let ``Input value rule does not go through the variables of an invalid value for every operation reporting it`` () =
    let usages = String.Join (", ", Seq.init 100_000 (fun i -> $"$v%i{i}"))
    let document = StringBuilder (300 * 48 + usages.Length + 64)
    for i in 0..299 do
        document.AppendLine $"query Q%i{i}($v0: Int = 1) {{ ...B }}" |> ignore
    document.AppendLine $"fragment B on Query {{ values(list: [\"s\", %s{usages}]) }}"
    |> ignore

    let context = getContext (document.ToString ())

    let struct (result, allocated) =
        runIsolated (fun () ->
            use _ = ErrorLimit.within DocumentLimitsDefaults.MaxValidationErrors
            allocatedBy (fun () -> validateInputValues context)
        )

    result
    |> errorsOf
    |> Array.map _.Message
    |> equals (Array.replicate (DocumentLimitsDefaults.MaxValidationErrors + 1) (canNotCoerceMessage "list"))
    Assert.InRange (allocated, 0L, allocationBudget)

/// The value is right, and each operation defines the first of the hundred thousand variables that it uses with a default
/// value that is not: the use of that variable is found without going through the others for each of the operations
[<Fact>]
let ``Input value rule does not go through the variables of a value for every operation defining one with an invalid default value`` () =
    let usages = String.Join (", ", Seq.init 100_000 (fun i -> $"$v%i{i}"))
    let document = StringBuilder (300 * 48 + usages.Length + 64)
    for i in 0..299 do
        document.AppendLine $"query Q%i{i}($v0: Int = \"s\") {{ ...B }}" |> ignore
    document.AppendLine $"fragment B on Query {{ values(list: [%s{usages}]) }}"
    |> ignore

    let context = getContext (document.ToString ())

    let struct (result, allocated) =
        runIsolated (fun () ->
            use _ = ErrorLimit.within DocumentLimitsDefaults.MaxValidationErrors
            allocatedBy (fun () -> validateInputValues context)
        )

    let errors = errorsOf result

    errors
    |> Array.map _.Message
    |> equals (Array.replicate (DocumentLimitsDefaults.MaxValidationErrors + 1) (canNotCoerceMessage "list"))

    // The fragment has no variables, so only the operations report the default value, each in order
    errors
    |> Array.take 2
    |> Array.map errorPath
    |> equals [| [| "Q0"; "values" |]; [| "Q1"; "values" |] |]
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

/// The errors of each use are reported at the path of the operation that spreads the fragment, in the order of the
/// value, and the errors of a default value are reported where the variable is used
[<Fact>]
let ``Input value rule reports every error of a value in order for each operation spreading it`` () =
    let context = getContextIn shapeSchema wrongValueDocument

    // What is wrong with the value, apart from the variables in it
    let wrongValue = [|
        missingFieldMessage "point" "Point" "y"
        unknownFieldMessage "point" "extra"
        canNotCoerceMessage "label"
    |]
    let wrongItems = [| nullForNonNullMessage "points"; canNotCoerceMessage "points"; nullForNonNullMessage "id" |]
    let reportedIn (definition : string) (messages : string seq) =
        messages
        |> Seq.map (fun message -> struct ($"%s{definition}>shape", message))
    let expected = [|
        // The fragment is checked without the variables of an operation
        yield! wrongValue |> reportedIn "F"
        yield! wrongItems |> reportedIn "F"
        // The default values of all the variables are wrong: the first is used in an input object, the second in an item
        // of a list, and the third twice in the list, where it is an input object whose default value lacks a field
        yield! wrongValue |> reportedIn "Q1"
        yield!
            [|
                canNotCoerceMessage "x"
                canNotCoerceMessage "y"
                missingFieldMessage "points" "Point" "y"
                canNotCoerceMessage "x"
                nullForNonNullMessage "points"
                canNotCoerceMessage "points"
                missingFieldMessage "points" "Point" "y"
                canNotCoerceMessage "x"
                nullForNonNullMessage "id"
            |]
            |> reportedIn "Q1"
        // The default values of the variables defined are right
        yield! wrongValue |> reportedIn "Q2"
        yield! wrongItems |> reportedIn "Q2"
        // There are no variables
        yield! wrongValue |> reportedIn "Q3"
        yield! wrongItems |> reportedIn "Q3"
        // The type of a variable that is not an input type, which no default value can match
        yield! wrongValue |> reportedIn "Q4"
        yield!
            [| canNotCoerceMessage "x"; nullForNonNullMessage "points"; canNotCoerceMessage "points"; nullForNonNullMessage "id" |]
            |> reportedIn "Q4"
    |]

    let errors = runIsolated (fun () -> validateInputValues context |> errorsOf)

    errors
    |> Array.map (fun error -> struct (String.Join (">", errorPath error), error.Message))
    |> equals expected

/// Whichever error the limit stops at, the errors up to it are those that are reported without a limit, which keeps the
/// positions of the uses of the variables and of the errors of the values merged in order
[<Fact>]
let ``Input value rule reports the same first errors of a value in order whatever the error limit is`` () =
    let context = getContextIn shapeSchema wrongValueDocument
    let reported () =
        validateInputValues context
        |> errorsOf
        |> Array.map (fun error -> struct (errorPath error, error.Message))

    let allErrors = runIsolated reported

    Assert.NotEmpty allErrors
    for limit in 0 .. allErrors.Length do
        let limited =
            runIsolated (fun () ->
                use _ = ErrorLimit.within limit
                reported ()
            )
        // One error beyond the limit is enough to know that validation reports too many
        equals (struct (limit, Array.truncate (limit + 1) allErrors)) (struct (limit, limited))

/// The errors, up to the error limit, of a query whose variable $p has a default value with three errors, each of which
/// every use of the variable reports for the argument that uses it
let private reportedWithDefaultValueErrors (limit : int) (selection : string) =
    let context = getContextIn shapeSchema $"query Q($p: Point = {{ extra: 1 }}) {{ %s{selection} }}"
    runIsolated (fun () ->
        use _ = ErrorLimit.within limit
        validateInputValues context |> errorsOf
    )

[<Fact>]
let ``Input value rule stops at the error limit within the errors of the second use of a default value`` () =
    let limit = 3

    let errors = reportedWithDefaultValueErrors limit "shape(points: [$p, $p], id: 1)"

    // The first use of the variable reports its three errors, and the second one the error beyond the limit, not all three
    errors
    |> Array.map _.Message
    |> equals [|
        missingFieldMessage "points" "Point" "x"
        missingFieldMessage "points" "Point" "y"
        unknownFieldMessage "points" "extra"
        missingFieldMessage "points" "Point" "x"
    |]
    errors
    |> Array.map errorPath
    |> equals (Array.replicate (limit + 1) [| "Q"; "shape" |])

[<Fact>]
let ``Input value rule stops at the error limit within the errors of a use of a default value that follows other errors`` () =
    let limit = 3

    let errors = reportedWithDefaultValueErrors limit "shape(points: [1, 2, $p], id: 1)"

    // The two items that are not input objects are errors, so the use of the variable reports two of its three errors
    errors
    |> Array.map _.Message
    |> equals [|
        canNotCoerceMessage "points"
        canNotCoerceMessage "points"
        missingFieldMessage "points" "Point" "x"
        missingFieldMessage "points" "Point" "y"
    |]
    errors
    |> Array.map errorPath
    |> equals (Array.replicate (limit + 1) [| "Q"; "shape" |])

/// The input value rule followed the default value of a variable used in an argument, and so a variable used in a
/// default value, forever: both when the default value can be coerced and when it cannot
[<Fact>]
let ``Variables whose default value uses a variable are reported instead of followed`` () =
    let coercible =
        runIsolated (fun () -> validate "query Q($a: Int = $a, $b: [Int] = [1, $a]) { values(v: $a) other: values(list: $b) }")

    coercible
    |> errorMessages
    |> equals [|
        nonConstantDefaultInMessage "Q" "a"
        nonConstantDefaultInMessage "Q" "b"
    |]

    let invalid = runIsolated (fun () -> validate "query Q($b: [Int] = [\"s\", $b]) { values(list: $b) }")

    invalid
    |> errorMessages
    |> equals [|
        canNotCoerceMessage "list"
        nonConstantDefaultInMessage "Q" "b"
    |]

[<Fact>]
let ``Input value rule finds one error more only after a field that uses up the error limit`` () =
    let limit = DocumentLimitsDefaults.MaxValidationErrors
    let usages = String.Join (", ", Seq.replicate limit "$v")
    let context =
        getContext $"query Q($v: Int = \"s\") {{ a: values(list: [%s{usages}]) b: values(list: [%s{usages}]) }}"

    let errors =
        runIsolated (fun () ->
            use _ = ErrorLimit.within limit
            validateInputValues context |> errorMessages
        )

    errors |> Array.length |> equals (limit + 1)

[<Fact>]
let ``Input value rule takes the default value of the first definition of a variable`` () =
    validateInputValues (getContext "query Q($v: Int, $v: Int = \"s\") { values(v: $v) }")
    |> equals Success

/// A document built in code can hold one default value in many variables, so all its errors for each of them take far more
/// memory than the document. The first error tells that a default value is wrong, and only the variable that is used needs
/// the others
[<Fact>]
let ``Input value rule finds all the errors of a default value only for a variable that is used`` () =
    let limit = DocumentLimitsDefaults.MaxValidationErrors
    let items = String.Join (", ", Seq.replicate (limit + 1) "\"x\"")
    let document = Parser.parse $"query($v0: [Int!] = [%s{items}]) {{ list(x: $v0) }}"
    let definitions =
        document.Definitions
        |> List.map (
            function
            | OperationDefinition ({ VariableDefinitions = [ variable ] } as operation) ->
                let variables = List.init 20_000 (fun i -> { variable with VariableName = $"v%i{i}" })
                OperationDefinition { operation with VariableDefinitions = variables }
            | definition -> definition
        )

    let context = getValidationContext schemaInfo { document with Definitions = definitions }

    let struct (result, allocated) =
        runIsolated (fun () ->
            use _ = ErrorLimit.within limit
            allocatedBy (fun () -> validateInputValues context)
        )

    result
    |> errorMessages
    |> equals (Array.replicate (limit + 1) (canNotCoerceMessage "x"))
    Assert.InRange (allocated, 0L, allocationBudget)

[<Fact>]
let ``Input value rule reports the missing fields of an input object in the order of the schema`` () =
    let inputType = Define.InputObject<obj> ("Range", [ Define.Input ("start", IntType); Define.Input ("end", IntType) ])
    let queryType =
        Define.Object<obj>("Query", [ Define.Field ("one", StringType, [ Define.Input ("arg", inputType) ], (fun _ _ -> "")) ])

    getContextIn (Schema queryType) "{ one(arg: {}) }"
    |> validateInputValues
    |> errorMessages
    |> equals [| missingFieldMessage "arg" "Range" "start"; missingFieldMessage "arg" "Range" "end" |]
