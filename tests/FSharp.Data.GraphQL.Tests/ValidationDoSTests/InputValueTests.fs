/// The literals and the variables of arguments, and the default values of variables
module FSharp.Data.GraphQL.Tests.ValidationDoSTests.InputValueTests

open System
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Ast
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
    // Checking the items again in each of the operations builds the fields of the input type for each of a million items
    let items = String.Join (", ", Seq.replicate 1_000 """{ name: "x" }""")
    let operations = String.Join (" ", Seq.init 1_000 (fun i -> $"query Q%i{i} {{ ...F }}"))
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

/// A list that holds the list below it twice, so it has as many paths to its innermost list as two to the number of levels
let private sharedLists (levels : int) (innermost : InputValue) =
    Seq.fold (fun (value : InputValue) _ -> ListValue [ value; value ]) innermost (seq { 1..levels })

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
        String.Join (" ", Seq.init 1_000 (fun i -> $"query Q%i{i}($v: Item = {{ name: 1 }}) {{ ...F }}"))
    let context = getContext $"%s{operations} fragment F on Query {{ items(x: [%s{items}, $v]) }}"
    let struct (result, allocated) =
        runIsolated (fun () -> allocatedBy (fun () -> validateInputValues context))
    result |> errorMessages |> Array.length |> equals 1_000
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
