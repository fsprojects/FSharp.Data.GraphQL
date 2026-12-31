/// The limit of the errors that validation reports, and of those that it builds
module FSharp.Data.GraphQL.Tests.ValidationDoSTests.ErrorLimitTests

open System
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Types
open FSharp.Data.GraphQL.Validation
open FSharp.Data.GraphQL.Validation.Ast

/// A query that selects that many fields which the schema does not define, each of which is an error
let private unknownFieldsQuery count =
    let fields = String.Join (" ", Seq.init count (fun i -> $"zz%i{i}"))
    $"{{ %s{fields} }}"

/// The error of the unknown field at the index in the query of unknownFieldsQuery
let private unknownFieldMessage index = $"Field 'zz%i{index}' is not defined in schema type 'Query'."

[<Fact>]
let ``Validation errors are capped`` () =
    let errors = validate (unknownFieldsQuery 500) |> errorMessages

    errors
    |> Array.length
    |> equals (DocumentLimitsDefaults.MaxValidationErrors + 1)
    errors
    |> Array.last
    |> equals ErrorLimit.AbortedMessage

[<Fact>]
let ``Validation reports 128 errors by default, followed by the error that it was aborted`` () =
    // The 129th error is found, so that the validation knows that there are more errors than it reports, but it is not reported
    validate (unknownFieldsQuery 129)
    |> errorMessages
    |> equals [|
        yield! Seq.init 128 unknownFieldMessage
        yield ErrorLimit.AbortedMessage
    |]

[<Fact>]
let ``Validation reports all 128 errors of a document that has no more of them`` () =
    validate (unknownFieldsQuery 128)
    |> errorMessages
    |> equals (Array.init 128 unknownFieldMessage)

[<Fact>]
let ``Validation reports as many errors as its limit, followed by the error that it was aborted`` () =
    validateDocumentWithMaxErrors 5 introspectionSchema (Parser.parse (unknownFieldsQuery 10))
    |> errorMessages
    |> equals [|
        yield! Seq.init 5 unknownFieldMessage
        yield ErrorLimit.AbortedMessage
    |]

[<Fact>]
let ``Collecting validation errors stops once the limit is exceeded`` () =
    let called = ref 0
    use _ = ErrorLimit.within 3

    let result =
        seq { 1..1_000 }
        |> ValidationResult.collect (fun i ->
            called.Value <- called.Value + 1
            AstError.AsResult $"error %i{i}"
        )

    result
    |> errorMessages
    |> equals [| "error 1"; "error 2"; "error 3"; "error 4" |]
    // One error beyond the limit is enough to know that validation reports too many
    called.Value |> equals 4

[<Fact>]
let ``Collecting stops in the nested collections too once one has found more errors than the limit`` () =
    let childrenCalled = ref 0
    use _ = ErrorLimit.within 3

    let result =
        seq { 1..10 }
        |> ValidationResult.collect (fun parent ->
            // The errors of a selection followed by the validation of its children, as the rules over all the selections do
            let own =
                seq { 1..4 }
                |> ValidationResult.collect (fun i -> AstError.AsResult $"parent %i{parent}, error %i{i}")
            let children =
                seq { 1..1_000 }
                |> ValidationResult.collect (fun _ ->
                    childrenCalled.Value <- childrenCalled.Value + 1
                    Success
                )
            ValidationResult.(@@) own children
        )

    result
    |> errorMessages
    |> equals [| for i in 1..4 -> $"parent 1, error %i{i}" |]
    // The first parent has more errors than the limit of its own, so neither its children nor the other parents are visited
    childrenCalled.Value |> equals 0

[<Fact>]
let ``Collecting stops once the errors of separate collections together are more than the limit`` () =
    let childrenCalled = ref 0
    use _ = ErrorLimit.within 3

    // The errors of a selection followed by the validation of its children, neither with more errors than the limit
    let own =
        seq { 1..3 }
        |> ValidationResult.collect (fun i -> AstError.AsResult $"parent error %i{i}")
    let children =
        seq { 1..1_000 }
        |> ValidationResult.collect (fun i ->
            childrenCalled.Value <- childrenCalled.Value + 1
            AstError.AsResult $"child error %i{i}"
        )

    ValidationResult.(@@) own children
    |> errorMessages
    |> equals [| "parent error 1"; "parent error 2"; "parent error 3"; "child error 1" |]
    childrenCalled.Value |> equals 1

[<Fact>]
let ``Collecting counts an error once, however many collections it goes through`` () =
    use _ = ErrorLimit.within 3

    let result =
        seq { 1..10 }
        |> ValidationResult.collect (fun outer ->
            seq { outer }
            |> ValidationResult.collect (fun middle ->
                seq { middle }
                |> ValidationResult.collect (fun i -> AstError.AsResult $"error %i{i}")
            )
        )

    result
    |> errorMessages
    |> equals [| "error 1"; "error 2"; "error 3"; "error 4" |]

[<Fact>]
let ``Exhausting the error limit ends with its scope`` () =
    let exhaust () =
        use _ = ErrorLimit.within 1
        seq { 1..5 }
        |> ValidationResult.collect (fun i -> AstError.AsResult $"error %i{i}")
        |> ignore
        (ErrorLimit.scope ()).IsExhausted |> equals true

    use _ = ErrorLimit.within 3
    (ErrorLimit.scope ()).IsExhausted |> equals false

    exhaust ()

    (ErrorLimit.scope ()).IsExhausted |> equals false
    ErrorLimit.current () |> equals 3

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
    // The two million errors of this document take seconds and gigabytes to build, though only the first ones are reported
    let arguments = String.Join (", ", Seq.init 1_000 (fun i -> $"x%i{i}: 1"))
    let spreads = String.Join (" ", Seq.replicate 2_000 "...F")
    let document = Parser.parse $"{{ %s{spreads} }} fragment F on Query {{ a(%s{arguments}) }}"

    let struct (errors, allocated) =
        runIsolated (fun () ->
            allocatedBy (fun () ->
                validateDocument introspectionSchema document
                |> errorMessages
            )
        )

    errors
    |> Array.length
    |> equals (DocumentLimitsDefaults.MaxValidationErrors + 1)
    errors
    |> Array.last
    |> equals ErrorLimit.AbortedMessage
    Assert.InRange (allocated, 0L, allocationBudget)

[<Fact>]
let ``Validation of duplicate arguments selected by many fragment spreads stays within the error limit`` () =
    let arguments = String.Join (", ", Seq.replicate 5_000 "x: [1]")
    let spreads = String.Join (" ", Seq.replicate 1_000 "...F")
    let document = Parser.parse $"{{ %s{spreads} }} fragment F on Query {{ list(%s{arguments}) }}"

    let struct (errors, allocated) =
        runIsolated (fun () ->
            allocatedBy (fun () ->
                validateDocument introspectionSchema document
                |> errorMessages
            )
        )

    errors
    |> Array.length
    |> equals (DocumentLimitsDefaults.MaxValidationErrors + 1)
    Assert.InRange (allocated, 0L, allocationBudget)

/// The field has ten thousand arguments, one of them twice. Counting them again for each of the spreads takes gigabytes
[<Fact>]
let ``Argument uniqueness rule counts the arguments of a failing field once however many spreads select it`` () =
    let arguments = String.Join (", ", Seq.init 10_000 (fun i -> $"x%i{i}: 1"))
    let spreadCount = 2_000
    let spreads = String.Join (" ", Seq.replicate spreadCount "...F")
    let context = getContext $"{{ %s{spreads} }} fragment F on Query {{ a(%s{arguments}, x0: 1) }}"

    let struct (result, allocated) = runIsolated (fun () -> allocatedBy (fun () -> validateArgumentUniqueness context))

    result
    |> errorMessages
    |> equals (
        Array.replicate (spreadCount + 1) "There are 2 arguments with name 'x0' defined in alias or field 'a'. Field arguments must be unique."
    )
    Assert.InRange (allocated, 0L, allocationBudget)

/// Every level is wrong. If each of them could report as many errors as the limit for the levels under it, the errors
/// would be as many as the levels
[<Fact>]
let ``Errors of fields nested in each other count against one error limit`` () =
    let depth = 50
    let opening = String.replicate depth "field(no: 1) { "
    let closing = String.replicate depth " }"
    let context = getContext $"{{ %s{opening}a%s{closing} }}"
    use _ = ErrorLimit.within 5

    // The outermost fields come first, and one error beyond the limit is enough to know that there are too many
    validateArgumentNames context
    |> errorsOf
    |> Array.map errorPath
    |> equals (Array.init 6 (fun level -> Array.replicate (level + 1) "field"))

[<Fact>]
let ``Validation reporting fifty thousand errors completes quickly`` () =
    let document = Parser.parse (unknownFieldsQuery 50_000)

    let errors =
        runIsolated (fun () ->
            validateDocumentWithLimits Int32.MaxValue 128 Int32.MaxValue introspectionSchema document
            |> errorMessages
        )

    errors |> Array.length |> equals 50_000

[<Fact>]
let ``Validation of a field with too many errors does not validate its many children`` () =
    // The field has more unknown arguments than are reported. Its spreads select a field with many arguments that are all
    // known, which takes about half a minute to check for errors that are not reported anyway
    let unknownArguments =
        String.Join (", ", Seq.init (DocumentLimitsDefaults.MaxValidationErrors + 1) (fun i -> $"u%i{i}: 1"))
    let knownArguments = String.Join (", ", Seq.replicate 60_000 "x: 1")
    let spreads = String.Join (" ", Seq.replicate 10_000 "...F")
    let document =
        Parser.parse
            $"{{ field(%s{unknownArguments}) {{ %s{spreads} }} }} fragment F on Query {{ list(%s{knownArguments}) }}"

    let errors = runIsolated (fun () -> validateDocument introspectionSchema document |> errorMessages)

    errors
    |> Array.length
    |> equals (DocumentLimitsDefaults.MaxValidationErrors + 1)
    errors
    |> Array.head
    |> equals "Field 'field' of type 'Query' does not have an input named 'u0' in its definition."
    errors
    |> Array.last
    |> equals ErrorLimit.AbortedMessage

[<Fact>]
let ``Collectors called by a collector share what is left of the error limit`` () =
    use _ = ErrorLimit.within 3
    let called = ref 0

    let result =
        [| 2; 10; 10 |]
        |> ValidationResult.collect (fun count ->
            seq { 1..count }
            |> ValidationResult.collect (fun i ->
                called.Value <- called.Value + 1
                AstError.AsResult $"error %i{i}"
            )
        )

    result
    |> errorMessages
    |> equals [| "error 1"; "error 2"; "error 1"; "error 2" |]
    // The first collector of the items leaves one error up to the limit, so the second one stops at the one beyond it
    called.Value |> equals 4
    ErrorLimit.current () |> equals 3

[<Fact>]
let ``Validation stops once the errors of a field and of its children together are more than the limit`` () =
    // The field has as many unknown arguments as are reported, and one field under it has one more. Ten thousand more fields
    // under it have only known arguments, which takes about half a minute to check for errors that are not reported anyway
    let unknownArguments =
        String.Join (", ", Seq.init DocumentLimitsDefaults.MaxValidationErrors (fun i -> $"u%i{i}: 1"))
    let knownArguments = String.Join (", ", Seq.replicate 60_000 "x: 1")
    let spreads = String.Join (" ", Seq.replicate 10_000 "...F")
    let document =
        Parser.parse
            $"{{ field(%s{unknownArguments}) {{ a(u: 1) %s{spreads} }} }} fragment F on Query {{ list(%s{knownArguments}) }}"

    let errors = runIsolated (fun () -> validateDocument introspectionSchema document |> errorMessages)

    errors
    |> Array.length
    |> equals (DocumentLimitsDefaults.MaxValidationErrors + 1)
    errors
    |> Array.last
    |> equals ErrorLimit.AbortedMessage

[<Fact>]
let ``Executor keeps the constructor without a limit of the errors`` () =
    // Code that was compiled before the limit was added calls it
    let parameters = [| typeof<ISchema<obj>>; typeof<IExecutorMiddleware seq>; typeof<IValidationResultCache voption> |]

    typeof<Executor<obj>>.GetConstructor parameters
    |> Assert.NotNull

[<Fact>]
let ``Executor keeps the constructor without a limit of the planned fields`` () =
    // Code that was compiled before the limit was added calls it
    let parameters = [|
        typeof<ISchema<obj>>
        typeof<IExecutorMiddleware seq>
        typeof<IValidationResultCache voption>
        typeof<int voption>
    |]
    typeof<Executor<obj>>.GetConstructor parameters
    |> Assert.NotNull

let private executorWithin (maxValidationErrors : int) =
    Executor (schema, Seq.empty, maxValidationErrors = ValueSome maxValidationErrors)

/// The messages of the errors that the executor rejects the query with
let private rejectionMessages (executor : Executor<obj>) (query : string) =
    match executor.CreateExecutionPlan query with
    | Ok _ ->
        fail "Expected the execution plan to be rejected."
        [||]
    | Error (struct (_, errors)) -> [| for error in errors -> error.Message |]

[<Fact>]
let ``Executor reports 128 errors of a document by default, followed by the error that it was aborted`` () =
    rejectionMessages (Executor (schema)) (unknownFieldsQuery 129)
    |> equals [|
        yield! Seq.init 128 unknownFieldMessage
        yield ErrorLimit.AbortedMessage
    |]

[<Theory>]
[<InlineData(1)>]
[<InlineData(5)>]
[<InlineData(9)>]
let ``Executor reports as many errors as its limit, followed by the error that it was aborted`` (maxValidationErrors : int) =
    rejectionMessages (executorWithin maxValidationErrors) (unknownFieldsQuery 10)
    |> equals [|
        yield! Seq.init maxValidationErrors unknownFieldMessage
        yield ErrorLimit.AbortedMessage
    |]

[<Fact>]
let ``Executor with a limit that is higher than the number of errors of a document reports all of them`` () =
    // The default limit reports 128 of these errors only
    rejectionMessages (executorWithin 200) (unknownFieldsQuery 129)
    |> equals (Array.init 129 unknownFieldMessage)

[<Fact>]
let ``Executors with different limits that share a validation cache report their own number of errors`` () =
    let cache : IValidationResultCache = MemoryValidationResultCache ()
    let executorSharingCache maxValidationErrors =
        Executor (schema, Seq.empty, validationCache = ValueSome cache, maxValidationErrors = ValueSome maxValidationErrors)
    let query = unknownFieldsQuery 10

    // The second one would get the five errors that the first one cached, if the results were not kept per limit
    rejectionMessages (executorSharingCache 5) query
    |> equals [|
        yield! Seq.init 5 unknownFieldMessage
        yield ErrorLimit.AbortedMessage
    |]

    rejectionMessages (executorSharingCache 10) query
    |> equals (Array.init 10 unknownFieldMessage)

[<Theory>]
[<InlineData(0)>]
[<InlineData(-1)>]
[<InlineData(Int32.MinValue)>]
let ``Configuring the executor with a number of errors that is not positive is rejected`` (maxValidationErrors : int) =
    let error = throws<ArgumentOutOfRangeException> (fun () -> executorWithin maxValidationErrors |> ignore)

    Assert.Equal ("maxValidationErrors", error.ParamName)
    Assert.Equal (box maxValidationErrors, error.ActualValue)
