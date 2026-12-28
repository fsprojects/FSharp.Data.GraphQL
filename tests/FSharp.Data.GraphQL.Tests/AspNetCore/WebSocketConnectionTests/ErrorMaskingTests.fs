module FSharp.Data.GraphQL.Tests.AspNetCore.WebSocketConnectionTests.ErrorMaskingTests

open System
open System.Threading.Tasks
open Microsoft.Extensions.Logging
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Server.AspNetCore
open FSharp.Data.GraphQL.Shared.WebSockets
open FSharp.Data.GraphQL.Types
open FSharp.Data.GraphQL.Tests.AspNetCore
open FSharp.Data.GraphQL.Tests.AspNetCore.RequestHandlerHelpers
open FSharp.Data.GraphQL.Tests.AspNetCore.WebSocketConnectionTests.Common

let private withoutMasking (options : GraphQLOptions<Root>) = { options with MaskUnexpectedErrors = false }

let private payloadOf (message : ReceivedMessage) = wantValueSome message.Payload

/// The payload as the JSON the client received
let private rawPayloadOf (message : ReceivedMessage) = (payloadOf message).GetRawText ()

/// The payloads of the results; that of an error message is not an object but a list of errors
let private resultsOf (messages : ReceivedMessage seq) =
    messages
    |> Seq.filter (fun message -> message.Type = MessageTypes.Next)
    |> Seq.vchoose _.Payload

/// The payloads of all messages, for the output of a failed test
let private describe (messages : ReceivedMessage seq) =
    messages
    |> Seq.map (fun message -> $"%s{message.Type}: %s{message.Payload |> ValueOption.map _.GetRawText() |> ValueOption.defaultValue String.Empty}")
    |> String.concat "\n"

/// The entries of the level whose message contains the text
let private entriesAbout (text : string) (level : LogLevel) (logger : RecordingLogger) =
    logger.Entries
    |> Seq.filter (fun struct (entryLevel, message) -> entryLevel = level && message.Contains (text, StringComparison.Ordinal))

/// A query with the given number of fields that fail with an unexpected exception
let private queryWithFailures (count : int) =
    let failures = String.Join (" ", Seq.init count (fun i -> $"f%d{i}: unexpectedFailure"))
    $$"""{ hero(id: "1000") { {{failures}} } }"""

[<Fact>]
let ``An unexpected exception of a resolver reaches a WebSocket client as a generic error at its path`` () : Task = task {
    // Open a connection
    let session = start ()
    use _ = session.Scope
    do! initialize session

    // Run a query with a field that fails unexpectedly
    subscribe session "1" """{ hero(id: "1000") { name unexpectedFailure } }"""
    let! messages = receiveUntilTerminal session "1"

    // The result tells where it failed, but not why
    Assert.Equal<string> ([| MessageTypes.Next; MessageTypes.Complete |], messages |> Seq.map _.Type)
    Assert.DoesNotContain (TestSchema.SecretDetail, rawPayloadOf messages.Head)
    let error = errorsOf (payloadOf messages.Head) |> single
    messageOf error |> equals ErrorMasking.UnexpectedErrorMessage
    pathOf error |> equals [ "hero"; "unexpectedFailure" ]

    // Close the connection
    do! closeFromClient session
}

[<Fact>]
let ``An unexpected exception of a resolver keeps its message over WebSocket when masking is disabled`` () : Task = task {
    // Open a connection that masks nothing
    let session = startConnection withoutMasking
    use _ = session.Scope
    do! initialize session

    // Run a query with a field that fails unexpectedly
    subscribe session "1" """{ hero(id: "1000") { name unexpectedFailure } }"""
    let! messages = receiveUntilTerminal session "1"

    // The result has the message of the exception
    let error = errorsOf (payloadOf messages.Head) |> single
    messageOf error |> equals TestSchema.SecretDetail
    pathOf error |> equals [ "hero"; "unexpectedFailure" ]

    // Close the connection
    do! closeFromClient session
}

[<Fact>]
let ``A GraphQL error of an exception declaring another message for clients reaches a WebSocket client with that message when masking is disabled`` () : Task = task {
    // Open a connection that masks nothing
    let session = startConnection withoutMasking
    use _ = session.Scope
    do! initialize session

    // Run a query with a field that fails with such an exception
    subscribe session "1" """{ hero(id: "1000") { name divergentFailure } }"""
    let! messages = receiveUntilTerminal session "1"

    // The client gets the message meant for it, and not that of the exception
    Assert.DoesNotContain (TestSchema.SecretDetail, rawPayloadOf messages.Head)
    errorsOf (payloadOf messages.Head)
    |> single
    |> messageOf
    |> equals TestSchema.DivergentClientMessage

    // Close the connection
    do! closeFromClient session
}

[<Fact>]
let ``The unexpected exceptions sent unmasked in one message are logged once at the error level`` () : Task = task {
    // Open a connection that masks nothing. That changes what the client sees, not what the log keeps
    let logger = RecordingLogger ()
    let session = startConnectionLogging logger withoutMasking
    use _ = session.Scope
    do! initialize session

    // Run a query with 20 fields that fail unexpectedly
    subscribe session "1" (queryWithFailures 20)
    let! messages = receiveUntilTerminal session "1"

    // The client gets the message of every exception
    let errorMessages = errorsOf (payloadOf messages.Head) |> Seq.map messageOf
    Assert.Equal<string | null> (Seq.replicate 20 TestSchema.SecretDetail, errorMessages)

    // The log has one entry about all of them at the error level, and one about each at the debug level
    let struct (_, errorEntry) = logger |> entriesAbout "unmasked" LogLevel.Error |> single
    Assert.Contains ("Sending 20 unexpected error(s) to the client unmasked", errorEntry, StringComparison.Ordinal)
    logger |> entriesAbout "unmasked" LogLevel.Debug |> Seq.length |> equals 20

    // Close the connection
    do! closeFromClient session
}

[<Fact>]
let ``An unexpected exception of a deferred field reaches a WebSocket client as a generic error at its path in the incremental payload`` () : Task = task {
    // Open a connection
    let session = start ()
    use _ = session.Scope
    do! initialize session

    // Run a query whose field fails inside the deferred object, so its failure is delivered with the deferred payload; a
    // deferred field's own resolver runs before the field is deferred, putting its failure in the initial payload
    subscribe session "1" """{ hero(id: "1000") @defer { name unexpectedFailure } }"""
    let! messages = receiveUntilTerminal session "1"

    // The deferred payload tells where it failed, but not why
    let delivered =
        resultsOf messages
        |> Seq.vtryFind (hasProperty "incremental")
        |> ValueOption.defaultWith (fun () -> failwith $"Expected a payload with an incremental entry, but received:\n%s{describe messages}")
    Assert.DoesNotContain (TestSchema.SecretDetail, delivered.GetRawText ())
    let error = errorsOf (delivered.GetProperty("incremental")[0]) |> single
    messageOf error |> equals ErrorMasking.UnexpectedErrorMessage
    pathOf error |> equals [ "hero"; "unexpectedFailure" ]

    // Close the connection
    do! closeFromClient session
}

[<Fact>]
let ``A GraphQL error a resolver raises on purpose keeps its message over WebSocket`` () : Task = task {
    // Open a connection
    let session = start ()
    use _ = session.Scope
    do! initialize session

    // Run a query with a field that reports an error on purpose
    subscribe session "1" """{ hero(id: "1000") { name deliberateFailure } }"""
    let! messages = receiveUntilTerminal session "1"

    // The client gets its message
    let error = errorsOf (payloadOf messages.Head) |> single
    messageOf error |> equals TestSchema.DeliberateFailureMessage
    pathOf error |> equals [ "hero"; "deliberateFailure" ]

    // Close the connection
    do! closeFromClient session
}

[<Fact>]
let ``A request error caused by an unexpected exception reaches a WebSocket client as a generic error`` () : Task = task {
    // Open a connection whose executor fails before it executes anything
    let session = startConnectionWith TestSchema.requestFailureExecutor id
    use _ = session.Scope
    do! initialize session

    // Run a query
    subscribe session "1" """{ hero(id: "1000") { name } }"""
    let! messages = receiveUntilTerminal session "1"

    // The only answer is an error that does not tell why
    let error = Assert.Single messages
    error.Type |> equals MessageTypes.Error
    Assert.DoesNotContain (TestSchema.SecretDetail, rawPayloadOf error)
    (payloadOf error).EnumerateArray ()
    |> single
    |> messageOf
    |> equals ErrorMasking.UnexpectedErrorMessage

    // Close the connection
    do! closeFromClient session
}

[<Fact>]
let ``The unexpected exceptions masked in one message are logged once at the error level`` () : Task = task {
    // Open a connection that logs
    let logger = RecordingLogger ()
    let session = startConnectionLogging logger id
    use _ = session.Scope
    do! initialize session

    // Run a query with 20 fields that fail unexpectedly
    subscribe session "1" (queryWithFailures 20)
    let! messages = receiveUntilTerminal session "1"
    errorsOf (payloadOf messages.Head) |> Seq.length |> equals 20

    // The log has one entry about all of them at the error level: a client controls how many errors a message holds, so an entry for each
    // would let it flood the log. Each one has an entry at the debug level only
    let struct (_, errorEntry) = logger |> entriesAbout "Masked" LogLevel.Error |> single
    Assert.Contains ("Masked 20 unexpected error(s)", errorEntry, StringComparison.Ordinal)
    logger |> entriesAbout "Masked" LogLevel.Debug |> Seq.length |> equals 20

    // Close the connection
    do! closeFromClient session
}

[<Fact>]
let ``A GraphQL error of an exception declaring another message for clients reaches a WebSocket client with that message`` () : Task = task {
    // Open a connection
    let session = start ()
    use _ = session.Scope
    do! initialize session

    // Run a query with a field that fails with such an exception
    subscribe session "1" """{ hero(id: "1000") { name divergentFailure } }"""
    let! messages = receiveUntilTerminal session "1"

    // The client gets the message meant for it, and not that of the exception
    Assert.DoesNotContain (TestSchema.SecretDetail, rawPayloadOf messages.Head)
    let error = errorsOf (payloadOf messages.Head) |> single
    messageOf error |> equals TestSchema.DivergentClientMessage
    pathOf error |> equals [ "hero"; "divergentFailure" ]

    // Close the connection
    do! closeFromClient session
}

[<Fact>]
let ``A GraphQL error thrown while an operation starts keeps its message over WebSocket`` () : Task = task {
    // Open a connection whose root value cannot be created
    let session =
        startConnection (fun options -> { options with RootFactory = fun _ -> raise (GQLMessageException "The root is closed") })
    use _ = session.Scope
    do! initialize session

    // Run a query
    subscribe session "1" """{ hero(id: "1000") { name } }"""
    let! messages = receiveUntilTerminal session "1"

    // The only answer is an error with the message of the exception
    let error = Assert.Single messages
    error.Type |> equals MessageTypes.Error
    (payloadOf error).EnumerateArray ()
    |> single
    |> messageOf
    |> equals "The root is closed"

    // Close the connection
    do! closeFromClient session
}

[<Fact>]
let ``A GraphQL error thrown while an operation starts ends only that operation when its extensions cannot be serialized`` () : Task = task {
    // Open a connection whose root value cannot be created for the first operation
    let mutable isFirst = true
    let failOnce (options : GraphQLOptions<Root>) = {
        options with
            RootFactory =
                fun context ->
                    if isFirst then
                        isFirst <- false
                        raise (GQLMessageException ("The root is closed", unserializableExtensions ()))
                    else
                        options.RootFactory context
    }
    let session = startConnection failOnce
    use _ = session.Scope
    do! initialize session

    // Run a query, which gets an error with the message of the exception
    subscribe session "1" """{ hero(id: "1000") { name } }"""
    let! messages = receiveUntilTerminal session "1"
    let error = Assert.Single messages
    error.Type |> equals MessageTypes.Error
    payloadOf error
    |> _.EnumerateArray()
    |> single
    |> messageOf
    |> equals "The root is closed"

    // Run another one over the same connection, which gets its result
    subscribe session "2" """{ hero(id: "1000") { name } }"""
    let! messages = receiveUntilTerminal session "2"
    Assert.Equal<string> ([| MessageTypes.Next; MessageTypes.Complete |], messages |> Seq.map _.Type)

    // Close the connection
    do! closeFromClient session
}

[<Fact>]
let ``An unexpected exception completing a deferred fragment reaches a WebSocket client as a generic error`` () : Task = task {
    // Open a connection
    let session = start ()
    use _ = session.Scope
    do! initialize session

    // Run a query whose deferred field is non-null, so its failure propagates up to the fragment, which completes with the error and no data
    subscribe session "1" """{ hero(id: "1000") { name ... @defer { unexpectedNonNullFailure } } }"""
    let! messages = receiveUntilTerminal session "1"

    // No message tells why it failed
    let received = describe messages
    Assert.DoesNotContain (TestSchema.SecretDetail, received)

    // The fragment completes with the generic error
    let completedErrors =
        resultsOf messages
        |> Seq.filter (hasProperty "completed")
        |> Seq.collect _.GetProperty("completed").EnumerateArray()
        |> Seq.filter (hasProperty "errors")
        |> Seq.collect errorsOf
        |> Seq.toArray
    match completedErrors with
    | [| error |] -> messageOf error |> equals ErrorMasking.UnexpectedErrorMessage
    | _ -> fail $"Expected a single error in the completed entries, but received:\n%s{received}"

    // Close the connection
    do! closeFromClient session
}

// The items of a streamed list are sent in the order of the list, so one that is resolved early waits for those before it. Its error
// is logged when it occurs, as it may never be sent

/// An executor with a list of two items: the first one is resolved once the gate opens, and the second one fails at once with an
/// unexpected exception
let private outOfOrderExecutor (gate : Task) =
    let resolveName (index : int) = async {
        if index = 0 then
            do! Async.AwaitTask gate
            return Some "first"
        else
            return raise (InvalidOperationException TestSchema.SecretDetail)
    }
    let itemType = Define.Object<int> ("Item", [ Define.AsyncField ("name", Nullable StringType, (fun _ index -> resolveName index)) ])
    Executor (Schema<Root> (Define.Object<Root> ("Query", [ Define.Field ("items", ListOf itemType, (fun _ _ -> [ 0; 1 ])) ])))

/// Waits until the exception of the second item is logged
let private waitForLoggedItem (logger : RecordingLogger) =
    let isLogged () = logger |> entriesAbout "items/1/name" LogLevel.Error |> Seq.isEmpty |> not
    isLogged |> waitUntil (fun () -> "The exception of the item was not logged while the item waits for the one before it")

[<Fact>]
let ``The unexpected exception of a streamed item is logged when the client leaves before the item can be sent`` () : Task = task {
    // Stream a list whose second item fails while its first one is still being resolved
    let logger = RecordingLogger ()
    let gate = TaskCompletionSource TaskCreationOptions.RunContinuationsAsynchronously
    let session = startConnectionLoggingWith logger (outOfOrderExecutor gate.Task) id
    use _ = session.Scope
    do! initialize session
    subscribe session "1" "{ items @stream { name } }"
    let! initial = receive session
    Assert.DoesNotContain ("incremental", rawPayloadOf initial, StringComparison.Ordinal)

    // The exception is logged without waiting for the first item
    do! waitForLoggedItem logger

    // The client completes the operation and leaves, and nothing is logged a second time
    session.Socket.EnqueueText """{"id":"1","type":"complete"}"""
    do! closeFromClient session
    logger |> entriesAbout "unexpected error" LogLevel.Error |> single |> ignore

    // Let the resolver of the first item end
    gate.SetResult ()
}

[<Fact>]
let ``The unexpected exception of a streamed item that is sent later is logged once`` () : Task = task {
    // Stream a list whose second item fails while its first one is still being resolved
    let logger = RecordingLogger ()
    let gate = TaskCompletionSource TaskCreationOptions.RunContinuationsAsynchronously
    let session = startConnectionLoggingWith logger (outOfOrderExecutor gate.Task) id
    use _ = session.Scope
    do! initialize session
    subscribe session "1" "{ items @stream { name } }"
    do! waitForLoggedItem logger

    // The first item is resolved, so both are sent, the second one with a generic error
    gate.SetResult ()
    let! messages = receiveUntilTerminal session "1"
    Assert.DoesNotContain (TestSchema.SecretDetail, describe messages)
    let error =
        resultsOf messages
        |> Seq.filter (hasProperty "incremental")
        |> Seq.collect _.GetProperty("incremental").EnumerateArray()
        |> Seq.filter (hasProperty "errors")
        |> Seq.collect errorsOf
        |> single
    messageOf error |> equals ErrorMasking.UnexpectedErrorMessage

    // Sending the item has logged nothing more
    logger |> entriesAbout "unexpected error" LogLevel.Error |> single |> ignore
    logger |> entriesAbout "unexpected error" LogLevel.Debug |> single |> ignore

    // Close the connection
    do! closeFromClient session
}

/// An execution error, an error of a request that is not executed, one next to the deferred parts of a result, and one in a deferred
/// field and in a deferred fragment
[<Theory>]
[<InlineData("""{ hero(id: "1000") { deliberateFailure } }""", TestSchema.DeliberateFailureMessage)>]
[<InlineData("{ unknown }", "unknown")>]
[<InlineData("""{ hero(id: "1000") { deliberateFailure ... @defer { name } } }""", TestSchema.DeliberateFailureMessage)>]
[<InlineData("""{ hero(id: "1000") @defer { deliberateFailure } }""", TestSchema.DeliberateFailureMessage)>]
[<InlineData("""{ hero(id: "1000") { name ... @defer { deliberateFailure } } }""", TestSchema.DeliberateFailureMessage)>]
let ``The message of a deliberate error is logged at the debug level`` (query : string, message : string) : Task = task {
    // Open a connection that logs
    let logger = RecordingLogger ()
    let session = startConnectionLogging logger id
    use _ = session.Scope
    do! initialize session

    // Run a query with an error that no unexpected exception has caused
    subscribe session "1" query
    let! messages = receiveUntilTerminal session "1"
    Assert.Contains (message, describe messages)

    // Its message is in the log, but a client cannot fill the log of a server in production with it
    let levels =
        logger.Entries
        |> Seq.filter (fun struct (level, entry) -> level > LogLevel.Trace && entry.Contains (message, StringComparison.Ordinal))
        |> Seq.map (fun struct (level, _) -> level)
    Assert.Equal<LogLevel> ([| LogLevel.Debug |], levels)

    // Close the connection
    do! closeFromClient session
}
