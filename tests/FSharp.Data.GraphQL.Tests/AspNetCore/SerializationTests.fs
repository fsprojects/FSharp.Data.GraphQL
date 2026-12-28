module FSharp.Data.GraphQL.Tests.AspNetCore.SerializationTests

open System
open System.Collections.Generic
open System.Text.Json
open System.Text.Json.Serialization
open Microsoft.Extensions.Logging
open Microsoft.Extensions.Logging.Abstractions

open Xunit

open FSharp.Data.GraphQL.Ast
open FSharp.Data.GraphQL.Shared
open FSharp.Data.GraphQL.Server.AspNetCore.ErrorMasking
open FSharp.Data.GraphQL.Server.AspNetCore.ObservableErrorHandling
open FSharp.Data.GraphQL.Shared.WebSockets

[<Fact>]
let ``Deserializes ConnectionInit correctly`` () =

    let input = "{\"type\":\"connection_init\"}"

    let result = JsonSerializer.Deserialize<ClientMessage>(input, serializerOptions)

    match result with
    | ConnectionInit ValueNone -> () // <-- expected
    | other -> Assert.Fail ($"unexpected actual value: '%A{other}'")

[<Fact>]
let ``Deserializes ConnectionInit with payload correctly`` () =

    let input = "{\"type\":\"connection_init\", \"payload\":\"hello\"}"

    let result = JsonSerializer.Deserialize<ClientMessage>(input, serializerOptions)

    match result with
    | ConnectionInit _ -> () // <-- expected
    | other -> Assert.Fail ($"unexpected actual value: '%A{other}'")

[<Fact>]
let ``Deserializes ClientPing correctly`` () =

    let input = "{\"type\":\"ping\"}"

    let result = JsonSerializer.Deserialize<ClientMessage>(input, serializerOptions)

    match result with
    | ClientPing ValueNone -> () // <-- expected
    | other -> Assert.Fail ($"unexpected actual value '%A{other}'")

[<Fact>]
let ``Deserializes ClientPing with payload correctly`` () =

    let input = "{\"type\":\"ping\", \"payload\":\"ping!\"}"

    let result = JsonSerializer.Deserialize<ClientMessage>(input, serializerOptions)

    match result with
    | ClientPing _ -> () // <-- expected
    | other -> Assert.Fail ($"unexpected actual value '%A{other}'")

[<Fact>]
let ``Deserializes ClientPong correctly`` () =

    let input = "{\"type\":\"pong\"}"

    let result = JsonSerializer.Deserialize<ClientMessage>(input, serializerOptions)

    match result with
    | ClientPong ValueNone -> () // <-- expected
    | other -> Assert.Fail ($"unexpected actual value: '%A{other}'")

[<Fact>]
let ``Deserializes ClientPong with payload correctly`` () =

    let input = "{\"type\":\"pong\", \"payload\": \"pong!\"}"

    let result = JsonSerializer.Deserialize<ClientMessage>(input, serializerOptions)

    match result with
    | ClientPong _ -> () // <-- expected
    | other -> Assert.Fail ($"unexpected actual value: '%A{other}'")

[<Fact>]
let ``Deserializes ClientComplete correctly`` () =

    let input = "{\"id\": \"65fca2b5-f149-4a70-a055-5123dea4628f\", \"type\":\"complete\"}"

    let result = JsonSerializer.Deserialize<ClientMessage>(input, serializerOptions)

    match result with
    | ClientComplete id -> Assert.Equal ("65fca2b5-f149-4a70-a055-5123dea4628f", id)
    | other -> Assert.Fail ($"unexpected actual value: '%A{other}'")

[<Fact>]
let ``Deserializes client subscription correctly`` () =

    let input =
        """{
            "id": "b5d4d2ff-d262-4882-a7b9-d6aec5e4faa6",
            "type": "subscribe",
            "payload" : {
                "query": "subscription { watchMoon(id: \"1\") { id name isMoon } }"
            }
           }
        """

    let result = JsonSerializer.Deserialize<ClientMessage>(input, serializerOptions)

    match result with
    | Subscribe (id, payload) ->
        Assert.Equal ("b5d4d2ff-d262-4882-a7b9-d6aec5e4faa6", id)
        Assert.Equal ("subscription { watchMoon(id: \"1\") { id name isMoon } }", payload.Query)
        Assert.Equal (Skip, payload.OperationName)
        Assert.Equal (Skip, payload.Variables)
        Assert.Equal (Skip, payload.Extensions)
    | other -> Assert.Fail ($"unexpected actual value: '%A{other}'")

[<Fact>]
let ``Deserializes the extensions of a client subscription`` () =
    let input =
        """{
            "id": "1",
            "type": "subscribe",
            "payload" : {
                "query": "subscription { watchMoon(id: \"1\") { id } }",
                "extensions": { "tracing": true }
            }
           }
        """

    let result = JsonSerializer.Deserialize<ClientMessage>(input, serializerOptions)

    match result with
    | Subscribe (_, { Extensions = Include extensions }) ->
        let extension = Assert.Single extensions
        Assert.Equal ("tracing", extension.Key)
        Assert.True (extension.Value.GetBoolean ())
    | other -> Assert.Fail ($"unexpected actual value: '%A{other}'")

open FSharp.Data.GraphQL

let private serializePayload (payload : SubscriptionExecutionResult) =
    let message : RawServerMessage = {
        Id = ValueSome "1"
        Type = MessageTypes.Next
        Payload = ValueSome (ExecutionResult payload)
    }
    JsonSerializer.Serialize (message, serializerOptions)

let private hasProperty (name : string) (element : JsonElement) =
    let mutable ignored = Unchecked.defaultof<JsonElement>
    element.TryGetProperty (name, &ignored)

[<Fact>]
let ``Serializes initial incremental payload with pending and hasNext, and no errors when there are none`` () =
    let pending = [ { Id = "0"; Path = [ box "numbers" ]; Label = Skip } ]
    let json =
        serializePayload (SubscriptionExecutionResult.CreateInitial (NameValueLookup.ofList [ "numbers", upcast [] ], [], pending))
    use document = JsonDocument.Parse json
    let payload = document.RootElement.GetProperty "payload"
    Assert.True (payload.GetProperty("hasNext").GetBoolean(), $"Expected hasNext to be true in {json}")
    let pendingElement = payload.GetProperty "pending"
    Assert.Equal ("0", pendingElement[0].GetProperty("id").GetString())
    Assert.Equal (
        "numbers",
        pendingElement[0].GetProperty("path").EnumerateArray()
        |> Seq.head
        |> fun element -> element.GetString ()
    )
    // The GraphQL response format requires errors to be absent when there are none
    Assert.False (hasProperty "errors" payload, $"Expected no errors property in the initial payload in {json}")

[<Fact>]
let ``Serializes initial incremental payload without pending when no field is announced yet`` () =
    let json =
        serializePayload (SubscriptionExecutionResult.CreateInitial (NameValueLookup.ofList [ "numbers", upcast [] ], [], []))
    use document = JsonDocument.Parse json
    let payload = document.RootElement.GetProperty "payload"
    Assert.False (hasProperty "pending" payload, $"Expected no pending in {json}")

[<Fact>]
let ``Serializes a subsequent payload with an incremental entry's items, and no top-level data or errors`` () =
    let incremental = [ { Id = "0"; SubPath = Skip; Data = Skip; Items = Include [| box 1 |]; Errors = Skip } ]
    let json = serializePayload (SubscriptionExecutionResult.CreateSubsequent ([], incremental, [], true))
    use document = JsonDocument.Parse json
    let payload = document.RootElement.GetProperty "payload"
    let entry = payload.GetProperty("incremental")[0]
    Assert.Equal ("0", entry.GetProperty("id").GetString())
    Assert.Equal (
        1,
        entry.GetProperty("items").EnumerateArray()
        |> Seq.head
        |> fun element -> element.GetInt32 ()
    )
    Assert.False (hasProperty "data" entry, $"Expected no data on an item entry in {json}")
    Assert.True (payload.GetProperty("hasNext").GetBoolean(), $"Expected hasNext to be true in {json}")
    Assert.False (hasProperty "data" payload, $"Expected no top-level data in {json}")
    Assert.False (hasProperty "errors" payload, $"Expected no top-level errors in {json}")

[<Fact>]
let ``Serializes a subsequent payload's newly announced pending alongside its incremental entry`` () =
    let pending = [ { Id = "1"; Path = [ box "testData"; box "a" ]; Label = Skip } ]
    let incremental = [ { Id = "1"; SubPath = Skip; Data = Include (ValueSome (box "value")); Items = Skip; Errors = Skip } ]
    let json =
        serializePayload (SubscriptionExecutionResult.CreateSubsequent (pending, incremental, [], true))
    use document = JsonDocument.Parse json
    let payload = document.RootElement.GetProperty "payload"
    let pendingEntry = payload.GetProperty("pending")[0]
    let incrementalEntry = payload.GetProperty("incremental")[0]
    Assert.Equal ("1", pendingEntry.GetProperty("id").GetString())
    Assert.Equal ("value", incrementalEntry.GetProperty("data").GetString())

[<Fact>]
let ``Serializes a pending label when present`` () =
    let pending = [ { Id = "1"; Path = [ box "testData"; box "a" ]; Label = Include "hero" } ]
    let incremental = [ { Id = "1"; SubPath = Skip; Data = Include (ValueSome (box "value")); Items = Skip; Errors = Skip } ]
    let json =
        serializePayload (SubscriptionExecutionResult.CreateSubsequent (pending, incremental, [], true))
    use document = JsonDocument.Parse json
    let payload = document.RootElement.GetProperty "payload"
    let pendingEntry = payload.GetProperty("pending")[0]
    Assert.Equal ("hero", pendingEntry.GetProperty("label").GetString())

[<Fact>]
let ``Serializes a subsequent payload's completed entry with its errors`` () =
    let completed = [
        {
            Id = "0"
            Errors = Include [ GQLProblemDetails.CreateWithKind ("Boom", Execution, [ box "items" ]) ]
        }
    ]
    let json = serializePayload (SubscriptionExecutionResult.CreateSubsequent ([], [], completed, true))
    use document = JsonDocument.Parse json
    let payload = document.RootElement.GetProperty "payload"
    let entry = payload.GetProperty("completed")[0]
    let errorEntry = entry.GetProperty("errors")[0]
    Assert.Equal ("0", entry.GetProperty("id").GetString())
    Assert.Equal ("Boom", errorEntry.GetProperty("message").GetString())

[<Fact>]
let ``Serializes a subsequent payload's completed entry without errors when completion succeeded`` () =
    let completed = [ { Id = "0"; Errors = Skip } ]
    let json = serializePayload (SubscriptionExecutionResult.CreateSubsequent ([], [], completed, true))
    use document = JsonDocument.Parse json
    let payload = document.RootElement.GetProperty "payload"
    let entry = payload.GetProperty("completed")[0]
    Assert.Equal ("0", entry.GetProperty("id").GetString())
    Assert.False (hasProperty "errors" entry, $"Expected no completed errors in {json}")

[<Fact>]
let ``Serializes the final subsequent payload with hasNext false and no other entries`` () =
    let json = serializePayload (SubscriptionExecutionResult.CreateSubsequent ([], [], [], false))
    use document = JsonDocument.Parse json
    let payload = document.RootElement.GetProperty "payload"
    Assert.False (payload.GetProperty("hasNext").GetBoolean(), $"Expected hasNext to be false in {json}")
    Assert.False (hasProperty "pending" payload, $"Expected no pending in {json}")
    Assert.False (hasProperty "incremental" payload, $"Expected no incremental in {json}")
    Assert.False (hasProperty "completed" payload, $"Expected no completed in {json}")

[<Fact>]
let ``Serializes complete payload without pending, incremental, completed or hasNext`` () =
    let json =
        serializePayload (SubscriptionExecutionResult.Create (ValueSome (NameValueLookup.ofList [ "name", upcast "R2-D2" ]), []))
    use document = JsonDocument.Parse json
    let payload = document.RootElement.GetProperty "payload"
    Assert.Equal ("R2-D2", payload.GetProperty("data").GetProperty("name").GetString())
    Assert.False (hasProperty "pending" payload, $"Expected no pending in {json}")
    Assert.False (hasProperty "hasNext" payload, $"Expected no hasNext in {json}")

[<Fact>]
let ``Serializes a complete payload whose data is ValueNone as data null`` () =
    let json =
        serializePayload (SubscriptionExecutionResult.Create (ValueNone, [ GQLProblemDetails.CreateWithKind ("Boom", Execution, [ box "numbers" ]) ]))
    use document = JsonDocument.Parse json
    let payload = document.RootElement.GetProperty "payload"
    Assert.Equal (JsonValueKind.Null, payload.GetProperty("data").ValueKind)
    Assert.Equal ("Boom", (payload.GetProperty "errors").Item(0).GetProperty("message").GetString())

[<Fact>]
let ``Serializes errors payload without top-level data`` () =
    let json =
        serializePayload (SubscriptionExecutionResult.CreateErrors [ GQLProblemDetails.CreateWithKind ("Boom", Execution, [ box "numbers" ]) ])
    use document = JsonDocument.Parse json
    let payload = document.RootElement.GetProperty "payload"
    Assert.False (hasProperty "data" payload, $"Expected no top-level data in {json}")
    Assert.Equal ("Boom", (payload.GetProperty "errors").Item(0).GetProperty("message").GetString())

[<Fact>]
let ``Serializes a pending path with list indices as JSON numbers`` () =
    let pending = [ { Id = "0"; Path = [ box "items"; box 0; box "children" ]; Label = Skip } ]
    let json = serializePayload (SubscriptionExecutionResult.CreateSubsequent (pending, [], [], true))
    use document = JsonDocument.Parse json
    let payload = document.RootElement.GetProperty "payload"
    let pendingEntry = payload.GetProperty("pending")[0]
    let path = pendingEntry.GetProperty("path").EnumerateArray() |> Seq.toList
    Assert.Equal (3, path.Length)
    Assert.Equal ("items", path[0].GetString())
    Assert.Equal (JsonValueKind.Number, path[1].ValueKind)
    Assert.Equal (0, path[1].GetInt32())
    Assert.Equal ("children", path[2].GetString())

[<Fact>]
let ``Serializes an incremental entry's subPath when present`` () =
    let incremental = [
        {
            Id = "0"
            SubPath = Include [ box "a" ]
            Data = Include (ValueSome (box (NameValueLookup.ofList [ "b", upcast "x" ])))
            Items = Skip
            Errors = Skip
        }
    ]
    let json = serializePayload (SubscriptionExecutionResult.CreateSubsequent ([], incremental, [], true))
    use document = JsonDocument.Parse json
    let payload = document.RootElement.GetProperty "payload"
    let entry = payload.GetProperty("incremental")[0]
    Assert.True (hasProperty "subPath" entry, $"Expected subPath on the incremental entry in {json}")
    let subPath = entry.GetProperty("subPath")[0]
    Assert.Equal ("a", subPath.GetString())

[<Fact>]
let ``Serializes an error message with its problem details as the payload`` () =
    // Regression test: RawServerMessageConverter used to write the ErrorMessages payload without a preceding
    // WritePropertyName ("payload"), which Utf8JsonWriter rejects, so every "error" message failed to serialize
    let message : RawServerMessage = {
        Id = ValueSome "1"
        Type = MessageTypes.Error
        Payload = ValueSome (ErrorMessages [ GQLProblemDetails.Create "Boom" ])
    }
    let json = JsonSerializer.Serialize (message, serializerOptions)
    use document = JsonDocument.Parse json
    let root = document.RootElement
    Assert.Equal ("error", root.GetProperty("type").GetString())
    Assert.Equal ("1", root.GetProperty("id").GetString())
    let payload = root.GetProperty "payload"
    Assert.Equal (JsonValueKind.Array, payload.ValueKind)
    Assert.Equal ("Boom", payload[0].GetProperty("message").GetString())

[<Fact>]
let ``Serializes a pong message with its payload`` () =
    // Regression test: the same missing WritePropertyName ("payload") affected a pong carrying a custom response
    use responseDocument = JsonDocument.Parse "\"pong!\""
    let message : RawServerMessage = {
        Id = ValueNone
        Type = MessageTypes.Pong
        Payload = ValueSome (CustomResponse responseDocument)
    }
    let json = JsonSerializer.Serialize (message, serializerOptions)
    use document = JsonDocument.Parse json
    let root = document.RootElement
    Assert.Equal ("pong", root.GetProperty("type").GetString())
    Assert.Equal ("pong!", root.GetProperty("payload").GetString())

[<Fact>]
let ``Observable error details sanitize non-GraphQL exception messages`` () =
    let actual = problemDetailsOfObservableError true (Exception "sensitive backend failure")
    let error = Assert.Single actual
    Assert.Equal (UnexpectedObservableErrorMessage, error.Message)

[<Fact>]
let ``Observable error details keep non-GraphQL exception messages when masking is disabled`` () =
    let actual = problemDetailsOfObservableError false (Exception "backend failure shown in development")
    let error = Assert.Single actual
    Assert.Equal ("backend failure shown in development", error.Message)

[<Fact>]
let ``Observable error details preserve GraphQL-facing messages inside aggregates`` () =
    let actual =
        AggregateException [| Exception "sensitive backend failure"; GQLMessageException "Visible to client" |]
        |> problemDetailsOfObservableError true
        |> List.map _.Message

    Assert.Contains (UnexpectedObservableErrorMessage, actual)
    Assert.Contains ("Visible to client", actual)
    Assert.DoesNotContain ("sensitive backend failure", actual)

[<Fact>]
let ``Observable error details fall back to the generic message for empty aggregates`` () =
    let actual = problemDetailsOfObservableError true (AggregateException ())
    let error = Assert.Single actual
    Assert.Equal (UnexpectedObservableErrorMessage, error.Message)

[<Fact>]
let ``Observable error details keep the message of an empty aggregate when masking is disabled`` () =
    let actual = problemDetailsOfObservableError false (AggregateException "backend failure shown in development")
    let error = Assert.Single actual
    Assert.Equal ("backend failure shown in development", error.Message)

[<Fact>]
let ``Observable error details report the nested aggregates that are empty or declare a message themselves`` () =
    let failure =
        AggregateException (
            GQLMessageException "Visible to client",
            AggregateException "empty aggregate",
            AggregateException (DeclaredAggregateException ("Declared for client", InvalidOperationException "sensitive backend failure"))
        )
    let messages maskUnexpectedErrors =
        problemDetailsOfObservableError maskUnexpectedErrors failure
        |> Seq.map _.Message

    Assert.Equal<string> ([| "Visible to client"; UnexpectedObservableErrorMessage; "Declared for client" |], messages true)
    Assert.Equal<string> ([| "Visible to client"; "empty aggregate"; "Declared for client" |], messages false)

[<Fact>]
let ``Observable error details do not duplicate repeated aggregate errors`` () =
    let actual =
        AggregateException [|
            GQLMessageException ("Visible to client", Dictionary<string, obj>(dict [ "a", box 1; "b", box 2 ])) :> exn
            GQLMessageException ("Visible to client", Dictionary<string, obj>(dict [ "b", box 2; "a", box 1 ])) :> exn
        |]
        |> problemDetailsOfObservableError true

    let error = Assert.Single actual
    Assert.Equal ("Visible to client", error.Message)

[<Fact>]
let ``Masking replaces the message of an error caused by a backend exception and keeps its path, locations and kind only`` () =
    let original : GQLProblemDetails = {
        Message = "sensitive backend failure"
        Exception = ValueSome (InvalidOperationException "sensitive backend failure")
        Path = Include [ box "hero"; box "secret" ]
        Locations = Include [ { Line = 1; Column = 3 } ]
        Extensions = Include (readOnlyDict [ CustomErrorFields.Kind, box ErrorKind.Execution; "connectionString", box "Password=secret" ])
    }

    let masked = maskProblemDetails true NullLogger.Instance original

    Assert.Equal (UnexpectedErrorMessage, masked.Message)
    Assert.Equal (original.Path, masked.Path)
    Assert.Equal (original.Locations, masked.Locations)
    Assert.True (masked.Exception.IsValueNone, "A masked error must not carry the exception it masks")
    let extensions = masked.Extensions |> Skippable.toValueOption |> wantValueSome
    Assert.Equal (box ErrorKind.Execution, extensions[CustomErrorFields.Kind])
    // A masked error keeps only the kind extension
    Assert.DoesNotContain ("connectionString", extensions.Keys)

[<Fact>]
let ``Masking disabled keeps the message of an error caused by a backend exception and logs its exception once`` () =
    let backendFailure = InvalidOperationException "sensitive backend failure"
    let original : GQLProblemDetails = {
        Message = "sensitive backend failure"
        Exception = ValueSome backendFailure
        Path = Include [ box "hero"; box "secret" ]
        Locations = Include [ { Line = 1; Column = 3 } ]
        Extensions = Include (readOnlyDict [ CustomErrorFields.Kind, box ErrorKind.Execution; "connectionString", box "Password=secret" ])
    }
    let logger = RecordingLogger ()

    let kept = maskProblemDetails false logger original

    Assert.Equal ({ original with Exception = ValueNone }, kept)
    Assert.True (kept.Exception.IsValueNone, "An error whose exception is logged must not carry it into a second pass")
    let entries = logger.Entries |> Seq.toArray
    let struct (_, errorEntry) = entries |> Array.filter (fun struct (level, _) -> level = LogLevel.Error) |> Assert.Single
    Assert.Contains ("Sending 1 unexpected error(s) to the client unmasked", errorEntry, StringComparison.Ordinal)
    let struct (_, loggedException) = logger.Exceptions |> Seq.filter (fun struct (level, _) -> level = LogLevel.Error) |> Assert.Single
    Assert.Same (backendFailure, loggedException)
    Assert.DoesNotContain (entries, fun struct (_, entry) -> entry.Contains ("Masked", StringComparison.Ordinal))

[<Fact>]
let ``Masking keeps an error caused by a GraphQL-facing exception`` () =
    let expected = GQLProblemDetails.OfError (GQLMessageException "Visible to client")
    let actual = maskProblemDetails true NullLogger.Instance expected
    Assert.Equal (expected, actual)

/// An error reported by the message of its exception, as the default ParseError of a schema reports it
let private reportedByExceptionMessage (ex : exn) = GQLProblemDetails.Create (ex.Message, ex)

[<Fact>]
let ``Masking reports a GraphQL exception by the message it declares for clients`` () =
    let original = reportedByExceptionMessage (DivergentGraphQLException ("Visible to client", "sensitive backend failure"))
    let masked = maskProblemDetails true NullLogger.Instance original
    Assert.Equal ("Visible to client", masked.Message)

[<Fact>]
let ``Masking disabled applies the message that an exception declares for clients`` () =
    let original = reportedByExceptionMessage (DivergentGraphQLException ("Visible to client", "sensitive backend failure"))
    let kept = maskProblemDetails false NullLogger.Instance original
    Assert.Equal ("Visible to client", kept.Message)

[<Fact>]
let ``Masking reports an aggregate by the messages of its exceptions only when every one of them is GraphQL-facing`` () =
    let masked (innerExceptions : exn list) =
        let original = reportedByExceptionMessage (AggregateException ("sensitive wrapper", innerExceptions))
        (maskProblemDetails true NullLogger.Instance original).Message

    Assert.Equal ("Visible to client", masked [ GQLMessageException "Visible to client" ])
    Assert.Equal (
        "Visible to client; Visible too",
        masked [
            DivergentGraphQLException ("Visible to client", "sensitive backend failure")
            AggregateException ("sensitive nested wrapper", GQLMessageException "Visible too", GQLMessageException "Visible to client")
        ]
    )
    Assert.Equal (UnexpectedErrorMessage, masked [ GQLMessageException "Visible to client"; InvalidOperationException "sensitive backend failure" ])
    // A nested aggregate without exceptions says as little about its reason as the one that holds it
    Assert.Equal (UnexpectedErrorMessage, masked [ GQLMessageException "Visible to client"; AggregateException "sensitive empty wrapper" ])
    Assert.Equal (
        "Visible to client; Declared for client",
        masked [
            GQLMessageException "Visible to client"
            DeclaredAggregateException ("Declared for client", InvalidOperationException "sensitive backend failure")
        ]
    )

[<Fact>]
let ``The declared message of a failed subscription source survives masking together with the exception that caused it`` () =
    let failure = CausedGraphQLError ("Visible to client", InvalidOperationException "sensitive backend failure")
    for reported in [| failure :> exn; AggregateException failure |] do
        let errors = reported |> problemDetailsOfObservableError true |> maskErrors true NullLogger.Instance
        let error = Assert.Single errors
        Assert.Equal ("Visible to client", error.Message)
