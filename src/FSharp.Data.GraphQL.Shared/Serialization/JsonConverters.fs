namespace FSharp.Data.GraphQL.Shared

open System
open System.Text.Json
open System.Text.Json.Serialization

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Shared
open FSharp.Data.GraphQL.Shared.WebSockets

/// <summary>Reads a <see cref="ClientMessage"/> of the <c>graphql-transport-ws</c> protocol.</summary>
[<Sealed>]
type ClientMessageConverter
    /// <param name="limits">The largest sizes of the members of a request, or none to read a request of any size.</param>
    internal (limits : RequestLimits voption) =
    inherit JsonConverter<ClientMessage> ()

    let raiseInvalidMsg explanation = raise <| InvalidWebsocketMessageException explanation

    /// From the spec: "Receiving a message of a type or format which is not specified in this document will result in an immediate socket closure with the event 4400: &lt;error-message&gt;.
    /// The &lt;error-message&gt; can be vaguely descriptive on why the received message is invalid."
    let invalidMsg (explanation : string) = InvalidMessage (4400, explanation) |> Result.Error

    let errMsgToStr (struct (docId : int, graphQLErrorMsgs : GQLProblemDetails list)) =
        String.Join ("\n", graphQLErrorMsgs |> Seq.map (fun err -> err.Message))

    let unpackRopResult ropResult =
        match ropResult with
        | Ok x -> x
        | Result.Error (InvalidMessage (_, explanation : string)) -> raiseInvalidMsg explanation

    let getOptionalString (reader : byref<Utf8JsonReader>) =
        if reader.TokenType.Equals (JsonTokenType.Null) then
            ValueNone
        else
            ValueSome (reader.GetString ())

    let readPropertyValueAsAString (propertyName : string) (reader : byref<Utf8JsonReader>) =
        if reader.Read () then
            getOptionalString (&reader)
        else
            raiseInvalidMsg
            <| $"Was expecting a value for property \"%s{propertyName}\""

    let requireId (raw : RawMessage) : Result<string, ClientMessageProtocolFailure> =
        match raw.Id with
        | ValueSome s -> Ok s
        | ValueNone ->
            invalidMsg
            <| $"Property \"{MessageMembers.Id}\" is required for this message but was not present."

    let requireSubscribePayload
        (serializerOptions : JsonSerializerOptions)
        (payload : JsonDocument voption)
        : Result<GQLRequestContent, ClientMessageProtocolFailure> =
        match payload with
        | ValueNone ->
            invalidMsg
            <| "Payload is required for this message, but none was present."
        | ValueSome p ->
            try
                JsonSerializer.Deserialize<GQLRequestContent>(p, serializerOptions) |> Ok
            with
            | :? JsonException as ex ->
                invalidMsg
                <| $"Invalid payload received: {ex.Message}."

    /// Reads the message. A request with an oversized member is left out of it, and the member is returned instead
    let readRawMessage (reader : byref<Utf8JsonReader>, options : JsonSerializerOptions) : struct (RawMessage * OversizedMember voption) =
        if not (reader.TokenType.Equals (JsonTokenType.StartObject)) then
            raise (new JsonException ($"reader's first token was not \"%A{JsonTokenType.StartObject}\", but \"%A{reader.TokenType}\""))
        else
            let mutable id : string voption = ValueNone
            let mutable theType : string voption = ValueNone
            // The payload is parsed once the type of the message is known, which can come after it: a request that is over a limit
            // is not parsed at all
            let mutable payloadReader = reader
            let mutable payloadSize = 0L
            while reader.Read ()
                  && (not (reader.TokenType.Equals (JsonTokenType.EndObject))) do
                match reader.GetString () with
                | MessageMembers.Id -> id <- readPropertyValueAsAString MessageMembers.Id &reader
                | MessageMembers.Type -> theType <- readPropertyValueAsAString MessageMembers.Type &reader
                | MessageMembers.Payload ->
                    reader.Read () |> ignore
                    payloadReader <- reader
                    JsonReader.skipValue &reader
                    payloadSize <- reader.BytesConsumed - payloadReader.TokenStartIndex
                | other -> raiseInvalidMsg <| $"Unknown property \"%s{other}\""

            match theType with
            | ValueNone -> raiseInvalidMsg $"Property \"{MessageMembers.Type}\" is missing"
            | ValueSome msgType ->
                let oversized =
                    match limits with
                    | ValueSome limits when msgType = MessageTypes.Subscribe ->
                        limits.TryFindOversized (payloadReader, payloadSize, options)
                    | _ -> ValueNone
                let payload =
                    if payloadSize > 0L && oversized.IsNone then
                        ValueSome (JsonDocument.ParseValue &payloadReader)
                    else
                        ValueNone
                struct ({ Id = id; Type = msgType; Payload = payload }, oversized)

    /// Reads messages with requests of any size
    new () = ClientMessageConverter ValueNone

    override __.Read (reader : byref<Utf8JsonReader>, typeToConvert : Type, options : JsonSerializerOptions) : ClientMessage =
        let struct (raw, oversized) = readRawMessage (&reader, options)
        match raw.Type with
        | MessageTypes.ConnectionInit -> ConnectionInit raw.Payload
        | MessageTypes.Ping -> ClientPing raw.Payload
        | MessageTypes.Pong -> ClientPong raw.Payload
        | MessageTypes.Complete ->
            raw
            |> requireId
            |> Result.map ClientComplete
            |> unpackRopResult
        | MessageTypes.Subscribe ->
            raw
            |> requireId
            |> Result.bind (fun id ->
                match oversized with
                | ValueSome oversized -> Ok (RejectedSubscribe (id, GQLProblemDetails.Create oversized.Message))
                | ValueNone ->
                    raw.Payload
                    |> requireSubscribePayload options
                    |> Result.map (fun payload -> Subscribe (id, payload))
            )
            |> unpackRopResult
        | other ->
            raiseInvalidMsg
            <| $"Invalid type \"%s{other}\" specified by client."


    override __.Write (writer : Utf8JsonWriter, value : ClientMessage, options : JsonSerializerOptions) =
        raise (NotSupportedException "Serializing a WebSocketClientMessage is not supported (yet(?))")

[<Sealed>]
type RawServerMessageConverter () =
    inherit JsonConverter<RawServerMessage> ()

    override __.Read (reader : byref<Utf8JsonReader>, typeToConvert : Type, options : JsonSerializerOptions) : RawServerMessage =
        raise (NotSupportedException "deserializing a RawServerMessage is not supported (yet(?))")

    override __.Write (writer : Utf8JsonWriter, value : RawServerMessage, options : JsonSerializerOptions) =
        writer.WriteStartObject ()
        writer.WriteString (MessageMembers.Type, value.Type)
        match value.Id with
        | ValueNone -> ()
        | ValueSome id -> writer.WriteString (MessageMembers.Id, id)

        match value.Payload with
        | ValueNone -> ()
        | ValueSome serverRawPayload ->
            match serverRawPayload with
            | ExecutionResult output ->
                writer.WritePropertyName MessageMembers.Payload
                JsonSerializer.Serialize (writer, output, options)
            | ErrorMessages msgs ->
                writer.WritePropertyName MessageMembers.Payload
                JsonSerializer.Serialize (writer, msgs, options)
            | CustomResponse jsonDocument ->
                writer.WritePropertyName MessageMembers.Payload
                jsonDocument.WriteTo (writer)

        writer.WriteEndObject ()
