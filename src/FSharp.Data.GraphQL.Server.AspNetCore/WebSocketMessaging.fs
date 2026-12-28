namespace FSharp.Data.GraphQL.Server.AspNetCore

open System
open System.Collections.Immutable
open System.Net.WebSockets
open System.Runtime.InteropServices
open System.Text.Json

open FSharp.Data.GraphQL.Shared.WebSockets

/// A message for the sender loop of a connection, the only writer of its socket.
type internal OutboundMessage =
    /// The JSON of a protocol message to send, and the room it takes in the queue, disposed once the message is sent or dropped.
    | Send of json : ImmutableArray<byte> * room : IDisposable
    /// Close the socket with the given status; every message queued before it is sent first, every one after it is dropped.
    | Close of status : WebSocketCloseStatus * description : string

/// An event for the control loop of a connection, the only owner of its subscription registry.
type internal ConnectionEvent =
    /// <summary>
    /// The client sent a message, as its JSON: the control loop deserializes it into a <see cref="ClientMessage"/>, so that
    /// a message waiting for it holds no more memory than its bytes.
    /// </summary>
    | MessageReceived of json : ImmutableArray<byte>
    /// The client sent something that is not a valid protocol message.
    | ProtocolFailure of code : int * explanation : string
    /// A subscription worker ended, whether by completing, failing, or being cancelled.
    | SubscriptionEnded of id : SubscriptionId * generation : int

/// Serialization of protocol messages sent to the client.
module internal ServerMessageSerialization =

    /// The JSON of a server message in the graphql-transport-ws wire format, as the UTF-8 bytes that are sent.
    let serializeServerMessage (jsonSerializerOptions : JsonSerializerOptions) (serverMessage : ServerMessage) : ImmutableArray<byte> =
        let raw =
            match serverMessage with
            | ConnectionAck p -> { Id = ValueNone; Type = MessageTypes.ConnectionAck; Payload = p |> ValueOption.map CustomResponse }
            | ServerPing -> { Id = ValueNone; Type = MessageTypes.Ping; Payload = ValueNone }
            | ServerPong p -> { Id = ValueNone; Type = MessageTypes.Pong; Payload = p |> ValueOption.map CustomResponse }
            | Next (id, payload) -> {
                Id = ValueSome id
                Type = MessageTypes.Next
                Payload = ValueSome <| ExecutionResult payload
              }
            | Complete id -> { Id = ValueSome id; Type = MessageTypes.Complete; Payload = ValueNone }
            | ServerError (id, errMessages) -> {
                Id = ValueSome id
                Type = MessageTypes.Error
                Payload = ValueSome <| ErrorMessages errMessages
              }
        // Wraps the new array instead of copying it: nothing else refers to it
        ImmutableCollectionsMarshal.AsImmutableArray (JsonSerializer.SerializeToUtf8Bytes (raw, jsonSerializerOptions))

/// Patterns over a received client message, as the reader produces it.
module internal ClientMessagePatterns =

    let (|InvalidReceivedMessage|EmptyReceivedMessage|ReceivedClientMessage|) receivedMessage =
        match receivedMessage with
        | Error (InvalidMessage (code, explanation)) -> InvalidReceivedMessage (code, explanation)
        | Ok ValueNone -> EmptyReceivedMessage
        | Ok (ValueSome message) -> ReceivedClientMessage message

    let (|ConnectionInitReceived|SubscribeBeforeConnectionInit|InvalidConnectionInitMessage|UnexpectedConnectionInitMessage|) receivedMessage =
        match receivedMessage with
        | Ok (ValueSome (ConnectionInit payload)) -> ConnectionInitReceived payload
        | Ok (ValueSome (Subscribe _ | RejectedSubscribe _)) -> SubscribeBeforeConnectionInit
        | Error (InvalidMessage (code, explanation)) -> InvalidConnectionInitMessage (code, explanation)
        | _ -> UnexpectedConnectionInitMessage
