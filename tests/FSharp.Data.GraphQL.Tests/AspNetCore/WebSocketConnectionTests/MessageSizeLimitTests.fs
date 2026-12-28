module FSharp.Data.GraphQL.Tests.AspNetCore.WebSocketConnectionTests.MessageSizeLimitTests

open System
open System.Net.WebSockets
open System.Text
open System.Threading
open System.Threading.Tasks
open Microsoft.AspNetCore.Http
open Microsoft.Extensions.DependencyInjection
open Microsoft.Extensions.Hosting
open Microsoft.Extensions.Logging.Abstractions
open Microsoft.Extensions.Options
open Xunit

open FSharp.Data.GraphQL.Server.AspNetCore
open FSharp.Data.GraphQL.Shared
open FSharp.Data.GraphQL.Shared.WebSockets
open FSharp.Data.GraphQL.Tests.AspNetCore
open FSharp.Data.GraphQL.Tests.AspNetCore.WebSocketConnectionTests.Common

let private smallSizeLimit = 1024

[<Theory>]
[<InlineData 1>]
[<InlineData 0>]
let ``A message up to the maximum size is processed`` (bytesBelowLimit : int) : Task = task {
    // Open a connection with a small limit
    let session = startConnection (withSizeLimit smallSizeLimit)
    use _ = session.Scope
    do! initialize session

    // Send a message of exactly the limit, or one byte less
    let ping = paddedMessage MessageTypes.Ping (smallSizeLimit - bytesBelowLimit)
    Encoding.UTF8.GetByteCount ping |> equals (smallSizeLimit - bytesBelowLimit)
    session.Socket.EnqueueText ping

    // It is answered, and nothing of its payload is lost
    let! pong = receive session
    pong.Type |> equals MessageTypes.Pong
    let sentPing = deserializeMessage ping
    (wantValueSome pong.Payload).GetProperty("pad").GetString ()
    |> equals ((wantValueSome sentPing.Payload).GetProperty("pad").GetString ())

    // The connection is still in order
    do! closeFromClient session
    session.Socket.ServerCloseStatus |> equals (ValueSome WebSocketCloseStatus.NormalClosure)
}

[<Fact>]
let ``A message over the maximum size closes the connection with 1009 without being read in full`` () : Task = task {
    // Open a connection with a small limit
    let session = startConnection (withSizeLimit smallSizeLimit)
    use _ = session.Scope
    do! initialize session

    // Send a message many times over the limit
    let deliveredBefore = session.Socket.DeliveredBytes
    let size = 64 * 1024
    session.Socket.EnqueueText (paddedMessage MessageTypes.Ping size)

    // The server closes the connection
    do! waitForTask timeout "The connection did not end after a message over the size limit" session.Run
    do! session.Run
    session.Socket.ServerCloseStatus |> equals (ValueSome WebSocketCloseStatus.MessageTooBig)

    // It has not read the message in full
    let read = session.Socket.DeliveredBytes - deliveredBefore
    // The server stops reading one byte past the limit instead of reading the whole message
    Assert.InRange (read, 0L, int64 smallSizeLimit + 1L)

    // Nor has it answered the message
    match session.Socket.Sent.TryRead () with
    | true, answer -> fail $"The message over the size limit was answered with %s{answer}"
    | false, _ -> ()
}

[<Fact>]
let ``A message over the default maximum size of 4 MiB closes the connection with 1009 without being read in full`` () : Task = task {
    // Open a connection with the default limit
    let limit = 4 * 1024 * 1024
    let session = start ()
    use _ = session.Scope
    session.Options.WebsocketOptions.MaxReceiveMessageSize |> equals limit
    do! initialize session

    // Send a message over the limit
    let deliveredBefore = session.Socket.DeliveredBytes
    session.Socket.EnqueueText (paddedMessage MessageTypes.Ping (limit + 4096))

    // The server closes the connection
    do! waitForTask timeout "The connection did not end after a message over the size limit" session.Run
    do! session.Run
    session.Socket.ServerCloseStatus |> equals (ValueSome WebSocketCloseStatus.MessageTooBig)

    // It has not read the message in full
    let read = session.Socket.DeliveredBytes - deliveredBefore
    // The server stops reading one byte past the limit instead of reading the whole message
    Assert.InRange (read, 0L, int64 limit + 1L)
}

[<Fact>]
let ``A connection_init over the maximum size closes the connection with 1009`` () : Task = task {
    // Open a connection with a small limit, without initializing it
    let session = startConnection (withSizeLimit smallSizeLimit)
    use _ = session.Scope

    // Send a connection_init over the limit
    session.Socket.EnqueueText (paddedMessage MessageTypes.ConnectionInit (smallSizeLimit + 1))

    // The server closes the connection
    do! waitForTask timeout "The connection did not end after a connection_init over the size limit" session.Run
    do! session.Run
    session.Socket.ServerCloseStatus |> equals (ValueSome WebSocketCloseStatus.MessageTooBig)
}

[<Theory>]
[<InlineData 0>]
[<InlineData(-1)>]
let ``A maximum message size that is not positive is rejected`` (maxMessageSize : int) =
    // Any socket and any limits of a request will do, since nothing is read
    use socket = new FakeWebSocket ()
    let requestLimits : RequestLimits = {
        MaxVariablesSize = GraphQLOptionsDefaults.MaxVariablesSize
        MaxExtensionsSize = GraphQLOptionsDefaults.MaxExtensionsSize
    }

    // Create a reader with the invalid limit
    let ex =
        Assert.Throws<ArgumentOutOfRangeException> (fun () ->
            WebSocketMessageReader (
                socket,
                serializerOptions,
                requestLimits,
                GraphQLOptionsDefaults.ReadBufferSize,
                maxMessageSize,
                NullLogger.Instance
            )
            |> ignore
        )

    // The error names the limit
    ex.ParamName |> equals "maxMessageSize"

[<Fact>]
let ``A maximum message size that is not positive fails when the middleware is created`` () =
    // Prepare what the middleware needs, with an invalid limit in its options
    use provider = buildServices TestSchema.executor
    let options = provider.GetRequiredService<IOptions<GraphQLOptions<Root>>>().Value
    let invalid = Options.Create { options with WebsocketOptions = { options.WebsocketOptions with MaxReceiveMessageSize = 0 } }
    let lifetime =
        { new IHostApplicationLifetime with
            member _.ApplicationStarted = CancellationToken.None
            member _.ApplicationStopping = CancellationToken.None
            member _.ApplicationStopped = CancellationToken.None
            member _.StopApplication () = () }

    // Create the middleware as the application does when it starts
    let create () =
        GraphQLWebSocketMiddleware<Root> (
            RequestDelegate (fun _ -> Task.CompletedTask),
            lifetime,
            provider,
            NullLogger<GraphQLWebSocketMiddleware<Root>>.Instance,
            invalid
        )
        |> ignore

    // The error names the option
    let error = Assert.Throws<ArgumentOutOfRangeException> (fun () -> create ())
    Assert.Contains ("MaxReceiveMessageSize", error.Message, StringComparison.Ordinal)
