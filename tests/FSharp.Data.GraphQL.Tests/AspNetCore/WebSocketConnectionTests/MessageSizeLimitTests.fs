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
open FSharp.Data.GraphQL.Shared.WebSockets
open FSharp.Data.GraphQL.Tests.AspNetCore
open FSharp.Data.GraphQL.Tests.AspNetCore.WebSocketConnectionTests.Common

let private smallSizeLimit = 1024

[<Theory>]
[<InlineData 1>]
[<InlineData 0>]
let ``A message up to the maximum size is processed`` (bytesBelowLimit : int) : Task = task {
    let session = startConnection (withSizeLimit smallSizeLimit)
    use _ = session.Scope
    do! initialize session

    let ping = paddedMessage "ping" (smallSizeLimit - bytesBelowLimit)
    Encoding.UTF8.GetByteCount ping |> equals (smallSizeLimit - bytesBelowLimit)
    session.Socket.EnqueueText ping

    let! pong = receive session
    pong.Type |> equals "pong"
    let sentPing = deserializeMessage ping
    (wantValueSome pong.Payload).GetProperty("pad").GetString ()
    |> equals ((wantValueSome sentPing.Payload).GetProperty("pad").GetString ())

    do! closeFromClient session
    session.Socket.ServerCloseStatus |> equals (ValueSome WebSocketCloseStatus.NormalClosure)
}

[<Fact>]
let ``A message over the maximum size closes the connection with 1009 without being read in full`` () : Task = task {
    let session = startConnection (withSizeLimit smallSizeLimit)
    use _ = session.Scope
    do! initialize session

    let deliveredBefore = session.Socket.DeliveredBytes
    let size = 64 * 1024
    session.Socket.EnqueueText (paddedMessage "ping" size)

    do! waitForTask timeout "The connection did not end after a message over the size limit" session.Run
    do! session.Run
    session.Socket.ServerCloseStatus |> equals (ValueSome WebSocketCloseStatus.MessageTooBig)

    let read = session.Socket.DeliveredBytes - deliveredBefore
    // The server stops reading one byte past the limit instead of reading the whole message
    Assert.InRange (read, 0L, int64 smallSizeLimit + 1L)

    match session.Socket.Sent.TryRead () with
    | true, answer -> fail $"The message over the size limit was answered with %s{answer}"
    | false, _ -> ()
}

[<Fact>]
let ``A message over the default maximum size of 4 MiB closes the connection with 1009 without being read in full`` () : Task = task {
    let limit = 4 * 1024 * 1024
    let session = start ()
    use _ = session.Scope
    session.Options.WebsocketOptions.MaxReceiveMessageSize |> equals limit
    do! initialize session

    let deliveredBefore = session.Socket.DeliveredBytes
    session.Socket.EnqueueText (paddedMessage "ping" (limit + 4096))

    do! waitForTask timeout "The connection did not end after a message over the size limit" session.Run
    do! session.Run
    session.Socket.ServerCloseStatus |> equals (ValueSome WebSocketCloseStatus.MessageTooBig)

    let read = session.Socket.DeliveredBytes - deliveredBefore
    // The server stops reading one byte past the limit instead of reading the whole message
    Assert.InRange (read, 0L, int64 limit + 1L)
}

[<Fact>]
let ``A connection_init over the maximum size closes the connection with 1009`` () : Task = task {
    let session = startConnection (withSizeLimit smallSizeLimit)
    use _ = session.Scope

    session.Socket.EnqueueText (paddedMessage "connection_init" (smallSizeLimit + 1))

    do! waitForTask timeout "The connection did not end after a connection_init over the size limit" session.Run
    do! session.Run
    session.Socket.ServerCloseStatus |> equals (ValueSome WebSocketCloseStatus.MessageTooBig)
}

[<Theory>]
[<InlineData 0>]
[<InlineData(-1)>]
let ``A maximum message size that is not positive is rejected`` (maxMessageSize : int) =
    use socket = new FakeWebSocket ()

    let ex =
        Assert.Throws<ArgumentOutOfRangeException> (fun () ->
            WebSocketMessageReader (socket, serializerOptions, GraphQLOptionsDefaults.ReadBufferSize, maxMessageSize, NullLogger.Instance)
            |> ignore
        )

    ex.ParamName |> equals "maxMessageSize"

[<Fact>]
let ``A maximum message size that is not positive fails when the middleware is created`` () =
    use provider = buildServices TestSchema.executor
    let options = provider.GetRequiredService<IOptions<GraphQLOptions<Root>>>().Value
    let invalid = Options.Create { options with WebsocketOptions = { options.WebsocketOptions with MaxReceiveMessageSize = 0 } }
    let lifetime =
        { new IHostApplicationLifetime with
            member _.ApplicationStarted = CancellationToken.None
            member _.ApplicationStopping = CancellationToken.None
            member _.ApplicationStopped = CancellationToken.None
            member _.StopApplication () = () }

    let create () =
        GraphQLWebSocketMiddleware<Root> (
            RequestDelegate (fun _ -> Task.CompletedTask),
            lifetime,
            provider,
            NullLogger<GraphQLWebSocketMiddleware<Root>>.Instance,
            invalid
        )
        |> ignore

    let error = Assert.Throws<ArgumentOutOfRangeException> (fun () -> create ())
    Assert.Contains ("MaxReceiveMessageSize", error.Message, StringComparison.Ordinal)
