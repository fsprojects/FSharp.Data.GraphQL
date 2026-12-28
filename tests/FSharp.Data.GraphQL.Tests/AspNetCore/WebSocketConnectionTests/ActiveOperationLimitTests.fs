module FSharp.Data.GraphQL.Tests.AspNetCore.WebSocketConnectionTests.ActiveOperationLimitTests

open System
open System.Net.WebSockets
open System.Text.Json
open System.Threading
open System.Threading.Tasks
open Xunit

open FSharp.Data.GraphQL.Server.AspNetCore
open FSharp.Data.GraphQL.Shared.WebSockets
open FSharp.Data.GraphQL.Tests.AspNetCore
open FSharp.Data.GraphQL.Tests.AspNetCore.WebSocketConnectionTests.Common

let private withMaxActiveOperations (limit : int) (options : GraphQLOptions<Root>) = {
    options with
        WebsocketOptions = { options.WebsocketOptions with MaxActiveOperations = limit }
}

/// A subscription that does not end by itself
let private endlessSubscription = """subscription { watchMoon(id: "1") { id isMoon } }"""

let private completeFromClient (session : Session) (id : string) =
    session.Socket.EnqueueText (JsonSerializer.Serialize {| id = id; ``type`` = MessageTypes.Complete |})

/// Checks that the next message rejects the operation with the id because of the limit
let private assertRejected (session : Session) (id : string) (limit : int) : Task = task {
    let! rejected = receive session
    Assert.Equal (MessageTypes.Error, rejected.Type)
    Assert.Equal (ValueSome id, rejected.Id)
    let error = Assert.Single ((wantValueSome rejected.Payload).EnumerateArray ())
    Assert.Contains ($"%d{limit} operations", error.GetProperty("message").GetString (), StringComparison.Ordinal)
}

[<Fact>]
let ``An operation over the limit is rejected, and the others and the connection go on`` () : Task = task {
    // Open a connection that may run two operations at once
    let limit = 2
    let session = startConnection (withMaxActiveOperations limit)
    use _ = session.Scope
    do! initialize session

    // The third subscription is one too many
    subscribe session "1" endlessSubscription
    subscribe session "2" endlessSubscription
    subscribe session "3" endlessSubscription
    do! assertRejected session "3" limit
    do! pingPong session

    // Once the client has completed one of the others, there is room for it
    completeFromClient session "1"
    subscribe session "3" endlessSubscription
    do! pingPong session
    subscribe session "4" endlessSubscription
    do! assertRejected session "4" limit

    // Close the connection
    do! closeFromClient session
    Assert.Equal (ValueSome WebSocketCloseStatus.NormalClosure, session.Socket.ServerCloseStatus)
}

[<Fact>]
let ``A mutation over the limit is not executed`` () : Task = task {
    // Open a connection that may run one operation at once
    let struct (operations, countOperations) = countingOperations ()
    let session = startConnection (withMaxActiveOperations 1 >> countOperations)
    use _ = session.Scope
    do! initialize session

    // Only the subscription runs
    subscribe session "1" endlessSubscription
    subscribe session "2" """mutation { setMoon(id: "2", isMoon: true) { id } }"""
    do! assertRejected session "2" 1
    Assert.Equal (1, operations.Value)

    // Close the connection
    do! closeFromClient session
}

[<Fact>]
let ``A connection may run a hundred operations at once by default`` () : Task = task {
    // Open a connection with the default options
    let session = start ()
    use _ = session.Scope
    do! initialize session

    // Start as many subscriptions as may run, and one more
    let limit = 100
    for number in 1 .. limit + 1 do
        subscribe session $"%d{number}" endlessSubscription
    do! assertRejected session $"%d{limit + 1}" limit

    // Close the connection
    do! closeFromClient session
}

[<Fact>]
let ``An id that is in use closes the connection with 4409 at the limit too`` () : Task = task {
    // Open a connection that runs as many operations as it may
    let session = startConnection (withMaxActiveOperations 1)
    use _ = session.Scope
    do! initialize session
    subscribe session "1" endlessSubscription

    // Use its id for another operation
    subscribe session "1" endlessSubscription
    do! waitForTask timeout "The connection did not end after the duplicate subscription id" session.Run
    do! session.Run
    Assert.Equal (ValueSome (enum<WebSocketCloseStatus> CustomWebSocketStatus.SubscriberAlreadyExists), session.Socket.ServerCloseStatus)
}

/// A schema with a subscription to a source that takes its time to stop
module private SlowlyStoppingSchema =

    open FSharp.Data.GraphQL
    open FSharp.Data.GraphQL.Types

    let private rootType = Define.Object<Root> ("SubscriptionRoot", [ Define.Field ("id", StringType, fun _ root -> root.RequestId) ])

    /// Creates an executor that counts how often its source is subscribed to, and whose source stops only once the gate is open
    let createExecutor (stopGate : ManualResetEventSlim) =
        let subscribers = ref 0
        let source =
            { new IObservable<obj> with
                member _.Subscribe _ =
                    Interlocked.Increment subscribers |> ignore
                    { new IDisposable with
                        member _.Dispose () = stopGate.Wait () } }
        let provider =
            { new ISubscriptionProvider with
                member _.AsyncRegister _ = async.Return ()
                member _.Add _ _ _ = source
                member _.AsyncPublish _ _ = async.Return ()
                member _.AsyncPublishTag _ _ _ = async.Return () }
        let subscription =
            Define.SubscriptionObject<Root> (
                "Subscription",
                [ Define.SubscriptionField ("events", rootType, StringType, (fun _ _ (event : string) -> Some event)) ]
            )
        let query = Define.Object<Root> ("Query", [ Define.Field ("id", StringType, fun _ root -> root.RequestId) ])
        let config = { SchemaConfig.Default with SubscriptionProvider = provider }
        struct (subscribers, Executor (Schema<Root> (query, subscription = subscription, config = config)))

/// A client could otherwise run any number of them by completing each one right after its start
[<Fact>]
let ``A subscription that has not stopped yet after its client completed it keeps the next one waiting`` () : Task = task {
    // Open a connection that may run one operation at once, and whose subscriptions do not stop until the test lets them
    use stopGate = new ManualResetEventSlim (false)
    let struct (subscribers, executor) = SlowlyStoppingSchema.createExecutor stopGate
    let session = startConnectionWith executor (withMaxActiveOperations 1)
    use _ = session.Scope
    do! initialize session
    subscribe session "1" "subscription { events }"
    do! (fun () -> subscribers.Value = 1) |> waitUntil (fun () -> "The first subscription did not start")

    // Complete it and start another one, which does not start while the first one stops
    completeFromClient session "1"
    subscribe session "2" "subscription { events }"
    // Whatever the server would start, it starts in this time: both messages are already in the socket
    do! Task.Delay 200
    Assert.Equal (1, subscribers.Value)

    // The client is not refused the second one, since it runs no other
    stopGate.Set ()
    do! (fun () -> subscribers.Value = 2) |> waitUntil (fun () -> "The second subscription did not start once the first one had stopped")
    do! pingPong session

    // Close the connection
    do! closeFromClient session
}

[<Theory>]
[<InlineData 0>]
[<InlineData -1>]
let ``A limit of active operations that is not positive fails when the middleware is created`` (limit : int) =
    // Create the middleware with an invalid limit
    let error =
        Assert.Throws<ArgumentOutOfRangeException> (fun () ->
            createMiddleware (fun options -> { options with MaxActiveOperations = limit })
        )

    // The error names the option
    Assert.Contains (nameof Unchecked.defaultof<GraphQLTransportWSOptions>.MaxActiveOperations, error.Message, StringComparison.Ordinal)
