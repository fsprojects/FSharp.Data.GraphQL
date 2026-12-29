module FSharp.Data.GraphQL.Tests.AspNetCore.WebSocketConnectionTests.ActiveOperationLimitTests

open System
open System.Collections.Concurrent
open System.Net.WebSockets
open System.Reactive.Disposables
open System.Text.Json
open System.Threading
open System.Threading.Tasks
open Xunit

open FSharp.Data.GraphQL.Server.AspNetCore
open FSharp.Data.GraphQL.Shared.WebSockets
open FSharp.Data.GraphQL.Tests.AspNetCore
open FSharp.Data.GraphQL.Tests.AspNetCore.WebSocketConnectionTests.AuthenticationExpirationTests
open FSharp.Data.GraphQL.Tests.AspNetCore.WebSocketConnectionTests.Common

let private withMaxActiveOperations (limit : int) (options : GraphQLOptions<Root>) = {
    options with
        WebsocketOptions = { options.WebsocketOptions with MaxActiveOperations = limit }
}

/// A subscription that does not end by itself
let internal endlessSubscription = """subscription { watchMoon(id: "1") { id isMoon } }"""

let internal completeFromClient (session : Session) (id : string) =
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

[<Fact>]
let ``An operation over the limit ends the connection of a client whose authentication has expired`` () : Task = task {
    // Open a connection for an hour that runs as many operations as it may
    let clock = ObservedClock ()
    let expires = clock.GetUtcNow().AddHours 1.0
    let session = startConnectionWithClock clock TestSchema.executor (withMaxActiveOperations 1 >> acceptUntil expires)
    use _ = session.Scope
    do! initialize session
    subscribe session "1" endlessSubscription
    do! pingPong session

    // The clock is set forward, so the timer of the authentication is late. The client starts another operation
    clock.SetForwardBy <- TimeSpan.FromHours 1.0
    subscribe session "2" endlessSubscription

    // The client is told to authenticate again, and not that it runs too many operations
    do! waitForTask timeout "The connection did not end with the authentication of its client" session.Run
    do! assertExpired session
    Assert.Equal (1 + 1, session.Socket.SentFrames)
}

// Subscriptions that the client has completed, but whose source has not stopped yet

/// Starts the only subscription that the connection may run, completes it, and starts another one, which waits for the first one to stop
let internal replaceSubscription (clock : ObservedClock) (source : SlowlyStoppingSource) (session : Session) : Task = task {
    subscribe session "1" "subscription { events }"
    do! (fun () -> source.Started = 1) |> waitUntil (fun () -> "The first subscription did not start")
    completeFromClient session "1"
    subscribe session "2" "subscription { events }"
    do!
        (fun () -> clock.TimersFor WebSocketConnectionLimits.SubscriptionStopTimeout = 1)
        |> waitUntil (fun () -> "The second subscription does not wait for the first one to stop")
}

/// A client could otherwise run any number of them by completing each one right after its start
[<Fact>]
let ``A subscription that has not stopped yet after its client completed it keeps the next one waiting`` () : Task = task {
    // Open a connection that may run one operation at once, and whose subscriptions do not stop until the test lets them
    use stopGate = new ManualResetEventSlim ()
    let clock = ObservedClock ()
    let source = SlowlyStoppingSource stopGate
    let session = startConnectionWithClock clock (TestSchema.createExecutorWithSource source) (withMaxActiveOperations 1)
    use _ = session.Scope
    do! initialize session

    // Replace a subscription with another one, which is not refused, since the client runs no other
    do! session |> replaceSubscription clock source
    stopGate.Set ()
    do! (fun () -> source.Started = 2) |> waitUntil (fun () -> "The second subscription did not start once the first one had stopped")
    do! pingPong session

    // It has not started before the first one had stopped
    Assert.Equal (1, source.MostAtOnce)

    // Close the connection
    do! closeFromClient session
}

[<Fact>]
let ``An operation is refused when a completed subscription does not stop in time, and the others and the connection go on`` () : Task = task {
    // Open a connection that may run two operations at once, and whose subscriptions do not stop until the test lets them
    let limit = 2
    use stopGate = new ManualResetEventSlim ()
    let clock = ObservedClock ()
    let source = SlowlyStoppingSource stopGate
    let session = startConnectionWithClock clock (TestSchema.createExecutorWithSource source) (withMaxActiveOperations limit)
    use _ = session.Scope
    do! initialize session
    subscribe session "1" "subscription { events }"
    subscribe session "2" "subscription { events }"
    do! (fun () -> source.Started = limit) |> waitUntil (fun () -> "The subscriptions did not start")

    // Replace the first one, which has all the time it may take to stop
    completeFromClient session "1"
    subscribe session "3" "subscription { events }"
    do!
        (fun () -> clock.TimersFor WebSocketConnectionLimits.SubscriptionStopTimeout = 1)
        |> waitUntil (fun () -> "The third subscription does not wait for the first one to stop")
    clock.Advance WebSocketConnectionLimits.SubscriptionStopTimeout
    do! assertRejected session "3" limit

    // The next operation is refused without another wait, for which the clock would have to move on, and the connection is still in order
    subscribe session "4" "subscription { events }"
    do! assertRejected session "4" limit
    do! pingPong session
    Assert.Equal (limit, source.Started)

    // Once they can stop, there is room again
    stopGate.Set ()
    completeFromClient session "2"
    subscribe session "5" "subscription { events }"
    do! (fun () -> source.Started = limit + 1) |> waitUntil (fun () -> "No subscription started once the others had stopped")
    do! pingPong session
    Assert.Equal (limit, source.MostAtOnce)

    // Close the connection
    do! closeFromClient session
}

[<Fact>]
let ``An operation that waits for a completed subscription to stop does not start when the connection ends at that moment`` () : Task = task {
    // Open a connection that may run one operation at once, and whose subscriptions do not stop until the test lets them
    use application = new CancellationTokenSource ()
    use stopGate = new ManualResetEventSlim ()
    let clock = ObservedClock ()
    let source = SlowlyStoppingSource stopGate
    let session = startEndingConnectionWithClock application.Token clock (TestSchema.createExecutorWithSource source) (withMaxActiveOperations 1)
    use _ = session.Scope
    do! initialize session

    // Replace a subscription with another one, and stop the application right after the first one has ended: that is when its time is taken
    do! session |> replaceSubscription clock source
    clock.OnTimestamp <- application.Cancel
    stopGate.Set ()

    // The connection ends without the second one
    do! waitForTask timeout "The connection did not end with the application" session.Run
    do! session.Run
    Assert.Equal (1, source.Started)
}

/// Replaces one of two subscriptions with another one while an event fills the queue of a client that has stopped reading, and checks that the new one
/// starts only once the client reads. The options have to let the connection run two operations at once
let assertWaitsForReadingClient (allowTwoOperations : GraphQLOptions<Root> -> GraphQLOptions<Root>) : Task = task {
    // Open a connection that may run two operations at once, and whose subscriptions do not stop until the test lets them
    use stopGate = new ManualResetEventSlim ()
    let clock = ObservedClock ()
    let observers = ConcurrentQueue<IObserver<obj>> ()
    let source =
        { new IObservable<obj> with
            member _.Subscribe observer =
                observers.Enqueue observer
                Disposable.Create (fun () -> stopGate.Wait longestStop |> ignore) }
    let struct (operations, countOperations) = countingOperations ()
    let session =
        startConnectionWithClock clock (TestSchema.createExecutorWithSource source) (allowTwoOperations >> countOperations)
    use _ = session.Scope
    do! initialize session
    subscribe session "1" "subscription { events }"
    subscribe session "2" "subscription { events }"
    do! (fun () -> observers.Count = 2) |> waitUntil (fun () -> "The subscriptions did not start")

    // Replace the second one, and let an event of the first one fill the queue of a client that has stopped reading
    completeFromClient session "2"
    subscribe session "3" "subscription { events }"
    do!
        (fun () -> clock.TimersFor WebSocketConnectionLimits.SubscriptionStopTimeout = 1)
        |> waitUntil (fun () -> "The third subscription does not wait for the second one to stop")
    session.Socket.BlockSends ()
    (Seq.head observers).OnNext (String ('x', WebSocketConnectionLimits.OutgoingQueueByteLimit))
    do!
        (fun () -> session.Socket.HasWaitingSend)
        |> waitUntil (fun () -> "The event is not on its way to the client")

    // Nothing shows that the third one goes on waiting once the second one has stopped, so it gets some time to start by mistake
    stopGate.Set ()
    do! Task.Delay 200
    Assert.Equal (2, operations.Value)

    // It starts once the client reads
    session.Socket.ResumeSends ()
    do! (fun () -> operations.Value = 3) |> waitUntil (fun () -> "The third subscription did not start")

    // Close the connection
    do! closeFromClient session
}

[<Fact>]
let ``An operation that has waited for a completed subscription to stop does not start before the client reads what waits for it`` () : Task =
    assertWaitsForReadingClient (withMaxActiveOperations 2)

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
