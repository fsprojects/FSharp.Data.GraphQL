module FSharp.Data.GraphQL.Tests.AspNetCore.WebSocketConnectionTests.OperationRateLimiterTests

open System
open System.Threading
open System.Threading.RateLimiting
open System.Threading.Tasks
open Microsoft.AspNetCore.Http
open Microsoft.Extensions.Time.Testing
open Xunit

open FSharp.Data.GraphQL.Server.AspNetCore
open FSharp.Data.GraphQL.Shared.WebSockets
open FSharp.Data.GraphQL.Tests.AspNetCore
open FSharp.Data.GraphQL.Tests.AspNetCore.WebSocketConnectionTests.ActiveOperationLimitTests
open FSharp.Data.GraphQL.Tests.AspNetCore.WebSocketConnectionTests.AuthenticationExpirationTests
open FSharp.Data.GraphQL.Tests.AspNetCore.WebSocketConnectionTests.Common

let private withRateLimiter (limiter : PartitionedRateLimiter<HttpContext>) (options : GraphQLOptions<Root>) = {
    options with
        WebsocketOptions = { options.WebsocketOptions with OperationRateLimiter = ValueSome limiter }
}

/// Lets every user start as many operations within an hour
let private limitPerHour (operations : int) =
    PartitionedRateLimiter.Create<HttpContext, string> (fun context ->
        RateLimitPartition.GetFixedWindowLimiter (
            nameOfUser context,
            fun _ -> FixedWindowRateLimiterOptions (PermitLimit = operations, Window = TimeSpan.FromHours 1.0)
        )
    )

/// Lets all clients together run as many operations at once, with room for others to wait
let private limitAtOnce (operations : int) =
    PartitionedRateLimiter.Create<HttpContext, string> (fun _ ->
        RateLimitPartition.GetConcurrencyLimiter ("all", fun _ -> ConcurrencyLimiterOptions (PermitLimit = operations, QueueLimit = 10))
    )

let private limitToOneAtOnce () = limitAtOnce 1

/// Fails whenever it is asked for a permit
let private failingLimiter () =
    PartitionedRateLimiter.Create<HttpContext, string> (fun _ -> raise (InvalidOperationException "The user service at 10.0.0.1 is down"))

/// Calls the function whenever a connection asks the limiter for a permit, before the limiter answers
let private whenAsked (action : unit -> unit) (limiter : PartitionedRateLimiter<HttpContext>) =
    let observer =
        PartitionedRateLimiter.Create<HttpContext, string> (fun _ ->
            action ()
            RateLimitPartition.GetNoLimiter "all"
        )
    PartitionedRateLimiter.CreateChained (observer, limiter)

/// Runs a query, and checks that it gets a result
let private assertRuns (session : Session) (id : string) : Task = task {
    subscribe session id """{ hero(id: "1000") { name } }"""
    let! messages = receiveUntilTerminal session id
    Assert.Equal<string list> ([ MessageTypes.Next; MessageTypes.Complete ], messages |> List.map _.Type)
}

/// Checks that the next message rejects the operation with the id because of the rate limiter
let private assertRejected (session : Session) (id : string) : Task = task {
    let! rejected = receive session
    Assert.Equal (MessageTypes.Error, rejected.Type)
    Assert.Equal (ValueSome id, rejected.Id)
    let error = Assert.Single ((wantValueSome rejected.Payload).EnumerateArray ())
    Assert.Equal ("Too many operations. Try again later", error.GetProperty("message").GetString ())
}

[<Fact>]
let ``An operation without a permit is not executed, and the connection goes on`` () : Task = task {
    // Open a connection of a user that may start two operations
    use limiter = limitPerHour 2
    let struct (operations, countOperations) = countingOperations ()
    let session = startConnection (withRateLimiter limiter >> countOperations)
    use _ = session.Scope
    do! initialize session
    do! assertRuns session "1"
    do! assertRuns session "2"

    // The third one gets an error instead of a result
    subscribe session "3" """mutation { setMoon(id: "2", isMoon: true) { id } }"""
    do! assertRejected session "3"
    Assert.Equal (2, operations.Value)

    // The connection is still in order
    do! pingPong session
    do! closeFromClient session
}

[<Fact>]
let ``The permits belong to the user that connection_init signs in, whichever connection the user opens`` () : Task = task {
    // Open two connections of one user and one of another, where each may start one operation
    use limiter = limitPerHour 1
    let signInAs (user : string) : ConnectionInitHandler = fun _ context _ ->
        context.User <- userOf user
        Task.FromResult (ConnectionInitResult.Accepted ValueNone)
    let connectAs (user : string) = startConnection (withRateLimiter limiter >> withConnectionInitHandler (signInAs user))
    let first = connectAs "luke"
    use _ = first.Scope
    let second = connectAs "luke"
    use _ = second.Scope
    let other = connectAs "leia"
    use _ = other.Scope
    for session in [| first; second; other |] do
        do! initialize session

    // The first user has no permit left for the second connection
    do! assertRuns first "1"
    subscribe second "1" """{ hero(id: "1000") { name } }"""
    do! assertRejected second "1"

    // That does not concern the other user
    do! assertRuns other "1"

    // Close the connections
    for session in [| first; second; other |] do
        do! closeFromClient session
}

[<Fact>]
let ``An operation gives its permit back when it ends`` () : Task = task {
    // Open two connections that may run one operation at once together
    use limiter = limitToOneAtOnce ()
    let holder = startConnection (withRateLimiter limiter)
    use _ = holder.Scope
    let other = startConnection (withRateLimiter limiter)
    use _ = other.Scope
    do! initialize holder
    do! initialize other

    // A query has the permit only while it runs
    do! assertRuns holder "1"
    do! assertRuns holder "2"

    // A subscription keeps it. The other connection does not wait for it, although the limiter has room for that
    subscribe holder "3" endlessSubscription
    do! pingPong holder
    subscribe other "1" """{ hero(id: "1000") { name } }"""
    do! assertRejected other "1"

    // It has it no longer once its connection has ended
    do! closeFromClient holder
    do! assertRuns other "2"

    // Close the connection
    do! closeFromClient other
}

// The permits of a user are counted over all of the connections of that user, so one that is lost with a connection would be missing in the next.

[<Fact>]
let ``An operation that does not run because the authentication has expired gives its permit back`` () : Task = task {
    // Open a connection whose authentication expires while it asks for a permit, and another one, that may run one operation at once together
    use limiter = limitToOneAtOnce ()
    let clock = LateClock ()
    use expiringLimiter = limiter |> whenAsked (fun () -> clock.Now <- clock.Now.AddHours 2.0)
    let expiring =
        startConnectionWithClock clock TestSchema.executor (withRateLimiter expiringLimiter >> acceptUntil (clock.Now.AddHours 1.0))
    use _ = expiring.Scope
    let other = startConnection (withRateLimiter limiter)
    use _ = other.Scope
    do! initialize expiring
    do! initialize other

    // The first one ends with an operation that gets the permit too late
    subscribe expiring "1" """{ hero(id: "1000") { name } }"""
    do! waitForTask timeout "The connection did not end with the authentication of its client" expiring.Run

    // The other one gets the permit
    do! assertRuns other "1"
    do! closeFromClient other
}

/// Checks that the client is told only to authenticate again when that expires while an operation asks the limiter for a permit that it does not get
let private assertExpiresWithoutPermit (limiter : PartitionedRateLimiter<HttpContext>) : Task = task {
    // Open a connection whose authentication expires while it asks for a permit, and whose timer for that has not fired
    let clock = LateClock ()
    use expiringLimiter = limiter |> whenAsked (fun () -> clock.Now <- clock.Now.AddHours 2.0)
    let session =
        startConnectionWithClock clock TestSchema.executor (withRateLimiter expiringLimiter >> acceptUntil (clock.Now.AddHours 1.0))
    use _ = session.Scope
    do! initialize session
    let sentBefore = session.Socket.SentFrames

    // The connection ends with the operation, which gets no error of its own
    subscribe session "1" """{ hero(id: "1000") { name } }"""
    do! waitForTask timeout "The connection did not end with the authentication of its client" session.Run
    do! assertExpired session
    Assert.Equal (sentBefore, session.Socket.SentFrames)
}

[<Fact>]
let ``An operation that gets no permit does not keep the connection open once the authentication has expired`` () : Task = task {
    // Take the only permit
    use limiter = limitToOneAtOnce ()
    use lease = limiter.AttemptAcquire (DefaultHttpContext ())
    Assert.True (lease.IsAcquired, "The only permit is taken already")
    do! assertExpiresWithoutPermit limiter
}

[<Fact>]
let ``An operation whose limiter fails does not keep the connection open once the authentication has expired`` () : Task = task {
    use limiter = failingLimiter ()
    do! assertExpiresWithoutPermit limiter
}

[<Fact>]
let ``An operation whose deferred part is not delivered because the authentication has expired gives its permit back`` () : Task = task {
    // Open a connection whose authentication expires while an operation runs, and another one, that may run one operation at once together
    use limiter = limitToOneAtOnce ()
    let clock = FakeTimeProvider ()
    let expiring =
        startConnectionWithClock
            clock
            TestSchema.executor
            (withRateLimiter limiter
             >> acceptUntil (clock.GetUtcNow().AddHours 1.0)
             >> onOperation (fun () -> clock.Advance (TimeSpan.FromHours 1.0)))
    use _ = expiring.Scope
    let other = startConnection (withRateLimiter limiter)
    use _ = other.Scope
    do! initialize expiring
    do! initialize other

    // The first one ends with this operation
    subscribe expiring "1" """{ hero(id: "1000") { name homePlanet @defer } }"""
    do! expiring.Run |> advanceUntilEnd clock "The connection did not end with the authentication of its client"

    // The other one gets the permit
    do! assertRuns other "1"
    do! closeFromClient other
}

[<Fact>]
let ``A client that replaces a subscription with another one is not refused because the first one is still stopping`` () : Task = task {
    // Open a connection that may run one operation at once, and whose subscriptions do not stop until the test lets them
    use limiter = limitToOneAtOnce ()
    use stopGate = new ManualResetEventSlim ()
    let clock = ObservedClock ()
    let source = SlowlyStoppingSource stopGate
    let session = startConnectionWithClock clock (TestSchema.createExecutorWithSource source) (withRateLimiter limiter)
    use _ = session.Scope
    do! initialize session

    // Replace a subscription with another one, which waits for the permit of the first one
    do! session |> replaceSubscription clock source

    // It starts once the first one has stopped, and was not rejected before: the next message is the pong
    stopGate.Set ()
    do! (fun () -> source.Started = 2) |> waitUntil (fun () -> "The second subscription did not start once the first one had stopped")
    do! pingPong session
    Assert.Equal (1, source.MostAtOnce)

    // Close the connection
    do! closeFromClient session
}

[<Fact>]
let ``An operation is refused when a completed subscription does not give its permit back in time, and the connection goes on`` () : Task = task {
    // Open a connection that may run one operation at once, and whose subscriptions do not stop until the test lets them
    use limiter = limitToOneAtOnce ()
    use stopGate = new ManualResetEventSlim ()
    let clock = ObservedClock ()
    let source = SlowlyStoppingSource stopGate
    let session = startConnectionWithClock clock (TestSchema.createExecutorWithSource source) (withRateLimiter limiter)
    use _ = session.Scope
    do! initialize session

    // Replace a subscription with another one, and let the first one have all the time it may take to stop
    do! session |> replaceSubscription clock source
    clock.Advance WebSocketConnectionLimits.SubscriptionStopTimeout
    do! assertRejected session "2"

    // The next operation is refused without another wait, for which the clock would have to move on, and the connection is still in order
    subscribe session "3" "subscription { events }"
    do! assertRejected session "3"
    do! pingPong session
    Assert.Equal (1, source.Started)

    // Close the connection
    stopGate.Set ()
    do! closeFromClient session
}

[<Fact>]
let ``An operation that has waited for the permit of a completed subscription does not start before the client reads what waits for it`` () : Task = task {
    use limiter = limitAtOnce 2
    do! assertWaitsForReadingClient (withRateLimiter limiter)
}

/// Where limiters are chained, every refusal may count in those that come before the one that refuses
[<Fact>]
let ``An operation asks the limiter only once more, however many completed subscriptions have to stop`` () : Task = task {
    // Open a connection that may start two operations, and whose subscriptions do not stop until the test lets them
    let asked = ref 0
    use limiter =
        PartitionedRateLimiter.Create<HttpContext, string> (fun _ ->
            Interlocked.Increment asked |> ignore
            RateLimitPartition.GetFixedWindowLimiter (
                "all",
                fun _ -> FixedWindowRateLimiterOptions (PermitLimit = 2, Window = TimeSpan.FromHours 1.0)
            )
        )
    use stopGate = new ManualResetEventSlim ()
    let clock = ObservedClock ()
    let source = SlowlyStoppingSource stopGate
    let session = startConnectionWithClock clock (TestSchema.createExecutorWithSource source) (withRateLimiter limiter)
    use _ = session.Scope
    do! initialize session
    subscribe session "1" "subscription { events }"
    subscribe session "2" "subscription { events }"
    do! (fun () -> source.Started = 2) |> waitUntil (fun () -> "The subscriptions did not start")

    // Replace both with another one, which waits for them to stop, as they might give their permits back
    completeFromClient session "1"
    completeFromClient session "2"
    subscribe session "3" "subscription { events }"
    do!
        (fun () -> clock.TimersFor WebSocketConnectionLimits.SubscriptionStopTimeout = 1)
        |> waitUntil (fun () -> "The third subscription does not wait for the others to stop")
    stopGate.Set ()
    do! assertRejected session "3"
    Assert.Equal (2 + 2, asked.Value)

    // Close the connection
    do! closeFromClient session
}

[<Fact>]
let ``An operation is not executed when the limiter fails`` () : Task = task {
    // Open a connection whose limiter cannot tell the partition of a client
    use limiter = failingLimiter ()
    let struct (operations, countOperations) = countingOperations ()
    let session = startConnection (withRateLimiter limiter >> countOperations)
    use _ = session.Scope
    do! initialize session

    // The client is not told what has failed
    subscribe session "1" """{ hero(id: "1000") { name } }"""
    let! failed = receive session
    Assert.Equal (MessageTypes.Error, failed.Type)
    Assert.DoesNotContain ("10.0.0.1", (wantValueSome failed.Payload).GetRawText (), StringComparison.Ordinal)
    Assert.Equal (0, operations.Value)

    // The connection is still in order
    do! pingPong session
    do! closeFromClient session
}
