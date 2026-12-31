module FSharp.Data.GraphQL.Tests.AspNetCore.WebSocketConnectionTests.IdleTimeoutTests

open System
open System.Collections.Concurrent
open System.Net.WebSockets
open System.Reactive.Disposables
open System.Threading
open System.Threading.Tasks
open Microsoft.Extensions.Time.Testing
open Xunit

open FSharp.Data.GraphQL.Server.AspNetCore
open FSharp.Data.GraphQL.Shared.WebSockets
open FSharp.Data.GraphQL.Tests.AspNetCore
open FSharp.Data.GraphQL.Tests.AspNetCore.WebSocketConnectionTests.AuthenticationExpirationTests
open FSharp.Data.GraphQL.Tests.AspNetCore.WebSocketConnectionTests.Common

let private idleTimeout = TimeSpan.FromHours 1.0

/// Almost as long as a connection may be idle
let private almostIdleTimeout = idleTimeout - TimeSpan.FromMinutes 1.0

let private withIdleTimeout (options : GraphQLOptions<Root>) = {
    options with
        WebsocketOptions = { options.WebsocketOptions with IdleTimeout = ValueSome idleTimeout }
}

// The connection looks at the clock whenever it starts to wait for its client while no operation runs, when the last operation ends during such a
// wait, and when the timer of the wait ends. Every time it sets the next timer, unless the client has been idle for too long. The clock moves on
// only once that timer is set, so the tests know to the minute when the connection is closed.

/// Does something that the connection handles, once it has, and waits for its client again. It has to wait for its client before, too
let private untilWaiting (clock : ObservedClock) (session : Session) (action : unit -> Task) : Task = task {
    let waits = clock.TimersFor WebSocketConnectionLimits.ClockCheckInterval
    do! action ()
    do!
        (fun () ->
            clock.TimersFor WebSocketConnectionLimits.ClockCheckInterval > waits
            || session.Socket.ServerCloseStatus.IsSome
        )
        |> waitUntil (fun () -> "The connection does not wait for its client")
    Assert.Equal (ValueNone, session.Socket.ServerCloseStatus)
}

/// Moves the clock on, and checks that the connection has looked at it and stays open
let private assertOpenAfter (time : TimeSpan) (clock : ObservedClock) (session : Session) : Task =
    untilWaiting clock session (fun () ->
        clock.Advance time
        Task.CompletedTask
    )

/// Moves the clock on, and checks that the connection is closed because it was idle
let private assertClosedAfter (time : TimeSpan) (clock : ObservedClock) (session : Session) : Task = task {
    clock.Advance time
    do! waitForTask timeout "The connection did not end although it had been idle for the whole time" session.Run
    do! session.Run
    Assert.Equal (ValueSome WebSocketCloseStatus.NormalClosure, session.Socket.ServerCloseStatus)
    Assert.Equal ("Idle timeout", session.Socket.CloseStatusDescription)
}

/// Checks that a connection that has been idle for the time is closed once the rest of the idle timeout has passed, neither before nor after
let private assertClosedWhenIdleFor (passed : TimeSpan) (clock : ObservedClock) (session : Session) : Task = task {
    do! session |> assertOpenAfter (almostIdleTimeout - passed) clock
    do! session |> assertClosedAfter (idleTimeout - almostIdleTimeout) clock
}

/// Checks that a connection that is idle from now on is closed once the time has passed, neither before nor after
let private assertClosedWhenIdle (clock : ObservedClock) (session : Session) : Task = assertClosedWhenIdleFor TimeSpan.Zero clock session

/// Does something after which the connection waits for its client while an operation runs, and returns once it does. No timer is set then, but the
/// connection takes the time at which the wait starts
let private untilWaitingDuringOperation (clock : ObservedClock) (action : unit -> unit) : Task = task {
    let started = TaskCompletionSource TaskCreationOptions.RunContinuationsAsynchronously
    clock.OnTimestamp <- started.TrySetResult >> ignore
    action ()
    do! waitForTask timeout "The connection does not wait for its client" started.Task
    clock.OnTimestamp <- ignore
}

[<Fact>]
let ``A connection stays open by default, however long its client does nothing`` () : Task = task {
    // Open a connection with the default options
    let clock = FakeTimeProvider ()
    let session = startConnectionWithClock clock TestSchema.executor id
    use _ = session.Scope
    do! initialize session

    // It still works after a week
    clock.Advance (TimeSpan.FromDays 7.0)
    do! pingPong session

    // Close the connection
    do! closeFromClient session
}

[<Fact>]
let ``A connection is closed with 1000 when its client has sent nothing for the time`` () : Task = task {
    // Open a connection that may be idle for an hour
    let clock = ObservedClock ()
    let session = startConnectionWithClock clock TestSchema.executor withIdleTimeout
    use _ = session.Scope
    do! untilWaiting clock session (fun () -> initialize session)

    // Every message starts the time again
    for _ in 1..3 do
        do! session |> assertOpenAfter almostIdleTimeout clock
        do! untilWaiting clock session (fun () -> pingPong session)

    // Without one the connection ends
    do! session |> assertClosedWhenIdle clock
}

[<Fact>]
let ``A connection is not idle while a subscription runs`` () : Task = task {
    // Open a connection that may be idle for an hour
    let clock = ObservedClock ()
    let withOneOperation (options : GraphQLOptions<Root>) = {
        options with
            WebsocketOptions = { options.WebsocketOptions with MaxActiveOperations = 1 }
    }
    let session = startConnectionWithClock clock TestSchema.executor (withIdleTimeout >> withOneOperation)
    use _ = session.Scope
    do! untilWaiting clock session (fun () -> initialize session)
    let timers = clock.TimersFor WebSocketConnectionLimits.ClockCheckInterval

    // Start a subscription that does not end by itself, whose client only waits for events, for longer than it may be idle
    let subscription = """subscription { watchMoon(id: "1") { id isMoon } }"""
    do! untilWaitingDuringOperation clock (fun () -> subscribe session "1" subscription)
    clock.Advance (3.0 * idleTimeout)
    do! pingPong session
    Assert.Equal (ValueNone, session.Socket.ServerCloseStatus)

    // The connection has not even set a timer meanwhile: each one would cost an exception a minute
    Assert.Equal (timers, clock.TimersFor WebSocketConnectionLimits.ClockCheckInterval)

    // The client completes it. The connection runs the next operation only once the subscription has stopped
    do!
        untilWaiting clock session (fun () ->
            session.Socket.EnqueueText """{"type":"complete","id":"1"}"""
            Task.CompletedTask
        )
    do!
        untilWaiting clock session (fun () -> task {
            subscribe session "2" """{ hero(id: "1000") { name } }"""
            let! messages = receiveUntilTerminal session "2"
            Assert.Equal (MessageTypes.Complete, (List.last messages).Type)
        })

    // From then on the connection can be idle
    do! session |> assertClosedWhenIdle clock
}

[<Fact>]
let ``The time starts when the last operation ends, and not with the last message of the client`` () : Task = task {
    // Open a connection that may be idle for an hour
    let clock = ObservedClock ()
    let struct (slow, executor) = TestSchema.createGatedExecutor ()
    let session = startConnectionWithClock clock executor withIdleTimeout
    use _ = session.Scope
    do! untilWaiting clock session (fun () -> initialize session)

    // Start an operation that ends by itself, long after the last message of the client
    do! untilWaitingDuringOperation clock (fun () -> subscribe session "1" "{ fast ... @defer { slow } }")
    let! initial = receive session
    Assert.Equal (MessageTypes.Next, initial.Type)
    clock.Advance (3.0 * idleTimeout)
    do!
        untilWaiting clock session (fun () ->
            slow.SetResult "slow"
            Task.CompletedTask
        )

    // The client has the whole time from then on
    do! session |> assertClosedWhenIdle clock
}

[<Fact>]
let ``The time starts with the last end of several operations, even when an earlier one is recorded after it`` () : Task = task {
    // Open a connection that may be idle for an hour, and start two subscriptions that end when the test wants
    let clock = ObservedClock ()
    let observers = ConcurrentQueue<IObserver<obj>> ()
    let source =
        { new IObservable<obj> with
            member _.Subscribe observer =
                observers.Enqueue observer
                Disposable.Empty }
    let session = startConnectionWithClock clock (TestSchema.createExecutorWithSource source) withIdleTimeout
    use _ = session.Scope
    do! untilWaiting clock session (fun () -> initialize session)
    for number in 1..2 do
        do! untilWaitingDuringOperation clock (fun () -> subscribe session $"%d{number}" "subscription { events }")
        do!
            (fun () -> observers.Count = number)
            |> waitUntil (fun () -> $"The subscription %d{number} did not start")
    let subscriptions = observers.ToArray ()

    // The first one ends, but does not get to record the time that it has taken
    use canRecord = new ManualResetEventSlim ()
    let firstEnded = TaskCompletionSource TaskCreationOptions.RunContinuationsAsynchronously
    clock.OnTimestamp <-
        fun () ->
            firstEnded.SetResult ()
            canRecord.Wait longestStop |> ignore
    let passed = TimeSpan.FromMinutes 1.0
    try
        subscriptions[0].OnCompleted ()
        do! waitForTask timeout "The first subscription did not end" firstEnded.Task

        // The second one ends half an hour later, and records that
        clock.Advance (TimeSpan.FromMinutes 30.0)
        let secondEnded = TaskCompletionSource TaskCreationOptions.RunContinuationsAsynchronously
        clock.OnTimestamp <- secondEnded.SetResult
        subscriptions[1].OnCompleted ()
        do! waitForTask timeout "The second subscription did not end" secondEnded.Task
        clock.OnTimestamp <- ignore

        // A minute later the first one does too
        clock.Advance passed
        do!
            untilWaiting clock session (fun () ->
                canRecord.Set ()
                Task.CompletedTask
            )
    finally
        // Also when a check has failed, as the first subscription would hold its thread otherwise
        canRecord.Set ()

    // The client still has the whole time from the end of the second one
    do! session |> assertClosedWhenIdleFor passed clock
}

/// The connection does not show when an operation has recorded its end, so the test before this one cannot tell for sure that they come in this order
[<Fact>]
let ``An earlier end that is recorded after a later one does not replace it`` () =
    // Record the ends out of order
    let lastEnd = LatestTimestamp 1L
    lastEnd.Record 3L
    lastEnd.Record 2L

    // The later one stays
    Assert.Equal (3L, lastEnd.Value)

[<Fact>]
let ``A message that comes at the moment when the connection would be closed keeps it open`` () : Task = task {
    // Open a connection that may be idle for an hour
    let clock = ObservedClock ()
    let session = startConnectionWithClock clock TestSchema.executor withIdleTimeout
    use _ = session.Scope
    do! untilWaiting clock session (fun () -> initialize session)

    // The client sends a ping while the connection asks whether the time has passed. The server has queued it once it asks for the next message
    let receives = session.Socket.StartedReceives
    clock.OnTimestamp <-
        fun () ->
            clock.OnTimestamp <- ignore
            session.Socket.EnqueueText """{"type":"ping"}"""
            SpinWait.SpinUntil ((fun () -> session.Socket.StartedReceives > receives), timeout) |> ignore
    clock.Advance idleTimeout

    // The connection answers it and stays open
    let! pong = receive session
    Assert.Equal (MessageTypes.Pong, pong.Type)
    do! pingPong session
    Assert.Equal (ValueNone, session.Socket.ServerCloseStatus)

    // Close the connection
    do! closeFromClient session
}

[<Fact>]
let ``An idle client whose authentication has expired is told to authenticate again`` () : Task = task {
    // Open a connection that may be idle for an hour, with an authentication that is valid for longer
    let clock = ObservedClock ()
    let session =
        startConnectionWithClock clock TestSchema.executor (withIdleTimeout >> acceptUntil (clock.GetUtcNow () + 2.0 * idleTimeout))
    use _ = session.Scope
    do! initialize session
    // One timer is for the authentication, and the other one for the client
    do!
        (fun () -> clock.TimersFor WebSocketConnectionLimits.ClockCheckInterval = 2)
        |> waitUntil (fun () -> "The connection does not wait for its client")

    // The clock is set forward right when the client has been idle for the whole time, so the timer of the authentication is late
    clock.OnTimestamp <- fun () -> clock.SetForwardBy <- 2.0 * idleTimeout
    clock.Advance idleTimeout

    // The connection ends because of the authentication
    do! waitForTask timeout "The connection of the idle client did not end" session.Run
    do! assertExpired session
}

[<Fact>]
let ``An idle timeout that is not positive fails when the middleware is created`` () =
    // Create the middleware with an invalid timeout
    let error =
        Assert.Throws<ArgumentOutOfRangeException> (fun () ->
            createMiddleware (fun options -> { options with IdleTimeout = ValueSome TimeSpan.Zero })
        )

    // The error names the option
    Assert.Contains (nameof Unchecked.defaultof<GraphQLTransportWSOptions>.IdleTimeout, error.Message, StringComparison.Ordinal)
