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
open FSharp.Data.GraphQL.Tests.AspNetCore.WebSocketConnectionTests.Common

let private idleTimeout = TimeSpan.FromHours 1.0

/// Almost as long as a connection may be idle
let private almostIdleTimeout = idleTimeout - TimeSpan.FromMinutes 1.0

let private withIdleTimeout (options : GraphQLOptions<Root>) = {
    options with
        WebsocketOptions = { options.WebsocketOptions with IdleTimeout = ValueSome idleTimeout }
}

// The connection looks at the clock whenever it starts to wait for its client, which it does again after every message, and when the timer of
// such a wait ends. Every time it sets the next timer, unless the client has been idle for too long. The clock moves on only once that timer is
// set, so the tests know to the minute when the connection is closed.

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

/// How often the connection may look for running operations before the test gives up on the one that has to end
let private mostChecksForEnd = 28

/// Moves the clock on from one check of the connection to the next, until a check finds no running operation, and returns the time that has passed.
/// An operation still counts as running for a moment after it has taken the time of its end, and that moment is long on a busy computer
let private untilNoneRuns (clock : ObservedClock) (session : Session) : Task<TimeSpan> = task {
    // The connection needs the time at a check only when no operation runs
    let noneRuns = TaskCompletionSource ()
    clock.OnTimestamp <- noneRuns.TrySetResult >> ignore
    let mutable checks = 0
    while not noneRuns.Task.IsCompleted do
        if checks = mostChecksForEnd then
            fail "The operation still counts as running although it has ended"
        if checks > 0 then
            do! Task.Delay (timeout / float mostChecksForEnd)
        do! session |> assertOpenAfter WebSocketConnectionLimits.ClockCheckInterval clock
        checks <- checks + 1
    clock.OnTimestamp <- ignore
    return float checks * WebSocketConnectionLimits.ClockCheckInterval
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

    // Start a subscription that does not end by itself
    do!
        untilWaiting clock session (fun () ->
            subscribe session "1" """subscription { watchMoon(id: "1") { id isMoon } }"""
            Task.CompletedTask
        )

    // Its client only waits for events, for longer than it may be idle
    for _ in 1..3 do
        do! session |> assertOpenAfter idleTimeout clock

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

    // The connection answers the next message only once it has removed the operation, which may still run for a moment after its last message
    do! untilWaiting clock session (fun () -> pingPong session)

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
    do!
        untilWaiting clock session (fun () -> task {
            subscribe session "1" "{ fast ... @defer { slow } }"
            let! initial = receive session
            Assert.Equal (MessageTypes.Next, initial.Type)
        })
    do! session |> assertOpenAfter (3.0 * idleTimeout) clock
    let ended = TaskCompletionSource TaskCreationOptions.RunContinuationsAsynchronously
    clock.OnTimestamp <- ended.SetResult
    slow.SetResult "slow"
    do! waitForTask timeout "The operation did not record the time of its end" ended.Task
    let! passed = session |> untilNoneRuns clock

    // The client has the whole time from then on
    do! session |> assertClosedWhenIdleFor passed clock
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
        do!
            untilWaiting clock session (fun () ->
                subscribe session $"%d{number}" "subscription { events }"
                (fun () -> observers.Count = number)
                |> waitUntil (fun () -> $"The subscription %d{number} did not start")
            )
    let subscriptions = observers.ToArray ()

    // The first one ends, but does not get to record the time that it has taken
    use canRecord = new ManualResetEventSlim ()
    let firstEnded = TaskCompletionSource TaskCreationOptions.RunContinuationsAsynchronously
    clock.OnTimestamp <-
        fun () ->
            firstEnded.SetResult ()
            canRecord.Wait ()
    subscriptions[0].OnCompleted ()
    do! waitForTask timeout "The first subscription did not end" firstEnded.Task

    // The second one ends half an hour later, and records that
    do! session |> assertOpenAfter (TimeSpan.FromMinutes 30.0) clock
    let secondEnded = TaskCompletionSource TaskCreationOptions.RunContinuationsAsynchronously
    clock.OnTimestamp <- secondEnded.SetResult
    subscriptions[1].OnCompleted ()
    do! waitForTask timeout "The second subscription did not end" secondEnded.Task
    clock.OnTimestamp <- ignore
    let beforeFirst = TimeSpan.FromMinutes 1.0
    do! session |> assertOpenAfter beforeFirst clock

    // Now the first one does too. The client still has the whole time from the end of the second one
    canRecord.Set ()
    let! passed = session |> untilNoneRuns clock
    do! session |> assertClosedWhenIdleFor (beforeFirst + passed) clock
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
