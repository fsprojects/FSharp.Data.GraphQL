module FSharp.Data.GraphQL.Tests.AspNetCore.WebSocketConnectionTests.AuthenticationExpirationTests

open System
open System.Net.WebSockets
open System.Reactive.Disposables
open System.Threading
open System.Threading.Tasks
open Microsoft.Extensions.Time.Testing
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Server.AspNetCore
open FSharp.Data.GraphQL.Types
open FSharp.Data.GraphQL.Shared.WebSockets
open FSharp.Data.GraphQL.Tests.AspNetCore
open FSharp.Data.GraphQL.Tests.AspNetCore.WebSocketConnectionTests.Common

// How a connection ends once the authentication of its client expires. The handler of connection_init tells when that is; the tests of
// the endpoint take the time from the authentication of the handshake.

let private acceptUntil (expires : DateTimeOffset) =
    withConnectionInitHandler (fun _ _ _ -> Task.FromResult (ConnectionInitResult.AcceptedUntil (expires, ValueNone)))

/// Calls the function for every operation that runs, before it does
let private onOperation (action : unit -> unit) (options : GraphQLOptions<Root>) = {
    options with
        RootFactory =
            fun context ->
                action ()
                options.RootFactory context
}

/// A clock that the test sets, and whose timers never fire, as those of a computer that has just woken up have not yet
type private LateClock () =
    inherit TimeProvider ()

    member val Now = DateTimeOffset.UnixEpoch with get, set

    override this.GetUtcNow () = this.Now
    override _.CreateTimer (callback, state, _, _) =
        TimeProvider.System.CreateTimer (callback, state, Timeout.InfiniteTimeSpan, Timeout.InfiniteTimeSpan)

/// The source of a subscription, whose observer the test gets, and which does not stop before the event is set
type private HeldSource (released : ManualResetEventSlim) =
    let mutable observer : IObserver<obj> voption = ValueNone

    /// The observer of the subscription, once it has started
    member _.Observer = observer

    interface IObservable<obj> with
        member _.Subscribe subscriber =
            observer <- ValueSome subscriber
            Disposable.Create (fun () -> released.Wait ())

/// An executor with an object whose field waits for the task, and with a text that takes as much room as a large pong
let private createExecutorWaitingFor (slow : Task<string>) =
    // The resolver of a deferred field itself runs before the initial result, so the slow field is one of the object
    let slowType =
        Define.Object<Root> ("Slow", [ Define.AsyncField ("value", StringType, fun _ (_ : Root) -> Async.AwaitTask slow) ])
    let query =
        Define.Object<Root> (
            "Query",
            [
                Define.Field ("text", StringType, fun _ (_ : Root) -> String ('x', largePongSize))
                Define.Field ("slow", Nullable slowType, fun _ (root : Root) -> Some root)
            ]
        )
    Executor (Schema<Root> query)

/// Checks that the message is the initial result of an operation of that executor, whose deferred part is still to come
let private assertInitial (message : ReceivedMessage) =
    Assert.Equal (MessageTypes.Next, message.Type)
    let payload = wantValueSome message.Payload
    Assert.Equal (largePongSize, payload.GetProperty("data").GetProperty("text").GetString().Length)
    Assert.True (payload.GetProperty("hasNext").GetBoolean (), "The initial result does not tell that there is a deferred part")

let private waitUntilExpirationIsLogged (logger : RecordingLogger) =
    (fun () ->
        logger.Entries
        |> Seq.exists (fun struct (_, entry) -> entry.StartsWith ("Closing the connection, since the authentication", StringComparison.Ordinal))
    )
    |> waitUntil (fun () -> "The authentication of the client did not expire")

/// Checks that the connection was closed because of the authentication, and not for another reason
let private assertExpired (session : Session) : Task = task {
    do! session.Run
    Assert.Equal (ValueSome (enum<WebSocketCloseStatus> CustomWebSocketStatus.Forbidden), session.Socket.ServerCloseStatus)
    Assert.Equal ("Authentication expired", session.Socket.CloseStatusDescription)
}

[<Fact>]
let ``A connection is closed with 4403 when the authentication of its client expires, and not before`` () : Task = task {
    // Open a connection for an hour
    let clock = FakeTimeProvider ()
    let session = startConnectionWithClock clock (acceptUntil (clock.GetUtcNow().AddHours 1.0))
    use _ = session.Scope
    do! initialize session

    // A minute before the time it still works
    clock.Advance (TimeSpan.FromMinutes 59.0)
    session.Socket.EnqueueText """{"type":"ping"}"""
    let! pong = receive session
    Assert.Equal (MessageTypes.Pong, pong.Type)
    Assert.Equal (ValueNone, session.Socket.ServerCloseStatus)

    // Then it ends, although the client is still there
    do! session.Run |> advanceUntilEnd clock "The connection did not end with the authentication of its client"
    do! assertExpired session
}

[<Fact>]
let ``A running subscription does not keep the connection of a client whose authentication has expired`` () : Task = task {
    // Open a connection for an hour
    let clock = FakeTimeProvider ()
    let session = startConnectionWithClock clock (acceptUntil (clock.GetUtcNow().AddHours 1.0))
    use _ = session.Scope
    do! initialize session

    // Start a subscription that does not end by itself. The pong shows that the server has handled it
    subscribe session "1" """subscription { watchMoon(id: "1") { id isMoon } }"""
    session.Socket.EnqueueText """{"type":"ping"}"""
    let! pong = receive session
    Assert.Equal (MessageTypes.Pong, pong.Type)

    // It ends with the authentication
    do! session.Run |> advanceUntilEnd clock "The connection did not end with the authentication of its client"
    do! assertExpired session
}

[<Fact>]
let ``The message handled when the authentication expires is still answered, and the operation after it does not run`` () : Task = task {
    // Open a connection for an hour, whose ping handler waits for the test
    let clock = FakeTimeProvider ()
    let struct (gate, handler) = gatedPingHandler ()
    let handling = TaskCompletionSource TaskCreationOptions.RunContinuationsAsynchronously
    let signallingHandler : PingHandler = fun services payload ->
        handling.SetResult ()
        handler services payload
    let operations = ref 0
    let session =
        startConnectionWithClock
            clock
            (acceptUntil (clock.GetUtcNow().AddHours 1.0)
             >> withPingHandler signallingHandler
             >> onOperation (fun () -> Interlocked.Increment operations |> ignore))
    use _ = session.Scope
    do! initialize session

    // The server is handling a ping, and an operation waits behind it. That both are read does not tell that the ping is being handled
    session.Socket.EnqueueText """{"type":"ping"}"""
    subscribe session "1" """{ hero(id: "1000") { name } }"""
    do! waitForTask timeout "The server did not handle the ping" handling.Task
    let bothRead = 1 + 2
    do!
        (fun () -> session.Socket.DeliveredMessages = bothRead)
        |> waitUntil (fun () -> "The server did not read the ping and the operation")

    // The authentication expires before the ping is answered
    clock.Advance (TimeSpan.FromHours 1.0)
    gate.SetResult ()
    do! session.Run |> advanceUntilEnd clock "The connection did not end with the authentication of its client"
    do! assertExpired session

    // The client gets the pong and nothing else
    let! pong = receive session
    Assert.Equal (MessageTypes.Pong, pong.Type)
    Assert.Equal (1 + 1, session.Socket.SentFrames)
    Assert.Equal (0, operations.Value)
}

[<Fact>]
let ``No operation runs once the authentication has expired, even when the timer for it is late`` () : Task = task {
    // Open a connection for an hour
    let clock = LateClock ()
    let operations = ref 0
    let session =
        startConnectionWithClock
            clock
            (acceptUntil (clock.Now.AddHours 1.0)
             >> onOperation (fun () -> Interlocked.Increment operations |> ignore))
    use _ = session.Scope
    do! initialize session

    // The client sends an operation after the computer has slept for longer than that
    clock.Now <- clock.Now.AddHours 2.0
    subscribe session "1" """{ hero(id: "1000") { name } }"""

    // The connection ends without running it
    do! waitForTask timeout "The connection did not end with the authentication of its client" session.Run
    do! assertExpired session
    Assert.Equal (1, session.Socket.SentFrames)
    Assert.Equal (0, operations.Value)
}

/// Without the result, the client would not know that a mutation with a deferred part has had an effect, and it would run it again after it has
/// connected again if the operation were not complete
[<Fact>]
let ``An operation with a deferred part that is running when the authentication expires still sends its initial result and ends`` () : Task = task {
    // Open a connection whose authentication expires while an operation runs
    let clock = FakeTimeProvider ()
    let session =
        startConnectionWithClock
            clock
            (acceptUntil (clock.GetUtcNow().AddHours 1.0)
             >> onOperation (fun () -> clock.Advance (TimeSpan.FromHours 1.0)))
    use _ = session.Scope
    do! initialize session

    // Run it
    subscribe session "1" """{ hero(id: "1000") { name homePlanet @defer } }"""
    do! waitForTask timeout "The connection did not end with the authentication of its client" session.Run
    do! assertExpired session

    // The client gets what is not deferred, and learns that there would have been more
    let! initial = receive session
    Assert.Equal (MessageTypes.Next, initial.Type)
    let payload = wantValueSome initial.Payload
    Assert.Equal ("Luke Skywalker", payload.GetProperty("data").GetProperty("hero").GetProperty("name").GetString ())
    Assert.True (payload.GetProperty("hasNext").GetBoolean (), "The initial result does not tell that the deferred part is missing")
    let! complete = receive session
    Assert.Equal (MessageTypes.Complete, complete.Type)
    Assert.Equal (1 + 2, session.Socket.SentFrames)
}

/// As above, when the authentication expires while the deferred part is still awaited
[<Fact>]
let ``An operation whose deferred part is still running when the authentication expires is completed`` () : Task = task {
    // Open a connection for an hour
    let clock = FakeTimeProvider ()
    let slow = TaskCompletionSource<string> TaskCreationOptions.RunContinuationsAsynchronously
    let session =
        startConnectionWithClockAnd clock (createExecutorWaitingFor slow.Task) (acceptUntil (clock.GetUtcNow().AddHours 1.0))
    use _ = session.Scope
    do! initialize session

    // Run an operation whose deferred part does not end
    subscribe session "1" "{ text slow @defer { value } }"
    let! initial = receive session
    assertInitial initial

    // It is complete before the connection is closed
    do! session.Run |> advanceUntilEnd clock "The connection did not end with the authentication of its client"
    do! assertExpired session
    let! complete = receive session
    Assert.Equal (MessageTypes.Complete, complete.Type)
    Assert.Equal (ValueSome "1", complete.Id)
    Assert.Equal (0, session.Socket.Sent.Count)
    slow.SetResult "too late"
}

/// As above, when the client is slow to read
[<Fact>]
let ``The initial result of an operation with a deferred part is sent when the authentication expires while it waits for room`` () : Task = task {
    // Open a connection for an hour
    let clock = FakeTimeProvider ()
    let logger = RecordingLogger ()
    let slow = TaskCompletionSource<string> TaskCreationOptions.RunContinuationsAsynchronously
    let session =
        startConnectionLoggingWithClock logger clock (createExecutorWaitingFor slow.Task) (acceptUntil (clock.GetUtcNow().AddHours 1.0))
    use _ = session.Scope
    do! initialize session

    // The client stops reading, so that the result of its operation has to wait for room
    session.Socket.BlockSends ()
    let pongs = handledWithoutReading - 1
    for number in 1..pongs do
        session.Socket.EnqueueText (numberedPing number largePongSize)
    subscribe session "1" "{ text slow @defer { value } }"
    do!
        (fun () ->
            logger.Entries
            |> Seq.exists (fun struct (_, entry) -> entry.StartsWith ("<- Response: Next", StringComparison.Ordinal))
        )
        |> waitUntil (fun () -> "The server did not prepare the initial result")

    // The authentication expires before the client reads again
    clock.Advance (TimeSpan.FromHours 1.0)
    do! waitUntilExpirationIsLogged logger
    session.Socket.ResumeSends ()
    do! waitForTask timeout "The connection did not end with the authentication of its client" session.Run
    do! assertExpired session

    // The client gets the result, and learns that the operation is over
    for _ in 1..pongs do
        let! pong = receive session
        Assert.Equal (MessageTypes.Pong, pong.Type)
    let! initial = receive session
    assertInitial initial
    let! complete = receive session
    Assert.Equal (MessageTypes.Complete, complete.Type)
    slow.SetResult "too late"
}

[<Fact>]
let ``A connection is closed with 4403 even when the clock is set back after the authentication has expired`` () : Task = task {
    // Open a connection for an hour, whose ping handler waits for the test
    let clock = FakeTimeProvider ()
    let logger = RecordingLogger ()
    let struct (gate, handler) = gatedPingHandler ()
    let handling = TaskCompletionSource TaskCreationOptions.RunContinuationsAsynchronously
    let signallingHandler : PingHandler = fun services payload ->
        handling.SetResult ()
        handler services payload
    let session =
        startConnectionLoggingWithClock
            logger
            clock
            TestSchema.executor
            (acceptUntil (clock.GetUtcNow().AddHours 1.0) >> withPingHandler signallingHandler)
    use _ = session.Scope
    do! initialize session

    // The authentication expires while a ping is handled, and the clock is set back before the connection ends
    session.Socket.EnqueueText """{"type":"ping"}"""
    do! waitForTask timeout "The server did not handle the ping" handling.Task
    clock.Advance (TimeSpan.FromHours 1.0)
    do! waitUntilExpirationIsLogged logger
    clock.AdjustTime (clock.GetUtcNow().AddHours -1.0)
    gate.SetResult ()

    // The client is told all the same
    do! waitForTask timeout "The connection did not end with the authentication of its client" session.Run
    do! assertExpired session
}

[<Fact>]
let ``A subscription does not start when the authentication expires while it is prepared`` () : Task = task {
    // Open a connection whose authentication expires while an operation runs, before the timer for it ends
    let clock = LateClock ()
    use released = new ManualResetEventSlim (true)
    let source = HeldSource released
    let session =
        startConnectionWithClockAnd
            clock
            (TestSchema.createExecutorWithSource source)
            (acceptUntil (clock.Now.AddHours 1.0)
             >> onOperation (fun () -> clock.Now <- clock.Now.AddHours 1.0))
    use _ = session.Scope
    do! initialize session

    // Start a subscription, which ends the connection instead
    subscribe session "1" "subscription { events }"
    do! waitForTask timeout "The connection did not end with the authentication of its client" session.Run
    do! assertExpired session
    Assert.Equal (ValueNone, source.Observer)
}

[<Fact>]
let ``A running subscription sends no event once the authentication has expired, even when the timer for it is late`` () : Task = task {
    // Open a connection for an hour
    let clock = LateClock ()
    use released = new ManualResetEventSlim (true)
    let source = HeldSource released
    let session =
        startConnectionWithClockAnd clock (TestSchema.createExecutorWithSource source) (acceptUntil (clock.Now.AddHours 1.0))
    use _ = session.Scope
    do! initialize session

    // Start a subscription, which has an event
    subscribe session "1" "subscription { events }"
    do!
        (fun () -> source.Observer.IsSome)
        |> waitUntil (fun () -> "The subscription did not start")
    let observer = wantValueSome source.Observer
    observer.OnNext "in time"
    let! next = receive session
    Assert.Equal (MessageTypes.Next, next.Type)

    // The next event comes after the computer has slept for longer than the authentication lasts. The connection ends instead of sending it
    clock.Now <- clock.Now.AddHours 2.0
    observer.OnNext "late"
    do! waitForTask timeout "The connection did not end with the authentication of its client" session.Run
    do! assertExpired session
    Assert.Equal (1 + 1, session.Socket.SentFrames)
}

[<Fact>]
let ``An event that finds room only once the authentication has expired is not sent, even when the timer for it is late`` () : Task = task {
    // Open a connection for an hour, whose client stops reading
    let clock = LateClock ()
    let logger = RecordingLogger ()
    use released = new ManualResetEventSlim (true)
    let source = HeldSource released
    let session =
        startConnectionLoggingWithClock logger clock (TestSchema.createExecutorWithSource source) (acceptUntil (clock.Now.AddHours 1.0))
    use _ = session.Scope
    do! initialize session
    session.Socket.BlockSends ()

    // Start a subscription whose last event waits for room
    subscribe session "1" "subscription { events }"
    do!
        (fun () -> source.Observer.IsSome)
        |> waitUntil (fun () -> "The subscription did not start")
    let observer = wantValueSome source.Observer
    for _ in 1..handledWithoutReading do
        observer.OnNext (String ('x', largePongSize))
    let preparedEvents () =
        logger.Entries
        |> Seq.where (fun struct (_, entry) -> entry.StartsWith ("<- Response: Next", StringComparison.Ordinal))
        |> Seq.length
    do!
        (fun () -> preparedEvents () = handledWithoutReading)
        |> waitUntil (fun () -> $"The server prepared {preparedEvents ()} of {handledWithoutReading} events")

    // The client reads again after the computer has slept for longer than the authentication lasts
    clock.Now <- clock.Now.AddHours 2.0
    session.Socket.ResumeSends ()
    do! waitForTask timeout "The connection did not end with the authentication of its client" session.Run
    do! assertExpired session

    // It gets the events that had room before that, and not the one that waited
    Assert.Equal (handledWithoutReading - 1, session.Socket.Sent.Count)
}

[<Fact>]
let ``A subscription that is slow to stop does not delay the close that tells the client to authenticate again`` () : Task = task {
    // Open a connection for an hour
    use released = new ManualResetEventSlim ()
    let clock = FakeTimeProvider ()
    let executor = TestSchema.createExecutorWithSource (HeldSource released)
    let session = startConnectionWithClockAnd clock executor (acceptUntil (clock.GetUtcNow().AddHours 1.0))
    use _ = session.Scope
    do! initialize session

    // Start a subscription whose source does not stop at once. The pong shows that the server has handled it
    subscribe session "1" "subscription { events }"
    session.Socket.EnqueueText """{"type":"ping"}"""
    let! pong = receive session
    Assert.Equal (MessageTypes.Pong, pong.Type)

    try
        // The client is told while the source still runs
        do!
            (fun () ->
                clock.Advance (TimeSpan.FromMinutes 10.0)
                session.Socket.ServerCloseStatus.IsSome
            )
            |> waitUntil (fun () -> "The connection was not closed while the source of its subscription was stopping")
        Assert.False (session.Run.IsCompleted, "The connection has ended before the source of its subscription")
    finally
        // Also when a check has failed, as the source would hold its thread for ever otherwise
        released.Set ()

    // The connection ends with the source
    do! waitForTask timeout "The connection did not end after the source of its subscription had stopped" session.Run
    do! assertExpired session
}

[<Fact>]
let ``A client that reads nothing does not hold an expired connection whose subscription is slow to stop`` () : Task = task {
    // Open a connection for an hour
    use released = new ManualResetEventSlim ()
    let clock = FakeTimeProvider ()
    let executor = TestSchema.createExecutorWithSource (HeldSource released)
    let session =
        startConnectionWithCloseTimeout (TimeSpan.FromMilliseconds 100.0) clock executor (acceptUntil (clock.GetUtcNow().AddHours 1.0))
    use _ = session.Scope
    do! initialize session

    // Start a subscription whose source does not stop at once, and stop reading. The waiting pong shows that the server has handled both messages
    session.Socket.BlockSends ()
    subscribe session "1" "subscription { events }"
    session.Socket.EnqueueText """{"type":"ping"}"""
    do!
        (fun () -> session.Socket.HasWaitingSend)
        |> waitUntil (fun () -> "The server did not answer the ping")

    try
        // The socket is aborted while the source still runs, as the close cannot reach the client
        do!
            (fun () ->
                clock.Advance (TimeSpan.FromMinutes 10.0)
                session.Socket.State = WebSocketState.Aborted
            )
            |> waitUntil (fun () -> "The socket was not aborted while the source of its subscription was stopping")
        Assert.False (session.Run.IsCompleted, "The connection has ended before the source of its subscription")
    finally
        // Also when a check has failed, as the source would hold its thread for ever otherwise
        released.Set ()

    // The connection ends with the source
    do! waitForTask timeout "The connection did not end after the source of its subscription had stopped" session.Run
}

[<Fact>]
let ``A client whose credentials have expired already is not acknowledged`` () : Task = task {
    // Open a connection whose handler does not look at the time itself
    let clock = FakeTimeProvider ()
    let session = startConnectionWithClock clock (acceptUntil (clock.GetUtcNow ()))
    use _ = session.Scope

    // Initialize it, which ends it
    session.Socket.EnqueueText """{"type":"connection_init"}"""
    do! waitForTask timeout "The connection did not end after a client with expired credentials initialized it" session.Run
    do! assertExpired session
    Assert.Equal (0, session.Socket.SentFrames)
}

/// A timer cannot wait that long
[<Fact>]
let ``Authentication that is valid for years does not disturb the connection`` () : Task = task {
    // Open a connection for as long as a date can tell
    let clock = FakeTimeProvider ()
    let session = startConnectionWithClock clock (acceptUntil DateTimeOffset.MaxValue)
    use _ = session.Scope
    do! initialize session

    // It still works after a year
    clock.Advance (TimeSpan.FromDays 365.0)
    session.Socket.EnqueueText """{"type":"ping"}"""
    let! pong = receive session
    Assert.Equal (MessageTypes.Pong, pong.Type)

    // It does not wait for the time when the client leaves
    do! closeFromClient session
    Assert.Equal (ValueSome WebSocketCloseStatus.NormalClosure, session.Socket.ServerCloseStatus)
}
