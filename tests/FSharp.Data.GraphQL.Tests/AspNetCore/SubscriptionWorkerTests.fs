module FSharp.Data.GraphQL.Tests.AspNetCore.SubscriptionWorkerTests

open System
open System.Collections.Immutable
open System.Reactive.Disposables
open System.Reactive.Linq
open System.Reactive.Subjects
open System.Text.Json.Serialization
open System.Threading
open System.Threading.Channels
open System.Threading.Tasks
open Microsoft.Extensions.Logging.Abstractions
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Execution
open FSharp.Data.GraphQL.Server.AspNetCore
open FSharp.Data.GraphQL.Server.AspNetCore.ObservableErrorHandling
open FSharp.Data.GraphQL.Shared.WebSockets

// Drives SubscriptionWorker over in-memory channels, standing in for the connection's sender and control loop.

let private subscriptionId = "1"
let private generation = 7
let private timeout = TimeSpan.FromSeconds 10.0

/// <summary>
/// Runs one <see cref="SubscriptionWorker{T}"/> and records what it sends to the client and what it reports to the control loop.
/// </summary>
type private Harness<'T>
    /// <param name="source">The events of the subscription.</param>
    /// <param name="payloads">Translates the events into payloads.</param>
    /// <param name="maxWaitingEvents">How many events may wait to be sent before the subscription ends with an error; any number by default.</param>
    /// <param name="maskUnexpectedErrors">Whether the errors that unexpected exceptions caused are masked, as they are by default.</param>
    /// <param name="room">Completed once the sender has room for the messages, which it has from the start by default.</param>
    (
        source : IObservable<'T>,
        payloads : ISubscriptionPayloads<'T>,
        [<Struct>] ?maxWaitingEvents : int,
        [<Struct>] ?maskUnexpectedErrors : bool,
        [<Struct>] ?room : Task
    ) =
    let outbound = Channel.CreateUnbounded<ServerMessage> ()
    let inbox = Channel.CreateUnbounded<ConnectionEvent> ()
    let cancellation = new CancellationTokenSource ()
    let room = room |> ValueOption.defaultValue Task.CompletedTask
    let mutable waitsForRoom = false
    let prepareMessage (cancellationToken : CancellationToken) (message : ServerMessage) : Task<unit -> unit> = task {
        Volatile.Write (&waitsForRoom, not room.IsCompleted)
        do! room.WaitAsync cancellationToken
        return fun () -> outbound.Writer.TryWrite message |> ignore
    }
    let worker =
        SubscriptionWorker<'T> (
            subscriptionId,
            generation,
            source,
            payloads,
            maxWaitingEvents,
            prepareMessage,
            inbox.Writer,
            maskUnexpectedErrors |> ValueOption.defaultValue true,
            NullLogger.Instance
        )

    let drain (reader : ChannelReader<'Event>) =
        let events = ImmutableArray.CreateBuilder<'Event> ()
        let mutable more = true
        while more do
            match reader.TryRead () with
            | true, event -> events.Add event
            | false, _ -> more <- false
        events.DrainToImmutable ()

    /// Starts the worker; the task ends with it
    member _.Run () = worker.RunAsync cancellation.Token
    /// Starts the worker, which has to send its result even when it is cancelled; the task ends with it
    member _.RunForResult () = worker.RunAsync (cancellation.Token, CancellationToken.None)
    /// Completed once the worker sends nothing more
    member _.ResultQueued = worker.ResultQueued
    /// Cancels the worker, as the client completing the subscription does
    member _.Cancel () = cancellation.Cancel ()
    /// Whether the worker has a message the sender has no room for
    member _.WaitsForRoom = Volatile.Read &waitsForRoom
    /// Waits until the worker has queued at least one message
    member _.WaitForMessage () : Task = task {
        use waitCancellation = new CancellationTokenSource (timeout)
        let! _ = outbound.Reader.WaitToReadAsync waitCancellation.Token
        ()
    }
    /// Takes the messages the worker has sent since the last call
    member _.SentMessages () = drain outbound.Reader
    /// Takes the events the worker has reported to the control loop since the last call
    member _.InboxEvents () = drain inbox.Reader

let private runToEnd (harness : Harness<'T>) : Task = task {
    let run = harness.Run ()
    do! waitForTask timeout "The worker did not end in time" run
    do! run
}

let private kindOf message =
    match message with
    | Next _ -> MessageTypes.Next
    | Complete _ -> MessageTypes.Complete
    | ServerError _ -> MessageTypes.Error
    | other -> $"%A{other}"

let private nextPayloads (messages : ImmutableArray<ServerMessage>) =
    messages
    |> ImmutableArray.vchoose (function
        | Next (_, payload) -> ValueSome payload
        | _ -> ValueNone
    )

let private deferredPayloads () : ISubscriptionPayloads<GQLDeferredResponseContent> =
    DeferredPayloads (NullLogger.Instance, NameValueLookup.ofList [ "items", upcast [||] ], [])

let private streamPayloads () : ISubscriptionPayloads<GQLSubscriptionResponseContent> = StreamPayloads NullLogger.Instance

let private itemsPath = [ box "items" ]

[<Fact>]
let ``A pending announced before the initial payload is emitted in the initial payload`` () : Task = task {
    let source = [ DeferredPending (itemsPath, ValueNone, true, 0); DeferredCompleted itemsPath ].ToObservable ()
    let harness = Harness (source, deferredPayloads ())
    do! runToEnd harness
    let messages = harness.SentMessages ()
    Assert.Equal<string> ([| MessageTypes.Next; MessageTypes.Next; MessageTypes.Next; MessageTypes.Complete |], messages |> Seq.map kindOf)

    let payloads = nextPayloads messages
    let initial, completed, final = payloads[0], payloads[1], payloads[2]
    initial.HasNext |> equals (Include true)
    (initial.Pending |> Skippable.toValueOption |> wantValueSome |> single).Path |> equals itemsPath
    (completed.Completed |> Skippable.toValueOption |> wantValueSome |> single).Errors |> equals Skip
    final.HasNext |> equals (Include false)

    Assert.Equal<ConnectionEvent> ([| SubscriptionEnded (subscriptionId, generation) |], harness.InboxEvents ())
}

[<Fact>]
let ``A source completing before any event still sends the initial payload first, then hasNext false and complete`` () : Task = task {
    let harness = Harness (Observable.Empty<GQLDeferredResponseContent> (), deferredPayloads ())
    do! runToEnd harness
    let messages = harness.SentMessages ()
    Assert.Equal<string> ([| MessageTypes.Next; MessageTypes.Next; MessageTypes.Complete |], messages |> Seq.map kindOf)

    let payloads = nextPayloads messages
    let initial, final = payloads[0], payloads[1]
    initial.HasNext |> equals (Include true)
    initial.Pending |> equals Skip
    final.HasNext |> equals (Include false)

    Assert.Equal<ConnectionEvent> ([| SubscriptionEnded (subscriptionId, generation) |], harness.InboxEvents ())
}

[<Fact>]
let ``A source failing before any event still sends the initial payload first, then error`` () : Task = task {
    let harness = Harness (Observable.Throw<GQLDeferredResponseContent> (InvalidOperationException "sensitive backend failure"), deferredPayloads ())
    do! runToEnd harness
    let messages = harness.SentMessages ()
    Assert.Equal<string> ([| MessageTypes.Next; MessageTypes.Error |], messages |> Seq.map kindOf)

    match messages[0], messages[1] with
    | Next (_, initial), ServerError (id, errors) ->
        initial.HasNext |> equals (Include true)
        id |> equals subscriptionId
        (errors |> single).Message |> equals UnexpectedObservableErrorMessage
    | messages -> fail $"Unexpected messages %A{messages}"

    Assert.Equal<ConnectionEvent> ([| SubscriptionEnded (subscriptionId, generation) |], harness.InboxEvents ())
}

[<Fact>]
let ``A source failing with an unexpected exception reports its message when masking is disabled`` () : Task = task {
    let source = Observable.Throw<GQLDeferredResponseContent> (InvalidOperationException "sensitive backend failure")
    let harness = Harness (source, deferredPayloads (), maskUnexpectedErrors = false)
    do! runToEnd harness
    let messages = harness.SentMessages ()
    Assert.Equal<string> ([| MessageTypes.Next; MessageTypes.Error |], messages |> Seq.map kindOf)

    match messages[1] with
    | ServerError (_, errors) -> (errors |> single).Message |> equals "sensitive backend failure"
    | message -> fail $"Unexpected message %A{message}"
}

[<Fact>]
let ``A subscription stream sends next per item and complete when the source completes`` () : Task = task {
    let source =
        [
            SubscriptionResult (NameValueLookup.ofList [ "value", upcast 1 ])
            SubscriptionResult (NameValueLookup.ofList [ "value", upcast 2 ])
        ]
            .ToObservable ()
    let harness = Harness (source, streamPayloads ())
    do! runToEnd harness
    let messages = harness.SentMessages ()
    Assert.Equal<string> ([| MessageTypes.Next; MessageTypes.Next; MessageTypes.Complete |], messages |> Seq.map kindOf)
    Assert.Equal<Skippable<obj voption>> (
        [|
            Include (ValueSome (box (NameValueLookup.ofList [ "value", upcast 1 ])))
            Include (ValueSome (box (NameValueLookup.ofList [ "value", upcast 2 ])))
        |],
        nextPayloads messages |> Seq.map _.Data
    )
    Assert.Equal<ConnectionEvent> ([| SubscriptionEnded (subscriptionId, generation) |], harness.InboxEvents ())
}

[<Fact>]
let ``A source whose Subscribe throws sends error, sends no next, and ends the subscription`` () : Task = task {
    let source =
        { new IObservable<GQLSubscriptionResponseContent> with
            member _.Subscribe _ = raise (InvalidOperationException "sensitive backend failure")
        }
    let harness = Harness (source, streamPayloads ())
    do! runToEnd harness
    match Assert.Single (harness.SentMessages ()) with
    | ServerError (id, errors) ->
        id |> equals subscriptionId
        (errors |> single).Message |> equals UnexpectedObservableErrorMessage
    | message -> fail $"Unexpected message %A{message}"
    Assert.Equal<ConnectionEvent> ([| SubscriptionEnded (subscriptionId, generation) |], harness.InboxEvents ())
}

[<Fact>]
let ``Cancelling the worker disposes the source, sends nothing further, and posts SubscriptionEnded`` () : Task = task {
    use subject = new Subject<GQLSubscriptionResponseContent> ()
    let harness = Harness (subject, streamPayloads ())
    let run = harness.Run ()
    // The worker subscribes on its own thread; an item published before that would reach nobody
    waitFor (fun () -> subject.HasObservers) 100 "The worker did not subscribe to the source in time"
    subject.OnNext (SubscriptionResult (NameValueLookup.ofList [ "value", upcast 1 ]))
    do! harness.WaitForMessage ()
    harness.Cancel ()
    do! waitForTask timeout "The worker did not end after cancellation" run
    do! run
    Assert.False (subject.HasObservers, "The source must be unsubscribed when the worker is cancelled")
    // An item published after the cancellation reaches nobody
    subject.OnNext (SubscriptionResult (NameValueLookup.ofList [ "value", upcast 2 ]))
    Assert.Equal<string> ([| MessageTypes.Next |], harness.SentMessages () |> Seq.map kindOf)
    Assert.Equal<ConnectionEvent> ([| SubscriptionEnded (subscriptionId, generation) |], harness.InboxEvents ())
}

[<Fact>]
let ``A source whose disposal throws still posts SubscriptionEnded`` () : Task = task {
    let source =
        { new IObservable<GQLSubscriptionResponseContent> with
            member _.Subscribe _ = Disposable.Create (fun () -> raise (InvalidOperationException "Boom disposing"))
        }
    let harness = Harness (source, streamPayloads ())
    let run = harness.Run ()
    harness.Cancel ()
    do! waitForTask timeout "The worker did not end after cancellation" run
    do! run
    Assert.Empty (harness.SentMessages ())
    Assert.Equal<ConnectionEvent> ([| SubscriptionEnded (subscriptionId, generation) |], harness.InboxEvents ())
}

let private resultOf (value : int) = NameValueLookup.ofList [ "value", upcast value ]

[<Fact>]
let ``A subscription ends with an error after the events that wait once more of them wait than may`` () : Task = task {
    // Start a worker that may keep three events waiting, for a client that does not read yet
    use subject = new Subject<GQLSubscriptionResponseContent> ()
    let room = TaskCompletionSource TaskCreationOptions.RunContinuationsAsynchronously
    let harness = Harness (subject, streamPayloads (), maxWaitingEvents = 3, room = room.Task)
    let run = harness.Run ()
    waitFor (fun () -> subject.HasObservers) 100 "The worker did not subscribe to the source in time"

    // Fill the queue: the worker waits for room with the first event, and three more may wait behind it
    subject.OnNext (SubscriptionResult (resultOf 1))
    waitFor (fun () -> harness.WaitsForRoom) 100 "The worker did not take the first event in time"
    for value in 2..4 do
        subject.OnNext (SubscriptionResult (resultOf value))
    Assert.True (subject.HasObservers, "The source must stay subscribed while no more events wait than may")

    // One event more ends the subscription
    subject.OnNext (SubscriptionResult (resultOf 5))
    waitFor (fun () -> not subject.HasObservers) 100 "The source must be unsubscribed once more events wait than may"

    // The client reads again: it gets the events that waited, and then the error
    room.SetResult ()
    do! run.WaitAsync timeout
    let messages = harness.SentMessages ()
    Assert.Equal<string> (
        [| MessageTypes.Next; MessageTypes.Next; MessageTypes.Next; MessageTypes.Next; MessageTypes.Error |],
        messages |> Seq.map kindOf
    )
    Assert.Equal<Skippable<obj voption>> (
        [| for value in 1..4 -> Include (ValueSome (box (resultOf value))) |],
        nextPayloads messages |> Seq.map _.Data
    )
    match messages[messages.Length - 1] with
    | ServerError (_, errors) ->
        Assert.Equal ("The subscription ended because too many of its events were waiting to be sent", (errors |> single).Message)
    | message -> fail $"Unexpected last message %A{message}"
    Assert.Equal<ConnectionEvent> ([| SubscriptionEnded (subscriptionId, generation) |], harness.InboxEvents ())
}

/// A source that takes until it is released to unsubscribe
type private SlowlyStoppingSource<'T> (source : IObservable<'T>) =
    let released = new ManualResetEventSlim ()
    let mutable isStopping = false

    /// Whether the source is being unsubscribed, or has been
    member _.IsStopping = Volatile.Read &isStopping

    /// Lets the source stop
    member _.Release () = released.Set ()

    interface IObservable<'T> with
        member _.Subscribe observer =
            let subscription = source.Subscribe observer
            Disposable.Create (fun () ->
                Volatile.Write (&isStopping, true)
                released.Wait ()
                subscription.Dispose ()
            )

    interface IDisposable with
        /// Releases the thread that waits when a test fails
        member _.Dispose () = released.Set ()

/// Publishes one event more than may wait for a client that does not read, to a worker of which one event may wait
let private publishTooManyEvents
    (subject : Subject<GQLSubscriptionResponseContent>)
    (source : SlowlyStoppingSource<GQLSubscriptionResponseContent>)
    (harness : Harness<GQLSubscriptionResponseContent>)
    : Task =
    task {
        waitFor (fun () -> subject.HasObservers) 100 "The worker did not subscribe to the source in time"
        // The worker waits for room with the first event, and the second one waits behind it
        subject.OnNext (SubscriptionResult (resultOf 1))
        waitFor (fun () -> harness.WaitsForRoom) 100 "The worker did not take the first event in time"
        subject.OnNext (SubscriptionResult (resultOf 2))
        // The third one is too many. The publisher can go on with its other subscribers at once, although the source has not stopped yet
        let publish = Task.Run (fun () -> subject.OnNext (SubscriptionResult (resultOf 3)))
        do! waitForTask timeout "The publisher waited for the source to be unsubscribed" publish
        waitFor (fun () -> source.IsStopping) 100 "The source must be unsubscribed once more events wait than may"
    }

/// Fails when the worker ends although its source has not stopped yet. A worker that does not wait for the source ends long before this returns
let private assertWaitsForSource (run : Task) : Task = task {
    let! _ = Task.WhenAny (run, Task.Delay 250)
    Assert.False (run.IsCompleted, "The subscription must not end before its source has stopped")
}

[<Fact>]
let ``A subscription with too many waiting events ends once its source has stopped, which the publisher does not wait for`` () : Task = task {
    // Start a worker for a client that does not read yet, and publish too many events
    use subject = new Subject<GQLSubscriptionResponseContent> ()
    use source = new SlowlyStoppingSource<GQLSubscriptionResponseContent> (subject)
    let room = TaskCompletionSource TaskCreationOptions.RunContinuationsAsynchronously
    let harness = Harness (source, streamPayloads (), maxWaitingEvents = 1, room = room.Task)
    let run = harness.Run ()
    do! publishTooManyEvents subject source harness

    // The client reads again, but the subscription does not end before its source has stopped
    room.SetResult ()
    do! assertWaitsForSource run
    Assert.Empty (harness.InboxEvents ())

    // The source stops, and then the client gets the error
    source.Release ()
    do! run.WaitAsync timeout
    Assert.False (subject.HasObservers, "The source must be unsubscribed when the subscription ends")
    Assert.Equal<string> ([| MessageTypes.Next; MessageTypes.Next; MessageTypes.Error |], harness.SentMessages () |> Seq.map kindOf)
    Assert.Equal<ConnectionEvent> ([| SubscriptionEnded (subscriptionId, generation) |], harness.InboxEvents ())
}

[<Fact>]
let ``A subscription with too many waiting events that is cancelled ends once its source has stopped`` () : Task = task {
    // Start a worker for a client that does not read, and publish too many events
    use subject = new Subject<GQLSubscriptionResponseContent> ()
    use source = new SlowlyStoppingSource<GQLSubscriptionResponseContent> (subject)
    let room = TaskCompletionSource ()
    let harness = Harness (source, streamPayloads (), maxWaitingEvents = 1, room = room.Task)
    let run = harness.Run ()
    do! publishTooManyEvents subject source harness

    // The client completes the subscription, but it does not end before its source has stopped
    harness.Cancel ()
    do! assertWaitsForSource run
    Assert.Empty (harness.InboxEvents ())

    // The source stops, and the subscription ends without a message
    source.Release ()
    do! run.WaitAsync timeout
    Assert.False (subject.HasObservers, "The source must be unsubscribed when the subscription ends")
    Assert.Empty (harness.SentMessages ())
    Assert.Equal<ConnectionEvent> ([| SubscriptionEnded (subscriptionId, generation) |], harness.InboxEvents ())
}

[<Fact>]
let ``Cancelling a worker that waits for room ends it without a message`` () : Task = task {
    // Start a worker that waits for room with its only event
    let room = TaskCompletionSource ()
    let harness = Harness (Observable.Return (SubscriptionResult (resultOf 1)), streamPayloads (), room = room.Task)
    let run = harness.Run ()
    waitFor (fun () -> harness.WaitsForRoom) 100 "The worker did not take the event in time"

    // The event is not sent, and the end is still reported
    harness.Cancel ()
    do! run.WaitAsync timeout
    Assert.Empty (harness.SentMessages ())
    Assert.Equal<ConnectionEvent> ([| SubscriptionEnded (subscriptionId, generation) |], harness.InboxEvents ())
}

[<Fact>]
let ``Cancelling the worker ends it before the next event, however many of them wait`` () : Task = task {
    // The translation of the first event cancels the worker
    let translated = ref 0
    let cancel = ref ignore
    let payloads =
        { new ISubscriptionPayloads<int> with
            member _.TryAbsorbBeforeInitial _ = false
            member _.Initial () = ValueNone
            member _.Translate _ =
                translated.Value <- translated.Value + 1
                cancel.Value ()
                ValueNone
            member _.Final () = ValueNone
        }

    // All the events wait before the worker takes the first one, since the source produces them while it is subscribed to
    let harness = Harness (Observable.Range (1, 10), payloads)
    cancel.Value <- harness.Cancel

    // The other nine events are neither translated nor sent
    do! runToEnd harness
    Assert.Equal (1, translated.Value)
    Assert.Empty (harness.SentMessages ())
    Assert.Equal<ConnectionEvent> ([| SubscriptionEnded (subscriptionId, generation) |], harness.InboxEvents ())
}

[<Fact>]
let ``The source is unsubscribed before the error of a subscription waits for room`` () : Task = task {
    // Start a worker that cannot translate its events, for a client that does not read yet
    use subject = new Subject<int> ()
    let payloads =
        { new ISubscriptionPayloads<int> with
            member _.TryAbsorbBeforeInitial _ = false
            member _.Initial () = ValueNone
            member _.Translate _ = raise (InvalidOperationException "Boom translating")
            member _.Final () = ValueNone
        }
    let room = TaskCompletionSource TaskCreationOptions.RunContinuationsAsynchronously
    let harness = Harness (subject, payloads, room = room.Task)
    let run = harness.Run ()
    waitFor (fun () -> subject.HasObservers) 100 "The worker did not subscribe to the source in time"

    // The first event fails the subscription, whose error waits for room
    subject.OnNext 1
    waitFor (fun () -> harness.WaitsForRoom) 100 "The worker did not report the failed translation in time"
    // Nobody reads the events any more, so they would only pile up until the client reads
    Assert.False (subject.HasObservers, "The source must be unsubscribed once the subscription has failed")

    // The client reads again and gets the error
    room.SetResult ()
    do! run.WaitAsync timeout
    Assert.Equal<string> ([| MessageTypes.Error |], harness.SentMessages () |> Seq.map kindOf)
    Assert.Equal<ConnectionEvent> ([| SubscriptionEnded (subscriptionId, generation) |], harness.InboxEvents ())
}

[<Fact>]
let ``The end of a subscription is reported before its last message is queued`` () : Task = task {
    // Record with every message how many events the worker has reported by the time it is queued. There are two messages, next and complete
    let inbox = Channel.CreateUnbounded<ConnectionEvent> ()
    let queued = ResizeArray<struct (string * int)> 2
    let prepareMessage _ message = Task.FromResult (fun () -> queued.Add (struct (kindOf message, inbox.Reader.Count)))
    let source = Observable.Return (SubscriptionResult (resultOf 1))
    let worker =
        SubscriptionWorker (subscriptionId, generation, source, streamPayloads (), ValueNone, prepareMessage, inbox.Writer, true, NullLogger.Instance)

    do! (worker.RunAsync CancellationToken.None).WaitAsync timeout

    // The client can use the id again as soon as it receives the complete, so the control loop must find the end reported by then
    Assert.Equal<struct (string * int)> ([| struct (MessageTypes.Next, 0); struct (MessageTypes.Complete, 1) |], queued)
}

[<Fact>]
let ``A cancelled worker that has to send its result does so without waiting for its source to stop`` () : Task = task {
    // Start a worker whose source has no event yet, and does not stop before the test lets it
    use released = new ManualResetEventSlim ()
    let source =
        Observable.Create<GQLDeferredResponseContent> (fun (_ : IObserver<GQLDeferredResponseContent>) ->
            Disposable.Create (fun () -> released.Wait ())
        )
    let harness = Harness (source, deferredPayloads ())
    let run = harness.RunForResult ()
    do! harness.WaitForMessage ()

    try
        // Cancel it
        harness.Cancel ()
        do! waitForTask timeout "The worker did not send its result while its source was stopping" harness.ResultQueued
        Assert.False (run.IsCompleted, "The worker has ended before its source")

        // The initial payload is not sent twice
        Assert.Equal<string> ([| MessageTypes.Next; MessageTypes.Complete |], harness.SentMessages () |> Seq.map kindOf)
    finally
        // Also when a check has failed, as the source would hold its thread for ever otherwise
        released.Set ()

    // It ends with the source
    do! waitForTask timeout "The worker did not end after its source had stopped" run
    Assert.Equal (0, harness.SentMessages().Length)
    Assert.Equal<ConnectionEvent> ([| SubscriptionEnded (subscriptionId, generation) |], harness.InboxEvents ())
}

/// A source during whose subscription something happens
let private whenSubscribed (action : unit -> unit) =
    { new IObservable<GQLDeferredResponseContent> with
        member _.Subscribe _ =
            action ()
            Disposable.Empty
    }

/// Runs the worker, which has to send its result even when it is cancelled, to its end
let private runForResultToEnd (harness : Harness<'T>) : Task = task {
    let run = harness.RunForResult ()
    do! waitForTask timeout "The worker did not end in time" run
    Assert.Equal<ConnectionEvent> ([| SubscriptionEnded (subscriptionId, generation) |], harness.InboxEvents ())
}

let private assertUnexpectedError (message : ServerMessage) =
    match message with
    | ServerError (id, errors) ->
        id |> equals subscriptionId
        (errors |> single).Message |> equals UnexpectedObservableErrorMessage
    | message -> fail $"Unexpected message %A{message}"

[<Fact>]
let ``A cancelled worker that has to send its result ends with an error when its source fails at the same time`` () : Task = task {
    let cancel = ref ignore
    let source =
        whenSubscribed (fun () ->
            cancel.Value ()
            raise (InvalidOperationException "sensitive backend failure")
        )
    let harness = Harness (source, deferredPayloads ())
    cancel.Value <- harness.Cancel
    do! runForResultToEnd harness

    let messages = harness.SentMessages ()
    Assert.Equal<string> ([| MessageTypes.Next; MessageTypes.Error |], messages |> Seq.map kindOf)
    assertUnexpectedError messages[1]
}

[<Fact>]
let ``A cancelled worker that has to send its result ends with an error when there is no result to send`` () : Task = task {
    let payloads =
        { new ISubscriptionPayloads<GQLDeferredResponseContent> with
            member _.Initial () = raise (InvalidOperationException "sensitive backend failure")
            member _.TryAbsorbBeforeInitial _ = false
            member _.Translate _ = ValueNone
            member _.Final () = ValueNone
        }
    let cancel = ref ignore
    let harness = Harness (whenSubscribed (fun () -> cancel.Value ()), payloads)
    cancel.Value <- harness.Cancel
    do! runForResultToEnd harness

    Assert.Single (harness.SentMessages ()) |> assertUnexpectedError
}
