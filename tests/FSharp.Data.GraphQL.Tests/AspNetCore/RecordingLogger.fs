namespace FSharp.Data.GraphQL.Tests.AspNetCore

open System
open System.Collections.Concurrent
open System.Collections.Generic
open Microsoft.Extensions.Logging

/// A logger that keeps the level and the message of every entry, and its exception if it has one, so that a test can look at what
/// was logged
type RecordingLogger () =
    let entries = ConcurrentQueue<struct (LogLevel * string)> ()
    let exceptions = ConcurrentQueue<struct (LogLevel * exn)> ()

    /// The entries in the order in which they were logged
    member _.Entries : IReadOnlyCollection<struct (LogLevel * string)> = entries

    /// The exceptions of the entries that have one, with the levels of these entries, in the order in which they were logged
    member _.Exceptions : IReadOnlyCollection<struct (LogLevel * exn)> = exceptions

    interface ILogger with
        member _.BeginScope<'TState> (_ : 'TState) : IDisposable = Unchecked.defaultof<IDisposable>
        member _.IsEnabled (_ : LogLevel) = true
        member _.Log<'TState> (level : LogLevel, _ : EventId, state : 'TState, ex : exn | null, formatter : Func<'TState, exn | null, string>) =
            entries.Enqueue (struct (level, formatter.Invoke (state, ex)))
            match ex with
            | null -> ()
            | ex -> exceptions.Enqueue (struct (level, ex))
