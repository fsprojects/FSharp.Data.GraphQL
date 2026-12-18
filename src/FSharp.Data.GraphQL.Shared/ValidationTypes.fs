namespace FSharp.Data.GraphQL.Validation

open System
open System.Collections.Generic
open System.Text.Json.Serialization
open System.Threading
open Microsoft.FSharp.Core.CompilerServices
open FsToolkit.ErrorHandling

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Extensions

[<Struct>]
type ValidationResult<'Err> =
    | Success
    | ValidationError of 'Err list

    member this.AsResult : Result<unit, 'Err list> =
        match this with
        | Success -> Ok ()
        | ValidationError errors -> Error errors

[<AutoOpen>]
module Result =

    type ResultBuilder with

        member inline _.Source (result : ValidationResult<'error>) = result.AsResult

/// <summary>
/// The number of errors beyond which <see cref="ValidationResult.collect"/> stops collecting on the current thread.
/// </summary>
/// <remarks>
/// <para>
/// Validation reports the first errors of a document only, but a rule that builds all of its errors before they are counted
/// does the work of all of them: a field with a thousand unknown arguments that is selected by two thousand fragment spreads
/// takes seconds and gigabytes to report a hundred errors.
/// </para>
/// <para>
/// The rules gather their errors with <see cref="ValidationResult.collect"/>, which stops once it holds more errors than the
/// limit, so the rule that finds too many errors stops where it is, however deep. The limit is kept per thread instead of
/// being passed to every rule, because the rules reach <see cref="ValidationResult.collect"/> through helpers that take no
/// context, and a document is validated on a single thread from start to end.
/// </para>
/// </remarks>
module internal ErrorLimit =

    let private limits = new ThreadLocal<int> (fun () -> Int32.MaxValue)

    /// The number of errors beyond which collecting stops: unlimited, unless a limit is in scope.
    let current () = limits.Value

    /// <summary>
    /// Limits the errors collected on the current thread until the returned scope is disposed, which restores the limit
    /// that was in scope before.
    /// </summary>
    /// <param name="limit">The number of errors beyond which collecting stops.</param>
    let within (limit : int) : IDisposable =
        let previous = limits.Value
        limits.Value <- limit
        { new IDisposable with
            member _.Dispose () = limits.Value <- previous
        }

    /// <summary>
    /// Changes the limit in scope on the current thread, for the collector that restores the limit itself.
    /// </summary>
    /// <param name="limit">The number of errors beyond which collecting stops.</param>
    let set (limit : int) = limits.Value <- limit

module ValidationResult =

    let (@@) (res1 : ValidationResult<'Err>) (res2 : ValidationResult<'Err>) : ValidationResult<'Err> =
        match res1, res2 with
        | Success, Success -> Success
        | Success, _ -> res2
        | _, Success -> res1
        | ValidationError e1, ValidationError e2 -> ValidationError (e1 @ e2)

    /// <summary>
    /// Call the given sequence of validations, accumulating any errors, and return one ValidationResult.
    /// </summary>
    /// <remarks>
    /// While validation of a document is running, the sequence is not called any further once more errors than validation
    /// reports are accumulated: the errors after them cannot change the result. The collectors called for the items share
    /// what is left of the limit, so that together with the errors already accumulated they exceed it by one at most,
    /// instead of each of them finding as many errors as the limit on its own.
    /// </remarks>
    let collect (f : 'T -> ValidationResult<'Err>) (xs : 'T seq) : ValidationResult<'Err> =
        // Appending to the accumulated list with @@ copies it on every step,
        // which makes a validation reporting many errors quadratic
        let limit = ErrorLimit.current ()
        let mutable errors = ListCollector<'Err> ()
        let mutable count = 0
        let mutable failed = false
        use items = xs.GetEnumerator ()
        try
            while count <= limit && items.MoveNext () do
                match f items.Current with
                | Success -> ()
                | ValidationError e ->
                    failed <- true
                    errors.AddMany e
                    count <- count + e.Length
                    if limit <> Int32.MaxValue then
                        ErrorLimit.set (max 0 (limit - count))
        finally
            ErrorLimit.set limit
        if failed then ValidationError (errors.Close ()) else Success

    let mapErrors (f : 'Err1 -> 'Err2) (res : ValidationResult<'Err1>) : ValidationResult<'Err2> =
        match res with
        | Success -> Success
        | ValidationError errors -> ValidationError (List.map f errors)

type internal GQLValidator<'Val> = 'Val -> ValidationResult<IGQLError>

module GQLValidator =

    let empty = fun _ -> Success

[<AbstractClass; Sealed>]
type AstError =

    /// <summary>Creates a validation error.</summary>
    /// <param name="message">The message of the error.</param>
    /// <param name="path">The reversed path of the selection that the error is about.</param>
    static member Create (message : string, ?path : FieldPath) : GQLProblemDetails = {
        Message = message
        Exception = ValueNone
        Path = path |> Skippable.ofOption |> Skippable.map List.rev
        Locations = Skip
        Extensions =
            Include (
                Dictionary<string, obj> ()
                |> GQLProblemDetails.SetErrorKind ErrorKind.Validation
            )
    }

    static member AsResult (message : string, ?path : FieldPath) =
        [ AstError.Create (message, ?path = path) ]
        |> ValidationResult.ValidationError
