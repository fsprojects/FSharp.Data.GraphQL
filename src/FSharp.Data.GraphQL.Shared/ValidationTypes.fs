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
/// The number of errors beyond which <see cref="ValidationResult.collect"/> stops collecting for the document that the current
/// thread validates, and the number of errors found so far.
/// </summary>
/// <remarks>
/// <para>
/// Validation reports the first errors of a document only, but a rule that builds all of its errors before they are counted
/// does the work of all of them: a field with a thousand unknown arguments that is selected by two thousand fragment spreads
/// takes seconds and gigabytes to report the first <see cref="DocumentLimitsDefaults.MaxValidationErrors"/> of its two million
/// errors.
/// </para>
/// <para>
/// The rules gather their errors with <see cref="ValidationResult.collect"/>, which counts them for the whole document and
/// stops once there are more than the limit, so the rule that finds too many errors stops where it is, however deep. The
/// limit is not passed to every rule, because the rules reach <see cref="ValidationResult.collect"/> through helpers that
/// take no context.
/// </para>
/// <para>
/// The errors are counted over all the collections: however they are split between a selection and its children, or between
/// rules, nothing more is collected once there are too many, as the errors that follow cannot change the result. An error
/// that goes through several collections is counted once: a collection counts only the errors of a check that the
/// collections inside that check have not counted.
/// </para>
/// <para>
/// The validation of a document is not parallel: it runs on one thread from start to end. A server validates the documents of
/// several requests at the same time though, each on a thread of its own, so the limit is kept per thread: a single static
/// limit would be shared by all of them.
/// </para>
/// </remarks>
module internal ErrorLimit =

    /// The message of the error that ends the errors of a validation that stopped at the limit.
    [<Literal>]
    let AbortedMessage = "Too many validation errors, error limit reached. Validation aborted."

    /// The limit of the errors that are collected and the number of errors found, for the scope of a limit.
    [<Sealed>]
    type Scope
        /// <param name="limit">The number of errors beyond which collecting stops.</param>
        (limit : int) =

        /// The number of errors beyond which collecting stops.
        member _.Limit = limit

        /// The number of errors found so far, each counted once however many collections it went through.
        member val Count = 0 with get, set

        /// Whether more errors than the limit were found, after which no collecting goes on.
        member this.IsExhausted = this.Count > limit

    let private scopes = new ThreadLocal<Scope> (fun () -> Scope Int32.MaxValue)

    /// The scope of the limit that the current thread collects within: unlimited, unless a limit is in scope.
    let scope () = scopes.Value

    /// The number of errors beyond which collecting stops: unlimited, unless a limit is in scope.
    let current () = scopes.Value.Limit

    /// <summary>
    /// Limits the errors that the current thread collects until the returned scope is disposed, which restores the limit
    /// that was in scope before.
    /// </summary>
    /// <param name="limit">The number of errors beyond which collecting stops.</param>
    let within (limit : int) : IDisposable =
        let previous = scopes.Value
        scopes.Value <- Scope limit
        { new IDisposable with
            member _.Dispose () = scopes.Value <- previous
        }

    /// <summary>
    /// Whether a check finds no errors, for a check whose errors are not reported.
    /// </summary>
    /// <remarks>
    /// <para>
    /// The first error decides, so the check stops there: collecting all the errors of a large value to throw them away builds
    /// as many errors as the value has parts, however few of them validation reports.
    /// </para>
    /// <para>
    /// The check runs in a scope of its own, so that the errors it finds do not exhaust the limit of the validation: that would
    /// stop the collections that report the errors of the document, which would then be reported without any.
    /// </para>
    /// </remarks>
    /// <param name="check">The check, which is run once.</param>
    let inline passes ([<InlineIfLambda>] check : unit -> ValidationResult<'Err>) : bool =
        use _ = within 0
        (check ()).IsSuccess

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
    /// reports are found in the document: the errors after them cannot change the result. This holds for every collection of
    /// the document, not only for the one that accumulated them, so the nested and the following ones stop at once.
    /// </remarks>
    let collect (f : 'T -> ValidationResult<'Err>) (xs : 'T seq) : ValidationResult<'Err> =
        match xs with
        // Most of the lists of a document are empty: the arguments and the directives of most fields, the fields of every leaf
        | :? ('T list) as items when items.IsEmpty -> Success
        | _ ->
            // Seq.fold does not fit: it goes through all the items, and this has to stop at the limit. Joining the errors with @@
            // on every step, as a fold would, also copies those already found, so many errors would take quadratic time
            let scope = ErrorLimit.scope ()
            let mutable errors = ListCollector<'Err> ()
            let mutable failed = false
            use items = xs.GetEnumerator ()
            while not scope.IsExhausted && items.MoveNext () do
                let countedBefore = scope.Count
                match f items.Current with
                | Success -> ()
                | ValidationError e ->
                    failed <- true
                    errors.AddMany e
                    // The collections inside the check counted their errors as they found them, so only the others are counted
                    scope.Count <- scope.Count + max 0 (e.Length - (scope.Count - countedBefore))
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
                Dictionary<string, obj> (1, StringComparer.Ordinal)
                |> GQLProblemDetails.SetErrorKind ErrorKind.Validation
            )
    }

    static member AsResult (message : string, ?path : FieldPath) =
        [ AstError.Create (message, ?path = path) ]
        |> ValidationResult.ValidationError
