// The MIT License (MIT)
// Copyright (c) 2016 Bazinga Technologies Inc
module FSharp.Data.GraphQL.Execution

open System
open System.Collections.Concurrent
open System.Collections.Generic
open System.Collections.Immutable
open System.Diagnostics
open System.Runtime.CompilerServices
open System.Text.Json
open System.Threading
open FSharp.Control.Reactive
open FsToolkit.ErrorHandling

open FSharp.Data.GraphQL.Ast
open FSharp.Data.GraphQL.Errors
open FSharp.Data.GraphQL.Helpers
open FSharp.Data.GraphQL.Types
open FSharp.Data.GraphQL.Types.Patterns
open FSharp.Data.GraphQL

let private collectDefaultArgValue acc (argDef : InputFieldDef) =
    match argDef.DefaultValue with
    | ValueSome defVal -> Map.add argDef.Name defVal acc
    | ValueNone -> acc

/// <summary>
/// Tells whether the query gives an argument a variable that the request omits.
/// </summary>
/// <remarks>
/// Such a variable is not a value, so the argument is as if it was not written. A variable that the operation does not declare has
/// no entry among the variables either, so it looks the same here: validation rejects it before any argument is coerced.
/// </remarks>
let private isOmittedVariable (variables : IReadOnlyDictionary<string, obj>) (argument : Argument) =
    match argument.Value with
    | VariableName variableName -> not (variables.ContainsKey variableName)
    | _ -> false

/// <summary>
/// Coerces the value that the query gives to an argument.
/// </summary>
/// <remarks>
/// <para>
/// The default value is for an argument that has no value: a variable that the request omits is not a value, so the argument is
/// as if it was not written. A <see langword="null"/> is a value, the one of a literal and the one of a variable alike.
/// </para>
/// <para>
/// So a mandatory argument refuses a <see langword="null"/> even if it has a default value: validation lets a nullable variable
/// through for such an argument. This is checked here and not in the function that the argument is compiled into, as an input object
/// that has the same definition for a field replaces that function.
/// </para>
/// </remarks>
let internal argumentValue inputContext (variables : IReadOnlyDictionary<string, obj>) (argDef : InputFieldDef) (argument : Argument) =
    if isOmittedVariable variables argument then
        match argDef.DefaultValue with
        | ValueSome value -> Ok value
        | ValueNone -> Ok null
    else
        match argDef.ExecuteInput inputContext argument.Value variables with
        // Only the GraphQL definition tells whether a null is allowed. An option as the .NET type of the argument does not allow it:
        // the values of a mandatory custom scalar may be options themselves
        | Ok null when not (argDef.TypeDef :? NullableDef) ->
            Error [
                {
                    CoercionError.InputSource = Argument argDef
                    Message = $"Non-nullable argument '%s{argDef.Name}' expected value of type '%s{string argDef.TypeDef}', but got 'null'."
                    ErrorKind = InputCoercion
                    Path = []
                    FieldErrorDetails = ValueNone
                }
                :> IGQLError
            ]
        | result -> result

let private getArgumentValues
    (argDefs : InputFieldDef[])
    (args : Argument list)
    (inputContext : InputExecutionContextProvider)
    (variables : ImmutableDictionary<string, obj>)
    : Result<Map<string, obj>, IGQLError list>
    =
    argDefs
    |> Array.fold
        (fun acc argdef ->
            match List.vtryFind (fun (a : Argument) -> a.Name = argdef.Name) args with
            | ValueSome argument -> validation {
                let! acc = acc
                and! arg = argumentValue inputContext variables argdef argument
                match arg with
                // A variable that the request omits gives no value, and there is no default value to take its place: the argument is as
                // if it was not written. A default value may be a null itself, which is as much a value as any other
                | null when isOmittedVariable variables argument && argdef.DefaultValue.IsValueNone -> return acc
                // A null is a value, so the argument has an entry that holds it, and a resolver tells it from an argument that is not there
                | v -> return Map.add argdef.Name v acc
              }
            | ValueNone -> validation {
                let! acc = acc
                return collectDefaultArgValue acc argdef
              }
        )
        (Ok Map.empty)

let private getOperation def =
    match def with
    | OperationDefinition odef -> ValueSome odef
    | _ -> ValueNone


/// Search through the Definitions in the given Document for an OperationDefinition with the given name.
/// Or, if there was no name given, and there is only one OperationDefinition in the Document, return that.
let internal findOperation doc opName =
    match doc.Definitions |> List.vchoose getOperation, opName with
    | [ def ], _ -> ValueSome def
    | defs, name -> defs |> List.vtryFind (fun def -> def.Name = name)

let private defaultResolveType possibleTypesFn abstractDef : obj -> ObjectDef =
    let possibleTypes = possibleTypesFn abstractDef
    let mapper =
        match abstractDef with
        | Union u -> u.ResolveValue
        | _ -> id
    fun value ->
        let mapped = mapper value
        possibleTypes
        |> Array.find (fun objdef ->
            match objdef.IsTypeOf with
            | ValueSome isTypeOf -> isTypeOf mapped
            | ValueNone -> false)

let private resolveInterfaceType possibleTypesFn (interfacedef : InterfaceDef) =
    match interfacedef.ResolveType with
    | ValueSome resolveType -> resolveType
    | ValueNone -> defaultResolveType possibleTypesFn interfacedef

let private resolveUnionType possibleTypesFn (uniondef : UnionDef) =
    match uniondef.ResolveType with
    | ValueSome resolveType -> resolveType
    | ValueNone -> defaultResolveType possibleTypesFn uniondef

let private createFieldContext objdef inputContext argDefs ctx (info : ExecutionInfo) (path : FieldPath) = result {
    let fdef = info.Definition
    let! args = getArgumentValues argDefs info.Ast.Arguments inputContext ctx.Variables
    return {
        ExecutionInfo = info
        Context = ctx.Context
        ReturnType = fdef.TypeDef
        ParentType = objdef
        Schema = ctx.Schema
        Args = args
        Variables = ctx.Variables
        Path = normalizeErrorPath path
    }
}

let private resolveField (execute : ExecuteField) (ctx : ResolveFieldContext) (parentValue : obj) =
    // A resolver can throw before it returns its value, as an asynchronous resolver throwing instead of returning its
    // computation does: that is an error of its own field, like a failed value. Thrown on, it would fail the whole
    // operation for a root field, discarding the root fields of a mutation already executed, and fail the parent field
    // instead of this one for a nested field
    let value =
        try
            execute ctx parentValue
        with e ->
            AsyncVal.Failure e
    if ctx.ExecutionInfo.IsNullable then
        value |> AsyncVal.map (objectOptionCast)
    else
        value
        |> AsyncVal.map (fun v -> if isNull v then ValueNone else ValueSome v)


type ResolverResult<'T> = Result<'T * IObservable<GQLDeferredResponseContent> voption * GQLProblemDetails list, GQLProblemDetails list>

/// <summary>
/// A deferred event stream whose leading <see cref="GQLDeferredResponseContent.DeferredPending"/> announcements are
/// known up front, so a containing payload can replay them before itself without subscribing first. Subscribing
/// yields the announcements, then the events.
/// </summary>
/// <remarks>
/// Kept private to the execution engine: outside of it the stream is an ordinary <see cref="IObservable{T}"/>, which
/// keeps <see cref="ResolverResult{T}"/> unchanged.
/// </remarks>
[<Sealed>]
type private AnnouncedEvents
    (announcements : GQLDeferredResponseContent list, events : IObservable<GQLDeferredResponseContent>)
    =
    member _.Announcements = announcements
    member _.Events = events

    interface IObservable<GQLDeferredResponseContent> with
        member _.Subscribe observer =
            match announcements with
            | [] -> events.Subscribe observer
            | _ -> (Observable.ofSeq announcements |> Observable.concat events).Subscribe observer

[<RequireQualifiedAccess>]
module private AnnouncedEvents =

    /// The announcements carried by the stream, none for a stream that does not carry any.
    let announcementsOf (events : IObservable<GQLDeferredResponseContent>) =
        match events with
        | :? AnnouncedEvents as announced -> announced.Announcements
        | _ -> []

    /// The stream without its announcements.
    let eventsOf (events : IObservable<GQLDeferredResponseContent>) =
        match events with
        | :? AnnouncedEvents as announced -> announced.Events
        | _ -> events

    /// The stream, announced by the given event before anything it produces.
    let announced (announcement : GQLDeferredResponseContent) (events : IObservable<GQLDeferredResponseContent>) : IObservable<GQLDeferredResponseContent> =
        AnnouncedEvents ([ announcement ], events)

    /// The announcements of first before those of second, and their events merged with first subscribed first.
    let merge (first : IObservable<GQLDeferredResponseContent>) (second : IObservable<GQLDeferredResponseContent>) : IObservable<GQLDeferredResponseContent> =
        AnnouncedEvents (
            [ yield! announcementsOf first; yield! announcementsOf second ],
            Observable.merge (eventsOf second) (eventsOf first)
        )

[<RequireQualifiedAccess>]
module ResolverResult =

    let data data = Ok (data, ValueNone, [])
    let defered data deferred = Ok (data, ValueSome deferred, [])

    let mapValue (f : 'T -> 'U) (r : ResolverResult<'T>) : ResolverResult<'U> = Result.map (fun (data, deferred, errs) -> (f data, deferred, errs)) r


type StreamOutput =
    | NonList of (KeyValuePair<string, obj> * GQLProblemDetails list)
    | NonBufferedList of int * (KeyValuePair<string, obj> * GQLProblemDetails list)
    | BufferedList of int list * (KeyValuePair<string, obj> * GQLProblemDetails list) list

/// An event of a streamed list: a resolved item with its index in the source,
/// or a failure raised while enumerating an asynchronous source.
[<Struct>]
type private StreamEvent =
    | StreamedItem of index : int * result : ResolverResult<KeyValuePair<string, obj>>
    | StreamFailure of error : exn

let private raiseErrors errs = AsyncVal.wrap <| Error errs

/// Given an error e, call ParseError in the given context's Schema to convert it into
/// a list of one or more <see href="IGQLErrors">IGQLErrors</see>, then convert those
/// to a list of <see href="GQLProblemDetails">GQLProblemDetails</see>.
let private resolverError path ctx e =
    ctx.Schema.ParseError path e
    |> List.map (GQLProblemDetails.OfFieldExecutionError (normalizeErrorPath path))
// Helper functions for generating more specific <see href="GQLProblemDetails">GQLProblemDetails</see>.
let private nullResolverError name path ctx =
    resolverError path ctx (GQLMessageException $"Non-Null field %s{name} resolved as a null!")
let private coercionError value tyName path ctx =
    resolverError path ctx (GQLMessageException $"Value '{value}' could not be coerced to scalar %s{tyName}")
let private interfaceImplError ifaceName tyName path ctx =
    resolverError path ctx (GQLMessageException $"GraphQL Interface '%s{ifaceName}' is not implemented by the type '%s{tyName}'")
let private unionImplError unionName tyName path ctx =
    resolverError path ctx (GQLMessageException $"GraphQL Union '%s{unionName}' is not implemented by the type '%s{tyName}'")
let private deferredNullableError name tyName path ctx =
    resolverError path ctx (GQLMessageException $"Deferred field %s{name} of type '%s{tyName}' must be nullable")
let private streamListError name tyName path ctx =
    resolverError path ctx (GQLMessageException $"Streamed field %s{name} of type '%s{tyName}' must be list")

let private resolved name v : AsyncVal<ResolverResult<KeyValuePair<string, obj>>> =
    KeyValuePair (name, box v)
    |> ResolverResult.data
    |> AsyncVal.wrap

/// <summary>
/// The <c>label</c> argument of the <c>@defer</c> or <c>@stream</c> directive on the field, which validation requires
/// to be a literal.
/// </summary>
let private directiveLabel (directiveName : string) (field : Field) = voption {
    let! directive = field.Directives |> List.vtryFind (fun directive -> directive.Name = directiveName)
    let! argument = directive.Arguments |> List.vtryFind (fun argument -> argument.Name = "label")
    match argument.Value with
    | StringValue label -> return label
    | NullValue -> return! ValueNone
    | value ->
        return
            raise (
                MalformedGQLQueryException
                    $"Argument 'label' of directive '@%s{directiveName}' on field '%s{field.AliasOrName}' must be a string literal, but '%O{value}' was provided"
            )
}

/// <summary>
/// Whether the <c>@defer</c> or <c>@stream</c> directive on the field applies: its <c>if</c> argument, true by
/// default, evaluated against the variables of the request.
/// </summary>
let private isDirectiveEnabled (directiveName : string) (field : Field) (variables : ImmutableDictionary<string, obj>) =
    voption {
        let! directive = field.Directives |> List.vtryFind (fun directive -> directive.Name = directiveName)
        let! argument = directive.Arguments |> List.vtryFind (fun argument -> argument.Name = "if")
        match argument.Value with
        | BooleanValue enabled -> return enabled
        | VariableName name ->
            match variables.TryGetValue name with
            | true, (:? bool as enabled) -> return enabled
            | _ -> return true
        | _ -> return true
    }
    |> ValueOption.defaultValue true

/// <summary>
/// The <c>initialCount</c> argument of the <c>@stream</c> directive on the field: how many items go into the initial
/// payload.
/// </summary>
let private streamInitialCount (field : Field) (variables : ImmutableDictionary<string, obj>) =
    voption {
        let! directive = field.Directives |> List.vtryFind (fun directive -> directive.Name = "stream")
        let! argument = directive.Arguments |> List.vtryFind (fun argument -> argument.Name = "initialCount")
        match argument.Value with
        | IntValue count -> return int count
        | VariableName name ->
            match variables.TryGetValue name with
            | true, (:? int as count) -> return count
            | true, (:? int64 as count) -> return int count
            | _ -> return 0
        | _ -> return 0
    }
    |> ValueOption.defaultValue 0
    |> max 0

/// The result at path itself, not including any of its own nested deferred/streamed fields.
let private ownDeferredResult
    path
    (res : ResolverResult<obj>)
    : IObservable<GQLDeferredResponseContent> * IObservable<GQLDeferredResponseContent> voption
    =
    let formattedPath = normalizeErrorPath path
    match res with
    | Ok (data, nested, errs) ->
        let ownResult =
            match errs with
            | [] -> DeferredResult (data, formattedPath)
            | _ -> DeferredErrors (data, errs, formattedPath)
            |> Observable.singleton
        ownResult, nested
    | Error errs -> Observable.singleton (DeferredErrors (null, errs, formattedPath)), ValueNone

/// <summary>
/// Replays the announcements of the nested deferred and streamed fields before the containing payload that makes
/// them visible, then the payload itself, its completion, and every later nested event in its original order.
/// </summary>
/// <remarks>
/// The announcements are data carried by the nested stream (see <see cref="AnnouncedEvents"/>), so nothing has to be
/// subscribed, captured or synchronized to find them: the result is a plain concatenation.
/// </remarks>
let private withNestedEvents
    (ownResult : IObservable<GQLDeferredResponseContent>)
    (nested : IObservable<GQLDeferredResponseContent> voption)
    (completed : IObservable<GQLDeferredResponseContent> voption)
    : IObservable<GQLDeferredResponseContent>
    =
    let ownAndCompletion =
        match completed with
        | ValueSome completed -> ownResult |> Observable.concat completed
        | ValueNone -> ownResult

    match nested with
    | ValueNone -> ownAndCompletion
    | ValueSome nested ->
        let withAnnouncements =
            match AnnouncedEvents.announcementsOf nested with
            | [] -> ownAndCompletion
            | announcements -> Observable.ofSeq announcements |> Observable.concat ownAndCompletion

        withAnnouncements |> Observable.concat (AnnouncedEvents.eventsOf nested)

let deferResults path (res : ResolverResult<obj>) : IObservable<GQLDeferredResponseContent> =
    let ownResult, nested = ownDeferredResult path res
    withNestedEvents ownResult nested ValueNone

/// <summary>
/// As <see cref="deferResults"/>, followed by a <see cref="DeferredCompleted"/> for path once that field's own
/// payload has been delivered; any nested deferred or streamed fields keep using their own pending ids afterwards.
/// </summary>
let private deferResultsCompleted path (res : ResolverResult<obj>) : IObservable<GQLDeferredResponseContent> =
    let ownResult, nested = ownDeferredResult path res
    let completed = Observable.singleton (DeferredCompleted (normalizeErrorPath path))
    withNestedEvents ownResult nested (ValueSome completed)

/// <summary>
/// The delivery of a fragment deferred with <c>@defer</c>: its fields, resolved together as one object of the object
/// at <paramref name="fragmentPath"/>, announced up front when labeled, then its own nested deferred and streamed
/// fields, exactly as for a deferred field.
/// </summary>
let private deferredFragmentEvents
    (label : string voption)
    (fragmentId : int)
    (fragmentPath : FieldPath)
    (fragment : AsyncVal<ResolverResult<KeyValuePair<string, obj>>>)
    : IObservable<GQLDeferredResponseContent>
    =
    let events =
        fragment
        |> Observable.ofAsyncVal
        |> Observable.bind (fun result ->
            let ownResult, nested =
                match result with
                | Ok (data, nested, errs) ->
                    Observable.singleton (DeferredFragmentResult (ValueSome (data.Value :?> Output), errs, fragmentPath, fragmentId)), nested
                // An error propagated up to the fragment itself: the object it belongs to was already delivered, so
                // the fragment completes with the errors and delivers no data
                | Error errs -> Observable.singleton (DeferredFragmentResult (ValueNone, errs, fragmentPath, fragmentId)), ValueNone
            let completed = Observable.singleton (DeferredFragmentCompleted (fragmentPath, fragmentId))
            withNestedEvents ownResult nested (ValueSome completed))
    match label with
    | ValueSome _ -> AnnouncedEvents.announced (DeferredFragmentPending (fragmentPath, label, fragmentId)) events
    | ValueNone -> events

/// <summary>
/// The selection sets of one request with the deferred fragments its variables disable inlined, by the fields of the
/// selection set, compared by reference.
/// </summary>
[<Sealed>]
type internal InlinedSelectionSets
    /// <param name="maxFields">The number of fields that all the inlined selection sets of the request may hold together.</param>
    (maxFields : int) =
    // Lazy values, because the dictionary may run its factory on several threads that miss at the same time and keeps
    // only one of the values they make: the merge must run when the value that was kept is forced, which runs it once
    let inlined = ConcurrentDictionary<ExecutionInfo list, Lazy<ExecutionInfo list>> (HashIdentity.Reference)

    /// The number of fields that all the inlined selection sets of the request may hold together
    member val Budget = Planning.PlanBudget maxFields

    /// <summary>
    /// The fields inlined by <paramref name="inlineFields"/>, which runs once for the same fields, even when several
    /// threads ask for them at the same time.
    /// </summary>
    member _.GetOrInline (fields : ExecutionInfo list, inlineFields : ExecutionInfo list -> ExecutionInfo list) =
        inlined.GetOrAdd(fields, fun fields -> lazy (inlineFields fields)).Value

/// <summary>
/// The selection sets of each request with the deferred fragments its variables disable inlined.
/// </summary>
/// <remarks>
/// Every object of a list resolves the same selection set, and inlining it for each of them would merge the fields of
/// the fragments once per object: the time would grow with the number of objects times the size of the fragments. The
/// table holds the inlined selection sets for as long as the execution context of the request is alive.
/// </remarks>
let private inlinedSelectionSets = ConditionalWeakTable<ExecutionContext, InlinedSelectionSets> ()

/// <summary>
/// The fields with every deferred fragment whose <c>if</c> argument is <see langword="false"/> with the variables of
/// the request replaced by its own fields, merged into the selection as if the directive were absent; a fragment
/// still deferred, or excluded by <c>@skip</c> or <c>@include</c>, stays among the fields as it is.
/// </summary>
let private inlineDisabledFragments (ctx : ExecutionContext) (fields : ExecutionInfo list) =
    let isDisabled (fragment : ExecutionInfo) =
        match fragment.Kind with
        | ResolveDeferredFragment (_, _, enabled, _) ->
            enabled ctx.Variables = Ok false
            && fragment.Include ctx.Variables <> Ok false
        | _ -> false
    if not (fields |> List.exists isDisabled) then
        fields
    else
        // The limit of the plan, which the executor that planned the operation gave it
        let inlined = inlinedSelectionSets.GetValue (ctx, fun context -> InlinedSelectionSets context.ExecutionPlan.MaxPlannedFields)
        inlined.GetOrInline (fields, Planning.inlineDeferredFragments inlined.Budget isDisabled)

/// The root fields a deferred fragment at the operation's root selects, those of the fragments nested in it included.
let rec private rootFieldsOfFragment (info : ExecutionInfo) =
    match info.Kind with
    | ResolveDeferredFragment (_, _, _, fragmentFields) -> fragmentFields |> Seq.collect rootFieldsOfFragment
    | _ -> Seq.singleton info

/// The results of the fields merged together in the order of the fields: their data, their deferred parts and their
/// errors, or the errors of every field that failed.
let private mergeFieldResults (collected : ResolverResult<KeyValuePair<string, obj>>[]) : ResolverResult<KeyValuePair<string, obj>[]> =
    let data = Array.zeroCreate (collected.Length)

    // TODO: Measure and consider improvement
    let merge r acc =
        match (r, acc) with
        | Ok (field, d, errsField), Ok (i, deferred, errsMerged) ->
            Array.set data i field
            // Folded from the last field back, so the current field comes before the ones already merged
            Ok (i - 1, ValueOption.mergeWith (fun later current -> AnnouncedEvents.merge current later) deferred d, errsField @ errsMerged)
        | Error errsField, Ok (_, _, errsMerged) -> Error (errsField @ errsMerged)
        | Ok (_, _, errsField), Error errsMerged -> Error (errsField @ errsMerged)
        | Error errsField, Error errsMerged -> Error (errsField @ errsMerged)
    Array.foldBack merge collected (Ok (data.Length - 1, ValueNone, []))
    |> ResolverResult.mapValue (fun _ -> data)

/// <summary>
/// Collect together an array of results using the appropriate execution strategy.
/// </summary>
/// <remarks>
/// The results already exist, so with <see cref="ExecutionStrategy.Sequential"/> they are only awaited one after
/// another: whatever creating them ran or started is not held back. Fields that must not start before the previous
/// ones have completed, as the root fields of a mutation, are executed through
/// <see cref="AsyncVal.collectSequentialWith"/> instead.
/// </remarks>
let collectFields
    (strategy : ExecutionStrategy)
    (rs : AsyncVal<ResolverResult<KeyValuePair<string, obj>>>[])
    : AsyncVal<ResolverResult<KeyValuePair<string, obj>[]>>
    =
    asyncVal {
        let! collected =
            match strategy with
            | Parallel -> AsyncVal.collectParallel rs
            | Sequential -> AsyncVal.collectSequential rs
        return mergeFieldResults collected
    }

let rec private direct
    (returnDef : OutputDef)
    (inputContext : InputExecutionContextProvider)
    (ctx : ResolveFieldContext)
    (path : FieldPath)
    (parent : obj)
    (value : obj)
    : AsyncVal<ResolverResult<KeyValuePair<string, obj>>>
    =

    let name = ctx.ExecutionInfo.Identifier
    match returnDef with

    | Object objDef ->
        let fields =
            match ctx.ExecutionInfo.Kind with
            | SelectFields fields -> fields
            | kind -> failwithf $"Unexpected value of ctx.ExecutionPlan.Kind: %A{kind}"
        executeObjectFields fields name objDef inputContext ctx path value

    | Scalar scalarDef ->
        match scalarDef.CoerceOutput (downcast value) with
        | Some v' -> resolved name v'
        | None -> raiseErrors <| coercionError value scalarDef.Name path ctx

    | Enum enumDef ->
        let enumCase =
            enumDef.Options
            |> Array.vtryPick (fun case ->
                if case.Value.Equals (value) then
                    ValueSome case.Name
                else
                    ValueNone)
        match enumCase with
        | ValueSome v' -> resolved name (v' :> obj)
        | ValueNone -> raiseErrors <| coercionError value enumDef.Name path ctx

    | List (Output innerDef) ->
        let innerCtx =
            match ctx.ExecutionInfo.Kind with
            | ResolveCollection innerPlan -> { ctx with ExecutionInfo = { innerPlan with ReturnDef = innerDef } }
            | kind -> failwithf "Unexpected value of ctx.ExecutionPlan.Kind: %A" kind
        let resolveItem index item =
            executeResolvers inputContext innerCtx (box index :: path) value (toValueOption item |> AsyncVal.wrap)
        let resolveItems (items : obj[]) =
            items
            |> Array.mapi resolveItem
            |> collectFields Parallel
            |> AsyncVal.map (ResolverResult.mapValue (fun items -> KeyValuePair (name, items |> Array.map _.Value |> box)))
        match value with
        | :? IAsyncEnumerableFieldValue as fieldValue ->
            async {
                // The sequence is drained first, the same way a lazy seq is materialized below.
                // Enumeration errors are caught inside the computation, because resolveWith only catches synchronous exceptions.
                let! drained = async {
                    try
                        let! items = AsyncEnumerable.toArrayAsync fieldValue.Items
                        return Ok items
                    with e ->
                        return Error (resolverError path ctx e)
                }
                match drained with
                | Error errs -> return Error errs
                | Ok items -> return! resolveItems items
            }
            |> AsyncVal.ofAsync
        | :? System.Collections.IEnumerable as enumerable -> enumerable |> Seq.cast<obj> |> Seq.toArray |> resolveItems
        | _ ->
            raise
            <| GQLMessageException (ErrorMessages.expectedEnumerableValue ctx.ExecutionInfo.Identifier (value.GetType ()))

    | Nullable (Output innerDef) ->
        let innerCtx = {
            ctx with
                ExecutionInfo = { ctx.ExecutionInfo with IsNullable = true; ReturnDef = innerDef }
        }
        executeResolvers inputContext innerCtx path parent (toValueOption value |> AsyncVal.wrap)
        |> AsyncVal.map (
            Result.valueOr (fun errs -> (KeyValuePair (name, null), ValueNone, errs))
            >> Ok
        )

    | Interface iDef ->
        let possibleTypesFn = ctx.Schema.GetPossibleTypes
        let resolver = resolveInterfaceType possibleTypesFn iDef
        let resolvedDef = resolver value
        let typeMap =
            match ctx.ExecutionInfo.Kind with
            | ResolveAbstraction typeMap -> typeMap
            | kind -> failwithf $"Unexpected value of ctx.ExecutionPlan.Kind: %A{kind}"
        match Map.vtryFind resolvedDef.Name typeMap with
        | ValueSome fields -> executeObjectFields fields name resolvedDef inputContext ctx path value
        | ValueNone ->
            KeyValuePair (name, obj ())
            |> ResolverResult.data
            |> AsyncVal.wrap

    | Union uDef ->
        let possibleTypesFn = ctx.Schema.GetPossibleTypes
        let resolver = resolveUnionType possibleTypesFn uDef
        let resolvedDef = resolver value
        let typeMap =
            match ctx.ExecutionInfo.Kind with
            | ResolveAbstraction typeMap -> typeMap
            | kind -> failwithf $"Unexpected value of ctx.ExecutionPlan.Kind: %A{kind}"
        match Map.vtryFind resolvedDef.Name typeMap with
        | ValueSome fields -> executeObjectFields fields name resolvedDef inputContext ctx path (uDef.ResolveValue value)
        | ValueNone ->
            KeyValuePair (name, obj ())
            |> ResolverResult.data
            |> AsyncVal.wrap

    | _ -> failwithf "Unexpected value of returnDef: %O" returnDef

and deferred (inputContext : InputExecutionContextProvider) (ctx : ResolveFieldContext) (path : FieldPath) (parent : obj) (value : obj) =
    let info = ctx.ExecutionInfo
    let events =
        executeResolvers inputContext ctx path parent (toValueOption value |> AsyncVal.wrap)
        |> Observable.ofAsyncVal
        |> Observable.bind (
            ResolverResult.mapValue (_.Value)
            >> deferResultsCompleted path
        )
    // A labeled field is announced up front, so its pending entry can be sent with the payload that exposes it
    let deferred =
        match directiveLabel "defer" info.Ast with
        | ValueSome label -> AnnouncedEvents.announced (DeferredPending (normalizeErrorPath path, ValueSome label, false, 0)) events
        | ValueNone -> events
    ResolverResult.defered (KeyValuePair (info.Identifier, null)) deferred
    |> AsyncVal.wrap

and private streamed
    (options : BufferedStreamOptions)
    (innerDef : OutputDef)
    (inputContext : InputExecutionContextProvider)
    (ctx : ResolveFieldContext)
    (path : FieldPath)
    (parent : obj)
    (value : obj)
    =
    let info = ctx.ExecutionInfo
    let name = info.Identifier
    let innerCtx =
        match info.Kind with
        | ResolveCollection innerPlan -> { ctx with ExecutionInfo = innerPlan }
        | kind -> failwithf "Unexpected value of ctx.ExecutionPlan.Kind: %A" kind

    // A batch size requested by the @stream directive takes precedence over the batching policy declared on the field.
    // The policy is evaluated here, lazily, so it never runs for an ordinary or deferred query, and only once per
    // streamed query even when the query itself supplies a batch size.
    let options =
        match options.PreferredBatchSize, value with
        | ValueNone, (:? IAsyncEnumerableFieldValue as fieldValue) -> { options with PreferredBatchSize = fieldValue.GetPreferredBatchSize () }
        | _ -> options

    let collectItems : struct (int * ResolverResult<KeyValuePair<string, obj>>) list -> IObservable<GQLDeferredResponseContent> =
        function
        | [] -> Observable.empty
        | [ struct (index, result) ] ->
            result
            |> ResolverResult.mapValue (fun d -> box [| d.Value |])
            |> deferResults (box index :: path)
        | chunk ->
            let data = Array.zeroCreate (chunk.Length)
            let merge struct (index, r : ResolverResult<KeyValuePair<string, obj>>) (i, indices, deferred, errs) =
                match r with
                | Ok (item, d, e) ->
                    Array.set data i item.Value
                    (i - 1, box index :: indices, ValueOption.mergeWith (fun later current -> AnnouncedEvents.merge current later) deferred d, e @ errs)
                | Error e -> (i - 1, box index :: indices, deferred, e @ errs)
            let (_, indices, deferred, errs) = List.foldBack merge chunk (chunk.Length - 1, [], ValueNone, [])
            deferResults (box indices :: path) (Ok (box data, deferred, errs))

    let collectBuffered (events : StreamEvent list) : IObservable<GQLDeferredResponseContent> =
        // An enumeration failure is delivered as a value after the items of the same buffer,
        // so it neither loses buffered items nor terminates sibling deferred streams
        let struct (items, failures) =
            (events, struct ([], []))
            ||> List.foldBack (fun event struct (items, failures) ->
                match event with
                | StreamedItem (index, result) -> struct (index, result) :: items, failures
                | StreamFailure error ->
                    items,
                    DeferredErrors (null, resolverError path ctx error, normalizeErrorPath path)
                    :: failures)
        match failures with
        | [] -> collectItems items
        | failures ->
            collectItems items
            |> Observable.concat (Observable.ofSeq failures)

    let buffer (events : IObservable<StreamEvent>) : IObservable<GQLDeferredResponseContent> =
        let buffered =
            match options.Interval, options.PreferredBatchSize with
            | ValueSome i, ValueNone ->
                Observable.bufferMilliseconds i events
                |> Observable.map List.ofSeq
            | ValueNone, ValueSome c -> Observable.bufferCount c events |> Observable.map List.ofSeq
            | ValueSome i, ValueSome c ->
                Observable.bufferMillisecondsCount i c events
                |> Observable.map List.ofSeq
            | ValueNone, ValueNone -> Observable.map (List.singleton) events
        buffered |> Observable.bind collectBuffered

    /// A DeferredCompleted for path once every item, or the source's own failure, has been delivered.
    let withStreamCompleted (events : IObservable<GQLDeferredResponseContent>) =
        events
        |> Observable.concat (Observable.singleton (DeferredCompleted (normalizeErrorPath path)))

    let initialCount = streamInitialCount info.Ast ctx.Variables

    /// A streamed field is announced up front, so its pending entry can be sent with the payload that exposes its list;
    /// the announcement carries how many items that payload already holds, so the streamed ones start at that index
    let announceStream (events : IObservable<GQLDeferredResponseContent>) =
        AnnouncedEvents.announced (DeferredPending (normalizeErrorPath path, directiveLabel "stream" info.Ast, true, initialCount)) events

    let streamEvents (items : IObservable<StreamEvent>) =
        items |> buffer |> withStreamCompleted |> announceStream

    let resolveItem index item = asyncVal {
        let! result =
            executeResolvers inputContext innerCtx (box index :: path) parent (toValueOption item |> AsyncVal.wrap)
        return (index, result)
    }

    /// Resolves the items the initial payload carries, like the items of an ordinary list field, and attaches the
    /// stream of the remaining ones, if any, as the field's deferred part
    let withInitialItems (initialItems : obj[]) (rest : IObservable<GQLDeferredResponseContent> voption) = asyncVal {
        let! resolved =
            initialItems
            |> Array.mapi (fun index item -> executeResolvers inputContext innerCtx (box index :: path) parent (toValueOption item |> AsyncVal.wrap))
            |> collectFields Parallel
        match resolved with
        | Error errs -> return Error errs
        | Ok (items, nested, errs) ->
            let deferred =
                match nested, rest with
                | ValueSome nested, ValueSome rest -> ValueSome (AnnouncedEvents.merge nested rest)
                | ValueSome nested, ValueNone -> ValueSome nested
                | ValueNone, rest -> rest
            return Ok (KeyValuePair (name, items |> Array.map _.Value |> box), deferred, errs)
    }

    match value with
    | :? IAsyncEnumerableFieldValue as fieldValue when initialCount = 0 ->
        let resolveStreamedItem index item = resolveItem index item |> AsyncVal.map StreamedItem
        let stream : IObservable<GQLDeferredResponseContent> =
            fieldValue.Items
            // At most fieldValue.MaxConcurrency items are pulled from the source and resolved at the same time,
            // each emitted as soon as it is resolved; a failure of the source itself is emitted last
            |> Observable.ofAsyncEnumerableResolved fieldValue.MaxConcurrency resolveStreamedItem StreamFailure
            |> streamEvents
        ResolverResult.defered (KeyValuePair (name, box [])) stream
        |> AsyncVal.wrap
    | :? IAsyncEnumerableFieldValue as fieldValue ->
        // The initial items are pulled here, then the rest of the sequence is streamed through the same enumerator;
        // a pull already pending when a resolution fails can therefore only be awaited, not cancelled
        let resolveStreamedItem index item = resolveItem index item |> AsyncVal.map StreamedItem
        async {
            let enumerator = fieldValue.Items.GetAsyncEnumerator CancellationToken.None
            let! pulled = async {
                try
                    let items = ResizeArray<obj> ()
                    let mutable exhausted = false
                    while items.Count < initialCount && not exhausted do
                        let! moved = enumerator.MoveNextAsync().AsTask () |> Async.AwaitTask
                        if moved then
                            items.Add enumerator.Current
                        else
                            exhausted <- true
                    return Ok (items.ToArray (), exhausted)
                with e ->
                    // A failure while pulling the initial items is the list field's own failure, as for a plain list
                    return Error (resolverError path ctx e)
            }
            match pulled with
            | Error errs ->
                let! _ = Observable.disposeEnumerator (ValueSome enumerator) ValueNone |> Async.AwaitTask
                return Error errs
            | Ok (initialItems, true) ->
                // The sequence ended within the initial items: delivered whole, nothing is announced or streamed
                let! _ = Observable.disposeEnumerator (ValueSome enumerator) ValueNone |> Async.AwaitTask
                return! withInitialItems initialItems ValueNone |> AsyncVal.toAsync
            | Ok (initialItems, false) ->
                let remaining =
                    { new IAsyncEnumerable<obj> with
                        member _.GetAsyncEnumerator _ = enumerator
                    }
                let stream =
                    remaining
                    |> Observable.ofAsyncEnumerableResolved
                        fieldValue.MaxConcurrency
                        (fun index item -> resolveStreamedItem (index + initialItems.Length) item)
                        StreamFailure
                    |> streamEvents
                return! withInitialItems initialItems (ValueSome stream) |> AsyncVal.toAsync
        }
        |> AsyncVal.ofAsync
    | :? System.Collections.IEnumerable as enumerable ->
        let items = enumerable |> Seq.cast<obj> |> Seq.toArray
        let initialItems, streamedItems = items |> Array.splitAt (min initialCount items.Length)
        let stream : IObservable<GQLDeferredResponseContent> =
            streamedItems
            |> Array.mapi (fun index item -> resolveItem (index + initialItems.Length) item)
            |> Observable.ofAsyncValSeq
            |> Observable.map StreamedItem
            |> streamEvents
        if initialItems.Length = 0 then
            ResolverResult.defered (KeyValuePair (name, box [])) stream
            |> AsyncVal.wrap
        elif streamedItems.Length = 0 then
            // Every item went into the initial payload: delivered whole, nothing is announced or streamed
            withInitialItems initialItems ValueNone
        else
            withInitialItems initialItems (ValueSome stream)
    | _ ->
        raise
        <| GQLMessageException (ErrorMessages.expectedEnumerableValue ctx.ExecutionInfo.Identifier (value.GetType ()))

and private live (inputContext : InputExecutionContextProvider) (ctx : ResolveFieldContext) (path : FieldPath) (parent : obj) (value : obj) =
    let info = ctx.ExecutionInfo
    let name = info.Identifier

    let rec getObjectName =
        function
        | Object objDef -> objDef.Name
        | Scalar scalarDef -> scalarDef.Name
        | Enum enumDef -> enumDef.Name
        | Nullable (Output innerDef) -> getObjectName innerDef
        | Interface iDef -> iDef.Name
        | Union uDef ->
            let resolver = resolveUnionType ctx.Schema.GetPossibleTypes uDef
            getObjectName (resolver value)
        | returnDef -> failwithf $"Unexpected value of returnDef: {returnDef}"

    let typeName = getObjectName info.ParentDef

    /// So the updatedValue here is actually the fresh parent.
    let resolveUpdate updatedValue =
        executeResolvers inputContext ctx path parent (updatedValue |> ValueSome |> AsyncVal.wrap)
        |> AsyncVal.map (
            ResolverResult.mapValue (fun d -> d.Value)
            >> deferResults path
        )
        |> Observable.ofAsyncVal
        |> Observable.mergeInner

    let provider = ctx.Schema.LiveFieldSubscriptionProvider
    let filter = provider.TryFind typeName name |> Option.map _.Filter
    let updates =
        match filter with
        | Some filterFn ->
            provider.Add (filterFn parent) typeName name
            |> Observable.bind resolveUpdate
        | None -> failwithf "No live provider for %s:%s" typeName name

    executeResolvers inputContext ctx path parent (value |> ValueSome |> AsyncVal.wrap)
    // TODO: Add tests for `Observable.merge deferred updates` correct order
    |> AsyncVal.map (
        Result.map (fun (data, deferred, errs) ->
            // The updates are subscribed first; the nested deferred fields of the initial value keep their announcements
            (data, ValueSome (ValueOption.foldBack (fun nested updates -> AnnouncedEvents.merge updates nested) deferred updates), errs)
        )
    )

/// Actually execute the resolvers.
and private executeResolvers
    (inputContext : InputExecutionContextProvider)
    (ctx : ResolveFieldContext)
    (path : FieldPath)
    (parent : obj)
    (value : AsyncVal<obj voption>)
    : AsyncVal<ResolverResult<KeyValuePair<string, obj>>>
    =
    let info = ctx.ExecutionInfo
    let name = info.Identifier
    let returnDef = info.ReturnDef

    let rec innerListDef =
        function
        | Nullable (Output innerDef) -> innerListDef innerDef
        | List (Output innerDef) -> ValueSome innerDef
        | _ -> ValueNone

    let (|HasList|_|) = innerListDef

    /// Run a resolution strategy with the provided context.
    /// This handles all null resolver errors/error propagation.
    let resolveWith
        (ctx : ResolveFieldContext)
        (onSuccess : ResolveFieldContext -> FieldPath -> obj -> obj -> AsyncVal<ResolverResult<KeyValuePair<string, obj>>>)
        : AsyncVal<ResolverResult<KeyValuePair<string, obj>>> = asyncVal {
        let! resolved = value |> AsyncVal.rescue path ctx.Schema.ParseError
        let additionalErrs =
            match ctx.Context.Errors.TryGetValue ctx with
            | true, errors ->
                errors
                |> Seq.map (GQLProblemDetails.OfFieldExecutionError (normalizeErrorPath path))
                |> Seq.toList
            | false, _ -> []
        match resolved with
        | Error errs when ctx.ExecutionInfo.IsNullable -> return Ok (KeyValuePair (name, null), ValueNone, errs @ additionalErrs)
        | Ok ValueNone when ctx.ExecutionInfo.IsNullable -> return Ok (KeyValuePair (name, null), ValueNone, additionalErrs)
        | Error errs -> return Error (errs @ additionalErrs)
        | Ok ValueNone -> return Error ((nullResolverError name path ctx) @ additionalErrs)
        | Ok (ValueSome v) ->
            let! onSuccessResult =
                try
                    onSuccess ctx path parent v
                with e ->
                    resolverError path ctx e |> Error |> AsyncVal.wrap
            match onSuccessResult with
            | Ok (res, deferred, errs) -> return Ok (res, deferred, errs @ additionalErrs)
            | Error errs when ctx.ExecutionInfo.IsNullable -> return Ok (KeyValuePair (name, null), ValueNone, errs @ additionalErrs)
            | Error errs -> return Error (errs @ additionalErrs)
    }

    match info.Kind, returnDef with
    // Disabled with `if: false` given through a variable: resolved inline, as if the directive were absent
    | ResolveDeferred innerInfo, _ when not (isDirectiveEnabled "defer" innerInfo.Ast ctx.Variables) ->
        direct returnDef inputContext
        |> resolveWith { ctx with ExecutionInfo = innerInfo }
    | ResolveStreamed (innerInfo, _), _ when not (isDirectiveEnabled "stream" innerInfo.Ast ctx.Variables) ->
        direct returnDef inputContext
        |> resolveWith { ctx with ExecutionInfo = innerInfo }
    | ResolveDeferred innerInfo, _ when innerInfo.IsNullable -> // We can only defer nullable fields
        deferred inputContext
        |> resolveWith { ctx with ExecutionInfo = innerInfo }
    | ResolveDeferred innerInfo, _ ->
        raiseErrors
        <| deferredNullableError (innerInfo.Identifier) (innerInfo.ReturnDef.ToString ()) path ctx
    | ResolveStreamed (innerInfo, mode), HasList innerDef -> // We can only stream lists
        streamed mode innerDef inputContext
        |> resolveWith { ctx with ExecutionInfo = innerInfo }
    | ResolveStreamed (innerInfo, _), _ ->
        raiseErrors
        <| streamListError innerInfo.Identifier (returnDef.ToString ()) path ctx
    | ResolveLive innerInfo, _ ->
        live inputContext
        |> resolveWith { ctx with ExecutionInfo = innerInfo }
    | _ -> direct returnDef inputContext |> resolveWith ctx


and executeObjectFields
    (fields : ExecutionInfo list)
    (objName : string)
    (objDef : ObjectDef)
    (inputContext : InputExecutionContextProvider)
    (ctx : ResolveFieldContext)
    (path : FieldPath)
    (value : obj)
    : AsyncVal<ResolverResult<KeyValuePair<string, obj>>>
    =
    let inlined =
        try
            Ok (inlineDisabledFragments ctx.Context fields)
        with (:? Planning.PlanTooLargeException | :? Planning.PlanMergeException) as ex ->
            // Returned as the error of these fields: when they are those of a deferred fragment, an exception would fail
            // the object that holds the fragment as well, although its own fields are resolved already
            Error (resolverError path ctx ex)
    match inlined with
    | Ok fields -> executeInlinedFields fields objName objDef inputContext ctx path value
    | Error errs -> raiseErrors errs

/// Executes the fields of an object, into which the deferred fragments that the variables of the request disable are merged already.
and private executeInlinedFields
    (fields : ExecutionInfo list)
    (objName : string)
    (objDef : ObjectDef)
    (inputContext : InputExecutionContextProvider)
    (ctx : ResolveFieldContext)
    (path : FieldPath)
    (value : obj)
    : AsyncVal<ResolverResult<KeyValuePair<string, obj>>> = asyncVal {
    let executeField field =
        let argDefs = ctx.Context.FieldExecuteMap.GetArgs (objDef.Name, field.Definition.Name)
        let resolver = ctx.Context.FieldExecuteMap.GetExecute (objDef.Name, field.Definition.Name)
        let fieldPath = (box field.Identifier :: path)
        match createFieldContext objDef inputContext argDefs ctx field fieldPath with
        | Ok fieldCtx -> executeResolvers inputContext fieldCtx fieldPath value (resolveField resolver fieldCtx value)
        // An argument that cannot be coerced is an error of its own field, which is not resolved: it has the path of the
        // field, and it nulls the field, or the object when the field cannot be null. The error keeps its kind, which tells
        // what was wrong with the argument
        | Error errs ->
            let errs = errs |> List.map (GQLProblemDetails.OfFieldError (normalizeErrorPath fieldPath))
            AsyncVal.wrap (
                if field.IsNullable then
                    Ok (KeyValuePair (field.Identifier, null), ValueNone, errs)
                else
                    Error errs
            )

    // A deferred fragment stands among the fields of the object; it contributes nothing to the object's own value
    // and is delivered afterwards, its fields resolved together against the same object, unless `@skip`/`@include`
    // on the fragment excludes it
    let ownFields, deferredFragments =
        fields
        |> List.partition (fun field ->
            match field.Kind with
            | ResolveDeferredFragment _ -> false
            | _ -> true)
    let deferredFragments =
        deferredFragments |> List.filter (fun fragment -> fragment.Include ctx.Variables <> Ok false)

    let executeDeferredFragment (deferred : IObservable<GQLDeferredResponseContent> voption) (fragment : ExecutionInfo) =
        match fragment.Kind with
        | ResolveDeferredFragment (label, fragmentId, _, fragmentFields) ->
            let events =
                executeObjectFields fragmentFields objName objDef inputContext ctx path value
                |> deferredFragmentEvents label fragmentId (normalizeErrorPath path)
            match deferred with
            | ValueSome deferred -> ValueSome (AnnouncedEvents.merge deferred events)
            | ValueNone -> ValueSome events
        | _ -> deferred

    let! res =
        ownFields
        |> Seq.map executeField
        |> Seq.toArray
        |> collectFields Parallel
    match res with
    | Error errs -> return Error errs
    | Ok (kvps, nested, errs) ->
        let deferred = deferredFragments |> List.fold executeDeferredFragment nested
        return Ok (KeyValuePair (objName, box <| NameValueLookup (kvps)), deferred, errs)
}

let internal compileSubscriptionField (subfield : SubscriptionFieldDef) =
    match subfield.Resolve with
    | Resolve.BoxedFilterExpr (_, _, _, filter) -> fun ctx a b -> filter ctx a b |> AsyncVal.wrap |> AsyncVal.toAsync
    | Resolve.BoxedAsyncFilterExpr (_, _, _, filter) -> filter
    | _ ->
        raise
        <| GQLMessageException ("Invalid filter expression for subscription field!")

let internal compileField (fieldDef : FieldDef) : ExecuteField =
    match fieldDef.Resolve with
    | Resolve.BoxedSync (_, _, resolve) ->
        fun resolveFieldCtx value ->
            try
                resolve resolveFieldCtx value |> AsyncVal.wrap
            with e ->
                AsyncVal.Failure (e)
    | Resolve.BoxedAsync (_, _, resolve) -> fun resolveFieldCtx value -> asyncVal { return! resolve resolveFieldCtx value }
    | Resolve.BoxedTaskSeq (_, _, resolve) ->
        fun resolveFieldCtx value ->
            try
                resolve resolveFieldCtx value |> AsyncVal.wrap
            with e ->
                AsyncVal.Failure (e)
    | Resolve.BoxedExpr (resolve) -> fun resolveFieldCtx value -> downcast resolve resolveFieldCtx value
    | _ ->
        fun _ _ ->
            raise (
                InvalidOperationException
                <| $"Field '{fieldDef.Name}' has been accessed, but no resolve function for that field definition was provided. Make sure, you've specified resolve function or declared field with Define.AutoField method"
            )

let private executeQueryOrMutation
    (resultSet : (string * ExecutionInfo)[])
    (ctx : ExecutionContext)
    (objDef : ObjectDef)
    (rootValue : obj)
    : AsyncVal<GQLExecutionResult> =
    let executeRootOperation (name, info) (args : Map<string, obj>) =
        let fDef = info.Definition
        let path = [ box info.Identifier ]
        let fieldCtx = {
            ExecutionInfo = info
            Context = ctx
            ReturnType = fDef.TypeDef
            ParentType = objDef
            Schema = ctx.Schema
            Args = args
            Variables = ctx.Variables
            Path = normalizeErrorPath path
        }
        let execute = ctx.FieldExecuteMap.GetExecute (ctx.ExecutionPlan.RootDef.Name, info.Definition.Name)
        asyncVal {
            let! result =
                executeResolvers ctx.GetInputContext fieldCtx path rootValue (resolveField execute fieldCtx rootValue)
                |> AsyncVal.rescue path ctx.Schema.ParseError
            let result =
                match result with
                | Ok (Ok value) -> Ok value
                | Ok (Error errs)
                | Error errs -> Error errs
            match result with
            | Error errs when info.IsNullable -> return Ok (KeyValuePair (name, null), ValueNone, errs)
            | Error errs -> return Error errs
            | Ok r -> return Ok r
        }

    /// A fragment deferred at the operation's root: its fields are root fields, resolved together against the root
    /// value once the root's own fields have been delivered
    let executeRootDeferredFragment (deferred : IObservable<GQLDeferredResponseContent> voption) (info : ExecutionInfo) =
        match info.Kind with
        | ResolveDeferredFragment (label, fragmentId, _, fragmentFields) ->
            let rootCtx = {
                ExecutionInfo = info
                Context = ctx
                ReturnType = objDef
                ParentType = objDef
                Schema = ctx.Schema
                Args = Map.empty
                Variables = ctx.Variables
                Path = []
            }
            let events =
                executeObjectFields fragmentFields objDef.Name objDef ctx.GetInputContext rootCtx [] rootValue
                |> deferredFragmentEvents label fragmentId []
            match deferred with
            | ValueSome deferred -> ValueSome (AnnouncedEvents.merge deferred events)
            | ValueNone -> ValueSome events
        | _ -> deferred

    asyncVal {
        let documentId = ctx.ExecutionPlan.DocumentId
        let rootFields, deferredFragments =
            resultSet
            |> Array.partition (fun (_, info) ->
                match info.Kind with
                | ResolveDeferredFragment _ -> false
                | _ -> true)
        // Inline argument coercion is request validation, the same as variable coercion in Executor.eval's
        // coerceVariables: it rejects the request before any root resolver runs, so its errors must never be
        // reported as an execution result with null data
        let coerced = SortedDictionary<int, struct (Map<string, obj> * IGQLError list)>()
        rootFields
        |> Array.iteri (fun i (_, info) ->
            let argDefs = ctx.FieldExecuteMap.GetArgs (ctx.ExecutionPlan.RootDef.Name, info.Definition.Name)
            match getArgumentValues argDefs info.Ast.Arguments ctx.GetInputContext ctx.Variables with
            | Ok args -> coerced.Add (i, struct (args, []))
            | Error errs -> coerced.Add (i, struct (Map.empty, errs)))
        // The root fields of a deferred fragment are validated the same way, so that an argument one of them rejects
        // fails the request before any root resolver runs instead of surfacing later as a deferred execution error;
        // the fragment coerces them again when it executes, since it resolves its fields as any object's
        let fragmentCoercionErrors =
            deferredFragments
            |> Seq.collect (snd >> rootFieldsOfFragment)
            |> Seq.collect (fun info ->
                let argDefs = ctx.FieldExecuteMap.GetArgs (ctx.ExecutionPlan.RootDef.Name, info.Definition.Name)
                match getArgumentValues argDefs info.Ast.Arguments ctx.GetInputContext ctx.Variables with
                | Ok _ -> []
                | Error errs -> errs)
        let coercionErrors = [
            yield! coerced.Values |> Seq.collect (fun struct (_, errs) -> errs)
            yield! fragmentCoercionErrors
        ]
        if not coercionErrors.IsEmpty then
            return GQLExecutionResult.Error (documentId, coercionErrors, ctx.Metadata)
        else
            let operations =
                coerced
                |> Seq.map (fun (KeyValue (i, struct (args, _))) -> struct (rootFields[i], args))
                |> Seq.toArray
            let execute (struct (field, args)) = executeRootOperation field args
            let collected =
                match ctx.ExecutionPlan.Strategy with
                | Parallel -> operations |> Array.map execute |> collectFields Parallel
                // Serial execution, as the root fields of a mutation require: a root field is started, its resolver
                // called, only once the previous one has completed with its nested fields, apart from those deferred
                // with @defer or streamed with @stream, which are delivered later. Creating every root field up front
                // and awaiting them in order would already run the synchronous resolvers and start the tasks of the
                // later ones while an earlier one is still pending
                | Sequential ->
                    operations
                    |> AsyncVal.collectSequentialWith execute
                    |> AsyncVal.map mergeFieldResults
            match! collected with
            | Ok (data, nested, errs) ->
                let deferred =
                    (nested, deferredFragments)
                    ||> Array.fold (fun deferred (_, info) -> executeRootDeferredFragment deferred info)
                match deferred with
                | ValueSome deferred ->
                    return GQLExecutionResult.Deferred (documentId, NameValueLookup (data), errs, deferred, ctx.Metadata)
                | ValueNone -> return GQLExecutionResult.Direct (documentId, NameValueLookup (data), errs, ctx.Metadata)
            // Only a non-null root field failing during execution reaches this branch: an execution result whose
            // data is null, as the spec requires, unlike the request error returned above for a coercion failure
            | Error errs -> return GQLExecutionResult.Direct (documentId, null, errs, ctx.Metadata)
    }

let private executeSubscription
    (resultSet : (string * ExecutionInfo)[])
    (inputContext : InputExecutionContextProvider)
    (ctx : ExecutionContext)
    (objDef : SubscriptionObjectDef)
    value
    = result {
    // Subscription queries can only have one root field, which `@skip`/`@include` may exclude
    let! nameOrAlias, info =
        match resultSet with
        | [||] -> Error [ GQLMessageException "A subscription operation must select exactly one root field, but `@skip` or `@include` excludes it." :> IGQLError ]
        | _ -> Ok resultSet[0]
    let subDef = info.Definition :?> SubscriptionFieldDef
    let! args = getArgumentValues subDef.Args info.Ast.Arguments inputContext ctx.Variables
    let returnType = subDef.OutputTypeDef
    let fieldPath = [ box info.Identifier ]
    let fieldCtx = {
        ExecutionInfo = info
        Context = ctx
        ReturnType = returnType
        ParentType = objDef
        Schema = ctx.Schema
        Args = args
        Variables = ctx.Variables
        Path = fieldPath |> List.rev
    }
    let onValue v = asyncVal {
        match! executeResolvers inputContext fieldCtx fieldPath value (toValueOption v |> AsyncVal.wrap) with
        | Ok (data, ValueNone, []) -> return SubscriptionResult (NameValueLookup.ofList [ nameOrAlias, data.Value ])
        | Ok (data, ValueNone, errs) -> return SubscriptionErrors (ValueSome (NameValueLookup.ofList [ nameOrAlias, data.Value ]), errs)
        | Ok (_, ValueSome _, _) -> return failwith "Deferred/Streamed/Live are not supported for subscriptions!"
        | Error errs -> return SubscriptionErrors (ValueNone, errs)
    }
    return
        ctx.Schema.SubscriptionProvider.Add fieldCtx value subDef
        |> Observable.bind (onValue >> Observable.ofAsyncVal)
}

/// Sets the source of the errors of an input value that have none yet, as the function that coerces the value does not know
/// whether it belongs to an argument or to a variable. The error of a scalar is only a message, so the one of a value that is
/// not nested in a list or an input object is wrapped into an error that has a source, as the errors of the nested ones are.
let private attachInputSource (inputSource : InputSource) (value : Result<obj, IGQLError list>) : Result<obj, IGQLError list> =
    value
    |> Result.mapError (
        List.map (fun error ->
            match error with
            | :? IInputSourceError as error ->
                if error.InputSource.IsUnknown then
                    error.InputSource <- inputSource
                error :> IGQLError
            | error ->
                {
                    CoercionErrorWrapper.InputSource = inputSource
                    InnerError = error
                    ErrorKind = InputCoercion
                    Path = []
                    FieldErrorDetails = ValueNone
                }
                :> IGQLError
        )
    )

let private compileInputObject (inputDef : InputObjectDef) (inputContext : InputExecutionContextProvider) =
    // The variables of the type, wherever they have it, are coerced by this function
    inputDef.ExecuteInput <- compileByType (inputDef, inputDef) inputContext
    inputDef.Fields
    |> Array.iter (fun inputField ->
        // TODO: Implement compilation cache to reuse for the same type
        let inputFieldTypeDef = inputField.TypeDef
        inputField.ExecuteInput <- compileByType (inputFieldTypeDef, inputFieldTypeDef) inputContext
    )

/// Compiles the arguments of a field or of a directive
let private compileArguments (args : InputFieldDef[]) (inputContext : InputExecutionContextProvider) =
    args
    |> Array.iter (fun arg ->
        //let errMsg = $"Object '%s{objdef.Name}': field '%s{fieldDef.Name}': argument '%s{arg.Name}': "
        // TODO: Pass arg name
        let argTypeDef = arg.TypeDef
        let executeInput = compileByType (argTypeDef, argTypeDef) inputContext
        let inputSource = Argument arg
        arg.ExecuteInput <-
            fun inputContext value variables ->
                executeInput inputContext value variables
                |> attachInputSource inputSource
    )

let private compileObject (objDef : ObjectDef) (executeFields : FieldDef -> unit) (inputContext : InputExecutionContextProvider) =
    objDef.Fields
    |> Map.iter (fun _ fieldDef ->
        executeFields fieldDef
        compileArguments fieldDef.Args inputContext
    )

let internal compileSchema (ctx : SchemaCompileContext) =
    // The directives go first: an input object that only their arguments use has to be compiled by the time
    // compileInputObject looks at it
    ctx.Schema.Directives
    |> Array.iter (fun directive -> compileArguments directive.Args ctx.GetInputContext)
    ctx.Schema.TypeMap.ToSeq ()
    |> Seq.iter (fun (tName, x) ->
        match x with
        | SubscriptionObject subDef ->
            compileObject
                subDef
                (fun sub ->
                    let filter =
                        match sub with
                        | :? SubscriptionFieldDef as subField -> compileSubscriptionField subField
                        | _ ->
                            failwith
                                $"Schema error: subscription object '%s{subDef.Name}' does have a field '%s{sub.Name}' that is not a subscription field definition."
                    ctx.Schema.SubscriptionProvider.Register { Name = sub.Name; Filter = filter })
                ctx.GetInputContext
        | Object objDef -> compileObject objDef (fun fieldDef -> ctx.FieldExecuteMap.SetExecute (tName, fieldDef)) ctx.GetInputContext
        | InputObject inputDef -> compileInputObject inputDef ctx.GetInputContext
        | _ -> ())
#if DEBUG
    // Checked only now, as a type that comes later in the map can be the one that compiles an input object
    ctx.Schema.TypeMap.ToSeq ()
    |> Seq.iter (fun (_, x) ->
        match x with
        | InputObject inputDef when isNull (box inputDef.ExecuteInput) ->
            Debug.Fail ($"Input object '{inputDef.Name}' has no ExecuteInput function!")
        | _ -> ()
    )
#endif

let internal coerceVariables
    (variables : VarDef list)
    (inputContext : InputExecutionContextProvider)
    (vars : ImmutableDictionary<string, JsonElement>)
    = result {
    // The variables that the request omits, and that have to be there, are errors
    let struct (variables, inlineValues, missing) =
        variables
        |> List.fold
            (fun struct (supplied, inlineValues, missing : Result<unit, IGQLError list> list) varDef ->
                match vars.TryGetValue varDef.Name with
                | false, _ ->
                    match varDef.DefaultValue with
                    | Some defaultValue ->
                        let item = struct (varDef, defaultValue)
                        struct (supplied, item :: inlineValues, missing)
                    | None ->
                        match varDef.TypeDef with
                        // A nullable variable that the request omits has no entry, as the specification says: an argument and
                        // a field of an input object then tell it from a null, which is a value, and take their default values
                        // for the omitted one only
                        | Nullable _ -> struct (supplied, inlineValues, missing)
                        | Named typeDef ->
                            let error =
                                Error [
                                    {
                                        Message =
                                            $"A variable '$%s{varDef.Name}' of type '%s{typeDef.Name}!' is not nullable but neither value was provided, nor a default value was specified."
                                        ErrorKind = InputCoercion
                                        InputSource = Variable varDef
                                        Path = []
                                        FieldErrorDetails = ValueNone
                                    }
                                    :> IGQLError
                                ]
                            struct (supplied, inlineValues, error :: missing)
                        | _ ->
                            Debug.Fail $"{varDef.TypeDef.GetType().Name} is not Named"
                            failwith "Impossible case"
                | true, jsonElement ->
                    let item = struct (varDef, jsonElement)
                    struct (item :: supplied, inlineValues, missing)
            )
            struct ([], [], [])

    // First we need to coerce variables
    let! variablesBuilder =
        variables
        |> List.fold
            (fun (acc : Result<ImmutableDictionary<string, obj>.Builder, IGQLError list>) struct (varDef, jsonElement) -> validation {
                let! value =
                    let varTypeDef = varDef.TypeDef
                    let ctx = {
                        IsNullable = false
                        InputObjectPath = []
                        ObjectFieldErrorDetails = ValueNone
                        OriginalTypeDef = varTypeDef
                        TypeDef = varTypeDef
                        VarDef = varDef
                        Input = jsonElement
                    }
                    coerceVariableValue (ctx, inputContext)
                    |> attachInputSource (Variable varDef)
                and! acc = acc
                acc.Add (varDef.Name, value)
                return acc
            })
            (ImmutableDictionary.CreateBuilder<string, obj>() |> Ok)

    let suppliedVariables = variablesBuilder.ToImmutable ()

    // TODO: consider how to execute inline objects validation having some variables coercion or validation failed
    // Having variables we can coerce inline values that contain on variables
    let! variablesBuilder =
        inlineValues
        |> List.fold
            (fun (acc : Result<ImmutableDictionary<string, obj>.Builder, IGQLError list>) struct (varDef, defaultValue) -> validation {
                let varTypeDef = varDef.TypeDef
                let executeInput = compileByType (varTypeDef, varTypeDef) inputContext
                let! value =
                    executeInput inputContext defaultValue suppliedVariables
                    |> attachInputSource (Variable varDef)
                and! acc = acc
                acc.Add (varDef.Name, value)
                return acc
            })
            (variablesBuilder |> Ok)

    let! _ = missing |> splitSeqErrorsList

    return variablesBuilder.ToImmutable ()
}

#nowarn "0046"

let internal executeOperation (ctx : ExecutionContext) : AsyncVal<GQLExecutionResult> =
    let includeResults =
        ctx.ExecutionPlan.Fields
        // A root fragment disabled with `if: false` through a variable contributes its fields to the root selection
        |> inlineDisabledFragments ctx
        |> List.map (fun info ->
            info.Include ctx.Variables
            |> Result.map (fun include -> struct (info, include)))
    match includeResults |> splitSeqErrorsList with
    | Error errs -> asyncVal { return GQLExecutionResult.Error (ctx.ExecutionPlan.DocumentId, errs, ctx.Metadata) }
    | Ok includes ->

    let resultSet =
        includes
        |> Seq.filter sndv
        |> Seq.map fstv
        |> Seq.map (fun info -> (info.Identifier, info))
        |> Seq.toArray
    match ctx.ExecutionPlan.Operation.OperationType with
    | Query -> executeQueryOrMutation resultSet ctx ctx.Schema.Query ctx.RootValue
    | Mutation ->
        match ctx.Schema.Mutation with
        | ValueSome m -> executeQueryOrMutation resultSet ctx m ctx.RootValue
        | ValueNone -> raise (InvalidOperationException ("Attempted to make a mutation but no mutation schema was present!"))
    | Subscription ->
        match ctx.Schema.Subscription with
        | ValueSome s ->
            match executeSubscription resultSet ctx.GetInputContext ctx s ctx.RootValue with
            | Ok data -> AsyncVal.wrap (GQLExecutionResult.Stream (ctx.ExecutionPlan.DocumentId, data, ctx.Metadata))
            | Error errs -> asyncVal { return GQLExecutionResult.Error (ctx.ExecutionPlan.DocumentId, errs, ctx.Metadata) }

        | ValueNone -> raise (InvalidOperationException ("Attempted to make a subscription but no subscription schema was present!"))
