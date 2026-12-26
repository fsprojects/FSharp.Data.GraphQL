// The MIT License (MIT)
// Copyright (c) 2016 Bazinga Technologies Inc

module FSharp.Data.GraphQL.Planning

open System
open System.Collections.Generic
open System.Collections.Immutable
open System.Diagnostics
open System.Linq
open FsToolkit.ErrorHandling

open FSharp.Data.GraphQL.Ast
open FSharp.Data.GraphQL.Extensions
open FSharp.Data.GraphQL.Types
open FSharp.Data.GraphQL.Types.Patterns
open FSharp.Data.GraphQL.Types.Introspection
open FSharp.Data.GraphQL.Introspection

/// Field definition allowing to access the current type schema of this server.
let SchemaMetaFieldDef =
    Define.Field(
        name = "__schema",
        description = "Access the current type schema of this server.",
        typedef = __Schema,
        resolve = fun ctx (_: obj) -> ctx.Schema.Introspected)

/// Field definition allowing to request the type information of a single type.
let TypeMetaFieldDef =
    Define.Field(
        name = "__type",
        description = "Request the type information of a single type.",
        typedef = StructNullable __Type,
        args = [
            { Name = "name"
              Description = ValueNone
              IsSkippable = false
              TypeDef = StringType
              DefaultValue = ValueNone
              ExecuteInput = variableOrElse(InlineConstant >> coerceStringInput >> Result.map box) }
        ],
        resolve = fun ctx (_:obj) ->
            ctx.Schema.Introspected.Types
            |> Seq.vtryFind (fun t -> t.Name = ctx.Arg("name"))
            |> ValueOption.map IntrospectionTypeRef.Named)

/// Field definition allowing to resolve a name of the current Object type at runtime.
let TypeNameMetaFieldDef : FieldDef<obj> =
    Define.Field(
        name = "__typename",
        description = "The name of the current Object type at runtime.",
        typedef = StringType,
        resolve = fun ctx (_:obj) -> ctx.ParentType.Name)

let private tryFindDef (schema: ISchema) (objdef: ObjectDef) (field: Field) : FieldDef option =
        match field.Name with
        | "__schema" when Object.ReferenceEquals(schema.Query, objdef) -> Some (upcast SchemaMetaFieldDef)
        | "__type" when Object.ReferenceEquals(schema.Query, objdef) -> Some (upcast TypeMetaFieldDef)
        | "__typename" -> Some (upcast TypeNameMetaFieldDef)
        | fieldName -> objdef.Fields |> Map.tryFind fieldName

let private objectInfo (ctx: PlanningContext) (parentDef: ObjectDef) field includer =
    match tryFindDef ctx.Schema parentDef field with
    | Some fdef ->
        { Identifier = field.AliasOrName
          Kind = ResolveValue
          ParentDef = parentDef
          ReturnDef =
            match parentDef with
            | SubscriptionObject _ -> (fdef :?> SubscriptionFieldDef).OutputTypeDef
            | Object _ -> fdef.TypeDef
            | _ ->
                Debug.Fail "Must be prevented by validation"
                raise (
                    NotSupportedException
                        $"Object definition '%s{parentDef.Name}' is implemented by '%s{parentDef.GetType().FullName}', which is not supported by query planning"
                )
          Definition = fdef
          Ast = field
          Include = includer
          IsNullable = false }
    | None ->
        Debug.Fail "Must be prevented by validation"
        raise (MalformedGQLQueryException $"No field '%s{field.Name}' was defined in object definition '%s{parentDef.Name}'")

let rec private abstractionInfo (ctx : PlanningContext) (parentDef : AbstractDef) field typeCondition includer =
    let objDefs = ctx.Schema.GetPossibleTypes parentDef
    match typeCondition with
    | ValueNone ->
        objDefs
        |> Array.choose (fun objDef ->
            match tryFindDef ctx.Schema objDef field with
            | Some fdef ->
                let data =
                    { Identifier = field.AliasOrName
                      ParentDef = parentDef :?> OutputDef
                      ReturnDef = fdef.TypeDef
                      Definition = fdef
                      Ast = field
                      Kind = ResolveAbstraction Map.empty
                      Include = includer
                      IsNullable = false }
                Some (objDef.Name, data)
            | None -> None)
        |> Map.ofArray
    | ValueSome typeName ->
        match objDefs |> Array.tryFind (fun o -> o.Name = typeName) with
        | Some objDef ->
            match tryFindDef ctx.Schema objDef field with
            | Some fdef ->
                let data =
                    { Identifier = field.AliasOrName
                      ParentDef = parentDef  :?> OutputDef
                      ReturnDef = fdef.TypeDef
                      Definition = fdef
                      Ast = field
                      Kind = ResolveAbstraction Map.empty
                      Include = includer
                      IsNullable = false }
                Map.ofList [ objDef.Name, data ]
            | None -> Map.empty
        | None ->
            match ctx.Schema.TryFindType typeName with
            | ValueSome (Abstract abstractDef) ->
                abstractionInfo ctx abstractDef field ValueNone includer
            | _ ->
                // Type condition doesn't match any possible types of the abstract type.
                // This is valid and should return an empty map (no fields for this type condition).
                Map.empty

/// <summary>
/// The value of the <c>if</c> argument of a <c>@skip</c> or <c>@include</c> directive given by a variable.
/// </summary>
/// <remarks>
/// The variable can be <see langword="null"/> although the argument cannot: validation allows a nullable variable there when
/// it has a default value, and a request may still pass <see langword="null"/> for it.
/// </remarks>
let private conditionOfVariable (directiveName : string) (variableName : string) : Includer =
    fun variables ->
        match variables.TryGetValue variableName with
        | true, (:? bool as value) -> Ok value
        | _ ->
            let error = {
                CoercionError.InputSource = Unknown
                Message = $"Argument 'if' of directive '@%s{directiveName}' must not be null, but variable '$%s{variableName}' is null."
                ErrorKind = InputCoercion
                Path = []
                FieldErrorDetails = ValueNone
            }
            Error [ error :> IGQLError ]

let private directiveIncluder (directive : Directive) : Includer =
    match directive.If.Value with
    | VariableName variableName -> conditionOfVariable directive.Name variableName
    | literal -> fun _ -> coerceBoolInput (InlineConstant literal)

/// <summary>
/// The includer of a selection that neither has nor inherits a <c>@skip</c> or an <c>@include</c>, always the same instance, so
/// that such a selection is recognized by reference.
/// </summary>
let private alwaysIncluded : Includer =
    // A lambda on its own would be compiled into a method, and every use of it would make another instance
    let includer : Includer = fun _ -> Ok true
    includer

let private getIncluder (directives : Directive list) (parentIncluder : Includer) : Includer =
    /// The includer restricted by the directives of the name, which include the selection when their condition has the given value
    let restrict (directiveName : string) (includedWhen : bool) (includer : Includer) : Includer =
        directives
        |> Seq.filter (fun directive -> directive.Name = directiveName)
        |> Seq.map directiveIncluder
        |> Seq.fold
            (fun (includer : Includer) condition ->
                fun variables ->
                    match includer variables with
                    | Ok true -> condition variables |> Result.map (fun value -> value = includedWhen)
                    // What is excluded already stays excluded, so the variable is not looked at: it may be null
                    | excludedOrError -> excludedOrError)
            includer
    // @skip is looked at before @include, whichever of them is written first: a selection that @skip excludes is not
    // asked about its @include, whose variable may be null
    parentIncluder |> restrict "skip" false |> restrict "include" true

let private doesFragmentTypeApply (schema: ISchema) fragment (objectType: ObjectDef) =
    match fragment.TypeCondition with
    | ValueNone -> true
    | ValueSome typeCondition ->
        match schema.TryFindType typeCondition with
        | ValueNone -> false
        | ValueSome conditionalType when conditionalType.Name = objectType.Name -> true
        | ValueSome (Abstract conditionalType) -> schema.IsPossibleType conditionalType objectType
        | _ -> false

/// <summary>
/// Whether an <c>@defer</c> or <c>@stream</c> directive applies as far as planning can tell: it is disabled only by a
/// literal <c>if: false</c>; an <c>if</c> given through a variable is decided at execution, so the field is planned
/// as deferred.
/// </summary>
let private isEnabledAtPlanning (directive : Directive) =
    match directive.Arguments |> List.vtryFind (fun argument -> argument.Name = "if") with
    | ValueSome { Value = BooleanValue false } -> false
    | _ -> true

let private isDeferredField (field: Field) =
    field.Directives |> List.exists (fun d -> d.Name = "defer" && isEnabledAtPlanning d)

let private isStreamedField (field : Field) =
    field.Directives |> List.exists (fun d -> d.Name = "stream" && isEnabledAtPlanning d)

let private getStreamBufferMode (field : Field) =
    let cast argName value =
        match value with
        | IntValue v -> int v
        | _ ->
            Debug.Fail "Must be prevented by validation"
            raise (
                MalformedGQLQueryException
                    $"Argument '%s{argName}' of the @stream directive on field '%s{field.AliasOrName}' must be an integer, but '%O{value}' was provided"
            )
    let directive =
        field.Directives
        |> List.vtryFind (fun d -> d.Name = "stream")
    let getArg argName (d : Directive) =
        d.Arguments
        |> List.vtryFind (fun x -> x.Name = argName)
        |> ValueOption.map (fun x -> x.Value |> cast argName)
    let interval = getArg "interval"
    let preferredBatchSize = getArg "preferredBatchSize"
    match directive with
    | ValueSome d -> { Interval = interval d; PreferredBatchSize = preferredBatchSize d }
    | ValueNone ->
        // Buffer options are read only for fields that have the @stream directive, so this indicates a planner bug
        Debug.Fail "Must be prevented by validation"
        raise (InvalidOperationException $"Field '%s{field.AliasOrName}' is planned as streamed, but it has no @stream directive")

let private isLiveField (field : Field) =
    field.Directives |> List.exists (fun d -> d.Name = "live")

let private (|Planned|Deferred|Streamed|Live|) field =
    if isStreamedField field then Streamed (getStreamBufferMode field)
    elif isDeferredField field then Deferred
    elif isLiveField field then Live
    else Planned

/// Returns the name of the execution kind for exception messages, without printing the whole planned subtree
let private kindName (kind : ExecutionInfoKind) =
    match kind with
    | ResolveValue -> nameof ResolveValue
    | SelectFields _ -> nameof SelectFields
    | ResolveCollection _ -> nameof ResolveCollection
    | ResolveAbstraction _ -> nameof ResolveAbstraction
    | ResolveDeferred _ -> nameof ResolveDeferred
    | ResolveStreamed _ -> nameof ResolveStreamed
    | ResolveLive _ -> nameof ResolveLive
    | ResolveDeferredFragment _ -> nameof ResolveDeferredFragment

/// Whether a field is planned as itself and not wrapped into the kind of a deferred, live or streamed field, which holds the plan
let private isPlainKind (kind : ExecutionInfoKind) =
    match kind with
    | ResolveValue
    | SelectFields _
    | ResolveCollection _
    | ResolveAbstraction _ -> true
    | ResolveDeferred _
    | ResolveStreamed _
    | ResolveLive _
    | ResolveDeferredFragment _ -> false

let private getSelectionFrag = function
    | SelectFields(fragmentFields) -> fragmentFields
    | kind ->
        Debug.Fail "Must be prevented by validation"
        raise (InvalidOperationException $"Expected a fragment to be planned as {nameof SelectFields}, but it was planned as {kindName kind}")

let private getAbstractionFrag = function
    | ResolveAbstraction(fragmentFields) -> fragmentFields
    | kind ->
        Debug.Fail "Must be prevented by validation"
        raise (InvalidOperationException $"Expected a fragment to be planned as {nameof ResolveAbstraction}, but it was planned as {kindName kind}")

/// The identifier of the plan entry of a deferred fragment; no field can have it, as no name of a field starts with `@`
let private fragmentIdentifier (fragmentId : int) = $"@defer#{fragmentId}"

/// Whether the field is the plan entry of a deferred fragment
let private isDeferredFragment (field : ExecutionInfo) =
    match field.Kind with
    | ResolveDeferredFragment _ -> true
    | _ -> false

/// The arguments of the directive on the field, none when the field does not have it
let private directiveArguments (directiveName : string) (field : Field) =
    field.Directives
    |> List.vtryFind (fun directive -> directive.Name = directiveName)
    |> ValueOption.map _.Arguments

let private isLive (field : ExecutionInfo) = field.Kind.IsResolveLive

/// The plan of the field without its delivery: a deferred, streamed or live field wraps the plan of the same field delivered with its object
let private withoutDelivery (field : ExecutionInfo) =
    match field.Kind with
    | ResolveDeferred inner
    | ResolveStreamed (inner, _)
    | ResolveLive inner -> inner
    | _ -> field

/// Whether both lists have the same arguments, which are not ordered: the order in which a directive names its arguments means nothing
let private haveSameArguments (arguments : Argument list) (other : Argument list) =
    arguments.Length = other.Length
    && arguments
       |> List.forall (fun argument ->
           other
           |> List.exists (fun candidate -> candidate.Name = argument.Name && candidate.Value = argument.Value)
       )

/// Whether both fields have the directive with the same arguments
let private haveSameDirective (directiveName : string) (field : ExecutionInfo) (other : ExecutionInfo) =
    match directiveArguments directiveName field.Ast, directiveArguments directiveName other.Ast with
    | ValueSome arguments, ValueSome otherArguments -> haveSameArguments arguments otherArguments
    | _ -> false

/// <summary>
/// Whether both selections are executed under the same conditions, which are compared by reference: those of their <c>@skip</c>
/// and <c>@include</c>, and for a deferred fragment that of its <c>@defer</c> as well.
/// </summary>
let private haveSameConditions (field : ExecutionInfo) (other : ExecutionInfo) =
    let enabledOf (selection : ExecutionInfo) =
        match selection.Kind with
        | ResolveDeferredFragment (_, _, enabled, _) -> enabled
        | _ -> alwaysIncluded
    obj.ReferenceEquals (field.Include, other.Include)
    && obj.ReferenceEquals (enabledOf field, enabledOf other)

/// Compares lists of execution kinds element by element, by reference
let private kindListComparer =
    { new IEqualityComparer<ExecutionInfoKind list> with
        member _.Equals (x, y) =
            List.length x = List.length y
            && List.forall2 (fun xKind yKind -> obj.ReferenceEquals (xKind, yKind)) x y
        member _.GetHashCode kinds =
            let mutable hash = HashCode ()
            for kind in kinds do
                hash.Add (LanguagePrimitives.PhysicalHash kind)
            hash.ToHashCode () }

/// Whether all the items are the first one, compared by reference
let private areAllSame (first : 'Item) (items : 'Item list) =
    items |> List.forall (fun item -> obj.ReferenceEquals (item, first))

/// Raised when planning rejects a request, which is reported as an error of the request
[<AbstractClass>]
type internal PlanRejectedException
    /// <param name="message">Why the request is rejected.</param>
    (message : string) =
    inherit GQLMessageExceptionBase (ErrorKind.Validation, message)

/// <summary>
/// Raised when planning meets fields of one response name that it cannot merge, such as a field with a selection set and
/// one without. Validation does not look into the selection set of a field that is selected once, so such fields can
/// reach planning, and the request is rejected then.
/// </summary>
type internal PlanMergeException
    /// <param name="identifier">The response name of the fields.</param>
    (identifier : string) =
    inherit
        PlanRejectedException (
            $"Field name or alias '%s{identifier}' is used for fields that cannot be merged, such as a field with a selection set and one without. Use different aliases for them."
        )

/// <summary>
/// Raised when a plan would hold more fields than a <see cref="PlanBudget"/> allows.
/// </summary>
type internal PlanTooLargeException
    /// <param name="maxFields">The number of fields that the plan may hold.</param>
    (maxFields : int) =
    inherit
        PlanRejectedException (
            $"The operation is too complex: its plan needs more than %i{maxFields} fields. Select fewer fields on interfaces and unions, or nest fewer type conditions."
        )

/// <summary>
/// The number of fields that may still be put into the selection sets of a plan, shared by everything that builds them.
/// </summary>
/// <remarks>
/// The size of a document does not bound the size of its plan, see <see cref="DocumentLimitsDefaults.MaxPlannedFields"/>.
/// </remarks>
[<Sealed>]
type internal PlanBudget
    /// <param name="maxFields">The number of fields that the plan may hold.</param>
    (maxFields : int) =
    let mutable remaining = maxFields

    /// <summary>
    /// Counts one more field, or one more fragment that is read to find fields, and raises a
    /// <see cref="PlanTooLargeException"/> when it is one too many.
    /// </summary>
    member _.Take () =
        remaining <- remaining - 1
        if remaining < 0 then
            raise (PlanTooLargeException maxFields)

    /// The number of fields that may still be taken
    member _.Remaining = max 0 remaining

/// <summary>
/// Merges the plans of a field selected more than once, the selections under it in selection order, as
/// <c>CollectFields</c> merges the selections of a response name.
/// </summary>
/// <remarks>
/// <para>
/// Only selections under the same conditions are merged. Whether the others are executed together is known with the variables
/// of a request, so each keeps a place of its own in the plan until <see cref="applyVariables"/> leaves those that are executed.
/// A selection is merged only into the one that comes right before it among those of its response name: a selection that is
/// merged into an earlier one, over those under other conditions, would be executed before them when all of them are, and not
/// in the order of the document.
/// </para>
/// <para>
/// All the plans of a field are merged at once: merging them one after another would copy the growing selection set
/// of the field for every selection of it, which is quadratic in the number of its selections.
/// </para>
/// <para>
/// A plan shares the plans of the selection sets that are planned the same way, so merging the plans of a field
/// selected twice with fields nested under an abstract type meets the same shared plans once for every possible type at
/// every level. The merged plans are therefore remembered by the plans merged, compared by reference.
/// </para>
/// <para>
/// That does not help with type conditions at several levels: every combination of them selects other plans, so the
/// number of merged plans doubles with every level. The budget bounds them.
/// </para>
/// </remarks>
[<Sealed>]
type internal PlanMerger
    /// <param name="budget">The number of fields that the merged plans may hold.</param>
    (budget : PlanBudget) =
    // Not sized: the merges of the document are known only by making them
    let mergedKinds = Dictionary<ExecutionInfoKind list, ExecutionInfoKind> (kindListComparer)

    /// The number of fields that the merged plans may still hold
    member _.Budget = budget

    /// <summary>
    /// The first field with the plans of every selection of it merged.
    /// </summary>
    /// <remarks>
    /// The field is deferred or streamed only when every selection of it is, with the same arguments. Otherwise one of them
    /// asks for the field with its object, which then holds all of it: the directives let the server deliver sooner than
    /// asked. The field is live when any selection of it is. A plan of the field that has no delivery left does not ask for one,
    /// whatever directives the field has: merging the selections of the field under the same conditions has taken it away.
    /// </remarks>
    member this.MergeFields (first : ExecutionInfo, later : ExecutionInfo seq) : ExecutionInfo =
        let kinds = [
            (withoutDelivery first).Kind
            for field in later do
                (withoutDelivery field).Kind
        ]
        let kind = this.MergeKinds (first.Identifier, kinds)
        if obj.ReferenceEquals (kind, first.Kind) && not (later |> Seq.exists isLive) then
            first
        else
            let field = { first with Kind = kind }
            match first.Kind with
            | _ when isLive first || later |> Seq.exists isLive -> { field with Kind = ResolveLive field }
            | ResolveDeferred _ when later |> Seq.forall (fun other -> other.Kind.IsResolveDeferred && haveSameDirective "defer" first other) ->
                { field with Kind = ResolveDeferred field }
            | ResolveStreamed (_, mode) when later |> Seq.forall (fun other -> other.Kind.IsResolveStreamed && haveSameDirective "stream" first other) ->
                { field with Kind = ResolveStreamed (field, mode) }
            | _ -> field

    /// The plans of the selections of a field merged into one
    member this.MergeKinds (identifier : string, kinds : ExecutionInfoKind list) : ExecutionInfoKind =
        match kinds with
        // Selections that share their plan, such as those of a fragment spread twice, select nothing more than one of them
        | first :: later when areAllSame first later -> first
        | _ ->
            match mergedKinds.TryGetValue kinds with
            | true, kind -> kind
            | false, _ ->
                let first = List.head kinds
                let cannotMerge (_ : ExecutionInfoKind) : 'Merged = raise (PlanMergeException identifier)
                let kind =
                    match first with
                    | ResolveValue ->
                        for kind in kinds do
                            match kind with
                            | ResolveValue -> ()
                            | other -> cannotMerge other
                        first
                    | ResolveCollection firstItem ->
                        let laterItems =
                            kinds.Tail
                            |> List.map (function
                                | ResolveCollection item -> item
                                | other -> cannotMerge other
                            )
                        ResolveCollection (this.MergeFields (firstItem, laterItems))
                    | SelectFields _ ->
                        kinds
                        |> List.map (function
                            | SelectFields fields -> fields
                            | other -> cannotMerge other
                        )
                        |> this.MergeLists
                        |> SelectFields
                    | ResolveAbstraction _ ->
                        // Each plan is read once and its fields are collected by type, in the order of the plans: looking every
                        // type up in every plan again takes time proportional to the number of plans times the number of types
                        let typeFields =
                            kinds
                            |> Seq.collect (function
                                | ResolveAbstraction typeFields -> typeFields
                                | other -> cannotMerge other
                            )
                        typeFields.ToLookup (_.Key, _.Value, StringComparer.Ordinal)
                        |> Seq.map (fun lists -> lists.Key, this.MergeLists (List.ofSeq lists))
                        |> Map.ofSeq
                        |> ResolveAbstraction
                    | ResolveDeferredFragment (label, fragmentId, enabled, _) ->
                        let fields =
                            kinds
                            |> List.map (function
                                | ResolveDeferredFragment (_, _, _, fields) -> fields
                                | other -> cannotMerge other
                            )
                            |> this.MergeLists
                        ResolveDeferredFragment (label, fragmentId, enabled, fields)
                    | _ -> cannotMerge (List.item 1 kinds)
                mergedKinds.Add (kinds, kind)
                kind

    /// The fields of the selection sets of one object as one: the fields of the first in order, then the fields only the
    /// others select, each field selected more than once under the same conditions with its plans merged
    member this.MergeLists (lists : ExecutionInfo list list) : ExecutionInfo list =
        match lists with
        | [] -> []
        | first :: later when areAllSame first later -> first
        | first :: _ ->
            let merged = PlannedFields (this, first.Length)
            for fields in lists do
                for field in fields do
                    merged.Merge field
            merged.ToList ()

/// <summary>
/// The fields and the deferred fragments of a selection set while it is planned, in selection order, indexed by the response
/// name of the last selection of each, so that selecting one of them again takes constant time instead of a search through those
/// selected so far.
/// </summary>
/// <remarks>
/// A selection is merged into the last one of its response name only when both are under the same conditions, and otherwise
/// stands on its own, so the selections of a response name keep the order of the document whichever of them the variables of a
/// request leave. Merging it into an earlier selection under the same conditions would move it before the selections between
/// them that are under other conditions.
/// </remarks>
and [<Sealed>] private PlannedFields
    /// <param name="merger">Merges the plans of a field selected more than once.</param>
    /// <param name="expectedCount">The expected number of fields, which the collections have room for from the start.</param>
    (merger : PlanMerger, expectedCount : int) =
    let fields = ResizeArray<ExecutionInfo> (expectedCount)
    let lastPositions = Dictionary<string, int> (expectedCount, StringComparer.Ordinal)
    // The later selections of the field at a position, merged into it all at once when the fields are listed. Few selection
    // sets have any, so the dictionary is made for the first one
    let mutable laterSelections : Dictionary<int, ResizeArray<ExecutionInfo>> voption = ValueNone

    let addLaterSelection (position : int) (field : ExecutionInfo) =
        let selections =
            match laterSelections with
            | ValueSome selections -> selections
            | ValueNone ->
                let selections = Dictionary<int, ResizeArray<ExecutionInfo>> ()
                laterSelections <- ValueSome selections
                selections
        match selections.TryGetValue position with
        | true, later -> later.Add field
        | false, _ ->
            // A field is seldom selected more than twice
            let later = ResizeArray<ExecutionInfo> (1)
            later.Add field
            selections.Add (position, later)

    /// The position of the last selection of the response name of the field, when the field is under the conditions of it
    let tryFindMergeTarget (field : ExecutionInfo) : int voption =
        match lastPositions.TryGetValue field.Identifier with
        | true, position when haveSameConditions fields[position] field -> ValueSome position
        | _ -> ValueNone

    /// Whether the field is selected right before, under the same conditions, so that it is merged into that selection
    member _.Contains (field : ExecutionInfo) = (tryFindMergeTarget field).IsSome

    /// Merges the field into the last selection of its response name when that is under the same conditions, or adds it
    member _.Merge (field : ExecutionInfo) =
        merger.Budget.Take ()
        match tryFindMergeTarget field with
        // A selection with the same plan as the first one, as every selection of a leaf has, selects nothing more
        | ValueSome position when obj.ReferenceEquals (field.Kind, fields[position].Kind) -> ()
        | ValueSome position -> addLaterSelection position field
        | ValueNone ->
            lastPositions[field.Identifier] <- fields.Count
            fields.Add field

    /// The fields in selection order
    member _.ToList () : ExecutionInfo list =
        match laterSelections with
        | ValueNone -> List.ofSeq fields
        | ValueSome laterSelections -> [
            for position in 0 .. fields.Count - 1 do
                match laterSelections.TryGetValue position with
                | true, later -> merger.MergeFields (fields[position], later)
                | false, _ -> fields[position]
          ]

/// <summary>
/// The fields that are delivered together: those of an object itself, or those of one of its deferred fragments.
/// </summary>
/// <remarks>
/// The deferred fragments of an object are delivered after the object, and those nested in a deferred fragment after that
/// fragment. A field is delivered with the first delivery on that way that selects it, together with whatever the later ones
/// select under it, and none of the later ones delivers it again.
/// </remarks>
[<Sealed>]
type private Delivery
    /// <param name="merger">Merges the plans of a field selected more than once.</param>
    /// <param name="previous">The delivery that this one follows, none for that of the object itself.</param>
    (merger : PlanMerger, previous : Delivery voption) =
    let fields = PlannedFields (merger, 0)
    // Not sized: most deliveries defer and inline no fragment
    let deferredFragments = ResizeArray<struct (ExecutionInfo * Delivery)> ()
    let inlinedFragments = HashSet<string> (StringComparer.Ordinal)

    /// The fields of the first delivery, from that of the object up to this one, that selects the field
    member _.TryFindFirst (field : ExecutionInfo) : PlannedFields voption =
        match previous |> ValueOption.bind (fun (previous : Delivery) -> previous.TryFindFirst field) with
        | ValueNone when fields.Contains field -> ValueSome fields
        | found -> found

    /// Delivers the field with the first delivery that selects it
    member this.Add (field : ExecutionInfo) =
        let target = this.TryFindFirst field |> ValueOption.defaultValue fields
        target.Merge field

    /// Whether the fields of the fragment are not among those of this delivery yet, which they are to be added to now
    member _.TryInline (fragment : ExecutionInfo) = inlinedFragments.Add fragment.Identifier

    /// The delivery of the deferred fragment, which follows this one
    member this.Defer (fragment : ExecutionInfo) =
        let delivery = Delivery (merger, ValueSome this)
        deferredFragments.Add (struct (fragment, delivery))
        delivery

    /// The fields, and then the deferred fragments. In the place of a deferred fragment that is left with no field to deliver
    /// stand those nested in it, as there is nothing that they would have to wait for
    member _.ToList () : ExecutionInfo list = [
        yield! fields.ToList ()
        for struct (fragment, delivery) in deferredFragments do
            let fragmentFields = delivery.ToList ()
            match fragment.Kind with
            | ResolveDeferredFragment (label, fragmentId, _, _) when not (fragmentFields |> List.forall isDeferredFragment) ->
                {
                    fragment with
                        Include = alwaysIncluded
                        Kind = ResolveDeferredFragment (label, fragmentId, alwaysIncluded, fragmentFields)
                }
            | _ -> yield! fragmentFields
    ]

/// <summary>
/// The plan with the variables of a request applied, which holds only what is executed, or the errors of the conditions that
/// cannot be evaluated, or of a plan that gets too large.
/// </summary>
/// <remarks>
/// <para>
/// In every selection set, at any level, the selections that <c>@skip</c> or <c>@include</c> excludes are left out, the fields
/// of a fragment that <c>@defer</c> does not defer, because its <c>if</c> argument is <see langword="false"/>, stand among the
/// fields of the object, and the selections of a field, whatever their conditions were, are merged in the order in which
/// they are selected. A deferred fragment is delivered once for an object, however often it is spread, without the fields
/// that are delivered before it.
/// </para>
/// <para>
/// The whole plan is gone through before anything is executed, so a request fails with the same errors whatever its resolvers
/// return and whichever of them finishes first, and the selection set of the objects of a list is worked out once for all of
/// them. What no variable changes is returned as it is, so applying the variables to the result returns an equal plan.
/// </para>
/// </remarks>
/// <param name="maxFields">
/// The number of fields that merging may put into the selection sets, which is the limit that the plan was made with.
/// </param>
/// <param name="variables">The variables of the request.</param>
/// <param name="fields">The fields of the operation.</param>
let internal applyVariables
    (maxFields : int)
    (variables : ImmutableDictionary<string, obj>)
    (fields : ExecutionInfo list)
    : Result<ExecutionInfo list, IGQLError list> =
    let merger = PlanMerger (PlanBudget maxFields)
    // Not sized: how many distinct conditions, errors and plans the fields have is known only by going through them
    let conditions = Dictionary<Includer, bool> (HashIdentity.Reference)
    let errors = ResizeArray<IGQLError> ()
    let appliedKinds = Dictionary<ExecutionInfoKind, ExecutionInfoKind> (HashIdentity.Reference)

    /// Whether the condition holds; one that cannot be evaluated does not, and leaves its errors
    let holds (condition : Includer) =
        match conditions.TryGetValue condition with
        | true, value -> value
        | false, _ ->
            let value =
                match condition variables with
                | Ok value -> value
                | Error errs ->
                    errors.AddRange errs
                    false
            conditions.Add (condition, value)
            value

    let withoutCondition (field : ExecutionInfo) =
        if obj.ReferenceEquals (field.Include, alwaysIncluded) then
            field
        else
            { field with Include = alwaysIncluded }

    /// The fields that the conditions leave of an object without deferred fragments
    let selectFields (fields : ExecutionInfo list) =
        let selected = PlannedFields (merger, fields.Length)
        for field in fields do
            if holds field.Include then
                selected.Merge (withoutCondition field)
        selected.ToList ()

    /// The fields of an object, and those of each of its deferred fragments, that the conditions leave
    let selectWithDeferredFragments (fields : ExecutionInfo list) =
        let ofObject = Delivery (merger, ValueNone)
        // Not sized, neither is the queue: how many deferred fragments the fields hold is known only by going through them
        let deferredFragments = HashSet<string> (StringComparer.Ordinal)
        let remaining = Queue<struct (Delivery * ExecutionInfo list)> ()
        let rec addTo (delivery : Delivery) (fields : ExecutionInfo list) =
            for field in fields do
                if holds field.Include then
                    match field.Kind with
                    | ResolveDeferredFragment (_, _, enabled, fragmentFields) when holds enabled ->
                        if deferredFragments.Add field.Identifier then
                            remaining.Enqueue (struct (delivery.Defer field, fragmentFields))
                    | ResolveDeferredFragment (_, _, _, fragmentFields) ->
                        if delivery.TryInline field then
                            addTo delivery fragmentFields
                    | _ -> delivery.Add (withoutCondition field)
        remaining.Enqueue (struct (ofObject, fields))
        // A deferred fragment is gone through only after everything that is delivered before it, which takes its fields out of
        // it, and after the deferred fragments that stand closer to the object, which are the ones to hold a fragment that
        // is spread at several levels: were it delivered with a fragment nested deeper, it would be lost when that one fails
        while remaining.Count > 0 do
            let struct (delivery, fields) = remaining.Dequeue ()
            addTo delivery fields
        ofObject.ToList ()

    let isUnconditional (field : ExecutionInfo) =
        obj.ReferenceEquals (field.Include, alwaysIncluded)
        && not (isDeferredFragment field)

    let rec applyToSelectionSet (fields : ExecutionInfo list) : ExecutionInfo list =
        if fields |> List.forall isUnconditional then applyToFields fields
        elif fields |> List.exists isDeferredFragment then applyToFields (selectWithDeferredFragments fields)
        else applyToFields (selectFields fields)
    /// The fields with the variables applied to what is under them, the list itself when they change nothing there, as in most
    /// requests: the list is not copied to find that out, and what is applied to a field is remembered
    and applyToFields (fields : ExecutionInfo list) : ExecutionInfo list =
        if areUnchanged fields then fields else [ for field in fields -> applyToField field ]

    and areUnchanged (fields : ExecutionInfo list) : bool =
        match fields with
        | [] -> true
        | field :: later -> obj.ReferenceEquals (applyToField field, field) && areUnchanged later

    and applyToField (field : ExecutionInfo) : ExecutionInfo =
        let kind = applyToKind field.Kind
        if obj.ReferenceEquals (kind, field.Kind) then field else { field with Kind = kind }

    and applyToKind (kind : ExecutionInfoKind) : ExecutionInfoKind =
        match appliedKinds.TryGetValue kind with
        | true, applied -> applied
        | false, _ ->
            let applied =
                match kind with
                | ResolveValue -> kind
                | SelectFields fields ->
                    let applied = applyToSelectionSet fields
                    if obj.ReferenceEquals (applied, fields) then kind else SelectFields applied
                | ResolveAbstraction typeFields ->
                    // A type whose selections are all excluded stays in the plan, as its values are still selected
                    if typeFields |> Map.forall (fun _ fields -> fields |> List.forall isUnconditional && areUnchanged fields) then
                        kind
                    else
                        typeFields
                        |> Map.map (fun _ fields -> applyToSelectionSet fields)
                        |> ResolveAbstraction
                // The conditions of a deferred fragment and of its fields are applied with those of the object that holds it
                | ResolveDeferredFragment (label, fragmentId, enabled, fields) ->
                    let applied = applyToFields fields
                    if obj.ReferenceEquals (applied, fields) then
                        kind
                    else
                        ResolveDeferredFragment (label, fragmentId, enabled, applied)
                | ResolveCollection item -> applyToPlan item ResolveCollection kind
                | ResolveDeferred plan -> applyToPlan plan ResolveDeferred kind
                | ResolveStreamed (plan, mode) -> applyToPlan plan (fun plan -> ResolveStreamed (plan, mode)) kind
                | ResolveLive plan -> applyToPlan plan ResolveLive kind
            appliedKinds.Add (kind, applied)
            applied

    and applyToPlan (plan : ExecutionInfo) (wrap : ExecutionInfo -> ExecutionInfoKind) (kind : ExecutionInfoKind) =
        let applied = applyToField plan
        if obj.ReferenceEquals (applied, plan) then kind else wrap applied

    try
        let applied = applyToSelectionSet fields
        match errors.Count with
        | 0 -> Ok applied
        // The condition of a fragment is evaluated again as a part of the conditions of the selections in it
        | _ -> Error (errors |> Seq.distinctBy _.Message |> List.ofSeq)
    with :? PlanRejectedException as ex ->
        Error [ ex :> IGQLError ]

/// <summary>
/// The includer of a field that is merged from several selections, which includes it when any of their includers does.
/// </summary>
/// <remarks>
/// The includers are evaluated one after another. Composing one function of two for every merge would nest a call for each
/// selection of the field, and a document can select a field tens of thousands of times, which would overflow the stack
/// and end the process.
/// </remarks>
[<Sealed>]
type private AnyIncluder
    /// <param name="includers">The includers of the selections, the one of the last selection first.</param>
    (includers : Includer list) =
    inherit FSharpFunc<ImmutableDictionary<string, obj>, Result<bool, IGQLError list>> ()

    // The includers in the order of the selections, listed once, when the first variables come
    let inOrder = lazy (includers |> List.rev |> Array.ofList)

    /// The includers of the selections, the one of the last selection first
    member _.Includers = includers

    override _.Invoke variables =
        let selections = inOrder.Force ()
        // The first includer that does not exclude its selection decides: it includes the field, or cannot tell
        let rec decide index =
            match selections[index] variables with
            | Ok false when index < selections.Length - 1 -> decide (index + 1)
            | decision -> decision
        decide 0

/// The includers of the selections that a field is merged from, the one of the last selection first
let private includersOf (field : ExecutionInfo) =
    match box field.Include with
    | :? AnyIncluder as any -> any.Includers
    | _ -> [ field.Include ]

/// The merged field, included as far as any of the two selections it merges is, so a field is left out only when every one
/// of its selections is skipped; the fields selected under it keep the includers of their own selections
let private includedIfEither (x : ExecutionInfo) (y : ExecutionInfo) (merged : ExecutionInfo) =
    // The selections that no directive skips of their own share the includer of the selection they are in
    if obj.ReferenceEquals (x.Include, y.Include) then
        merged
    else
        // The first selection has those of all the selections merged before, which are shared and not copied for every merge
        let includers = List.foldBack (fun includer later -> includer :: later) (includersOf y) (includersOf x)
        // The compiler does not take a subtype of a function type where the function type is expected, so it is cast
        { merged with Include = unbox<Includer> (box (AnyIncluder includers)) }

/// The id the next deferred fragment gets in a selection set whose fragments are the ones of the fields: one past the
/// largest id among them, those nested in other fragments included, as a selection set numbers all of them together. The
/// fields selected under a field of the selection set have a numbering of their own.
let rec private nextFragmentId (fields : ExecutionInfo list) =
    (0, fields)
    ||> List.fold (fun next field ->
        match field.Kind with
        | ResolveDeferredFragment (_, fragmentId, _, fragmentFields) ->
            max next (max (fragmentId + 1) (nextFragmentId fragmentFields))
        | _ -> next
    )

/// The fields with the id of every deferred fragment among them, those nested in other fragments included, moved up by the offset
let rec private shiftFragmentIds (offset : int) (fields : ExecutionInfo list) =
    fields
    |> List.map (fun field ->
        match field.Kind with
        | ResolveDeferredFragment (label, fragmentId, enabled, fragmentFields) ->
            let fragmentId = fragmentId + offset
            { field with
                Identifier = fragmentIdentifier fragmentId
                Kind = ResolveDeferredFragment (label, fragmentId, enabled, shiftFragmentIds offset fragmentFields) }
        | _ -> field
    )

/// <summary>
/// The fields of both selections as one: a field selected by both has the selections under it merged, in the order
/// of the first selection, and the fields only the second selects follow. Both are fields of one selection set, whose
/// deferred fragments are numbered together already, unlike the selections under a field selected by both: see
/// <see cref="mergeSelections"/>.
/// </summary>
let rec internal deepMerge (xs: ExecutionInfo list) (ys: ExecutionInfo list) =
     let rec merge (x: ExecutionInfo) (y: ExecutionInfo) =
         match x.Kind, y.Kind with
         | ResolveValue, ResolveValue -> x |> includedIfEither x y
         | ResolveCollection(x'), ResolveCollection(y') -> { x with Kind = ResolveCollection(merge x' y') } |> includedIfEither x y
         | ResolveAbstraction(xs'), ResolveAbstraction(ys') ->
            { x with Kind = ResolveAbstraction(Map.merge (fun _ -> mergeSelections) xs' ys') } |> includedIfEither x y
         | SelectFields(xs'), SelectFields(ys') -> { x with Kind = SelectFields(mergeSelections xs' ys') } |> includedIfEither x y
         // The selections of a deferred, live or streamed field are not merged, whatever the other selection of the field is
         // planned as: the one that comes first stays, as it did before the selections of a field were merged
         | (ResolveDeferred _ | ResolveStreamed _ | ResolveLive _), _
         | _, (ResolveDeferred _ | ResolveStreamed _ | ResolveLive _) -> x
         | _ -> raise (PlanMergeException x.Identifier)
     // Apply the merge to every conflict
     let xs' =
         xs
         |> List.fold(fun acc x ->
             match List.tryFind(fun y -> y.Identifier = x.Identifier) ys with
             | Some y -> (merge x y)::acc
             | None -> x::acc) []
         |> List.rev
     // Remove all merged conflicts from ys
     let ys' =
         ys
         |> List.filter(fun y -> not <| List.exists(fun x -> x.Identifier = y.Identifier) xs')
     xs' @ ys'

/// The fields selected under a field by two of its selections as one selection. Each selection was planned apart, so each
/// numbered its deferred fragments from zero: the fragments of the second continue the numbering of the first, or the
/// two fragments with the same id could not be delivered apart. The fields that a fragment of the merged selection
/// delivers again are then taken out of the fragment, as a field the other selection selects directly is delivered with
/// the object.
and private mergeSelections (xs : ExecutionInfo list) (ys : ExecutionInfo list) =
    // Without a fragment in the first selection the second one does not collide with it, whatever it has
    let offset = nextFragmentId xs
    let ys = if offset = 0 then ys else shiftFragmentIds offset ys
    withoutDirectlySelectedFields (deepMerge xs ys)

/// A field selected directly on the object is executed with it, so a deferred fragment that also selects it
/// delivers only its other fields, and whatever the fragment selects under that field is selected on the object's
/// own field instead, wherever in the selection the fragment stands; a fragment left without fields delivers nothing
/// and is dropped
and private withoutDirectlySelectedFields (plannedFields : ExecutionInfo list) =
    // Without a deferred fragment there is nothing to take out of one: the case of nearly every selection set
    if not (plannedFields |> List.exists isDeferredFragment) then
        plannedFields
    else
        // One pass tells the fields of the object, with their names, apart from its deferred fragments, both in their order
        let directlySelected = HashSet.ordinalNames plannedFields.Length
        // Not sized: few of the fields are deferred fragments
        let fragments = ResizeArray<ExecutionInfo> ()
        let mutable ownFields = [
            for field in plannedFields do
                if isDeferredFragment field then
                    fragments.Add field
                else
                    directlySelected.Add field.Identifier |> ignore
                    yield field
        ]
        let remainingFragments = ResizeArray<ExecutionInfo> (fragments.Count)
        for fragment in fragments do
            match fragment.Kind with
            | ResolveDeferredFragment (label, fragmentId, enabled, fragmentFields) ->
                // Not sized: a fragment seldom selects a field that the object selects itself
                let overlapping = ResizeArray<ExecutionInfo> ()
                // Merging an overlapping field adds no name, so the names selected directly stay those of the first pass
                let remaining = [
                    for fragmentField in fragmentFields do
                        if directlySelected.Contains fragmentField.Identifier then
                            overlapping.Add fragmentField
                        else
                            yield fragmentField
                ]
                if overlapping.Count > 0 then
                    ownFields <- deepMerge ownFields (List.ofSeq overlapping)
                if not remaining.IsEmpty then
                    remainingFragments.Add { fragment with Kind = ResolveDeferredFragment (label, fragmentId, enabled, remaining) }
            | _ -> ()
        [ yield! ownFields; yield! remainingFragments ]

/// <summary>
/// The state of planning one selection set together with the fragments spread into it: the fragments already spread
/// into the object's own selection, the fragments already spread deferred, and the next id of a deferred fragment,
/// unique among the deferred fragments of the selection set.
/// </summary>
/// <remarks>
/// A fragment is spread once. A deferred spread never stands in for a direct spread of the same fragment, whichever
/// comes first in the document, so the two are tracked apart: a direct spread is skipped only after a direct spread,
/// a deferred spread after a spread of either kind.
/// </remarks>
type private SelectionScope = {
    mutable VisitedFragments : string list
    mutable DeferredFragments : string list
    mutable NextFragmentId : int
}

/// The scope of a selection set no fragment was spread into yet.
let private newScope () = { VisitedFragments = []; DeferredFragments = []; NextFragmentId = 0 }

/// <summary>
/// Whether the fragment spread is planned, recording it in the scope when it is, as documented on
/// <see cref="SelectionScope"/>.
/// </summary>
let private tryVisitSpread (scope : SelectionScope) (spreadName : string) (isDeferred : bool) =
    let spreadDirectly = scope.VisitedFragments |> List.contains spreadName
    if isDeferred then
        if spreadDirectly || scope.DeferredFragments |> List.contains spreadName then
            false
        else
            scope.DeferredFragments <- spreadName :: scope.DeferredFragments
            true
    elif spreadDirectly then
        false
    else
        scope.VisitedFragments <- spreadName :: scope.VisitedFragments
        true

/// <summary>
/// The <c>@defer</c> directive of a fragment spread or inline fragment, when it applies as far as planning can tell.
/// </summary>
let private deferredFragmentDirective (directives : Directive list) =
    directives |> List.vtryFind (fun d -> d.Name = "defer" && isEnabledAtPlanning d)

/// <summary>
/// The <c>label</c> argument of the directive: a string literal, as validation requires, so there is none for any
/// other value.
/// </summary>
let private directiveLabel (directive : Directive) =
    directive.Arguments
    |> List.vtryFind (fun argument -> argument.Name = "label")
    |> ValueOption.bind (fun argument ->
        match argument.Value with
        | StringValue label -> ValueSome label
        | _ -> ValueNone)

/// <summary>
/// Whether the directive is enabled with the variables of a request: a literal <c>if</c> was decided by
/// <see cref="isEnabledAtPlanning"/>, so only an <c>if</c> given through a variable is evaluated here, the same way
/// the execution engine evaluates it for a deferred field.
/// </summary>
let private directiveEnabledAtExecution (directive : Directive) : Includer =
    match directive.Arguments |> List.vtryFind (fun argument -> argument.Name = "if") with
    | ValueSome { Value = VariableName name } ->
        fun variables ->
            match variables.TryGetValue name with
            | true, (:? bool as enabled) -> Ok enabled
            | _ -> Ok true
    | _ -> alwaysIncluded

/// The next id of a deferred fragment of the selection set.
let private allocateFragmentId (scope : SelectionScope) =
    let fragmentId = scope.NextFragmentId
    scope.NextFragmentId <- fragmentId + 1
    fragmentId

/// The plan entry delivering the fields of a deferred fragment as one payload of the object containing them; it
/// stands among that object's fields under an identifier no field can have
let private deferredFragmentEntry (directive : Directive) (fragmentId : int) (info : ExecutionInfo) (fragmentFields : ExecutionInfo list) =
    { info with
        Identifier = fragmentIdentifier fragmentId
        Kind = ResolveDeferredFragment (directiveLabel directive, fragmentId, directiveEnabledAtExecution directive, fragmentFields) }

let rec private plan (ctx : PlanningContext) (info : ExecutionInfo) : ExecutionInfo =
    match info.ReturnDef with
    | Leaf _ -> info
    | SubscriptionObject _ -> planSelection ctx info.Ast.SelectionSet info (newScope ())
    | Object _ -> planSelection ctx info.Ast.SelectionSet info (newScope ())
    | Nullable returnDef ->
        let inner = plan ctx { info with ParentDef = info.ReturnDef; ReturnDef = downcast returnDef }
        { inner with IsNullable = true }
    | List returnDef ->
        // We dont yet know the indices of our elements so we append a dummy value on
        let inner = plan ctx { info with ParentDef = info.ReturnDef; ReturnDef = downcast returnDef; }
        { info with Kind = ResolveCollection inner }
    | Abstract _ ->
        planAbstraction ctx info.Ast.SelectionSet info (newScope ()) ValueNone
    | returnDef ->
        Debug.Fail "Must be prevented by validation"
        raise (
            NotSupportedException
                $"Field '%s{info.Identifier}' returns the type definition '{returnDef}' implemented by '%s{returnDef.GetType().FullName}', which is not supported by query planning"
        )

and private planSelection (ctx: PlanningContext) (selectionSet: Selection list) (info: ExecutionInfo) (scope : SelectionScope) : ExecutionInfo =
    let parentDef = downcast info.ReturnDef
    /// The fields of a fragment merged into the object's selection, or, when the fragment is deferred, delivered
    /// later as one payload of the object; the entry carries the fragment's own includer, so `@skip`/`@include` on
    /// the spread or inline fragment decide whether it is delivered at all
    let withFragmentFields (fields : ExecutionInfo list) (fragmentInfo : ExecutionInfo) (directives : Directive list) (fragmentFields : ExecutionInfo list) =
        match deferredFragmentDirective directives with
        | ValueSome directive -> [ yield! fields; yield deferredFragmentEntry directive (allocateFragmentId scope) fragmentInfo fragmentFields ]
        | ValueNone -> deepMerge fields fragmentFields // filter out already existing fields
    let plannedFields =
        selectionSet
        |> List.fold(fun (fields : ExecutionInfo list) (selection : Selection) ->
            // FIXME: includer is not passed along from top level fragments (both inline and spreads)
            let includer = getIncluder selection.Directives info.Include
            let updatedInfo = { info with Include = includer }
            match selection with
            | Field field ->
                let identifier = field.AliasOrName
                match field, fields |> List.vtryFind (fun f -> f.Identifier = identifier) with
                // A field selected again under the response name of a planned one gets the selections of both of them, which
                // validation has checked to be mergeable. The fields wrapped into a deferred, live or streamed kind keep the
                // selections of the first one
                | Planned, ValueSome existing when isPlainKind existing.Kind ->
                    deepMerge fields [ plan ctx (objectInfo ctx parentDef field includer) ]
                | _, ValueSome _ -> fields
                | _, ValueNone ->
                    let innerInfo = objectInfo ctx parentDef field includer
                    let executionPlan = plan ctx innerInfo
                    match field with
                    | Deferred -> fields @ [ { executionPlan with Kind = ResolveDeferred executionPlan } ]
                    | Live -> fields @ [ { executionPlan with Kind = ResolveLive executionPlan } ]
                    | Streamed mode -> fields @ [ { executionPlan with Kind = ResolveStreamed (executionPlan, mode) } ]
                    | Planned -> fields @ [ executionPlan ]
            | FragmentSpread spread ->
                let spreadName = spread.Name
                if not (tryVisitSpread scope spreadName (deferredFragmentDirective spread.Directives).IsSome)
                then fields // Fragment already found
                else
                    match ctx.Document.Definitions |> List.tryFind (function FragmentDefinition f -> f.Name.Value = spreadName | _ -> false) with
                    | Some (FragmentDefinition fragment) when doesFragmentTypeApply ctx.Schema fragment parentDef ->
                        // Retrieve fragment data just as it was normal selection set
                        // TODO: Check if the path is correctly defined
                        let fragmentInfo = planSelection ctx fragment.SelectionSet updatedInfo scope
                        let fragmentFields = getSelectionFrag fragmentInfo.Kind
                        withFragmentFields fields updatedInfo spread.Directives fragmentFields
                    | _ -> fields
            | InlineFragment fragment when doesFragmentTypeApply ctx.Schema fragment parentDef ->
                 // retrieve fragment data just as it was normal selection set
                 let fragmentInfo = planSelection ctx fragment.SelectionSet updatedInfo scope
                 let fragmentFields = getSelectionFrag fragmentInfo.Kind
                 withFragmentFields fields updatedInfo fragment.Directives fragmentFields
            | _ -> fields
        ) []
    { info with Kind = SelectFields (withoutDirectlySelectedFields plannedFields) }

and private planAbstraction (ctx:PlanningContext) (selectionSet: Selection list) (info : ExecutionInfo) (scope : SelectionScope) typeCondition : ExecutionInfo =
    /// The fields of a fragment merged into every type's selection, or, when the fragment is deferred, delivered
    /// later as one payload of the object, whatever its concrete type turns out to be
    let withFragmentFields (fields : Map<string, ExecutionInfo list>) (fragmentInfo : ExecutionInfo) (directives : Directive list) (fragmentFields : Map<string, ExecutionInfo list>) =
        match deferredFragmentDirective directives with
        | ValueSome directive ->
            let fragmentId = allocateFragmentId scope
            // One entry per concrete type, appended to that type's fields: an entry's identifier is no field's, so
            // there is nothing to merge
            (fields, fragmentFields)
            ||> Map.fold (fun fields typeName typeFields ->
                let entry = deferredFragmentEntry directive fragmentId fragmentInfo typeFields
                fields
                |> Map.change typeName (function
                    | Some existing -> Some [ yield! existing; yield entry ]
                    | None -> Some [ entry ]))
        | ValueNone -> Map.merge (fun _ -> deepMerge) fields fragmentFields // Filter out already existing fields
    let plannedTypeFields =
        selectionSet
        |> List.fold(fun (fields : Map<string, ExecutionInfo list>) selection ->
            let includer = getIncluder selection.Directives info.Include
            let innerData = { info with Include = includer }
            match selection with
            | Field field ->
                let a = abstractionInfo ctx (info.ReturnDef :?> AbstractDef) field typeCondition includer
                let infoMap = Map.map (fun _ data -> [plan ctx data]) a
                let withKind update m : Map<string, ExecutionInfo list> = Map.map (fun _ -> List.map(fun info -> { info with Kind = update info })) m
                match field with
                | Deferred -> Map.merge (fun _ -> deepMerge) fields <| withKind ResolveDeferred infoMap
                | Live -> Map.merge (fun _ -> deepMerge) fields <| withKind ResolveLive infoMap
                | Streamed mode -> Map.merge(fun _ -> deepMerge) fields <| withKind (fun info -> ResolveStreamed (info, mode)) infoMap
                | Planned -> Map.merge (fun _ -> deepMerge) fields infoMap
            | FragmentSpread spread ->
                let spreadName = spread.Name
                if not (tryVisitSpread scope spreadName (deferredFragmentDirective spread.Directives).IsSome)
                then fields // Fragment already found
                else
                    match ctx.Document.Definitions |> List.tryFind (function FragmentDefinition f -> f.Name.Value = spreadName | _ -> false) with
                    | Some (FragmentDefinition fragment) ->
                        // Retrieve fragment data just as it was normal selection set
                        let fragmentInfo = planAbstraction ctx fragment.SelectionSet innerData scope fragment.TypeCondition
                        let fragmentFields = getAbstractionFrag fragmentInfo.Kind
                        withFragmentFields fields innerData spread.Directives fragmentFields
                    | _ -> fields
            | InlineFragment fragment ->
                // Retrieve fragment data just as it was normal selection set
                let fragmentInfo = planAbstraction ctx fragment.SelectionSet innerData scope fragment.TypeCondition
                let fragmentFields = getAbstractionFrag fragmentInfo.Kind
                withFragmentFields fields innerData fragment.Directives fragmentFields
        ) Map.empty
    // Always return ResolveAbstraction kind, even for empty maps.
    // An empty map is a valid state representing "no fields selected for this type condition."
    { info with Kind = ResolveAbstraction (plannedTypeFields |> Map.map (fun _ -> withoutDirectlySelectedFields)) }

let private planVariables (schema: ISchema) (operation: OperationDefinition) =
    operation.VariableDefinitions
    |> List.map (fun vdef ->
        let vname = vdef.VariableName
        match Values.tryConvertAst schema vdef.Type with
        | ValueNone ->
            Debug.Fail "Must be prevented by validation"
            raise (MalformedGQLQueryException $"GraphQL query defined variable '$%s{vname}' of type '%s{vdef.Type.ToString()}' which is not known in the current schema")
        | ValueSome (:? InputDef as idef) ->
            { VarDef.Name = vname; TypeDef = idef; DefaultValue = vdef.DefaultValue }
        | ValueSome tdef ->
            Debug.Fail "Must be prevented by validation"
            raise (MalformedGQLQueryException $"GraphQL query defined variable '$%s{vname}' of type '%s{tdef.ToString()}' which is not an input type definition"))

let internal planOperation (ctx: PlanningContext) : ExecutionPlan =
    // Create artificial plan info to start with
    let rootInfo = {
        Identifier = null
        Kind = Unchecked.defaultof<ExecutionInfoKind>
        Ast = Unchecked.defaultof<Field>
        ParentDef = ctx.RootDef
        ReturnDef = ctx.RootDef
        Definition = Unchecked.defaultof<FieldDef>
        Include = alwaysIncluded
        IsNullable = false }
    let resolvedInfo = planSelection ctx ctx.Operation.SelectionSet rootInfo (newScope ())
    let fields =
        match resolvedInfo.Kind with
        | SelectFields tf -> tf
        | kind -> raise (InvalidOperationException $"Expected the operation root to be planned as {nameof SelectFields}, but it was planned as {kindName kind}")
    let variables = planVariables ctx.Schema ctx.Operation
    match ctx.Operation.OperationType with
    | Query ->
        { DocumentId = ctx.DocumentId
          Operation = ctx.Operation
          RootDef = ctx.Schema.Query
          Fields = fields
          Variables = variables
          Strategy = Parallel
          Metadata = ctx.Metadata }
    | Mutation ->
        match ctx.Schema.Mutation with
        | ValueSome mutationDef ->
            { DocumentId = ctx.DocumentId
              Operation = ctx.Operation
              RootDef = mutationDef
              Fields = fields
              Variables = variables
              Strategy = Sequential
              Metadata = ctx.Metadata }
        | ValueNone ->
            Debug.Fail "Must be prevented by validation"
            raise (
                MalformedGQLQueryException
                    "Operation to be executed is of type mutation, but no mutation root object was defined in current schema"
            )
    | Subscription ->
        match ctx.Schema.Subscription with
        | ValueSome subscriptionDef ->
            { DocumentId = ctx.DocumentId
              Operation = ctx.Operation
              RootDef = subscriptionDef
              Fields = fields
              Variables = variables
              Strategy = Sequential
              Metadata = ctx.Metadata }
        | ValueNone ->
            Debug.Fail "Must be prevented by validation"
            raise (
                MalformedGQLQueryException
                    "Operation to be executed is of type subscription, but no subscription root object was defined in the current schema"
            )
