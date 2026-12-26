// The MIT License (MIT)
// Copyright (c) 2016 Bazinga Technologies Inc

module FSharp.Data.GraphQL.Planning

open System
open System.Collections.Generic
open System.Diagnostics
open System.Threading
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

let private directiveIncluder (directive: Directive) : Includer =
    fun variables ->
        match directive.If.Value with
        | VariableName vname -> Ok <| downcast variables.[vname]
        | other -> coerceBoolInput (InlineConstant other)

let private incl: Includer = fun _ -> Ok true
let private excl: Includer = fun _ -> Ok false
let private getIncluder (directives: Directive list) parentIncluder : Includer =
    directives
    |> List.fold (fun acc directive ->
        match directive.Name with
        | "skip" ->
            fun vars -> result {
                let! accValue = acc vars
                let! skipValue = directiveIncluder directive vars
                return accValue && not(skipValue)
            }
        | "include" ->
            fun vars -> result {
                let! accValue = acc vars
                let! includeValue = directiveIncluder directive vars
                return accValue && includeValue
            }
        | _ -> acc) parentIncluder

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

/// Whether the plan is of a field without a selection set: a value, or lists of values
let rec private isLeafKind (kind : ExecutionInfoKind) =
    match kind with
    | ResolveValue -> true
    | ResolveCollection item -> isLeafKind item.Kind
    | _ -> false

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

/// Whether a field is planned as deferred, live or streamed, which wraps the plan of its selection set into its own kind
let private isWrappedKind (kind : ExecutionInfoKind) =
    match kind with
    | ResolveDeferred _
    | ResolveStreamed _
    | ResolveLive _ -> true
    | _ -> false

/// Whether any of the includers includes the field; an error of an includer is the result when no includer before it does
let rec private isIncludedByAny (includers : Includer list) variables =
    match includers with
    | [] -> Ok false
    | [ last ] -> last variables
    | includer :: rest ->
        match includer variables with
        | Ok false -> isIncludedByAny rest variables
        | included -> included

/// <summary>
/// The includer of a field selected more than once, which includes it as far as any of its selections does, so the field
/// is left out only when every one of its selections is skipped. The fields selected under it keep the includers of their
/// own selections.
/// </summary>
let private includedIfAny (first : Includer) (later : ExecutionInfo seq) : Includer =
    // The selections that no directive skips of their own share the includer of the selection they are in
    if later |> Seq.forall (fun field -> obj.ReferenceEquals (field.Include, first)) then
        first
    else
        let includers = first :: [ for field in later -> field.Include ]
        isIncludedByAny includers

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

/// The most fields that the plan of a selection set is sized for before its selections are planned
[<Literal>]
let private MaxPresizedFields = 32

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

/// <summary>
/// Raised when planning meets fields of one response name that it cannot merge, such as a field with a selection set and
/// one without. Validation does not look into the selection set of a field that is selected once, so such fields can
/// reach planning, and the request is rejected then.
/// </summary>
type internal PlanMergeException
    /// <param name="identifier">The response name of the fields.</param>
    (identifier : string) =
    inherit
        GQLMessageException
            $"Field name or alias '%s{identifier}' is used for fields that cannot be merged, such as a field with a selection set and one without. Use different aliases for them."

/// <summary>
/// Raised when planning an operation would put more fields into selection sets than a <see cref="PlanBudget"/> allows.
/// </summary>
type internal PlanTooLargeException
    /// <param name="maxFields">The number of fields that planning may put into selection sets.</param>
    (maxFields : int) =
    inherit
        GQLMessageException
            $"The operation is too complex: planning it puts more than %i{maxFields} fields into selection sets. Select fewer fields on interfaces and unions, or nest fewer type conditions and fragments."

/// <summary>
/// The number of fields that may still be put into the selection sets of a plan, shared by everything that builds them.
/// </summary>
/// <remarks>
/// <para>
/// The size of a document does not bound the size of its plan, see <see cref="DocumentLimitsDefaults.MaxPlannedFields"/>.
/// Deferred fragments are merged on several threads while an operation is executed, so the number is changed atomically.
/// </para>
/// <para>
/// A field counts every time it is put into a selection set, so a field that a fragment selects counts again for every
/// fragment it is moved up through. That is the work and the memory of planning, which grow with the nesting of fragments
/// too, rather than the number of fields of the finished plan: on .NET 10, 24 000 fields under 127 nested fragments, which
/// validation accepts, take about 0.7 s and 400 MiB to plan without the limit, and are rejected in under 0.1 s with the
/// default limit.
/// </para>
/// </remarks>
[<Sealed>]
type internal PlanBudget
    /// <param name="maxFields">The number of fields that the plan may hold.</param>
    (maxFields : int) =
    let mutable remaining = maxFields

    /// <summary>
    /// Counts one more field, and raises a <see cref="PlanTooLargeException"/> when it is one too many.
    /// </summary>
    member _.TakeField () =
        if Interlocked.Decrement &remaining < 0 then
            raise (PlanTooLargeException maxFields)

/// <summary>
/// Merges the plans of a field selected more than once, the selections under it in selection order, as
/// <c>CollectFields</c> merges the selections of a response name.
/// </summary>
/// <remarks>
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
/// <para>
/// The merged field is included as far as any of its selections is, the fields under it keep the includers of their own
/// selections, the first selection of a deferred, live or streamed field stays, whatever the others are, and a deferred,
/// live or streamed selection after a plain one is left out.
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

    /// The first field with the plans of the selections of it merged, included when any of the selections it holds is.
    /// A deferred, live or streamed field keeps the plan of its first selection, so it keeps its includer as well, and
    /// the deferred, live and streamed selections of a plain field are left out with their includers
    member this.MergeFields (first : ExecutionInfo, later : ExecutionInfo seq) : ExecutionInfo =
        let kinds = first.Kind :: [ for field in later -> field.Kind ]
        let kind = this.MergeKinds (first.Identifier, kinds)
        let includer =
            if isWrappedKind first.Kind then
                first.Include
            else
                later |> Seq.filter (fun field -> not (isWrappedKind field.Kind)) |> includedIfAny first.Include
        if obj.ReferenceEquals (kind, first.Kind) && obj.ReferenceEquals (includer, first.Include) then
            first
        else
            { first with Kind = kind; Include = includer }

    /// The plans of the selections of a field merged into one
    member this.MergeKinds (identifier : string, kinds : ExecutionInfoKind list) : ExecutionInfoKind =
        match mergedKinds.TryGetValue kinds with
        | true, kind -> kind
        | false, _ ->
            let first = List.head kinds
            let cannotMerge (_ : ExecutionInfoKind) : 'Merged = raise (PlanMergeException identifier)
            let kind =
                // The selections of a deferred, live or streamed field are not merged, whatever the other selection of the
                // field is planned as: the one that comes first stays, as it did before the selections of a field were merged
                if isWrappedKind first then
                    first
                else
                    // A wrapped selection after a plain one is left out, and the plain ones around it are merged
                    let kinds =
                        if kinds |> List.exists isWrappedKind then
                            kinds |> List.filter (isWrappedKind >> not)
                        else
                            kinds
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
                        let typeFields =
                            kinds
                            |> List.map (function
                                | ResolveAbstraction typeFields -> typeFields
                                | other -> cannotMerge other
                            )
                        // Each plan is read once and its fields are collected by type, in the order of the plans: looking every
                        // type up in every plan again takes time proportional to the number of plans times the number of types
                        // The plans are of the same abstract field, so each has about the types of the first one
                        let listsByType =
                            Dictionary<string, ResizeArray<ExecutionInfo list>> (typeFields.Head.Count, StringComparer.Ordinal)
                        for fieldsByType in typeFields do
                            for KeyValue (typeName, fields) in fieldsByType do
                                match listsByType.TryGetValue typeName with
                                | true, lists -> lists.Add fields
                                | false, _ -> listsByType.Add (typeName, ResizeArray [ fields ])
                        listsByType
                        |> Seq.map (fun (KeyValue (typeName, lists)) -> typeName, this.MergeLists (List.ofSeq lists))
                        |> Map.ofSeq
                        |> ResolveAbstraction
                    | _ -> cannotMerge (List.last kinds)
            mergedKinds.Add (kinds, kind)
            kind

    /// The fields of the selection sets as one: the fields of the first in order, then the fields only the others select,
    /// each field selected more than once with its plans merged. Each selection set was planned apart, so each numbered its
    /// deferred fragments from zero: the fragments of a later one continue the numbering of the ones before it, or two
    /// fragments with the same id could not be delivered apart. The fields that a fragment of the merged selection set
    /// delivers again are then taken out of the fragment, as a field that another selection selects directly is delivered
    /// with the object.
    member this.MergeLists (lists : ExecutionInfo list list) : ExecutionInfo list =
        match lists with
        | [] -> []
        | [ fields ] -> fields
        | first :: later ->
            let merged = PlannedFields (this, first.Length)
            first |> List.iter merged.Add
            let mutable nextId = nextFragmentId first
            for fields in later do
                // Without a fragment in the selection sets before it a selection set does not collide with them, whatever it has
                let ids = nextFragmentId fields
                let fields = if nextId = 0 then fields else shiftFragmentIds nextId fields
                nextId <- nextId + ids
                fields |> List.iter merged.Merge
            this.WithoutDirectlySelectedFields (merged.ToList ())

    /// A field selected directly on the object is executed with it, so a deferred fragment that also selects it
    /// delivers only its other fields, and whatever the fragment selects under that field is selected on the object's
    /// own field instead, wherever in the selection the fragment stands; a fragment left without fields delivers nothing
    /// and is dropped
    member this.WithoutDirectlySelectedFields (plannedFields : ExecutionInfo list) =
        // Without a deferred fragment there is nothing to take out of one: the case of nearly every selection set
        if not (plannedFields |> List.exists isDeferredFragment) then
            plannedFields
        else
            let ownFields = PlannedFields (this, plannedFields.Length)
            // Not sized: few of the fields are deferred fragments
            let fragments = ResizeArray<ExecutionInfo> ()
            for field in plannedFields do
                if isDeferredFragment field then fragments.Add field else ownFields.Add field
            let remainingFragments = ResizeArray<ExecutionInfo> (fragments.Count)
            for fragment in fragments do
                match fragment.Kind with
                | ResolveDeferredFragment (label, fragmentId, enabled, fragmentFields) ->
                    // Merging an overlapping field adds no identifier, so only the fields selected directly are contained
                    let remaining = [
                        for fragmentField in fragmentFields do
                            if ownFields.Contains fragmentField.Identifier then
                                ownFields.Merge fragmentField
                            else
                                yield fragmentField
                    ]
                    match remaining with
                    | [] -> ()
                    | remaining -> remainingFragments.Add { fragment with Kind = ResolveDeferredFragment (label, fragmentId, enabled, remaining) }
                | _ -> ()
            [ yield! ownFields.ToList (); yield! remainingFragments ]

/// <summary>
/// The fields of a selection set while it is planned, in selection order, indexed by identifier, so that adding a field
/// or selecting a field again takes constant time instead of a search through the fields planned so far.
/// </summary>
and [<Sealed>] private PlannedFields
    /// <param name="merger">Merges the plans of a field selected more than once.</param>
    /// <param name="capacity">The number of fields that are expected, or zero when nothing tells it.</param>
    (merger : PlanMerger, capacity : int) =
    let fields = ResizeArray<ExecutionInfo> (capacity)
    let positions = Dictionary<string, int> (capacity, StringComparer.Ordinal)
    // The later selections of the field at a position, merged into it all at once when the fields are listed
    // Not sized: few fields are selected more than once
    let laterSelections = Dictionary<int, ResizeArray<ExecutionInfo>> ()

    /// Whether a field with the identifier is planned already
    member _.Contains (identifier : string) = positions.ContainsKey identifier

    /// Whether the first field with the identifier is planned as itself and not wrapped into the kind of a deferred, live or
    /// streamed field, which holds its plan
    member _.ContainsPlain (identifier : string) =
        match positions.TryGetValue identifier with
        | true, position -> isPlainKind fields[position].Kind
        | false, _ -> false

    /// Whether the first field planned with the identifier has no selection set and is included by the includer itself,
    /// compared by reference
    member _.IsLeafFirstIncludedBy (identifier : string, includer : Includer) =
        match positions.TryGetValue identifier with
        | true, position -> obj.ReferenceEquals (fields[position].Include, includer) && isLeafKind fields[position].Kind
        | false, _ -> false

    /// Adds the field after the fields planned so far, even when a field with its identifier is planned already
    member _.Add (field : ExecutionInfo) =
        merger.Budget.TakeField ()
        positions.TryAdd (field.Identifier, fields.Count) |> ignore
        fields.Add field

    /// Merges the field into the field planned with the same identifier, or adds it when there is none
    member this.Merge (field : ExecutionInfo) =
        match positions.TryGetValue field.Identifier with
        | true, position ->
            merger.Budget.TakeField ()
            match laterSelections.TryGetValue position with
            | true, later -> later.Add field
            | false, _ -> laterSelections.Add (position, ResizeArray [ field ])
        | false, _ -> this.Add field

    /// The fields in selection order
    member _.ToList () = [
        for position in 0 .. fields.Count - 1 do
            match laterSelections.TryGetValue position with
            | true, later -> merger.MergeFields (fields[position], later)
            | false, _ -> fields[position]
    ]

/// <summary>
/// The fields with every deferred fragment the predicate selects replaced by its own fields, merged into the selection
/// as if the directive were absent; a fragment the predicate does not select stays among the fields as it is.
/// </summary>
/// <param name="budget">The number of fields that the merged plans may hold.</param>
/// <param name="inlines">Whether a deferred fragment is replaced by its own fields.</param>
/// <param name="fields">The fields of the selection set.</param>
let internal inlineDeferredFragments (budget : PlanBudget) (inlines : ExecutionInfo -> bool) (fields : ExecutionInfo list) =
    let isInlined (field : ExecutionInfo) =
        match field.Kind with
        | ResolveDeferredFragment _ -> inlines field
        | _ -> false
    if not (fields |> List.exists isInlined) then
        fields
    else
        let merged = PlannedFields (PlanMerger budget, fields.Length)
        let rec mergeFragment (fragmentFields : ExecutionInfo list) =
            for field in fragmentFields do
                match field.Kind with
                | ResolveDeferredFragment (_, _, _, nestedFields) when inlines field -> mergeFragment nestedFields
                | _ -> merged.Merge field
        for field in fields do
            match field.Kind with
            | ResolveDeferredFragment (_, _, _, fragmentFields) when inlines field -> mergeFragment fragmentFields
            | _ -> merged.Add field
        merged.ToList ()

/// Whether a plan holds deferred fragment entries, which copy the field whose selection set holds them
let private hasDeferredFragments (kind : ExecutionInfoKind) =
    match kind with
    | SelectFields fields -> fields |> List.exists isDeferredFragment
    | ResolveAbstraction typeFields -> typeFields |> Map.exists (fun _ fields -> fields |> List.exists isDeferredFragment)
    | _ -> false

/// The fields with their deferred fragment entries, nested ones included, copying the field instead
let rec private withEntriesOf (budget : PlanBudget) (field : ExecutionInfo) (fields : ExecutionInfo list) =
    fields
    |> List.map (fun entry ->
        budget.TakeField ()
        match entry.Kind with
        | ResolveDeferredFragment (label, fragmentId, enabled, fragmentFields) -> {
            field with
                Identifier = entry.Identifier
                Include = entry.Include
                Kind = ResolveDeferredFragment (label, fragmentId, enabled, withEntriesOf budget field fragmentFields)
          }
        | _ -> entry
    )

/// The plan with the deferred fragment entries of its selection set copying the field, which reuses a plan made for another field
let private withDeferredFragmentsOf (budget : PlanBudget) (field : ExecutionInfo) (kind : ExecutionInfoKind) =
    match kind with
    | SelectFields fields -> SelectFields (withEntriesOf budget field fields)
    | ResolveAbstraction typeFields -> ResolveAbstraction (typeFields |> Map.map (fun _ fields -> withEntriesOf budget field fields))
    | kind -> kind

/// <summary>
/// Compares the field of the document, the type it returns and its includer by reference: planning the selection set
/// of the field again for the same three gives the same plan.
/// </summary>
let private plannedSelectionKeyComparer =
    { new IEqualityComparer<struct (Field * OutputDef * Includer)> with
        member _.Equals (x, y) =
            let struct (xField, xReturnDef, xInclude) = x
            let struct (yField, yReturnDef, yInclude) = y
            obj.ReferenceEquals (xField, yField)
            && obj.ReferenceEquals (xReturnDef, yReturnDef)
            && obj.ReferenceEquals (xInclude, yInclude)
        member _.GetHashCode key =
            let struct (field, returnDef, includer) = key
            HashCode.Combine (
                LanguagePrimitives.PhysicalHash field,
                LanguagePrimitives.PhysicalHash returnDef,
                LanguagePrimitives.PhysicalHash includer
            ) }

/// Compares the directives of a selection and the includer of its parent by reference
let private includerKeyComparer =
    { new IEqualityComparer<struct (Directive list * Includer)> with
        member _.Equals (x, y) =
            let struct (xDirectives, xParent) = x
            let struct (yDirectives, yParent) = y
            obj.ReferenceEquals (xDirectives, yDirectives) && obj.ReferenceEquals (xParent, yParent)
        member _.GetHashCode key =
            let struct (directives, parent) = key
            HashCode.Combine (LanguagePrimitives.PhysicalHash directives, LanguagePrimitives.PhysicalHash parent) }

/// <summary>
/// The state of planning one operation: the fragments of the document by name, the includers built so far, the plans
/// of the selection sets planned so far, and the merges of the plans of fields selected more than once.
/// </summary>
/// <remarks>
/// <para>
/// A field of an abstract type is planned once for every possible type of its parent, so without reusing the plans of
/// its selection set, nesting such fields multiplies the planning work by the number of possible types at every level:
/// a document of a few hundred characters could take hours to plan.
/// </para>
/// <para>
/// A plan is reused for the same field, return type and includer, which are compared by reference, so the includer of
/// a selection is built once for its directives and the includer of its parent. Otherwise every possible type would
/// build its own includers for the selections under it, and none of their plans would be reused.
/// </para>
/// <para>
/// A deferred fragment entry copies the field whose selection set holds it, so a reused plan gets entries copied from
/// the field reusing it, and is the same as the plan of planning the selection set again.
/// </para>
/// </remarks>
[<Sealed>]
type private PlanState
    /// <param name="ctx">The operation to plan.</param>
    /// <param name="budget">The number of fields that the plan may hold.</param>
    (ctx : PlanningContext, budget : PlanBudget) =
    let fragments = Dictionary<string, FragmentDefinition> (ctx.Document.Definitions.Length, StringComparer.Ordinal)
    do
        for definition in ctx.Document.Definitions do
            match definition with
            // The first definition of a name wins, as validation does
            | FragmentDefinition fragment when fragment.Name.IsSome && not (fragments.ContainsKey fragment.Name.Value) ->
                fragments.Add (fragment.Name.Value, fragment)
            | _ -> ()
    // Not sized: only the selections with directives get includers of their own
    let includers = Dictionary<struct (Directive list * Includer), Includer> (includerKeyComparer)

    member _.Context = ctx

    /// The fragment definition with the name
    member _.TryFindFragment (name : string) =
        match fragments.TryGetValue name with
        | true, fragment -> ValueSome fragment
        | false, _ -> ValueNone

    /// The includer of a selection with the directives under the parent includer, the same instance for the same two
    member _.GetIncluder (directives : Directive list, parentIncluder : Includer) =
        match directives with
        | [] -> parentIncluder
        | _ ->
            let key = struct (directives, parentIncluder)
            match includers.TryGetValue key with
            | true, includer -> includer
            | false, _ ->
                let includer = getIncluder directives parentIncluder
                includers.Add (key, includer)
                includer

    /// The plans of the selection sets of fields, as their execution kinds, each with whether it holds deferred fragment entries
    member val PlannedSelections =
        // Not sized: the selection sets that are planned apart are known only by planning
        Dictionary<struct (Field * OutputDef * Includer), struct (ExecutionInfoKind * bool)> (plannedSelectionKeyComparer)

    /// Merges the plans of the fields selected more than once
    member val Merger = PlanMerger budget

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
    VisitedFragments : HashSet<string>
    DeferredFragments : HashSet<string>
    mutable NextFragmentId : int
}

/// The scope of a selection set no fragment was spread into yet.
let private newScope () = {
    // Not sized: most selection sets spread no fragment
    VisitedFragments = HashSet<string> (StringComparer.Ordinal)
    DeferredFragments = HashSet<string> (StringComparer.Ordinal)
    NextFragmentId = 0
}

/// <summary>
/// Whether the fragment spread is planned, recording it in the scope when it is, as documented on
/// <see cref="SelectionScope"/>.
/// </summary>
let private tryVisitSpread (scope : SelectionScope) (spreadName : string) (isDeferred : bool) =
    let spreadDirectly = scope.VisitedFragments.Contains spreadName
    if isDeferred then
        if spreadDirectly || scope.DeferredFragments.Contains spreadName then
            false
        else
            scope.DeferredFragments.Add spreadName |> ignore
            true
    elif spreadDirectly then
        false
    else
        scope.VisitedFragments.Add spreadName |> ignore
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
    | _ -> incl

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

let rec private plan (state : PlanState) (info : ExecutionInfo) : ExecutionInfo =
    match info.ReturnDef with
    | Leaf _ -> info
    | SubscriptionObject _
    | Object _
    | Abstract _ -> planFieldSelection state info
    | Nullable returnDef ->
        let inner = plan state { info with ParentDef = info.ReturnDef; ReturnDef = downcast returnDef }
        { inner with IsNullable = true }
    | List returnDef ->
        // We dont yet know the indices of our elements so we append a dummy value on
        let inner = plan state { info with ParentDef = info.ReturnDef; ReturnDef = downcast returnDef; }
        { info with Kind = ResolveCollection inner }
    | returnDef ->
        Debug.Fail "Must be prevented by validation"
        raise (
            NotSupportedException
                $"Field '%s{info.Identifier}' returns the type definition '{returnDef}' implemented by '%s{returnDef.GetType().FullName}', which is not supported by query planning"
        )

/// <summary>
/// The plan of the selection set of a field returning an object or an abstract type, reused for the same field, return
/// type and includer, as documented on <see cref="PlanState"/>.
/// </summary>
and private planFieldSelection (state : PlanState) (info : ExecutionInfo) : ExecutionInfo =
    let key = struct (info.Ast, info.ReturnDef, info.Include)
    match state.PlannedSelections.TryGetValue key with
    | true, struct (kind, false) -> { info with Kind = kind }
    | true, struct (kind, true) -> { info with Kind = withDeferredFragmentsOf state.Merger.Budget info kind }
    | false, _ ->
        let planned =
            match info.ReturnDef with
            | Abstract _ -> planAbstraction state info.Ast.SelectionSet info (newScope ()) ValueNone
            | _ -> planSelection state info.Ast.SelectionSet info (newScope ())
        state.PlannedSelections.Add (key, struct (planned.Kind, hasDeferredFragments planned.Kind))
        planned

and private planSelection (state : PlanState) (selectionSet: Selection list) (info: ExecutionInfo) (scope : SelectionScope) : ExecutionInfo =
    let ctx = state.Context
    let parentDef = downcast info.ReturnDef
    // Capped, because a selection set may repeat one field any number of times, and one set is planned for each of many types
    let fields = PlannedFields (state.Merger, min selectionSet.Length MaxPresizedFields)
    /// The fields of a fragment merged into the object's selection, or, when the fragment is deferred, delivered
    /// later as one payload of the object; the entry carries the fragment's own includer, so `@skip`/`@include` on
    /// the spread or inline fragment decide whether it is delivered at all
    let addFragmentFields (fragmentInfo : ExecutionInfo) (directives : Directive list) (fragmentFields : ExecutionInfo list) =
        match deferredFragmentDirective directives with
        | ValueSome directive -> fields.Add (deferredFragmentEntry directive (allocateFragmentId scope) fragmentInfo fragmentFields)
        | ValueNone -> fragmentFields |> List.iter fields.Merge // filter out already existing fields
    for selection in selectionSet do
        // FIXME: includer is not passed along from top level fragments (both inline and spreads)
        let includer = state.GetIncluder (selection.Directives, info.Include)
        let updatedInfo = { info with Include = includer }
        match selection with
        | Field field ->
            match field with
            // A field selected again under the response name of a planned one gets the selections of both of them, which
            // validation has checked to be mergeable, and is included as far as either of them is: a leaf has no selections to
            // add, so one selected again under the same conditions adds nothing. Merging rejects a field without a selection
            // set that repeats one with a selection set, as validation does not look under a field that is selected once. The
            // fields wrapped into a deferred, live or streamed kind keep the selections of the first one
            | Planned when
                fields.ContainsPlain field.AliasOrName
                && not (field.SelectionSet.IsEmpty && fields.IsLeafFirstIncludedBy (field.AliasOrName, includer))
                ->
                fields.Merge (plan state (objectInfo ctx parentDef field includer))
            | _ when fields.Contains field.AliasOrName -> ()
            | _ ->
                let innerInfo = objectInfo ctx parentDef field includer
                let executionPlan = plan state innerInfo
                match field with
                | Deferred -> fields.Add { executionPlan with Kind = ResolveDeferred executionPlan }
                | Live -> fields.Add { executionPlan with Kind = ResolveLive executionPlan }
                | Streamed mode -> fields.Add { executionPlan with Kind = ResolveStreamed (executionPlan, mode) }
                | Planned -> fields.Add executionPlan
        | FragmentSpread spread ->
            // A fragment already found is not spread again
            if tryVisitSpread scope spread.Name (deferredFragmentDirective spread.Directives).IsSome then
                match state.TryFindFragment spread.Name with
                | ValueSome fragment when doesFragmentTypeApply ctx.Schema fragment parentDef ->
                    // Retrieve fragment data just as it was normal selection set
                    // TODO: Check if the path is correctly defined
                    let fragmentInfo = planSelection state fragment.SelectionSet updatedInfo scope
                    addFragmentFields updatedInfo spread.Directives (getSelectionFrag fragmentInfo.Kind)
                | _ -> ()
        | InlineFragment fragment when doesFragmentTypeApply ctx.Schema fragment parentDef ->
            // retrieve fragment data just as it was normal selection set
            let fragmentInfo = planSelection state fragment.SelectionSet updatedInfo scope
            addFragmentFields updatedInfo fragment.Directives (getSelectionFrag fragmentInfo.Kind)
        | InlineFragment _ -> ()
    { info with Kind = SelectFields (state.Merger.WithoutDirectlySelectedFields (fields.ToList ())) }

and private planAbstraction (state : PlanState) (selectionSet: Selection list) (info : ExecutionInfo) (scope : SelectionScope) typeCondition : ExecutionInfo =
    let ctx = state.Context
    // Not sized: only the object types that the selections apply to are added
    let typeFields = Dictionary<string, PlannedFields> (StringComparer.Ordinal)
    let fieldsOfType (typeName : string) =
        match typeFields.TryGetValue typeName with
        | true, fields -> fields
        | false, _ ->
            let fields = PlannedFields (state.Merger, 0)
            typeFields.Add (typeName, fields)
            fields
    /// The fields of a fragment merged into every type's selection, or, when the fragment is deferred, delivered
    /// later as one payload of the object, whatever its concrete type turns out to be
    let addFragmentFields (fragmentInfo : ExecutionInfo) (directives : Directive list) (fragmentFields : Map<string, ExecutionInfo list>) =
        match deferredFragmentDirective directives with
        | ValueSome directive ->
            let fragmentId = allocateFragmentId scope
            // One entry per concrete type, appended to that type's fields: an entry's identifier is no field's, so
            // there is nothing to merge
            for KeyValue (typeName, fields) in fragmentFields do
                (fieldsOfType typeName).Add (deferredFragmentEntry directive fragmentId fragmentInfo fields)
        | ValueNone ->
            // Filter out already existing fields
            for KeyValue (typeName, fields) in fragmentFields do
                let typeFields = fieldsOfType typeName
                fields |> List.iter typeFields.Merge
    for selection in selectionSet do
        let includer = state.GetIncluder (selection.Directives, info.Include)
        let innerData = { info with Include = includer }
        match selection with
        | Field field ->
            for KeyValue (typeName, data) in abstractionInfo ctx (info.ReturnDef :?> AbstractDef) field typeCondition includer do
                let executionPlan = plan state data
                let executionPlan =
                    match field with
                    | Deferred -> { executionPlan with Kind = ResolveDeferred executionPlan }
                    | Live -> { executionPlan with Kind = ResolveLive executionPlan }
                    | Streamed mode -> { executionPlan with Kind = ResolveStreamed (executionPlan, mode) }
                    | Planned -> executionPlan
                (fieldsOfType typeName).Merge executionPlan
        | FragmentSpread spread ->
            // A fragment already found is not spread again
            if tryVisitSpread scope spread.Name (deferredFragmentDirective spread.Directives).IsSome then
                match state.TryFindFragment spread.Name with
                | ValueSome fragment ->
                    // Retrieve fragment data just as it was normal selection set
                    let fragmentInfo = planAbstraction state fragment.SelectionSet innerData scope fragment.TypeCondition
                    addFragmentFields innerData spread.Directives (getAbstractionFrag fragmentInfo.Kind)
                | ValueNone -> ()
        | InlineFragment fragment ->
            // Retrieve fragment data just as it was normal selection set
            let fragmentInfo = planAbstraction state fragment.SelectionSet innerData scope fragment.TypeCondition
            addFragmentFields innerData fragment.Directives (getAbstractionFrag fragmentInfo.Kind)
    // Always return ResolveAbstraction kind, even for empty maps.
    // An empty map is a valid state representing "no fields selected for this type condition."
    let plannedTypeFields =
        typeFields
        |> Seq.map (fun (KeyValue (typeName, fields)) -> typeName, state.Merger.WithoutDirectlySelectedFields (fields.ToList ()))
        |> Map.ofSeq
    { info with Kind = ResolveAbstraction plannedTypeFields }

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

/// <summary>
/// Plans the operation, and raises a <see cref="PlanTooLargeException"/> when the plan would hold more fields.
/// </summary>
/// <param name="maxFields">The number of fields that the plan may hold, which the plan keeps for executing it.</param>
/// <param name="ctx">The operation to plan.</param>
let internal planOperationWithin (maxFields : int) (ctx : PlanningContext) : ExecutionPlan =
    // Create artificial plan info to start with
    let rootInfo = {
        Identifier = null
        Kind = Unchecked.defaultof<ExecutionInfoKind>
        Ast = Unchecked.defaultof<Field>
        ParentDef = ctx.RootDef
        ReturnDef = ctx.RootDef
        Definition = Unchecked.defaultof<FieldDef>
        Include = incl
        IsNullable = false }
    let resolvedInfo = planSelection (PlanState (ctx, PlanBudget maxFields)) ctx.Operation.SelectionSet rootInfo (newScope ())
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
          Metadata = ctx.Metadata
          MaxPlannedFields = maxFields }
    | Mutation ->
        match ctx.Schema.Mutation with
        | ValueSome mutationDef ->
            { DocumentId = ctx.DocumentId
              Operation = ctx.Operation
              RootDef = mutationDef
              Fields = fields
              Variables = variables
              Strategy = Sequential
              Metadata = ctx.Metadata
              MaxPlannedFields = maxFields }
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
              Metadata = ctx.Metadata
              MaxPlannedFields = maxFields }
        | ValueNone ->
            Debug.Fail "Must be prevented by validation"
            raise (
                MalformedGQLQueryException
                    "Operation to be executed is of type subscription, but no subscription root object was defined in the current schema"
            )

let internal planOperation (ctx : PlanningContext) : ExecutionPlan = planOperationWithin DocumentLimitsDefaults.MaxPlannedFields ctx
