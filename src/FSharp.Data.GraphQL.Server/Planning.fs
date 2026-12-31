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

let private tryFindDef (schema: ISchema) (objdef: ObjectDef) (field: Field) : FieldDef voption =
        // By the name, as a field can still refer to the query type that a middleware has overwritten
        let inline isQueryType () = objdef.Name = schema.Query.Name
        match field.Name with
        | "__schema" when isQueryType () -> ValueSome (upcast SchemaMetaFieldDef)
        | "__type" when isQueryType () -> ValueSome (upcast TypeMetaFieldDef)
        | "__typename" -> ValueSome (upcast TypeNameMetaFieldDef)
        | fieldName ->
            // Other types can still refer to the definition that a middleware has overwritten, while the document was validated
            // against the one in the type map
            let currentDef =
                match objdef with
                // Its fields can be executed only if the type that overwrites it is one of a subscription as well
                | SubscriptionObject _ ->
                    schema.TypeMap.TryFind<SubscriptionObjectDef> objdef.Name
                    |> ValueOption.map (fun subscriptionDef -> subscriptionDef :> ObjectDef)
                    |> ValueOption.defaultValue objdef
                | _ -> schema.TypeMap.CurrentOf objdef
            currentDef.Fields |> Map.vtryFind fieldName

/// The plan of a field before its selection set is planned. The type is unwrapped here when it is nullable, as that of most
/// fields is, which spares a copy of the plan made later only to unwrap it
let private fieldInfo
    (kind : ExecutionInfoKind)
    (parentDef : OutputDef)
    (returnDef : OutputDef)
    (definition : FieldDef)
    (field : Field)
    (includer : Includer)
    =
    let unwrappedDef =
        match returnDef with
        | Nullable unwrappedDef -> ValueSome (unwrappedDef :?> OutputDef)
        | _ -> ValueNone
    {
        Identifier = field.AliasOrName
        Kind = kind
        ParentDef = if unwrappedDef.IsSome then returnDef else parentDef
        ReturnDef = unwrappedDef |> ValueOption.defaultValue returnDef
        Definition = definition
        Ast = field
        Include = includer
        IsNullable = unwrappedDef.IsSome
    }

let private objectInfo (ctx: PlanningContext) (parentDef: ObjectDef) field includer =
    match tryFindDef ctx.Schema parentDef field with
    | ValueSome fdef ->
        let returnDef =
            match parentDef with
            | SubscriptionObject _ -> (fdef :?> SubscriptionFieldDef).OutputTypeDef
            | Object _ -> fdef.TypeDef
            | _ ->
                Debug.Fail "Must be prevented by validation"
                raise (
                    NotSupportedException
                        $"Object definition '%s{parentDef.Name}' is implemented by '%s{parentDef.GetType().FullName}', which is not supported by query planning"
                )
        fieldInfo ResolveValue parentDef returnDef fdef field includer
    | ValueNone ->
        Debug.Fail "Must be prevented by validation"
        raise (MalformedGQLQueryException $"No field '%s{field.Name}' was defined in object definition '%s{parentDef.Name}'")

/// The plan of a field of an abstract type before its selection set is planned, the same instance for every such field
let private noTypeFields = ResolveAbstraction Map.empty

/// The plan of the field selected on a value of an abstract type, for the values of the object type, when that type has the field
let private abstractionInfo (ctx : PlanningContext) (parentDef : OutputDef) (objectDef : ObjectDef) (field : Field) (includer : Includer) =
    tryFindDef ctx.Schema objectDef field
    |> ValueOption.map (fun definition -> fieldInfo noTypeFields parentDef definition.TypeDef definition field includer)

/// <summary>
/// The includer of a selection that neither has nor inherits a <c>@skip</c> or an <c>@include</c>, always the same instance, so
/// that such a selection is recognized by reference.
/// </summary>
let private alwaysIncluded : Includer =
    // A lambda on its own would be compiled into a method, and every use of it would make another instance
    let includer : Includer = fun _ -> Ok true
    includer

/// <summary>
/// The includer of a selection that a literal <c>@skip(if: true)</c> or <c>@include(if: false)</c> excludes, always the same
/// instance, whatever else restricts the selection.
/// </summary>
let private neverIncluded : Includer =
    let includer : Includer = fun _ -> Ok false
    includer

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
            let message = $"Argument 'if' of directive '@%s{directiveName}' must not be null, but variable '$%s{variableName}' is null."
            Error [ CoercionError.Create (Unknown, message, []) ]

/// The arguments of the directive on the field, none when the field does not have it
let private directiveArguments (directiveName : string) (field : Field) =
    field.Directives
    |> List.vtryFind (fun directive -> directive.Name = directiveName)
    |> ValueOption.map _.Arguments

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

/// The plan of the field, wrapped when a directive of the field asks to deliver it apart from its object
let private withDelivery (plan : ExecutionInfo) =
    let field = plan.Ast
    if isStreamedField field then { plan with Kind = ResolveStreamed (plan, getStreamBufferMode field) }
    elif isDeferredField field then { plan with Kind = ResolveDeferred plan }
    elif isLiveField field then { plan with Kind = ResolveLive plan }
    else plan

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

let private isDeferredFragment (field : ExecutionInfo) = field.Kind.IsResolveDeferredFragment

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

/// The identifier of the plan entry of a deferred fragment, which no field can have
let private deferredFragmentIdentifier (fragmentId : int) = $"@defer#%i{fragmentId}"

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

/// Compares the names of a directive and of its variable, and the includer the directive restricts by reference
let private includerKeyComparer =
    { new IEqualityComparer<struct (string * string * Includer)> with
        member _.Equals (x, y) =
            let struct (xDirective, xVariable, xIncluder) = x
            let struct (yDirective, yVariable, yIncluder) = y
            obj.ReferenceEquals (xIncluder, yIncluder)
            && String.Equals (xDirective, yDirective, StringComparison.Ordinal)
            && String.Equals (xVariable, yVariable, StringComparison.Ordinal)
        member _.GetHashCode key =
            let struct (directive, variable, includer) = key
            HashCode.Combine (
                StringComparer.Ordinal.GetHashCode directive,
                StringComparer.Ordinal.GetHashCode variable,
                LanguagePrimitives.PhysicalHash includer
            ) }

/// Compares both parts of a key by reference
let private referencePairComparer<'First, 'Second when 'First : not struct and 'Second : not struct> () =
    { new IEqualityComparer<struct ('First * 'Second)> with
        member _.Equals (x, y) =
            let struct (xFirst, xSecond) = x
            let struct (yFirst, ySecond) = y
            obj.ReferenceEquals (xFirst, yFirst)
            && obj.ReferenceEquals (xSecond, ySecond)
        member _.GetHashCode key =
            let struct (first, second) = key
            HashCode.Combine (LanguagePrimitives.PhysicalHash first, LanguagePrimitives.PhysicalHash second) }

/// Compares a fragment and the conditions that it is spread under, the same comparer for every selection set
let private fragmentSpreadComparer = referencePairComparer<FragmentDefinition, Includer> ()

/// Compares a fragment and the type that it selects on, the same comparer for every selection set
let private fragmentTypeComparer = referencePairComparer<FragmentDefinition, OutputDef> ()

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

/// The object types that the condition holds for, the array itself when it holds for all of them, as it does for most fragments
let private filterObjectDefs (condition : ObjectDef -> bool) (objectDefs : ObjectDef[]) =
    if objectDefs |> Array.forall condition then
        objectDefs
    else
        objectDefs |> Array.filter condition

/// <summary>
/// The state of planning one operation: the fragments of the document by name, the conditions built so far, the plans
/// of the selection sets planned so far, and the merges of the plans of fields selected more than once.
/// </summary>
/// <remarks>
/// <para>
/// A field of an abstract type is planned once for every possible type of its parent, so without reusing the plans of
/// its selection set, nesting such fields multiplies the planning work by the number of possible types at every level:
/// a document of a few hundred characters could take hours to plan.
/// </para>
/// <para>
/// A plan is reused for the same field and return type, which are compared by reference. It does not depend on the conditions
/// of the field: they say whether the field is executed, and nothing under a field that is not executed is.
/// </para>
/// <para>
/// Conditions are compared by reference to find the selections of a field to merge, so each is built once for a variable
/// and the conditions around it.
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
    // These four dictionaries are not sized: only some selections have conditions, are deferred or spread fragments on
    // abstract types, and how many there are is known only by planning
    let includers = Dictionary<struct (string * string * Includer), Includer> (includerKeyComparer)
    let deferConditions = Dictionary<string, Includer> (StringComparer.Ordinal)
    let fragmentIds = Dictionary<FragmentDefinition, int> (HashIdentity.Reference)
    let possibleTypeNames = Dictionary<string, HashSet<string>> (StringComparer.Ordinal)

    /// The names of the object types that the abstract type can be of, listed once for all the fragments on it
    let getPossibleTypeNames (typeName : string) (abstractDef : AbstractDef) =
        match possibleTypeNames.TryGetValue typeName with
        | true, names -> names
        | false, _ ->
            let names = HashSet<string> (ctx.Schema.GetPossibleTypes abstractDef |> Seq.map _.Name, StringComparer.Ordinal)
            possibleTypeNames.Add (typeName, names)
            names

    /// The includer restricted further by a directive, which includes the selection when its condition has the given value
    let restrict (includer : Includer) (directive : Directive) (includedWhen : bool) : Includer =
        match directive.If.Value with
        // What is excluded already stays excluded
        | _ when obj.ReferenceEquals (includer, neverIncluded) -> includer
        | VariableName variableName ->
            let key = struct (directive.Name, variableName, includer)
            match includers.TryGetValue key with
            | true, restricted -> restricted
            | false, _ ->
                let condition = conditionOfVariable directive.Name variableName
                let restricted : Includer =
                    fun variables ->
                        match includer variables with
                        | Ok true -> condition variables |> Result.map (fun value -> value = includedWhen)
                        // What is excluded already stays excluded, so the variable is not looked at: it may be null
                        | excludedOrError -> excludedOrError
                includers.Add (key, restricted)
                restricted
        | literal ->
            match coerceBoolInput (InlineConstant literal) with
            | Ok value when value = includedWhen -> includer
            | Ok _ -> neverIncluded
            | error -> fun _ -> error

    member _.Context = ctx

    /// <summary>
    /// The type that the fields of a fragment are selected on, and the object types that a value the fragment applies to
    /// can be of, when the fragment stands in a selection set of <paramref name="parentDef"/> for <paramref name="objectDefs"/>.
    /// </summary>
    member _.NarrowTypes (typeCondition : string voption, parentDef : OutputDef, objectDefs : ObjectDef[]) =
        match typeCondition with
        | ValueNone -> struct (parentDef, objectDefs)
        | ValueSome typeName ->
            match ctx.Schema.TryFindType typeName with
            | ValueSome (Abstract abstractDef) ->
                let possibleNames = getPossibleTypeNames typeName abstractDef
                struct (abstractDef :?> OutputDef, objectDefs |> filterObjectDefs (fun objectDef -> possibleNames.Contains objectDef.Name))
            // An object type that the value cannot be of leaves no object types, so the fragment selects nothing
            | _ -> struct (parentDef, objectDefs |> filterObjectDefs (fun objectDef -> objectDef.Name = typeName))

    /// The fragment definition with the name
    member _.TryFindFragment (name : string) =
        match fragments.TryGetValue name with
        | true, fragment -> ValueSome fragment
        | false, _ -> ValueNone

    /// <summary>
    /// The id of a fragment that is deferred, the same wherever it is spread, so that an object that holds it more than once,
    /// as several selections of a field spread it, delivers it once.
    /// </summary>
    member _.GetFragmentId (fragment : FragmentDefinition) =
        match fragmentIds.TryGetValue fragment with
        | true, fragmentId -> fragmentId
        | false, _ ->
            let fragmentId = fragmentIds.Count
            fragmentIds.Add (fragment, fragmentId)
            fragmentId

    /// <summary>
    /// The includer of a selection with the directives under the parent includer, the same instance for the same variables
    /// and parent includer, wherever the directives stand.
    /// </summary>
    member _.GetIncluder (directives : Directive list, parentIncluder : Includer) : Includer =
        // Loops instead of folds, which would make closures for every selection, though few have directives
        let mutable includer = parentIncluder
        // @skip is looked at before @include, whichever of them is written first: a selection that @skip excludes is not
        // asked about its @include, whose variable may be null
        for directive in directives do
            if directive.Name = "skip" then
                includer <- restrict includer directive false
        for directive in directives do
            if directive.Name = "include" then
                includer <- restrict includer directive true
        includer

    /// <summary>
    /// The condition that the <c>@defer</c> directive of a fragment is enabled under, the same instance for the same variable.
    /// A literal <c>if</c> was decided by <see cref="isEnabledAtPlanning"/>, so only an <c>if</c> given through a variable is left
    /// for the variables of a request to decide, the same way the execution engine lets them decide for a deferred field.
    /// </summary>
    member _.GetDeferCondition (directive : Directive) : Includer =
        match directive.Arguments |> List.vtryFind (fun argument -> argument.Name = "if") with
        | ValueSome { Value = VariableName name } ->
            match deferConditions.TryGetValue name with
            | true, condition -> condition
            | false, _ ->
                let condition : Includer =
                    fun variables ->
                        match variables.TryGetValue name with
                        | true, (:? bool as enabled) -> Ok enabled
                        | _ -> Ok true
                deferConditions.Add (name, condition)
                condition
        | _ -> alwaysIncluded

    /// The plans of the selection sets of fields, as their execution kinds
    // Not sized: the selection sets that are planned apart are known only by planning
    member val PlannedSelections = Dictionary<struct (Field * OutputDef), ExecutionInfoKind> (referencePairComparer ())

    /// Merges the plans of the fields selected more than once
    member val Merger = PlanMerger budget

/// <summary>
/// The selection set of a field while it is planned, for the object types that its values can be of.
/// </summary>
type private SelectionScope = {
    /// The field that the selection set belongs to.
    Owner : ExecutionInfo
    /// Creates the plan of a field selected on a type for the values of one of the object types, when that type has the field.
    CreateInfo : OutputDef -> ObjectDef -> Field -> Includer -> ExecutionInfo voption
    /// <summary>
    /// The fields of the deferred fragments by object type, for each fragment and the type that it selects on.
    /// </summary>
    /// <remarks>
    /// What a deferred fragment selects does not depend on where it is spread in the selection set, so it is planned once for
    /// an object type. Planning it again for every spread would be exponential in the nesting of fragments that spread
    /// the next ones deferred more than once.
    /// </remarks>
    DeferredFragments : Dictionary<struct (FragmentDefinition * OutputDef), Dictionary<ObjectDef, ExecutionInfo list>>
}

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

/// The fields planned for the object type, none when nothing is selected for it
let private plannedFieldsOf (objectDef : ObjectDef) (typeFields : Dictionary<string, PlannedFields>) =
    match typeFields.TryGetValue objectDef.Name with
    | true, fields -> fields.ToList ()
    | false, _ -> []

let rec private plan (state : PlanState) (info : ExecutionInfo) : ExecutionInfo =
    match info.ReturnDef with
    | Leaf _ -> info
    | SubscriptionObject _
    | Object _
    | Abstract _ -> { info with Kind = planFieldSelection state info }
    | Nullable returnDef -> plan state { info with ParentDef = info.ReturnDef; ReturnDef = downcast returnDef; IsNullable = true }
    | List returnDef ->
        // We dont yet know the indices of our elements so we append a dummy value on
        let inner = plan state { info with ParentDef = info.ReturnDef; ReturnDef = downcast returnDef; IsNullable = false }
        { info with Kind = ResolveCollection inner }
    | returnDef ->
        Debug.Fail "Must be prevented by validation"
        raise (
            NotSupportedException
                $"Field '%s{info.Identifier}' returns the type definition '{returnDef}' implemented by '%s{returnDef.GetType().FullName}', which is not supported by query planning"
        )

/// <summary>
/// The plan of the selection set of a field returning an object or an abstract type, reused for the same field and return
/// type, as documented on <see cref="PlanState"/>.
/// </summary>
and private planFieldSelection (state : PlanState) (info : ExecutionInfo) : ExecutionInfoKind =
    let key = struct (info.Ast, info.ReturnDef)
    match state.PlannedSelections.TryGetValue key with
    | true, kind -> kind
    | false, _ ->
        let kind = planSelectionSet state info info.Ast.SelectionSet
        state.PlannedSelections.Add (key, kind)
        kind

/// <summary>
/// The plan of a selection set of the type that <paramref name="owner"/> returns, an object or an abstract type.
/// </summary>
and private planSelectionSet (state : PlanState) (owner : ExecutionInfo) (selectionSet : Selection list) : ExecutionInfoKind =
    let ctx = state.Context
    let planWith createInfo (objectDefs : ObjectDef[]) =
        let scope = {
            Owner = owner
            CreateInfo = createInfo
            // Not sized: only the deferred fragments of the selection sets are added
            DeferredFragments = Dictionary<_, _> (fragmentTypeComparer)
        }
        planFields state scope owner.ReturnDef objectDefs selectionSet
    match owner.ReturnDef with
    | Abstract abstractDef ->
        ctx.Schema.GetPossibleTypes abstractDef
        |> planWith (abstractionInfo ctx)
        |> Seq.map (fun (KeyValue (typeName, fields)) -> typeName, fields.ToList ())
        |> Map.ofSeq
        |> ResolveAbstraction
    | returnDef ->
        let objectDef : ObjectDef = downcast returnDef
        [| objectDef |]
        |> planWith (fun _ objectDef field includer -> ValueSome (objectInfo ctx objectDef field includer))
        |> plannedFieldsOf objectDef
        |> SelectFields

/// <summary>
/// The fields that a selection set of <paramref name="parentDef"/>, that of a field or of a deferred fragment, selects for the
/// values of each of the object types; a type that it selects nothing for is not there.
/// </summary>
/// <remarks>
/// <para>
/// A fragment that is spread directly is spread once for an object type under the same conditions, as it selects nothing more
/// when it is spread again. Under other conditions it does: the variables of a request may exclude the first spread and
/// include the second.
/// </para>
/// <para>
/// A spread in a deferred fragment does not stand in for one outside of it, nor a deferred spread for a direct one: what is
/// selected directly is delivered with the object, wherever else it is selected.
/// </para>
/// </remarks>
and private planFields
    (state : PlanState)
    (scope : SelectionScope)
    (parentDef : OutputDef)
    (objectDefs : ObjectDef[])
    (selectionSet : Selection list)
    : Dictionary<string, PlannedFields> =
    let typeFields = Dictionary<string, PlannedFields> (objectDefs.Length, StringComparer.Ordinal)
    // Every object type gets the fields that stand in the selection set itself, while a fragment may be for a few types only
    let commonFieldCount = selectionSet |> List.sumBy (fun selection -> if selection.IsField then 1 else 0)
    let fieldsOfType (objectDef : ObjectDef) =
        match typeFields.TryGetValue objectDef.Name with
        | true, fields -> fields
        | false, _ ->
            // The room is reserved before the budget is charged for any field, so the types share what the budget leaves: a document
            // of many fields on an interface of many types would otherwise take memory for each of them before it is rejected
            let reservedCount = min commonFieldCount (state.Merger.Budget.Remaining / max 1 objectDefs.Length)
            let fields = PlannedFields (state.Merger, reservedCount)
            typeFields.Add (objectDef.Name, fields)
            fields
    // Not sized: only the fragment spreads are added
    let spreads = Dictionary<struct (FragmentDefinition * Includer), HashSet<ObjectDef>> (fragmentSpreadComparer)
    /// The object types that the fragment was not spread for under the conditions before
    let visitSpread (fragment : FragmentDefinition) (includer : Includer) (objectDefs : ObjectDef[]) =
        let spread = struct (fragment, includer)
        match spreads.TryGetValue spread with
        | true, visitedDefs -> objectDefs |> Array.filter visitedDefs.Add
        | false, _ ->
            // The first spread is for all of them
            spreads.Add (spread, HashSet<ObjectDef> (objectDefs, HashIdentity.Reference))
            objectDefs

    let rec collect (parentIncluder : Includer) (parentDef : OutputDef) (objectDefs : ObjectDef[]) (selectionSet : Selection list) =
        for selection in selectionSet do
            let includer = state.GetIncluder (selection.Directives, parentIncluder)
            match selection with
            | Field field ->
                for objectDef in objectDefs do
                    match scope.CreateInfo parentDef objectDef field includer with
                    | ValueSome info -> (fieldsOfType objectDef).Merge (plan state info |> withDelivery)
                    | ValueNone -> ()
            | FragmentSpread spread ->
                match state.TryFindFragment spread.Name with
                | ValueSome fragment -> collectFragment includer parentDef objectDefs spread.Directives fragment
                | ValueNone -> ()
            | InlineFragment fragment -> collectFragment includer parentDef objectDefs fragment.Directives fragment

    and collectFragment
        (includer : Includer)
        (parentDef : OutputDef)
        (objectDefs : ObjectDef[])
        (directives : Directive list)
        (fragment : FragmentDefinition)
        =
        // A fragment is counted even if it selects nothing: the number of fragments to read is not bounded by the size of the
        // document, as it doubles with every level of fragments that spread the next one twice under different conditions
        state.Merger.Budget.Take ()
        // The fragment selects for the object types that the fragments around it and its own type condition leave
        let struct (parentDef, objectDefs) = state.NarrowTypes (fragment.TypeCondition, parentDef, objectDefs)
        match deferredFragmentDirective directives with
        | _ when objectDefs.Length = 0 -> ()
        | ValueSome directive ->
            let fragmentId = state.GetFragmentId fragment
            let identifier = deferredFragmentIdentifier fragmentId
            let label = directiveLabel directive
            let enabled = state.GetDeferCondition directive
            let fieldsByType = planDeferredFragment state scope parentDef objectDefs fragment
            for objectDef in objectDefs do
                match fieldsByType[objectDef] with
                | [] -> ()
                // The entry of the fragment stands among the fields of the object under an identifier that no field can have. It
                // has no field definition of its own, so it copies the field that the selection set belongs to
                | fields ->
                    (fieldsOfType objectDef).Merge {
                        scope.Owner with
                            Identifier = identifier
                            Include = includer
                            Kind = ResolveDeferredFragment (label, fragmentId, enabled, fields)
                            IsNullable = false
                    }
        | ValueNone ->
            let objectDefs =
                match fragment.Name with
                | ValueSome _ -> visitSpread fragment includer objectDefs
                | ValueNone -> objectDefs
            if objectDefs.Length > 0 then
                collect includer parentDef objectDefs fragment.SelectionSet
    collect alwaysIncluded parentDef objectDefs selectionSet
    typeFields

/// <summary>
/// The fields that a deferred fragment on <paramref name="parentDef"/> selects for each of the object types, and for those that it
/// was planned for before, as documented on <see cref="SelectionScope"/>.
/// </summary>
and private planDeferredFragment
    (state : PlanState)
    (scope : SelectionScope)
    (parentDef : OutputDef)
    (objectDefs : ObjectDef[])
    (fragment : FragmentDefinition)
    : Dictionary<ObjectDef, ExecutionInfo list> =
    let key = struct (fragment, parentDef)
    let fieldsByType =
        match scope.DeferredFragments.TryGetValue key with
        | true, fieldsByType -> fieldsByType
        | false, _ ->
            let fieldsByType = Dictionary<ObjectDef, ExecutionInfo list> (objectDefs.Length, HashIdentity.Reference)
            scope.DeferredFragments.Add (key, fieldsByType)
            fieldsByType
    match objectDefs |> filterObjectDefs (fun objectDef -> not (fieldsByType.ContainsKey objectDef)) with
    | [||] -> ()
    | newDefs ->
        let typeFields = planFields state scope parentDef newDefs fragment.SelectionSet
        for objectDef in newDefs do
            fieldsByType.Add (objectDef, typeFields |> plannedFieldsOf objectDef)
    fieldsByType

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
        Include = alwaysIncluded
        IsNullable = false }
    let fields =
        match planSelectionSet (PlanState (ctx, PlanBudget maxFields)) rootInfo ctx.Operation.SelectionSet with
        | SelectFields fields -> fields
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
