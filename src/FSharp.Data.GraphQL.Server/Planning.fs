// The MIT License (MIT)
// Copyright (c) 2016 Bazinga Technologies Inc

module FSharp.Data.GraphQL.Planning

open System
open System.Collections.Immutable
open System.Diagnostics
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

let private incl: Includer = fun _ -> Ok true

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
        Include = incl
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
