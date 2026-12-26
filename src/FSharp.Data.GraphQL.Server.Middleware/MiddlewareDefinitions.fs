namespace FSharp.Data.GraphQL.Server.Middleware

open System
open System.Collections.Generic
open System.Collections.Immutable
open FSharp.Data.GraphQL.Shared
open FsToolkit.ErrorHandling

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Ast
open FSharp.Data.GraphQL.Types.Patterns
open FSharp.Data.GraphQL.Types

type internal QueryWeightMiddleware (threshold : float, reportToMetadata : bool) =

    let middleware
        (threshold : float)
        (inputContext : InputExecutionContextProvider)
        (ctx : ExecutionContext)
        (next : ExecutionContext -> AsyncVal<GQLExecutionResult>)
        =
        let measureThreshold (threshold : float) (fields : ExecutionInfo list) =
            let getWeight f =
                if f.ParentDef = upcast ctx.ExecutionPlan.RootDef then
                    0.0
                else
                    match f.Definition.Metadata.TryFind<float>("queryWeight") with
                    | ValueSome w -> w
                    | ValueNone -> 0.0
            // The weights are added field by field in selection order, the weights of every possible type of an
            // abstract field included, and the plan is rejected as soon as the sum exceeds the threshold.
            //
            // A plan shares the plans of the selection sets that are planned the same way, so walking it field by field
            // would visit a shared plan once for every path to it: exponentially often with the nesting of abstract
            // fields. Each plan is therefore measured once, as the weight it adds and the highest the sum gets while
            // adding it, both from the sum before it. A plan without fields has no highest sum: standing for it with
            // minus infinity would add up to NaN with an infinite weight.
            //
            // The sum of the fields of the operation is the sum of the plan, whereas the sum of the fields of a plan below them
            // is relative to the sum before that plan, and a weight can be negative, so a relative sum over the threshold does
            // not make the sum of the plan exceed it. Only the fields of the operation are therefore measured up to the first
            // field that takes the sum over the threshold, as the plan is rejected at that field whatever follows it. The
            // plans below the fields are still measured in full, each once.
            // Not sized: the number of the plans is known only by measuring them
            let measures = Dictionary<ExecutionInfoKind, struct (float * float voption)> (HashIdentity.Reference)
            // A peak that is not a number is over the threshold too, as it is not within it
            let isWithinThreshold = ValueOption.forall (fun peak -> peak <= threshold)
            let emptyMeasure : struct (float * float voption) = struct (0.0, ValueNone)
            // Adds the fields to the sum and the peak of the fields before them, so that the fields of every possible type of an
            // abstract field are measured one type after another, without a list of all of them
            let rec measureFields
                (stopOverThreshold : bool)
                (struct (total, peak) : struct (float * float voption))
                (fields : ExecutionInfo list)
                : struct (float * float voption)
                =
                let mutable total = total
                let mutable peak = peak
                let mutable remaining = fields
                while not remaining.IsEmpty && (not stopOverThreshold || isWithinThreshold peak) do
                    let struct (fieldTotal, fieldPeak) = measureField remaining.Head
                    let reached = total + fieldPeak
                    peak <-
                        match peak with
                        | ValueSome peak -> ValueSome (max peak reached)
                        | ValueNone -> ValueSome reached
                    total <- total + fieldTotal
                    remaining <- remaining.Tail
                struct (total, peak)

            and measureField (field : ExecutionInfo) : struct (float * float) =
                let weight = getWeight field
                match field.Kind with
                // The weight of a list field is checked, but its item is measured from the sum before the field
                | ResolveCollection item ->
                    let struct (total, peak) = measureField item
                    struct (total, max weight peak)
                | kind ->
                    let struct (total, peak) = measureKind kind
                    let highest =
                        match peak with
                        | ValueSome peak -> max weight (weight + peak)
                        | ValueNone -> weight
                    struct (weight + total, highest)

            and measureKind (kind : ExecutionInfoKind) =
                match measures.TryGetValue kind with
                | true, measure -> measure
                | false, _ ->
                    let measure =
                        match kind with
                        | ResolveValue -> emptyMeasure
                        | SelectFields fields
                        | ResolveDeferredFragment (_, _, _, fields) -> measureFields false emptyMeasure fields
                        | ResolveAbstraction typeFields ->
                            (emptyMeasure, typeFields)
                            ||> Map.fold (fun measure _ fields -> measureFields false measure fields)
                        | ResolveCollection item
                        | ResolveDeferred item
                        | ResolveStreamed (item, _)
                        | ResolveLive item ->
                            let struct (total, peak) = measureField item
                            struct (total, ValueSome peak)
                    measures.Add (kind, measure)
                    measure
            // The sum at the first field, in the order of the document, where the sum exceeds the threshold: the weight that
            // a rejected plan reports. It is found by walking down into the first field whose peak exceeds the threshold,
            // and the sums are added exactly as the peak adds them. The sum of floating-point numbers depends on the order
            // in which they are added, so a sum added up from left to right could be no higher than the threshold at every
            // field of a plan whose peak is higher, and the walk would find no field, or one that the peak did not reject.
            //
            // The walk always finds a field: adding is monotonic, so a sum added to the highest of the sums below a field
            // is the highest of the sums added to each of them, and the highest of them is above the threshold when the peak
            // of the field is. `enclose` turns the sum of the fields of the selection set that is walked into the sum of
            // the plan by adding the weights of the fields around the selection set, and the sums of the fields selected
            // before them, from the innermost field out.
            let rec exceedingWeight (enclose : float -> float) (before : float) (fields : ExecutionInfo list) =
                let mutable sum = before
                let mutable remaining = fields
                let mutable exceeding = ValueNone
                while exceeding.IsNone && not remaining.IsEmpty do
                    let field = remaining.Head
                    remaining <- remaining.Tail
                    let struct (total, peak) = measureField field
                    if enclose (sum + peak) <= threshold then
                        sum <- sum + total
                    else
                        exceeding <- ValueSome (exceedingWeightAt enclose sum field)
                match exceeding with
                | ValueSome weight -> weight
                // Every field was passed over, which cannot happen for a plan whose peak exceeds the threshold unless a weight
                // is infinite or NaN, as adding is not monotonic for them: infinities of both signs add up to NaN. The sum
                // of all the fields is the weight that is reported then.
                | ValueNone -> enclose sum
            // The sum at the field, or at the first field below it where the sum exceeds the threshold
            and exceedingWeightAt (enclose : float -> float) (sum : float) (field : ExecutionInfo) =
                let weight = getWeight field
                let current = enclose (sum + weight)
                if not (current <= threshold) then
                    current
                else
                    let below (selected : float) = enclose (sum + (weight + selected))
                    match field.Kind with
                    | ResolveValue -> current
                    // The item of a list field is measured from the sum before the field
                    | ResolveCollection item -> exceedingWeight enclose sum [ item ]
                    | SelectFields fields
                    | ResolveDeferredFragment (_, _, _, fields) -> exceedingWeight below 0.0 fields
                    | ResolveAbstraction typeFields -> exceedingWeight below 0.0 (typeFields.Values |> List.concat)
                    | ResolveDeferred item
                    | ResolveStreamed (item, _)
                    | ResolveLive item -> exceedingWeight below 0.0 [ item ]
            let struct (total, peak) = measureFields true emptyMeasure fields
            if isWithinThreshold peak then
                struct (true, total)
            else
                struct (false, exceedingWeight id 0.0 fields)
        let error (ctx : ExecutionContext) =
            GQLExecutionResult.ErrorAsync (
                ctx.ExecutionPlan.DocumentId,
                "Query complexity exceeds maximum threshold. Please reduce query complexity and try again.",
                ctx.Metadata
            )
        let struct (pass, totalWeight) = measureThreshold threshold ctx.ExecutionPlan.Fields
        let ctx =
            match reportToMetadata with
            | true -> {
                ctx with
                    Metadata = ctx.Metadata.Add("queryWeightThreshold", threshold).Add("queryWeight", totalWeight)
              }
            | false -> ctx
        if pass then next ctx else error ctx

    interface IExecutorMiddleware with
        member _.CompileSchema = ValueNone
        member _.PostCompileSchema = ValueNone
        member _.PlanOperation = ValueNone
        member _.ExecuteOperationAsync = ValueSome (middleware threshold)

/// <summary>
/// The path of a field from the root of an operation, by response names, with the plans walked under it.
/// </summary>
/// <remarks>
/// A path has a single instance, which its parent hands out, so that equal paths are compared in constant time however
/// deep they are.
/// </remarks>
[<Sealed; AllowNullLiteral>]
type internal SelectionPath private (parent : SelectionPath, name : string) =
    let mutable children : Dictionary<string, SelectionPath> = null
    let mutable firstPlan : ExecutionInfoKind voption = ValueNone
    let mutable laterPlans : HashSet<ExecutionInfoKind> = null

    /// The path of the root of an operation, which no field has
    static member Root () = SelectionPath (null, null)

    member _.Parent = parent

    member _.Name = name

    /// The path of the field with the response name under the field of this path, the same instance every time
    member this.Child (name : string) =
        let children =
            match children with
            | null ->
                // Most paths are leaves, so the dictionary is created only for a path that gets a child
                // Not sized: how many children the path gets is not known
                let created = Dictionary<string, SelectionPath> (StringComparer.Ordinal)
                children <- created
                created
            | children -> children
        match children.TryGetValue name with
        | true, child -> child
        | false, _ ->
            let child = SelectionPath (this, name)
            children.Add (name, child)
            child

    /// Whether the plan is walked under this path for the first time
    member _.FirstWalkOf (kind : ExecutionInfoKind) =
        match firstPlan with
        | ValueNone ->
            firstPlan <- ValueSome kind
            true
        | ValueSome first when obj.ReferenceEquals (first, kind) -> false
        | ValueSome _ ->
            // Most paths are walked with a single plan, so the set is created only for a path with a second one
            match laterPlans with
            // Not sized: how many more plans the path is walked with is not known
            | null -> laterPlans <- HashSet<ExecutionInfoKind> (HashIdentity.Reference)
            | _ -> ()
            laterPlans.Add kind

    /// The response names of the fields of the path from the root of the operation
    member this.ToList () : obj list =
        let rec prepend (path : SelectionPath) (names : obj list) =
            match path.Parent with
            | null -> names
            | parent -> prepend parent (box path.Name :: names)
        prepend this []

type internal ObjectListFilterMiddleware<'ObjectType, 'ListType> (reportToMetadata : bool) =

    let compileMiddleware (ctx : SchemaCompileContext) (next : SchemaCompileContext -> unit) =
        let modifyFields (object : ObjectDef<'ObjectType>) (fields : FieldDef<'ObjectType> seq) =
            let args = [ Define.Input ("filter", Nullable ObjectListFilterType) ]
            let fields = fields |> Seq.map _.WithArgs(args) |> Seq.toList
            object.WithFields (fields)
        let typesWithListFields = ctx.TypeMap.GetTypesWithListFields<'ObjectType, 'ListType>()
        if Seq.isEmpty typesWithListFields then
            failwith $"No lists with specified type '{typeof<'ObjectType>}' where found on object of type '{typeof<'ListType>}'."
        let modifiedTypes =
            typesWithListFields
            |> Seq.map (fun (object, fields) -> modifyFields object fields)
            |> Seq.cast<NamedDef>
        ctx.TypeMap.AddTypes (modifiedTypes, overwrite = true)
        next ctx

    let reportMiddleware
        (inputContext : InputExecutionContextProvider)
        (ctx : ExecutionContext)
        (next : ExecutionContext -> AsyncVal<GQLExecutionResult>)
        =
        // The definition of the filter argument of a field of the object type, if the values of the argument are object list
        // filters, as those of the argument that the middleware defines are, and not those of an argument that is named alike
        // and has nothing to do with the middleware. The arguments are those the executor takes, as the definition of a field
        // in a plan may be that of the type before the middleware added the argument to it.
        let tryFindFilterArgument (owner : string) (field : ExecutionInfo) =
            ctx.FieldExecuteMap.GetArgs (owner, field.Definition.Name)
            |> ValueOption.ofObj
            // The fields of a subscription are not in the map: the executor takes their arguments from the definition
            |> ValueOption.defaultValue field.Definition.Args
            |> Array.vtryFind (fun arg -> String.Equals (arg.Name, "filter", StringComparison.Ordinal))
            |> ValueOption.filter (fun arg ->
                match arg.TypeDef :> TypeDef with
                | Nullable (:? InputCustomDefinition<ObjectListFilter>)
                | :? InputCustomDefinition<ObjectListFilter> -> true
                | _ -> false
            )
        // The filter that a list field is filtered with, as the executor takes the value of its filter argument: coerced by the
        // definition of the argument, which does not give a null literal to the type of a nullable argument, and replaced by
        // the default of the argument when the field does not write it or writes a variable that the request omits. A null,
        // of a literal or of a variable, is no filter
        let fieldFilter (filterArgument : InputFieldDef) (field : ExecutionInfo) =
            let value =
                match
                    field.Ast.Arguments
                    |> List.vtryFind (fun argument -> String.Equals (argument.Name, "filter", StringComparison.Ordinal))
                with
                | ValueSome argument ->
                    Execution.argumentValue inputContext ctx.Variables filterArgument argument
                    |> Result.map ValueOption.ofObj
                | ValueNone -> Ok (filterArgument.DefaultValue |> ValueOption.bind ValueOption.ofObj)
            value
            |> Result.map (
                ValueOption.bind (fun filter ->
                    match filter with
                    // The default of a nullable argument is an option or a voption, as the executor holds it
                    | :? (ObjectListFilter option) as filter -> ValueOption.ofOption filter
                    | :? (ObjectListFilter voption) as filter -> filter
                    | _ -> ValueSome (filter :?> ObjectListFilter)
                )
            )
        // The filters of the list fields of the operation by path; the filters of the fields of a list field's items are
        // not collected.
        //
        // A plan shares the plans of the selection sets that are planned the same way, so walking it field by field
        // would walk a shared plan once for every path through the plans to it: exponentially often with the nesting of
        // abstract fields. A shared plan is therefore walked once per path of response names, which the plans sharing it
        // have in common. A path filtered differently under different types of an abstract field keeps its first filter:
        // the walk of a plan skipped under a path repeats an earlier one, so it never holds the first filter of a path,
        // while it could hold a later one.
        // Not sized: only the list fields that are filtered are added
        let filters = Dictionary<SelectionPath, ObjectListFilter> (HashIdentity.Reference)
        // The filters of the fields that an object type holds, the owner of the fields
        let rec collectFilters (parent : SelectionPath) (owner : string) (fields : ExecutionInfo list) =
            let mutable errors = ValueNone
            let mutable remaining = fields
            while errors.IsNone && not remaining.IsEmpty do
                let field = remaining.Head
                remaining <- remaining.Tail
                match collectFieldFilters parent owner field with
                | Error errs -> errors <- ValueSome errs
                | Ok () -> ()
            match errors with
            | ValueSome errs -> Error errs
            | ValueNone -> Ok ()
        // The filters of the fields selected under a field, those of every possible type of an abstract field included
        and collectSelectedFilters (path : SelectionPath) (field : ExecutionInfo) =
            match field.Kind with
            | SelectFields fields ->
                let owner =
                    match field.ReturnDef with
                    | Object objDef -> objDef.Name
                    | _ -> ""
                collectFilters path owner fields
            | ResolveAbstraction typeFields ->
                (Ok (), typeFields)
                ||> Map.fold (fun result typeName fields -> result |> Result.bind (fun () -> collectFilters path typeName fields))
            | _ -> Ok ()

        and collectFieldFilters (parent : SelectionPath) (owner : string) (field : ExecutionInfo) =
            // A deferred fragment is no field of the document: only the other plans have an AST to take a name from
            match field.Kind with
            // A leaf filters nothing. The plan of an abstract type holds it as an abstraction without types
            | ResolveValue -> Ok ()
            | ResolveAbstraction typeFields when typeFields.IsEmpty -> Ok ()
            // A field or a fragment that `@skip` or `@include` excludes filters nothing. The includer is asked before a walk is
            // recorded, as fields that are included differently share a plan
            | _ when field.Include ctx.Variables = Ok false -> Ok ()
            | SelectFields _
            | ResolveAbstraction _ ->
                let path = parent.Child field.Ast.AliasOrName
                if path.FirstWalkOf field.Kind then collectSelectedFilters path field else Ok ()
            | ResolveCollection item ->
                match tryFindFilterArgument owner item with
                | ValueSome filterArgument ->
                    fieldFilter filterArgument item
                    |> Result.map (ValueOption.iter (fun filter -> filters.TryAdd (parent.Child field.Ast.AliasOrName, filter) |> ignore))
                // The list fields without a filter argument that holds object list filters are not filtered
                | ValueNone -> Ok ()
            // The fields of a deferred fragment belong to the object that contains the fragment
            | ResolveDeferredFragment (_, _, _, fragmentFields) ->
                if parent.FirstWalkOf field.Kind then collectFilters parent owner fragmentFields else Ok ()
            // A deferred, streamed or live field wraps the plan of the field
            | ResolveDeferred plan
            | ResolveStreamed (plan, _)
            | ResolveLive plan -> collectFieldFilters parent owner plan

        let filtersByPath () =
            let builder = ImmutableDictionary.CreateBuilder<obj list, ObjectListFilter> ()
            for KeyValue (path, filter) in filters do
                builder.Add (path.ToList (), filter)
            builder.ToImmutable ()
        let ctxResult = result {
            do! collectFilters (SelectionPath.Root ()) ctx.ExecutionPlan.RootDef.Name ctx.ExecutionPlan.Fields

            match reportToMetadata with
            | true -> return { ctx with Metadata = ctx.Metadata.Add ("filters", filtersByPath ()) }
            | false -> return ctx
        }
        match ctxResult with
        | Ok ctx -> next ctx
        | Error errs -> asyncVal {
            return GQLExecutionResult.RequestError (ctx.ExecutionPlan.DocumentId, (errs |> List.map GQLProblemDetails.OfError), ctx.Metadata)
          }
    interface IExecutorMiddleware with
        member _.CompileSchema = ValueSome compileMiddleware
        member _.PostCompileSchema = ValueNone
        member _.PlanOperation = ValueNone
        member _.ExecuteOperationAsync = ValueSome reportMiddleware

/// A function that resolves an identity name for a schema object, based on a object definition of it.
type IdentityNameResolver = ObjectDef -> string

type internal LiveQueryMiddleware (identityNameResolver : IdentityNameResolver) =

    let middleware (ctx : SchemaCompileContext) (next : SchemaCompileContext -> unit) =
        let identity (identityName : string) (x : obj) = x.GetType().GetProperty(identityName).GetValue(x)
        let project (fieldName : string) (x : obj) = x.GetType().GetProperty(fieldName).GetValue(x)
        let makeSubscription id typeName fieldName : LiveFieldSubscription = {
            Filter = (fun x y -> identity id x = identity id y)
            Project = project fieldName
            TypeName = typeName
            FieldName = fieldName
        }
        let getObjDefs (def : FieldDef) =
            let rec helper (acc : ObjectDef list) (def : TypeDef) =
                match def with
                | Object objdef ->
                    if not (acc |> List.exists (fun x -> x.Name = objdef.Name)) then
                        helper (objdef :: acc) objdef
                    else
                        acc
                | Nullable innerdef -> helper acc innerdef
                | List innerdef -> helper acc innerdef
                | Union udef -> (udef.Options |> List.ofArray) @ acc
                | _ -> []
            helper [] def.TypeDef
        ctx.Schema.Query.Fields
        |> Map.toSeq
        |> Seq.collect (snd >> getObjDefs)
        |> Seq.map (fun objdef -> identityNameResolver objdef, objdef)
        |> Seq.filter (fun (id, objdef) -> not (isNull (objdef.Type.GetProperty (id))))
        |> Seq.collect (fun (id, objdef) ->
            objdef.Fields
            |> Map.toSeq
            |> Seq.map (
                snd
                >> (fun fdef -> makeSubscription id objdef.Name fdef.Name)
            ))
        |> Seq.iter (fun x ->
            if not (ctx.Schema.LiveFieldSubscriptionProvider.IsRegistered x.TypeName x.FieldName) then
                ctx.Schema.LiveFieldSubscriptionProvider.Register x)
        next ctx

    interface IExecutorMiddleware with
        member _.CompileSchema = ValueSome middleware
        member _.PostCompileSchema = ValueNone
        member _.PlanOperation = ValueNone
        member _.ExecuteOperationAsync = ValueNone
