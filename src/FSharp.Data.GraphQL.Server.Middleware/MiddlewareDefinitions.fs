namespace FSharp.Data.GraphQL.Server.Middleware

open System
open System.Collections.Generic
open System.Collections.Immutable
open System.Reflection
open System.Text.Json.Serialization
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
                match f.Kind with
                // A deferred fragment is no field, and the fields that it delivers have weights of their own
                | ResolveDeferredFragment _ -> 0.0
                | _ when f.ParentDef = upcast ctx.ExecutionPlan.RootDef -> 0.0
                | _ ->
                    f.Definition.Metadata.TryFind<float>("queryWeight")
                    |> ValueOption.defaultValue 0.0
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
                Include ctx.ExecutionPlan.DocumentId,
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
        let rec collectArgs (path : obj list) (acc : KeyValuePair<obj list, ObjectListFilter> list) (fields : ExecutionInfo list) =
            let fieldArgs currentPath field =
                let filterResults =
                    field.Ast.Arguments
                    |> Seq.map (fun x ->
                        match x.Name, x.Value with
                        | "filter", (VariableName variableName) ->
                            match ctx.Variables.TryGetValue variableName with
                            // The variable is null, which gives no filter, as the null of a literal does
                            | true, null -> Ok ValueNone
                            | true, filter -> Ok (ValueSome (filter :?> ObjectListFilter))
                            // The request omits the variable, so it gives no filter
                            | false, _ -> Ok ValueNone
                        | "filter", inlineConstant ->
                            ObjectListFilterType.CoerceInput inputContext (InlineConstant inlineConstant) ctx.Variables
                            |> Result.map ValueOption.ofObj
                        | _ -> Ok ValueNone
                    )
                    |> Seq.toList
                match filterResults |> splitSeqErrorsList with
                | Error errs -> Error errs
                | Ok filters ->
                    filters
                    |> Seq.vchoose id
                    |> Seq.map (fun x -> KeyValuePair (currentPath |> List.rev, x))
                    |> Seq.toList
                    |> Ok
            match fields with
            | [] -> Ok acc
            | x :: xs ->
                let currentPath = box x.Ast.AliasOrName :: path
                let accResult =
                    match x.Kind with
                    | SelectFields fields -> collectArgs currentPath acc fields
                    | ResolveCollection field -> fieldArgs currentPath field
                    | ResolveAbstraction typeFields ->
                        let fields = typeFields |> Map.toList |> List.collect (fun (_, v) -> v)
                        collectArgs currentPath acc fields
                    | _ -> Ok acc
                match accResult with
                | Error errs -> Error errs
                | Ok acc -> collectArgs path acc xs
        let ctxResult = result {
            let! args = collectArgs [] [] ctx.ExecutionPlan.Fields

            match reportToMetadata with
            | true ->
                let filters = ImmutableDictionary.CreateRange args
                return { ctx with Metadata = ctx.Metadata.Add ("filters", filters) }
            | false -> return ctx
        }
        match ctxResult with
        | Ok ctx -> next ctx
        | Error errs -> asyncVal {
            return GQLExecutionResult.RequestError (Include ctx.ExecutionPlan.DocumentId, (errs |> List.map GQLProblemDetails.OfError), ctx.Metadata)
          }
    interface IExecutorMiddleware with
        member _.CompileSchema = ValueSome compileMiddleware
        member _.PostCompileSchema = ValueNone
        member _.PlanOperation = ValueNone
        member _.ExecuteOperationAsync = ValueSome reportMiddleware

/// A function that resolves an identity name for a schema object, based on a object definition of it.
type IdentityNameResolver = ObjectDef -> string

type internal LiveQueryMiddleware (identityNameResolver : IdentityNameResolver) =

    // The property with the very name of the field comes first. A field is usually named in camel case after the property that
    // holds its value, such as isMoon after IsMoon, so without such a property the case of the letters is ignored
    let tryFindProperty (objectType : Type) (fieldName : string) =
        // An indexer takes an argument, so it holds the value of no field. GetProperty would throw for overloaded ones
        let properties =
            objectType.GetProperties ()
            |> Seq.where (fun property -> property.GetIndexParameters().Length = 0)

        let tryFind (comparison : StringComparison) =
            properties
            |> Seq.vtryFind (fun property -> property.Name.Equals (fieldName, comparison))

        tryFind StringComparison.Ordinal
        |> ValueOption.orElseWith (fun () -> tryFind StringComparison.OrdinalIgnoreCase)

    // The property of the type of the schema is found once. A published object can be of another type, such as a DTO,
    // whose property is then found by its own type
    let readProperty (objdef : ObjectDef) (fieldName : string) (propertyName : string) : obj -> obj =
        let declared = tryFindProperty objdef.Type propertyName

        fun source ->
            let property =
                match declared with
                | ValueSome property when objdef.Type.IsInstanceOfType source -> ValueSome property
                | _ -> tryFindProperty (source.GetType ()) propertyName

            match property with
            | ValueSome property -> property.GetValue source
            | ValueNone ->
                // Such as a field that computes its value: only a subscription of one's own can tell it from the object
                raise (
                    MissingMemberException (
                        $"The type '%s{(source.GetType ()).FullName}' has no property for the live field '%s{objdef.Name}.%s{fieldName}', register a subscription for the field with its own projection"
                    )
                )

    let makeSubscription (identityName : string) (objdef : ObjectDef) (fieldName : string) : LiveFieldSubscription =
        let identity = readProperty objdef fieldName identityName

        {
            Filter = (fun x y -> identity x = identity y)
            Project = readProperty objdef fieldName fieldName
            TypeName = objdef.Name
            FieldName = fieldName
        }

    let middleware (ctx : SchemaCompileContext) (next : SchemaCompileContext -> unit) =
        // The middlewares that follow can add types, so the types are looked at once all of them have run
        next ctx

        let provider = ctx.Schema.LiveFieldSubscriptionProvider

        for objdef in ctx.TypeMap.OfType<ObjectDef> () do
            let identityName = identityNameResolver objdef

            // The identity is looked for as it is read, so a type whose property is id is registered for Id too
            if (tryFindProperty objdef.Type identityName).IsSome then
                for fieldName in objdef.Fields.Keys do
                    if not (provider.IsRegistered objdef.Name fieldName) then
                        provider.Register (makeSubscription identityName objdef fieldName)

    interface IExecutorMiddleware with
        member _.CompileSchema = ValueSome middleware
        member _.PostCompileSchema = ValueNone
        member _.PlanOperation = ValueNone
        member _.ExecuteOperationAsync = ValueNone
