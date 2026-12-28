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
                if f.ParentDef = upcast ctx.ExecutionPlan.RootDef then
                    0.0
                else
                    match f.Definition.Metadata.TryFind<float>("queryWeight") with
                    | ValueSome w -> w
                    | ValueNone -> 0.0
            // let rec getFields = function
            //     | ResolveValue -> []
            //     | SelectFields fields -> fields
            //     | ResolveCollection field -> [ field ]
            //     | ResolveAbstraction typeFields -> typeFields |> Map.toList |> List.collect snd
            //     | ResolveDeferred info -> getFields info.Kind
            //     | ResolveStreamed (info, _) -> getFields info.Kind
            //     | ResolveLive info -> getFields info.Kind
            let rec checkThreshold acc fields =
                match fields with
                | [] -> (true, acc)
                | x :: xs ->
                    let current = acc + (getWeight x)
                    if current > threshold then
                        (false, current)
                    else
                        match x.Kind with
                        | ResolveValue -> checkThreshold current xs
                        | SelectFields fields ->
                            let (pass, current) = checkThreshold current fields
                            if pass then checkThreshold current xs else (false, current)
                        | ResolveCollection field ->
                            let (pass, current) = checkThreshold acc [ field ]
                            if pass then checkThreshold current xs else (false, current)
                        | ResolveAbstraction typeFields ->
                            let fields = typeFields |> Map.toList |> List.collect (fun (_, v) -> v)
                            let (pass, current) = checkThreshold current fields
                            if pass then checkThreshold current xs else (false, current)
                        | ResolveDeferred info -> checkThreshold current (info :: xs)
                        | ResolveStreamed (info, _) -> checkThreshold current (info :: xs)
                        | ResolveLive info -> checkThreshold current (info :: xs)
                        | ResolveDeferredFragment (_, _, _, fields) -> checkThreshold current [ yield! fields; yield! xs ]
            checkThreshold 0.0 fields
        let error (ctx : ExecutionContext) =
            GQLExecutionResult.ErrorAsync (
                Include ctx.ExecutionPlan.DocumentId,
                "Query complexity exceeds maximum threshold. Please reduce query complexity and try again.",
                ctx.Metadata
            )
        let (pass, totalWeight) = measureThreshold threshold ctx.ExecutionPlan.Fields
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
