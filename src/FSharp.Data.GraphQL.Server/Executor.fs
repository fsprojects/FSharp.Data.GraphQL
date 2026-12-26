namespace FSharp.Data.GraphQL

open System
open System.Collections.Concurrent
open System.Collections.Immutable
open System.Runtime.InteropServices
open System.Text.Json
open FsToolkit.ErrorHandling

open FSharp.Data.GraphQL.Types
open FSharp.Data.GraphQL.Execution
open FSharp.Data.GraphQL.Ast
open FSharp.Data.GraphQL.Validation
open FSharp.Data.GraphQL.Validation.Ast
open FSharp.Data.GraphQL.Parser
open FSharp.Data.GraphQL.Planning

/// A function signature that represents middleware for the schema compile phase.
/// It takes two arguments: A schema compile context, containing all the data used for the
/// compilation phase, and another function that can be called to pass
/// the execution for the next middleware.
type SchemaCompileMiddleware =
    SchemaCompileContext -> (SchemaCompileContext -> unit) -> unit

/// A function signature that represents a middleware for the post-schema compilation phase.
type SchemaPostCompileMiddleware =
    ISchema -> (ISchema -> unit) -> unit

/// A function signature that represents a middleware for operation planning phase.
/// I takes two arguments: A planning context, containing all the data used for the
/// planning phase, and another function that can be called to pass
/// the execution for the next middleware.
type OperationPlanningMiddleware =
    PlanningContext -> (PlanningContext -> ExecutionPlan) -> ExecutionPlan

/// A function signature that represents a middleware for query execution phase.
/// I takes two arguments: An execution context, containing all the data used for the
/// execution phase, and another function that can be called to pass
/// the execution for the next middleware.
type OperationExecutionMiddleware =
    InputExecutionContextProvider -> ExecutionContext -> (ExecutionContext -> AsyncVal<GQLExecutionResult>) -> AsyncVal<GQLExecutionResult>

/// An interface to implement Executor middlewares.
/// A middleware can have one to three sub-middlewares, one for each phase of the query execution.
type IExecutorMiddleware =
    /// Defines the sub-middleware that intercepts the schema compile process of the Executor.
    abstract CompileSchema : SchemaCompileMiddleware voption
    /// Defines the sub-middleware that executes after the schema compilation phase of the Executor is complete.
    abstract PostCompileSchema : SchemaPostCompileMiddleware voption
    /// Defines the sub-middleware that intercepts the operation planning phase of the Executor.
    abstract PlanOperation : OperationPlanningMiddleware voption
    /// Defines the sub-middleware that intercepts the operation execution phase of the Executor.
    abstract ExecuteOperationAsync : OperationExecutionMiddleware voption

/// A simple, concrete implementation for the IExecutorMiddleware interface.
type ExecutorMiddleware([<Struct>] ?compile, [<Struct>] ?postCompile, [<Struct>] ?plan, [<Struct>] ?execute) =
    interface IExecutorMiddleware with
        member _.CompileSchema = compile
        member _.PostCompileSchema = postCompile
        member _.PlanOperation = plan
        member _.ExecuteOperationAsync = execute

/// <summary>
/// The standard schema executor.
/// It compiles the schema and offers an interface for planning and executing queries.
/// The execution process can be customized through usage of middlewares.
/// </summary>
type Executor<'Root>
    /// <param name="schema">The schema to compile, and to plan and execute operations on.</param>
    /// <param name="middlewares">
    /// The middlewares that customize the compilation of the schema, and the planning and the execution of operations.
    /// </param>
    /// <param name="validationCache">An optional pre-existing validation cache. If not supplied, one is created and used internally.</param>
    /// <param name="maxValidationErrors">
    /// The number of errors that the validation of a document reports. Validation stops once it has found more errors than that,
    /// and reports the first ones followed by an error saying that it was aborted. It must be positive.
    /// If not supplied, it is <see cref="DocumentLimitsDefaults.MaxValidationErrors"/>.
    /// </param>
    /// <param name="maxPlannedFields">
    /// The number of fields that planning an operation may put into selection sets, which is also the number that merging the
    /// deferred fragments that the variables of a request disable may put into them again when the operation is executed.
    /// It must be positive. If not supplied, it is <see cref="DocumentLimitsDefaults.MaxPlannedFields"/>.
    /// </param>
    (
        schema : ISchema<'Root>,
        middlewares : IExecutorMiddleware seq,
        [<Optional>] validationCache : IValidationResultCache voption,
        [<Optional>] maxValidationErrors : int voption,
        [<Optional>] maxPlannedFields : int voption
    ) =
    let maxValidationErrors = maxValidationErrors |> ValueOption.defaultValue DocumentLimitsDefaults.MaxValidationErrors

    do
        // With a limit of zero, validation would report no error but the one that says that it was aborted, and with a negative
        // one it would fail to cut the errors down to the limit
        if maxValidationErrors <= 0 then
            raise (
                ArgumentOutOfRangeException (
                    nameof maxValidationErrors,
                    maxValidationErrors,
                    "The number of errors that the validation of a document reports must be positive."
                )
            )

    // Planning with the limit of this executor: the plan keeps it, so that merging the deferred fragments of the plan at
    // execution is allowed as many fields as planning was
    let planWithinLimit =
        match maxPlannedFields with
        | ValueSome maxFields when maxFields <= 0 ->
            raise (
                ArgumentOutOfRangeException (
                    nameof maxPlannedFields,
                    maxFields,
                    "The number of fields that planning an operation may put into selection sets must be positive."
                )
            )
        | ValueSome maxFields -> planOperationWithin maxFields
        | ValueNone -> planOperation

    // Created once the limit is accepted: the default cache starts a timer, which an executor that is rejected would leave running
    let validationCache = validationCache |> ValueOption.defaultWith (fun () -> upcast MemoryValidationResultCache())

    let fieldExecuteMap = FieldExecuteMap(compileField)

    // FIXME: for some reason, static do or do invocation in module doesn't work
    // for this reason we're compiling executors as part of identifier evaluation
    let __done =
        // We don't need to know possible types at this point
        fieldExecuteMap.SetExecute(SchemaMetaFieldDef)
        fieldExecuteMap.SetExecute(TypeMetaFieldDef)
        fieldExecuteMap.SetExecute(TypeNameMetaFieldDef)

    let middlewaresList = Seq.toList middlewares

    let rec runMiddlewares (phaseSel : IExecutorMiddleware -> ('ctx -> ('ctx -> 'res) -> 'res) voption)
                           (initialCtx : 'ctx)
                           (onComplete : 'ctx -> 'res)
                           : 'res =
        let rec go ctx (middlewares: IExecutorMiddleware list) =
            match middlewares with
            | [] -> onComplete ctx
            | m :: ms ->
                match (phaseSel m) with
                | ValueSome f -> f ctx (fun ctx' -> go ctx' ms)
                | ValueNone -> go ctx ms
        go initialCtx middlewaresList

    do
        let getInputContext = Unchecked.defaultof<InputExecutionContextProvider>
        let compileCtx = { Schema = schema; TypeMap = schema.TypeMap; FieldExecuteMap = fieldExecuteMap; GetInputContext = getInputContext }
        runMiddlewares _.CompileSchema compileCtx compileSchema
        runMiddlewares _.PostCompileSchema (upcast schema) ignore
        match Validation.Types.validateTypeMap schema.TypeMap with
        | Success -> ()
        | ValidationError errors -> raise (GQLMessageException (String.Join("\n", errors)))

    // Validation depends on the literals that the types declare, but the introspection does not tell them. Without them in the
    // key of a validation result, executors that share a cache could take the results of each other's schemas
    let acceptedLiteralsId =
        let mutable hashCode = HashCode ()
        for KeyValue (name, namedDef) in schema.TypeMap.Entries do
            match namedDef with
            | :? ScalarDef as scalar ->
                hashCode.Add name
                hashCode.Add scalar.AcceptedLiterals
            | :? InputCustomDef as customInput ->
                hashCode.Add name
                hashCode.Add customInput.AcceptedLiterals
            | _ -> ()
        hashCode.ToHashCode ()

    let eval (executionPlan: ExecutionPlan, data: 'Root voption, variables: ImmutableDictionary<string, JsonElement>, getInputContext : InputExecutionContextProvider): Async<GQLExecutionResult> =
        let documentId = executionPlan.DocumentId
        let prepareOutput res =
            match res.Content with
            | RequestError errs -> GQLExecutionResult.Error (documentId, errs, res.Metadata)
            | Direct (data, errors) -> GQLExecutionResult.Direct (documentId, data |> ValueOption.toObj, errors, res.Metadata)
            | Deferred (data, errors, deferred) -> GQLExecutionResult.Deferred (documentId, data, errors, deferred, res.Metadata)
            | Stream (stream) -> GQLExecutionResult.Stream (documentId, stream, res.Metadata)
        async {
            try
                let errors = ConcurrentDictionary<ResolveFieldContext, ConcurrentBag<IGQLError>>()
                let root = data |> ValueOption.map box |> ValueOption.toObj
                match coerceVariables executionPlan.Variables getInputContext variables with
                | Error errs -> return prepareOutput (GQLExecutionResult.Error (documentId, errs, executionPlan.Metadata))
                | Ok variables ->
                    let executionCtx =
                        { Schema = schema
                          RootValue = root
                          ExecutionPlan = executionPlan
                          GetInputContext = getInputContext
                          Variables = variables
                          Errors = errors
                          FieldExecuteMap = fieldExecuteMap
                          Metadata = executionPlan.Metadata }
                    let executorMiddlewareFunc = fun (executorMiddleware : IExecutorMiddleware) ->
                            executorMiddleware.ExecuteOperationAsync |> ValueOption.map (fun middleware -> middleware(getInputContext))
                    let! res = runMiddlewares executorMiddlewareFunc executionCtx executeOperation |> AsyncVal.toAsync
                    return prepareOutput res
            with
            | :? GQLMessageException as ex -> return prepareOutput(GQLExecutionResult.Error (documentId, ex, executionPlan.Metadata))
            | ex -> return prepareOutput (GQLExecutionResult.ErrorFromException(documentId, ex, executionPlan.Metadata))
        }

    let execute (executionPlan: ExecutionPlan, data: 'Root voption, variables: ImmutableDictionary<string, JsonElement> voption, getInputContext : InputExecutionContextProvider) =
        let variables = defaultValueArg variables ImmutableDictionary.Empty
        eval (executionPlan, data, variables, getInputContext)

    let createExecutionPlan (ast: Document, operationName: string voption, meta : Metadata) =
        let documentId = ast.GetHashCode()
        result {
            match findOperation ast operationName with
            | ValueSome operation ->
                let! rootDef =
                    match operation.OperationType with
                    | Query -> Ok schema.Query
                    | Mutation ->
                        match schema.Mutation with
                        | ValueSome m -> Ok m
                        | ValueNone -> Error <| [ GQLProblemDetails.CreateWithKind (
                            "Operation to be executed is of type mutation, but no mutation root object was defined in current schema",
                            ErrorKind.Validation
                        )]
                    | Subscription ->
                        match schema.Subscription with
                        | ValueSome s -> Ok <| upcast s
                        | ValueNone -> Error <| [ GQLProblemDetails.CreateWithKind (
                            "Operation to be executed is of type subscription, but no subscription root object was defined in the current schema",
                            ErrorKind.Validation
                        )]
                do!
                    // The result of validation depends on the number of errors that it reports, so executors that have
                    // different limits do not get the results of each other from a cache that they share
                    let schemaId = HashCode.Combine (schema.Introspected.GetHashCode (), acceptedLiteralsId, maxValidationErrors)
                    let key = { DocumentId = documentId; SchemaId = schemaId }
                    let producer = fun () -> Validation.Ast.validateDocumentAgainstSchemaWithMaxErrors maxValidationErrors schema ast
                    validationCache.GetOrAdd producer key
                let planningCtx =
                    { Schema = schema
                      RootDef = rootDef
                      Document = ast
                      Metadata = meta
                      Operation = operation
                      DocumentId = documentId }
                try
                    return runMiddlewares _.PlanOperation planningCtx planWithinLimit
                with (:? PlanTooLargeException | :? PlanMergeException) as ex ->
                    return! Error <| [ GQLProblemDetails.CreateWithKind (ex.Message, ErrorKind.Validation) ]
            | ValueNone -> return! Error <| [ GQLProblemDetails.CreateWithKind (
                "No operation with specified name has been found for provided document",
                ErrorKind.Validation
            )]
        }
        |> Result.mapError (fun errs -> struct (documentId, errs))

    /// <summary>
    /// Creates an executor that reports <see cref="DocumentLimitsDefaults.MaxValidationErrors"/> validation errors of a
    /// document.
    /// </summary>
    /// <remarks>
    /// Code that was compiled before the number of errors could be chosen calls this constructor, so it stays.
    /// </remarks>
    /// <param name="schema">The schema to compile, and to plan and execute operations on.</param>
    /// <param name="middlewares">
    /// The middlewares that customize the compilation of the schema, and the planning and the execution of operations.
    /// </param>
    /// <param name="validationCache">The validation cache to use, if there is one already; otherwise one is created.</param>
    new (schema : ISchema<'Root>, middlewares : IExecutorMiddleware seq, validationCache : IValidationResultCache voption) =
        Executor<'Root> (schema, middlewares, validationCache, ValueNone)

    /// <summary>
    /// Creates an executor whose planning puts no more than <see cref="DocumentLimitsDefaults.MaxPlannedFields"/> fields into
    /// selection sets.
    /// </summary>
    /// <remarks>
    /// Code that was compiled before the number of planned fields could be chosen calls this constructor, so it stays.
    /// </remarks>
    /// <param name="schema">The schema to compile, and to plan and execute operations on.</param>
    /// <param name="middlewares">
    /// The middlewares that customize the compilation of the schema, and the planning and the execution of operations.
    /// </param>
    /// <param name="validationCache">The validation cache to use, if there is one already; otherwise one is created.</param>
    /// <param name="maxValidationErrors">
    /// The number of errors that the validation of a document reports, which must be positive if it is supplied.
    /// </param>
    new (
        schema : ISchema<'Root>,
        middlewares : IExecutorMiddleware seq,
        validationCache : IValidationResultCache voption,
        maxValidationErrors : int voption
    ) =
        Executor<'Root> (schema, middlewares, validationCache, maxValidationErrors, ValueNone)

    new(schema) =
        Executor(schema, middlewares = Seq.empty)

    /// <summary>
    /// Asynchronously executes a provided execution plan. In case of repetitive queries, execution plan may be preprocessed
    /// and cached using `documentId` as an identifier.
    /// Returned value is a readonly dictionary consisting of following top level entries:
    /// 'documentId' (unique identifier of current document's AST, it can be used as a key/identifier of ExecutionPlan as well),
    /// 'data' (GraphQL response matching the structure provided in GraphQL query string), and
    /// 'errors' (optional, contains a list of errors that occurred while executing a GraphQL operation).
    /// </summary>
    /// <param name="executionPlan">Execution plan for the operation.</param>
    /// <param name="getInputContext">Gets input context provider for the operation.</param>
    /// <param name="data">Optional object provided as a root to all top level field resolvers</param>
    /// <param name="variables">Map of all variable values provided by the client request.</param>
    member _.AsyncExecute(executionPlan: ExecutionPlan, getInputContext : InputExecutionContextProvider, [<Struct>] ?data: 'Root, [<Struct>] ?variables: ImmutableDictionary<string, JsonElement>): Async<GQLExecutionResult> =
        execute (executionPlan, data, variables, getInputContext)

    /// <summary>
    /// Asynchronously executes parsed GraphQL query AST. Returned value is a readonly dictionary consisting of following top level entries:
    /// 'documentId' (unique identifier of current document's AST, it can be used as a key/identifier of ExecutionPlan as well),
    /// 'data' (GraphQL response matching the structure provided in GraphQL query string), and
    /// 'errors' (optional, contains a list of errors that occurred while executing a GraphQL operation).
    /// </summary>
    /// <param name="ast">Parsed GraphQL query string.</param>
    /// <param name="getInputContext">Gets input context for the operation.</param>
    /// <param name="data">Optional object provided as a root to all top level field resolvers</param>
    /// <param name="variables">Map of all variable values provided by the client request.</param>
    /// <param name="operationName">In case when document consists of many operations, this field describes which of them to execute.</param>
    /// <param name="meta">A plain dictionary of metadata that can be used through execution customizations.</param>
    member _.AsyncExecute(ast: Document, getInputContext : InputExecutionContextProvider, [<Struct>] ?data: 'Root, [<Struct>] ?variables: ImmutableDictionary<string, JsonElement>, [<Struct>] ?operationName: string, [<Struct>] ?meta : Metadata): Async<GQLExecutionResult> =
        let meta = defaultValueArg meta Metadata.Empty
        match createExecutionPlan (ast, operationName, meta) with
        | Ok executionPlan -> execute (executionPlan, data, variables, getInputContext)
        | Error (documentId, errors) -> async.Return <| GQLExecutionResult.Invalid(documentId, errors, meta)

    /// <summary>
    /// Asynchronously executes unparsed GraphQL query AST. Returned value is a readonly dictionary consisting of following top level entries:
    /// 'documentId' (unique identifier of current document's AST, it can be used as a key/identifier of ExecutionPlan as well),
    /// 'data' (GraphQL response matching the structure provided in GraphQL query string), and
    /// 'errors' (optional, contains a list of errors that occurred while executing a GraphQL operation).
    /// </summary>
    /// <param name="queryOrMutation">GraphQL query string.</param>
    /// <param name="getInputContext">Gets input context for the operation.</param>
    /// <param name="data">Optional object provided as a root to all top level field resolvers</param>
    /// <param name="variables">Map of all variable values provided by the client request.</param>
    /// <param name="operationName">In case when document consists of many operations, this field describes which of them to execute.</param>
    /// <param name="meta">A plain dictionary of metadata that can be used through execution customizations.</param>
    member _.AsyncExecute(queryOrMutation: string, getInputContext : InputExecutionContextProvider, [<Struct>] ?data: 'Root, [<Struct>] ?variables: ImmutableDictionary<string, JsonElement>, [<Struct>] ?operationName: string, [<Struct>] ?meta : Metadata): Async<GQLExecutionResult> =
        let meta = defaultValueArg meta Metadata.Empty
        let ast = parse queryOrMutation
        match createExecutionPlan (ast, operationName, meta) with
        | Ok executionPlan -> execute (executionPlan, data, variables, getInputContext)
        | Error (documentId, errors) -> async.Return <| GQLExecutionResult.Invalid(documentId, errors, meta)

    /// Creates an execution plan for provided GraphQL document AST without
    /// executing it. This is useful in cases when you have the same query executed
    /// multiple times with different parameters. In that case, query can be used
    /// to construct execution plan, which then is cached (using DocumentId as a key) and reused when needed.
    /// <param name="ast">The parsed GraphQL query string.</param>
    /// <param name="operationName">The name of the operation that should be executed on the parsed document.</param>
    /// <param name="meta">A plain dictionary of metadata that can be used through execution plan customizations.</param>
    member _.CreateExecutionPlan(ast: Document, [<Struct>] ?operationName: string, [<Struct>] ?meta : Metadata) =
        let meta = defaultValueArg meta Metadata.Empty
        createExecutionPlan (ast, operationName, meta)

    /// Creates an execution plan for provided GraphQL query string without
    /// executing it. This is useful in cases when you have the same query executed
    /// multiple times with different parameters. In that case, query can be used
    /// to construct execution plan, which then is cached (using DocumentId as a key) and reused when needed.
    /// <param name="queryOrMutation">The GraphQL query string.</param>
    /// <param name="operationName">The name of the operation that should be executed on the parsed document.</param>
    /// <param name="meta">A plain dictionary of metadata that can be used through execution plan customizations.</param>
    member _.CreateExecutionPlan(queryOrMutation: string, [<Struct>] ?operationName: string, [<Struct>] ?meta : Metadata) =
        let meta = defaultValueArg meta Metadata.Empty
        let ast = parse queryOrMutation
        createExecutionPlan (ast, operationName, meta)
