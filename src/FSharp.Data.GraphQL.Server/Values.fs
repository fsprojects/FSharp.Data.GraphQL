// The MIT License (MIT)
// Copyright (c) 2016 Bazinga Technologies Inc

[<AutoOpen>]
module internal FSharp.Data.GraphQL.Values

open System
open System.Collections.Generic
open System.Collections.Immutable
open System.Diagnostics
open System.Linq
open System.Reflection
open System.Text.Json
open FsToolkit.ErrorHandling

open FSharp.Data.GraphQL.Ast
open FSharp.Data.GraphQL.Types
open FSharp.Data.GraphQL.Types.Patterns
open FSharp.Data.GraphQL.Validation

let private wrapOptionalNone (outputType : Type) (inputType : Type) =
    if inputType.Name <> outputType.Name then
        if ReflectionHelper.isValueOptionType outputType then
            let _, valueNone, _ = ReflectionHelper.vOptionOfType outputType.GenericTypeArguments[0]
            valueNone
        elif outputType.IsValueType then
            Activator.CreateInstance (outputType)
        else
            null
    else
        null

let normalizeOptional (outputType : Type) value =
    match value with
    | null -> wrapOptionalNone outputType typeof<obj>
    | value ->
        let inputType = value.GetType ()
        if inputType.Name <> outputType.Name then
            // Use only when option or voption so must not be null
            let expectedOutputType = outputType.GenericTypeArguments.FirstOrDefault ()
            if
                ReflectionHelper.isOptionType outputType
                && expectedOutputType.IsAssignableFrom inputType
            then
                let some, _, _ = ReflectionHelper.optionOfType expectedOutputType
                some value
            elif
                ReflectionHelper.isValueOptionType outputType
                && expectedOutputType.IsAssignableFrom inputType
            then
                let valueSome, _, _ = ReflectionHelper.vOptionOfType expectedOutputType
                valueSome value
            else
                // Use only when option or voption so must not be null
                let actualInputType = inputType.GenericTypeArguments.FirstOrDefault ()
                if
                    ReflectionHelper.isOptionType inputType
                    && outputType.IsAssignableFrom actualInputType
                then
                    let _, _, getValue = ReflectionHelper.optionOfType actualInputType
                    // none is null so it is already covered above
                    getValue value
                elif
                    ReflectionHelper.isValueOptionType inputType
                    && outputType.IsAssignableFrom actualInputType
                then
                    let _, valueNone, getValue = ReflectionHelper.vOptionOfType actualInputType
                    if value = valueNone then null else getValue value
                // An option is converted into a value option and the other way round: a variable holds the items of
                // its nullable list as options, while the list that they are copied into may have value options for items
                elif
                    ReflectionHelper.isOptionType inputType
                    && ReflectionHelper.isValueOptionType outputType
                    && expectedOutputType.IsAssignableFrom actualInputType
                then
                    let _, _, getValue = ReflectionHelper.optionOfType actualInputType
                    let valueSome, _, _ = ReflectionHelper.vOptionOfType expectedOutputType
                    // none is null so it is already covered above
                    valueSome (getValue value)
                elif
                    ReflectionHelper.isValueOptionType inputType
                    && ReflectionHelper.isOptionType outputType
                    && expectedOutputType.IsAssignableFrom actualInputType
                then
                    let some, _, _ = ReflectionHelper.optionOfType expectedOutputType
                    let _, valueNone, getValue = ReflectionHelper.vOptionOfType actualInputType
                    if value = valueNone then null else some (getValue value)
                else
                    value
        else
            value

/// Creates the function that builds a collection of the type of a GraphQL list from its coerced items.
/// A type that no collection can be built for gets an F# list, as every type but an array did before.
let private createListCollection (listType : Type) (itemType : Type) : obj list -> obj =
    match ReflectionHelper.tryCreateCollectionFactory listType itemType with
    | ValueSome create -> create
    | ValueNone ->
        let cons, nil = ReflectionHelper.listOfType itemType
        fun items -> List.foldBack cons items nil

/// Builds a collection, and returns the reason it cannot be built instead of throwing when the collection type refuses
/// the items, as a dictionary does a repeated key. Reflection reports the failure of a constructor, a builder or
/// an Add method as a TargetInvocationException, which says nothing of what has failed.
let private tryBuild (build : 'Input -> obj) (input : 'Input) : Result<obj, string> =
    try
        Ok (build input)
    with :? TargetInvocationException as error ->
        Error (
            match error.InnerException with
            | null -> error.Message
            | inner -> inner.Message
        )

/// The message about a list whose collection type refuses its items, with the reason the type gives.
let private describeCollectionFailure (reason : string) = $"The items of the list cannot be collected: %s{reason}"

/// Creates the error of a list whose collection type refuses its items.
let private createCollectionError
    (inputSource : InputSource)
    (path : FieldPath)
    (fieldErrorDetails : ObjectFieldErrorDetails voption)
    (reason : string)
    : IGQLError list =
    [
        {
            CoercionError.InputSource = inputSource
            CoercionError.Message = describeCollectionFailure reason
            CoercionError.ErrorKind = InputCoercion
            CoercionError.Path = path
            CoercionError.FieldErrorDetails = fieldErrorDetails
        }
        :> IGQLError
    ]

/// The definition of the items of a list definition, which a nullable definition may wrap.
let private tryGetListItemDef (typeDef : InputDef) : voption<InputDef> =
    match typeDef with
    | Nullable (List (Input itemDef))
    | List (Input itemDef) -> ValueSome itemDef
    | _ -> ValueNone

/// The type of the items of the collection that a definition gives: that of the items of a list, or else that of the
/// collection type of the definition, as a scalar of a collection type has no definition of its items.
let private tryGetCollectionItemType (typeDef : InputDef) : voption<Type> =
    match tryGetListItemDef typeDef with
    | ValueSome itemDef -> ValueSome itemDef.Type
    | ValueNone -> ReflectionHelper.getItemTypes (ReflectionHelper.unwrapOptions typeDef.Type) |> Array.vtryItem 0

/// Copies the items of a collection with the function for the item at a path, and builds a collection of the copies.
/// The error of a collection that refuses its items, which a nested one can be too, names the path to that collection.
let private copyIntoCollection
    (inputSource : InputSource)
    (create : list<obj> -> obj)
    (copyItem : FieldPath -> obj -> Result<obj, IGQLError list>)
    (path : FieldPath)
    (items : System.Collections.IEnumerable)
    : Result<obj, IGQLError list> =
    items
    |> Seq.cast<obj>
    |> Seq.mapi (fun index item -> copyItem ((box index) :: path) item)
    |> Seq.toList
    |> splitSeqErrorsList
    |> Result.bind (fun copies ->
        tryBuild create (List.ofSeq copies)
        |> Result.mapError (createCollectionError inputSource path ValueNone))

/// Creates the function that copies a collection into the collection type, and the collections it holds
/// into the collection types of their own, down to the innermost list of the definitions.
let rec private tryCreateCollectionCopier
    (inputSource : InputSource)
    (collectionType : Type)
    (itemDef : InputDef)
    : voption<FieldPath -> obj -> Result<obj, IGQLError list>> =
    ReflectionHelper.tryCreateCollectionFactory collectionType itemDef.Type
    |> ValueOption.map (fun create ->
        let copyItem = createItemCopier inputSource itemDef
        fun path value ->
            match value with
            | null -> Ok null
            | value when collectionType.IsInstanceOfType value -> Ok value
            | :? System.Collections.IEnumerable as items -> copyIntoCollection inputSource create copyItem path items
            | value -> Ok value)

/// Creates the function that prepares an item of a list that a variable holds for the list it is passed to. The variable
/// coerces every list it nests to an F# list, and wraps a missing item of a nullable list into an option.
and private createItemCopier (inputSource : InputSource) (itemDef : InputDef) : FieldPath -> obj -> Result<obj, IGQLError list> =
    let itemType = itemDef.Type
    // Only an item that is a list by its definition is copied, so a collection of its own items is not copied forever
    let copyList =
        tryGetListItemDef itemDef
        |> ValueOption.bind (tryCreateCollectionCopier inputSource (ReflectionHelper.unwrapOptions itemType))
    match copyList with
    | ValueSome copy -> fun path item -> copy path (Helpers.unwrap item) |> Result.map (normalizeOptional itemType)
    | ValueNone -> fun _ item -> Ok (normalizeOptional itemType item)

/// Creates the function that copies the collection a GraphQL list field builds into the collection type
/// of the constructor parameter that the field is bound to, when the parameter has another collection type.
let private createCollectionConverter (fieldDef : InputDef) (parameterType : Type) : obj -> obj =
    let targetType =
        let valueType =
            if ReflectionHelper.isSkippableType parameterType then
                parameterType.GenericTypeArguments[0]
            else
                parameterType
        ReflectionHelper.unwrapOptions valueType
    if targetType.IsAssignableFrom (ReflectionHelper.unwrapOptions fieldDef.Type) then
        id
    else
        match
            tryGetCollectionItemType fieldDef
            |> ValueOption.bind (ReflectionHelper.tryCreateCollectionFactory targetType)
        with
        | ValueNone -> id
        | ValueSome create ->
            fun value ->
                // The default value of a nullable list is an option, which the parameter gets wrapped again afterwards
                match Helpers.unwrap value with
                | null -> null
                | value when targetType.IsInstanceOfType value -> value
                | :? System.Collections.IEnumerable as items -> create (items |> Seq.cast<obj> |> Seq.toList)
                | value -> value

/// Tries to convert type defined in AST into one of the type defs known in schema.
let inline tryConvertAst schema ast =
    let rec convert isNullable (schema : ISchema) (ast : InputType) : TypeDef voption =
        match ast with
        | NamedType name ->
            schema.TryFindType name
            |> ValueOption.map (fun namedDef ->
                if isNullable then
                    upcast namedDef.MakeNullable ()
                else
                    upcast namedDef
            )
        | ListType inner ->
            convert true schema inner
            |> ValueOption.map (fun i ->
                if isNullable then
                    upcast i.MakeList().MakeNullable ()
                else
                    upcast i.MakeList ())
        | NonNullType inner -> convert false schema inner

    convert true schema ast

let rec internal compileByType
    (inputObjectPath : FieldPath)
    (inputSource : InputSource)
    (originalInputDef : InputDef, inputDef : InputDef)
    (getInputContext : InputExecutionContextProvider)
    : ExecuteInput =
    match inputDef with

    | Scalar scalarDef -> variableOrElse (InlineConstant >> scalarDef.CoerceInput)
    | InputCustom customDef -> fun inputContext value variables -> customDef.CoerceInput inputContext (InlineConstant value) variables
    | InputObject objDef ->
        let objType = objDef.Type
        let ctor = ReflectionHelper.matchConstructor objType (objDef.Fields |> Array.map _.Name)

        let parametersMap =
            let typeMismatchParameters = HashSet ()
            let skippableMismatchParameters = HashSet ()
            let nullableMismatchParameters = HashSet ()
            let missingParameters = HashSet ()

            let allParameters =
                ctor.GetParameters ()
                |> Array.fold
                    (fun (allParameters : _ ResizeArray) param ->
                        match
                            objDef.Fields
                            // TODO: Improve parameter name matching logic
                            |> Array.tryFind (fun field -> String.Equals (field.Name, param.Name, StringComparison.InvariantCultureIgnoreCase))
                        with
                        | Some field ->
                            let isParameterSkippable = ReflectionHelper.isParameterSkippable param
                            match field.TypeDef with
                            | Nullable _ when field.IsSkippable <> isParameterSkippable -> skippableMismatchParameters.Add param.Name |> ignore
                            | Nullable _ when
                                not (isParameterSkippable)
                                && ReflectionHelper.isPrameterMandatory param
                                && field.DefaultValue.IsNone
                                ->
                                nullableMismatchParameters.Add param.Name |> ignore
                            | inputDef ->
                                let inputType, paramType =
                                    if isParameterSkippable then
                                        inputDef.Type, param.ParameterType.GenericTypeArguments[0]
                                    else
                                        inputDef.Type, param.ParameterType
                                if ReflectionHelper.isAssignableWithUnwrap (tryGetCollectionItemType inputDef) inputType paramType then
                                    allParameters.Add (struct (ValueSome field, param, createCollectionConverter inputDef paramType))
                                else
                                    let expectedType = inputDef.Type.ToString ()
                                    let actualType = paramType.ToString ()
                                    typeMismatchParameters.Add (struct (param.Name, expectedType, actualType))
                                    |> ignore
                        | None ->
                            if
                                ReflectionHelper.isParameterSkippable param
                                || ReflectionHelper.isParameterOptional param
                            then
                                allParameters.Add <| struct (ValueNone, param, id)
                            else
                                missingParameters.Add param.Name |> ignore
                        allParameters)
                    (ResizeArray ())
                |> ImmutableArray.CreateRange

            let exceptions : exn list = [
                if missingParameters.Any () then
                    let message =
                        let ``params`` = String.Join ("', '", missingParameters)
                        $"Input object '%s{objDef.Name}' refers to type '%O{objType}', but mandatory constructor parameters '%s{``params``}' don't match any of the defined GraphQL input fields"
                    InvalidInputTypeException (message, missingParameters.ToImmutableHashSet ())
                if nullableMismatchParameters.Any () then
                    let message =
                        let ``params`` = String.Join ("', '", nullableMismatchParameters)
                        $"Input object %s{objDef.Name} refers to type '%O{objType}', but constructor parameters for optional GraphQL fields '%s{``params``}' are not optional"
                    InvalidInputTypeException (message, nullableMismatchParameters.ToImmutableHashSet ())
                if skippableMismatchParameters.Any () then
                    let message =
                        let ``params`` = String.Join ("', '", skippableMismatchParameters)
                        $"Input object %s{objDef.Name} refers to type '%O{objType}', but skippable '%s{``params``}' GraphQL fields and constructor parameters do not match"
                    InvalidInputTypeException (message, skippableMismatchParameters.ToImmutableHashSet ())
                if typeMismatchParameters.Any () then

                    let typeMismatchParameterNames = HashSet ()

                    let details = 
                        typeMismatchParameters 
                        |> Seq.map (fun struct (name, expected, actual) ->
                            typeMismatchParameterNames.Add name |> ignore
                            $"Parameter '%s{name}': expected '%s{expected}', got %s{actual}")
                        |> String.concat "; "

                    let message =
                        let ``params`` = String.Join ("', '", typeMismatchParameters)
                        $"Input object %s{objDef.Name} refers to type '%O{objType}', but GraphQL fields '%s{``params``}' have different types than constructor parameters: {details}"
                    InvalidInputTypeException (message, typeMismatchParameterNames.ToImmutableHashSet ())
            ]
            match exceptions with
            | [] -> ()
            | [ ex ] -> raise ex
            | _ -> raise (AggregateException ($"Invalid input object '%O{objType}'", exceptions))

            allParameters

        let attachErrorExtensionsIfScalar inputSource path objDef (fieldDef : InputFieldDef) result =

            let mapFieldError err : IGQLError = {
                InputSource = inputSource
                InnerError = err
                ErrorKind = InputCoercion
                Path = (box fieldDef.Name) :: path
                FieldErrorDetails = ValueSome { ObjectDef = objDef; FieldDef = ValueSome fieldDef }
            }

            match fieldDef.TypeDef with
            | :? ScalarDef ->
                result
                |> Result.mapError (fun errs -> errs |> List.map mapFieldError)
            | _ -> result

        // The collection type of the parameter may refuse the items of the list that the field has built
        let convertFieldCollection inputSource path objDef (fieldDef : InputFieldDef) convertCollection value =
            tryBuild convertCollection value
            |> Result.mapError (
                createCollectionError
                    inputSource
                    ((box fieldDef.Name) :: path)
                    (ValueSome { ObjectDef = objDef; FieldDef = ValueSome fieldDef })
            )

        let mapInputObjectError inputSource inputObjectPath objectType (err : IGQLError) : IGQLError = {
            InputSource = inputSource
            InnerError = err
            ErrorKind = InputObjectValidation
            Path = inputObjectPath
            FieldErrorDetails = ValueSome { ObjectDef = objectType; FieldDef = ValueNone }
        }

        fun getInputContext value variables ->
#if DEBUG
            let objDef = objDef
#endif
            match value with
            | ObjectValue props -> result {
                let argResults =
                    parametersMap
                    |> Seq.map (fun struct (field, param, convertCollection) ->
                        match field with
                        | ValueSome field -> result {
                            match Map.tryFind field.Name props with
                            | None when field.IsSkippable -> return Activator.CreateInstance param.ParameterType
                            | None -> return wrapOptionalNone param.ParameterType field.TypeDef.Type
                            | Some prop ->
                                let! value =
                                    field.ExecuteInput getInputContext prop variables
                                    |> attachErrorExtensionsIfScalar inputSource inputObjectPath originalInputDef field
                                let! value = convertFieldCollection inputSource inputObjectPath originalInputDef field convertCollection value
                                if field.IsSkippable then
                                    let innerType = param.ParameterType.GenericTypeArguments[0]
                                    if
                                        not (ReflectionHelper.isTypeOptional innerType)
                                        && (value = null
                                            || (innerType.IsValueType
                                                && value = Activator.CreateInstance innerType))
                                    then
                                        return Activator.CreateInstance param.ParameterType
                                    else
                                        let ``include``, _ = ReflectionHelper.ofSkippable param.ParameterType
                                        return normalizeOptional innerType value |> ``include``
                                else
                                    return normalizeOptional param.ParameterType value
                          }
                        | ValueNone -> Ok <| wrapOptionalNone param.ParameterType typeof<obj>)
                    |> Seq.toList

                let! args = argResults |> splitSeqErrorsList

                let instance = ctor.Invoke args
                do!
                    objDef.Validator instance
                    |> ValidationResult.mapErrors (fun err ->
                        err
                        |> mapInputObjectError inputSource inputObjectPath originalInputDef)
                return instance
              }
            | VariableName variableName -> result {
                match variables.TryGetValue variableName with
                | true, found ->
                    match found with
                    | :? IReadOnlyDictionary<string, obj> as objectFields ->

                        let argResults =
                            parametersMap
                            |> Seq.map (fun struct (field, param, convertCollection) -> result {
                                match field with
                                | ValueSome field when field.IsSkippable && not (objectFields.ContainsKey field.Name) ->
                                    return (Activator.CreateInstance param.ParameterType)
                                | ValueSome field ->
                                    let! value =
                                        field.ExecuteInput getInputContext (VariableName field.Name) objectFields
                                        // TODO: Take into account variable name
                                        |> attachErrorExtensionsIfScalar inputSource inputObjectPath originalInputDef field
                                    let! value = convertFieldCollection inputSource inputObjectPath originalInputDef field convertCollection value
                                    if field.IsSkippable then
                                        let innerType = param.ParameterType.GenericTypeArguments[0]
                                        if not (ReflectionHelper.isTypeOptional innerType) &&
                                            (value = null || (innerType.IsValueType && value = Activator.CreateInstance innerType))
                                        then
                                            return Activator.CreateInstance param.ParameterType
                                        else
                                            let normalizedValue = normalizeOptional innerType value
                                            let ``include``, _ = ReflectionHelper.ofSkippable param.ParameterType
                                            return ``include`` normalizedValue
                                    else
                                        return normalizeOptional param.ParameterType value
                                | ValueNone -> return wrapOptionalNone param.ParameterType typeof<obj>
                            })
                            |> Seq.toList

                        let! args = argResults |> splitSeqErrorsList

                        let instance = ctor.Invoke args
                        do!
                            objDef.Validator instance
                            |> ValidationResult.mapErrors (fun err ->
                                err
                                |> mapInputObjectError inputSource inputObjectPath originalInputDef)
                        return instance
                    | null -> return null
                    | _ ->
                        let ty = found.GetType ()
                        if
                            ty = objType
                            || (ReflectionHelper.isOptionType ty
                                && ty.GetGenericArguments().[0] = objType)
                        then
                            return found
                        else
                            Debugger.Break ()
                            return!
                                Error [
                                    { new IGQLError with
                                        member _.Message = $"A variable '${variableName}' is not an object"
                                    }
                                ]
                | false, _ -> return null
              }
            | _ -> Ok null

    | List (Input innerDef) ->
        match innerDef with
        | InputObject inputObjDef
        | Nullable (InputObject inputObjDef) ->
            let inner = compileByType inputObjectPath inputSource (inputDef, innerDef) getInputContext
            inputObjDef.ExecuteInput <- inner
        | _ -> ()

        let createCollection = createListCollection inputDef.Type innerDef.Type
        // The lists that a variable nests are copied into the collection types of the definitions of this list
        let copyItem = createItemCopier inputSource innerDef
        // The collection type of the list may refuse its items
        let reportCollectionError = createCollectionError inputSource inputObjectPath ValueNone
        // TODO: Improve creation of inner
        let inner index = compileByType ((box index) :: inputObjectPath) inputSource (innerDef, innerDef) getInputContext

        fun getInputContext value variables ->
            match value with
            | ListValue list -> result {
                let! mappedValues =
                    list
                    |> Seq.mapi (fun i value -> inner i getInputContext value variables)
                    |> Seq.toList
                    |> splitSeqErrorsList
                let mappedValues =
                    mappedValues
                    |> Seq.map (normalizeOptional innerDef.Type)
                    |> Seq.toList

                return! tryBuild createCollection mappedValues |> Result.mapError reportCollectionError
              }
            | VariableName variableName ->
                // The variable is coerced by its own type, so its list gets the collection type of this one
                match variables[variableName] with
                | null -> Ok null
                | value when inputDef.Type.IsInstanceOfType value -> Ok value
                | :? System.Collections.IEnumerable as items ->
                    copyIntoCollection inputSource createCollection copyItem inputObjectPath items
                | value -> Ok value
            | _ -> result {
                // try to construct a list from single element
                let! single = inner 0 getInputContext value variables

                if single = null then
                    return null
                else
                    return!
                        tryBuild createCollection [ normalizeOptional innerDef.Type single ]
                        |> Result.mapError reportCollectionError
              }

    | Nullable (Input innerDef) ->
        let inner = compileByType inputObjectPath inputSource (inputDef, innerDef) getInputContext
        match innerDef with
        | InputObject inputObjDef -> inputObjDef.ExecuteInput <- inner
        | _ -> ()
        fun getInputContext value variables ->
            match value with
            | NullValue -> Ok null
            | _ -> inner getInputContext value variables

    | Enum enumDef ->
        fun _ value variables ->
            match value with
            | VariableName variableName ->
                match variables.TryGetValue variableName with
                | true, var -> Ok var
                | false, _ ->
                    Error [
                        { new IGQLError with
                            member _.Message = $"A variable '${variableName}' not found"
                        }
                    ]
            | _ -> result {
                let! coerced = coerceEnumInput value

                match coerced with
                | null -> return null
                | s ->
                    return
                        enumDef.Options
                        |> Seq.tryFind (fun v -> v.Name = s)
                        |> Option.map (fun x -> x.Value :?> _)
                        |> Option.defaultWith (fun () -> ReflectionHelper.parseUnion enumDef.Type s)
              }
    | _ ->
        Debug.Fail "Unexpected InputDef"
        failwithf $"Unexpected value of inputDef: {inputDef}"

type CoerceVariableContext = {
    IsNullable : bool
    InputObjectPath : FieldPath
    ObjectFieldErrorDetails : ObjectFieldErrorDetails voption
    OriginalTypeDef : InputDef
    TypeDef : InputDef
    VarDef : VarDef
    Input : JsonElement
}

type CoerceVariableInputContext = {
    InputObjectPath : FieldPath
    OriginalObjectDef : InputDef
    ObjectDef : InputObjectDef
    VarDef : VarDef
    Input : JsonElement
}

/// Creates the function that wraps an item of a nullable list into the option, or into the value option, that the
/// definition of the list has for its items. The functions that make the wrappers are looked up once for a list, not for each item.
let private createNullableItemWrapper (itemType : Type) : obj -> obj =
    let some, none, _ =
        let valueType = itemType.GenericTypeArguments[0]
        if ReflectionHelper.isValueOptionType itemType then
            ReflectionHelper.vOptionOfType valueType
        else
            ReflectionHelper.optionOfType valueType
    fun item -> if item = null then none else some item

let rec internal coerceVariableValue (ctx : CoerceVariableContext, inputContext : InputExecutionContextProvider) : Result<obj, IGQLError list> =

    //let {
    //        IsNullable = isNullable
    //        InputObjectPath = inputObjectPath
    //        ObjectFieldErrorDetails = objectFieldErrorDetails
    //        OriginalTypeDef = originalTypeDef
    //        TypeDef = typeDef
    //        VarDef = varDef
    //        Input = input
    //    } =
    //    ctx

    let createVariableCoercionError message =
        Error [
            {
                CoercionError.InputSource = InputSource.Variable ctx.VarDef
                CoercionError.Message = message
                CoercionError.ErrorKind = InputCoercion
                CoercionError.Path = ctx.InputObjectPath
                CoercionError.FieldErrorDetails = ctx.ObjectFieldErrorDetails
            }
            :> IGQLError
        ]

    let createNullError typeDef =
        let message =
            match ctx.ObjectFieldErrorDetails with
            | ValueSome details ->
                $"Non-nullable field '%s{details.FieldDef.Value.Name}' expected value of type '%s{string typeDef}', but got 'null'."
            | ValueNone -> $"Non-nullable variable '$%s{ctx.VarDef.Name}' expected value of type '%s{string typeDef}', but got 'null'."
        createVariableCoercionError message

    let mapInputError varDef inputObjectPath (objectFieldErrorDetails : ObjectFieldErrorDetails voption) (err : IGQLError) : IGQLError = {
        InnerError = err
        ErrorKind = InputCoercion
        InputSource = InputSource.Variable varDef
        Path = inputObjectPath
        FieldErrorDetails = objectFieldErrorDetails
    }

    match ctx.TypeDef with
    | Scalar scalarDef ->
        if ctx.Input.ValueKind = JsonValueKind.Null then
            createNullError ctx.OriginalTypeDef
        else
            match scalarDef.CoerceInput (InputParameterValue.Variable ctx.Input) with
            | Ok null when ctx.IsNullable -> Ok null
            // TODO: Capture position in the JSON document
            | Ok null -> createNullError ctx.OriginalTypeDef
            | Ok value when not ctx.IsNullable ->
                let ``type`` = value.GetType ()
                if
                    ``type``.IsValueType
                    && ReflectionHelper.isValueOptionType ``type``
                    && value = Activator.CreateInstance ``type``
                then
                    createNullError ctx.OriginalTypeDef
                else
                    Ok value
            | result ->
                result
                |> Result.mapError (List.map (mapInputError ctx.VarDef ctx.InputObjectPath ctx.ObjectFieldErrorDetails))
    | Nullable (InputObject innerdef) ->
        if ctx.Input.ValueKind = JsonValueKind.Null then
            Ok null
        else
            let ctx' = {
                ctx with
                    IsNullable = true
                    ObjectFieldErrorDetails = ValueNone
                    OriginalTypeDef = ctx.TypeDef
                    TypeDef = innerdef :> InputDef
            }
            coerceVariableValue(ctx', inputContext)
    | Nullable (Input innerDef) ->
        if ctx.Input.ValueKind = JsonValueKind.Null then
            Ok null
        else
            let ctx' = {
                ctx with
                    IsNullable = true
                    ObjectFieldErrorDetails = ValueNone
                    OriginalTypeDef = ctx.TypeDef
                    TypeDef = innerDef
            }
            coerceVariableValue(ctx', inputContext)
    | List (Input innerDef) ->
        let createCollection = createListCollection ctx.TypeDef.Type innerDef.Type

        match ctx.Input with
        | _ when ctx.Input.ValueKind = JsonValueKind.Null && ctx.IsNullable -> Ok null
        | _ when ctx.Input.ValueKind = JsonValueKind.Null -> createNullError ctx.TypeDef
        | _ -> result {
            let areItemsNullable =
                match innerDef with
                | Nullable _ -> true
                | _ -> false

            let! items =
                if ctx.Input.ValueKind = JsonValueKind.Array then
                    result {
                        let! items =
                            ctx.Input.EnumerateArray ()
                            |> Seq.mapi (fun i elem ->
                                let ctx' = {
                                    ctx with
                                        IsNullable = areItemsNullable
                                        InputObjectPath = (box i) :: ctx.InputObjectPath
                                        ObjectFieldErrorDetails = ValueNone
                                        TypeDef = innerDef
                                        Input = elem
                                }
                                coerceVariableValue(ctx', inputContext))
                            |> Seq.toList
                            |> splitSeqErrorsList
                        if areItemsNullable then
                            return items |> Seq.map (createNullableItemWrapper innerDef.Type) |> Seq.toList
                        else
                            return items |> Seq.toList
                    }
                else
                    result {
                        let ctx' = {
                            ctx with
                                IsNullable = areItemsNullable
                                ObjectFieldErrorDetails = ValueNone
                                OriginalTypeDef = innerDef
                                TypeDef = innerDef
                        }
                        let! single = coerceVariableValue(ctx', inputContext)

                        if areItemsNullable then
                            return [ createNullableItemWrapper innerDef.Type single ]
                        else
                            return [ single ]
                    }

            // The collection type of the variable, which an input object field gives it, may refuse its items
            match tryBuild createCollection items with
            | Ok collection -> return collection
            | Error reason -> return! createVariableCoercionError (describeCollectionFailure reason)
          }
    | InputObject objDef ->
        coerceVariableInputObject ({
            InputObjectPath = ctx.InputObjectPath
            OriginalObjectDef = ctx.OriginalTypeDef
            ObjectDef = objDef
            VarDef = ctx.VarDef
            Input = ctx.Input
        }, inputContext)
    | Enum enumDef ->
        match ctx.Input with
        | _ when ctx.Input.ValueKind = JsonValueKind.Null && ctx.IsNullable -> Ok null
        | _ when ctx.Input.ValueKind = JsonValueKind.Null ->
            createVariableCoercionError $"A variable '$%s{ctx.VarDef.Name}' expected value of type '%s{enumDef.Name}!', but no value was found."
        | _ when ctx.Input.ValueKind = JsonValueKind.String ->
            let value = ctx.Input.GetString ()
            match
                enumDef.Options
                |> Array.tryFind (fun o -> o.Name.Equals (value, StringComparison.InvariantCultureIgnoreCase))
            with
            | Some option -> Ok option.Value
            | None -> createVariableCoercionError $"A value '%s{value}' is not defined in Enum '%s{enumDef.Name}'."
        | _ -> createVariableCoercionError $"Enum values must be strings but got '%O{ctx.Input.ValueKind}'."
    | InputCustom customDef ->
        if ctx.Input.ValueKind = JsonValueKind.Null then
            createNullError ctx.OriginalTypeDef
        else
            match customDef.CoerceInput inputContext (InputParameterValue.Variable ctx.Input) ImmutableDictionary.Empty with
            | Ok null when ctx.IsNullable -> Ok null
            // TODO: Capture position in the JSON document
            | Ok null -> createNullError ctx.OriginalTypeDef
            | Ok value when not ctx.IsNullable ->
                let ``type`` = value.GetType ()
                if
                    ``type``.IsValueType
                    && ReflectionHelper.isValueOptionType ``type``
                    && value = Activator.CreateInstance ``type``
                then
                    createNullError ctx.OriginalTypeDef
                else
                    Ok value
            | result ->
                result
                |> Result.mapError (List.map (mapInputError ctx.VarDef ctx.InputObjectPath ctx.ObjectFieldErrorDetails))
    | _ -> failwith $"Variable '$%s{ctx.VarDef.Name}': Only Scalars, Nullables, Lists, and InputObjects are valid type definitions."

and private coerceVariableInputObject (ctx : CoerceVariableInputContext, getInputContext : InputExecutionContextProvider) =
    match ctx.Input.ValueKind with
    | JsonValueKind.Object -> result {
        let mappedResult =
            ctx.ObjectDef.Fields
            |> Seq.vchoose (fun field ->
                let inline coerce value =
                    let inputObjectPath' = (box field.Name) :: ctx.InputObjectPath
                    let objectFieldErrorDetails =
                        ValueSome
                        <| { ObjectDef = ctx.OriginalObjectDef; FieldDef = ValueSome field }
                    let fieldTypeDef = field.TypeDef
                    let value =
                        let ctx = {
                            IsNullable = false
                            InputObjectPath = inputObjectPath'
                            ObjectFieldErrorDetails = objectFieldErrorDetails
                            OriginalTypeDef = fieldTypeDef
                            TypeDef = fieldTypeDef
                            VarDef = ctx.VarDef
                            Input = value
                        }
                        coerceVariableValue(ctx, getInputContext)
                    KeyValuePair (field.Name, value)
                match ctx.Input.TryGetProperty field.Name with
                | true, value -> coerce value |> ValueSome
                | false, _ when field.IsSkippable -> ValueNone
                | false, _ ->
                    match field.DefaultValue with
                    | ValueSome value -> KeyValuePair (field.Name, Ok value)
                    | ValueNone -> coerce (JsonDocument.Parse("null").RootElement)
                    |> ValueSome)
            |> ImmutableDictionary.CreateRange

        let! mapped = mappedResult |> splitObjectErrorsList
        // TODO: Improve without creating a dictionary
        // This also causes incorrect error messages and extensions to be generated
        let variables =
            seq { KeyValuePair (ctx.VarDef.Name, mapped :> obj) }
            |> ImmutableDictionary.CreateRange

        return! ctx.ObjectDef.ExecuteInput getInputContext (VariableName ctx.VarDef.Name) variables
      }
    | JsonValueKind.Null -> Ok null
    | valueKind ->
        Error [
            {
                InputSource = InputSource.Variable ctx.VarDef
                Message = $"A variable '$%s{ctx.VarDef.Name}' expected to be '%O{JsonValueKind.Object}' but got '%O{valueKind}'."
                ErrorKind = InputCoercion
                Path = ctx.InputObjectPath
                FieldErrorDetails = ValueSome { ObjectDef = ctx.OriginalObjectDef; FieldDef = ValueNone }
            }
            :> IGQLError
        ]
