// The MIT License (MIT)
// Copyright (c) 2016 Bazinga Technologies Inc

namespace FSharp.Data.GraphQL.Validation

open System
open System.Collections.Frozen
open System.Collections.Generic
open System.Collections.Immutable
open System.Linq
open System.Runtime.InteropServices
open System.Text.Json.Serialization
open Microsoft.FSharp.Core.CompilerServices
open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Ast
open FSharp.Data.GraphQL.Extensions
open FSharp.Data.GraphQL.Types
open FSharp.Data.GraphQL.Types.Patterns
open FSharp.Data.GraphQL.Types.Introspection
open FSharp.Data.GraphQL.Validation.ValidationResult
open FsToolkit.ErrorHandling

module Types =

    let private asOutputDef (tdef : TypeDef) =
        match tdef with
        | :? OutputDef as output -> ValueSome output
        | _ -> ValueNone

    let private isOptionalInputField (field : InputFieldDef) =
        match field.TypeDef with
        | Nullable _ -> true
        | _ -> field.DefaultValue.IsSome || field.IsSkippable

    let private areFieldArgumentsCompatible (objArgs : InputFieldDef[]) (ifaceArgs : InputFieldDef[]) =
        let objectArguments = objArgs |> Array.map (fun arg -> arg.Name, arg) |> Map.ofArray
        let interfaceArguments = ifaceArgs |> Array.map (fun arg -> arg.Name, arg) |> Map.ofArray

        let hasCompatibleInterfaceArguments =
            ifaceArgs
            |> Array.forall (fun ifaceArg ->
                match Map.tryFind ifaceArg.Name objectArguments with
                | Some objArg -> objArg.TypeDef = ifaceArg.TypeDef
                | None -> false)

        let hasOptionalExtraObjectArguments =
            objArgs
            |> Array.forall (fun objArg ->
                match Map.tryFind objArg.Name interfaceArguments with
                | Some ifaceArg -> objArg.TypeDef = ifaceArg.TypeDef
                | None -> isOptionalInputField objArg)

        hasCompatibleInterfaceArguments && hasOptionalExtraObjectArguments

    let rec private isOutputSubtype (objType : OutputDef) (ifaceType : OutputDef) =
        match objType, ifaceType with
        | Nullable objInner, Nullable ifaceInner ->
            match asOutputDef objInner, asOutputDef ifaceInner with
            | ValueSome objOutput, ValueSome ifaceOutput -> isOutputSubtype objOutput ifaceOutput
            | _ -> false
        | Nullable _, _ -> false
        | _, Nullable ifaceInner ->
            match asOutputDef ifaceInner with
            | ValueSome ifaceOutput -> isOutputSubtype objType ifaceOutput
            | _ -> false
        | List objInner, List ifaceInner ->
            match asOutputDef objInner, asOutputDef ifaceInner with
            | ValueSome objOutput, ValueSome ifaceOutput -> isOutputSubtype objOutput ifaceOutput
            | _ -> false
        | List _, _
        | _, List _ -> false
        | _ when objType = ifaceType -> true
        | (:? ObjectDef as objObject), (:? InterfaceDef as ifaceInterface) ->
            objObject.Implements |> Array.exists ((=) ifaceInterface)
        | (:? ObjectDef as objObject), (:? UnionDef as ifaceUnion) ->
            ifaceUnion.Options |> Array.exists ((=) objObject)
        | _ -> false

    let private isFieldImplementationCompatible (objField : FieldDef) (ifaceField : FieldDef) =
        objField.Name = ifaceField.Name
        && areFieldArgumentsCompatible objField.Args ifaceField.Args
        && isOutputSubtype objField.TypeDef ifaceField.TypeDef

    let validateImplements (objdef : ObjectDef) (idef : InterfaceDef) =
        let objectFields = objdef.Fields
        let errors =
            idef.Fields
            |> Array.fold
                (fun acc f ->
                    match Map.tryFind f.Name objectFields with
                    | None ->
                        $"'%s{f.Name}' field is defined by interface '%s{idef.Name}', but not implemented in object '%s{objdef.Name}'"
                        :: acc
                    | Some objf when isFieldImplementationCompatible objf f -> acc
                    | Some _ ->
                        $"'%s{objdef.Name}.%s{f.Name}' field signature does not match it's definition in interface '%s{idef.Name}'"
                        :: acc)
                []
        match errors with
        | [] -> Success
        | err -> ValidationError err

    let validateType typedef =
        match typedef with
        | Scalar _ -> Success
        | Object objdef ->
            let nonEmptyResult =
                if objdef.Fields.Count > 0 then
                    Success
                else
                    ValidationError [ $"'%s{objdef.Name}' must have at least one field defined" ]
            let implementsResult =
                objdef.Implements
                |> ValidationResult.collect (validateImplements objdef)
            nonEmptyResult @@ implementsResult
        | InputObject indef ->
            let nonEmptyResult =
                if indef.Fields.Length > 0 then
                    Success
                else
                    ValidationError [ $"'%s{indef.Name}' must have at least one field defined" ]
            nonEmptyResult
        | Union uniondef ->
            let nonEmptyResult =
                if uniondef.Options.Length > 0 then
                    Success
                else
                    ValidationError [
                        $"'%s{uniondef.Name}' must have at least one type definition option"
                    ]
            nonEmptyResult
        | Enum enumdef ->
            let nonEmptyResult =
                if enumdef.Options.Length > 0 then
                    Success
                else
                    ValidationError [ $"'%s{enumdef.Name}' must have at least one enum value defined" ]
            nonEmptyResult
        | Interface idef ->
            let nonEmptyResult =
                if idef.Fields.Length > 0 then
                    Success
                else
                    ValidationError [ $"'%s{idef.Name}' must have at least one field defined" ]
            nonEmptyResult
        | InputCustom _ -> Success
        | _ -> failwithf "Unexpected value of typedef: %O" typedef

    let validateTypeMap (namedTypes : TypeMap) : ValidationResult<string> =
        namedTypes.ToSeq ()
        |> Seq.fold (fun acc (_, namedDef) -> acc @@ validateType namedDef) Success

module Ast =

    type MetaTypeFieldInfo = { Name : string; ArgumentNames : string[] }

    let private metaTypeFields =
        seq {
            { Name = "__type"; ArgumentNames = [| "name" |] }
            { Name = "__schema"; ArgumentNames = [||] }
            { Name = "__typename"; ArgumentNames = [||] }
        }
        |> Seq.map (fun x -> x.Name, x)
        |> Map.ofSeq

    let rec private tryGetSchemaTypeByRef (schemaTypes : Map<string, IntrospectionType>) (tref : IntrospectionTypeRef) =
        match tref.Kind with
        | TypeKind.NON_NULL
        | TypeKind.LIST when tref.OfType.IsSome -> tryGetSchemaTypeByRef schemaTypes tref.OfType.Value
        | _ ->
            tref.Name
            |> ValueOption.bind (schemaTypes.TryFind >> ValueOption.ofOption)

    /// The literals that the scalars of the GraphQL specification accept. Unlike those of a custom scalar, they are known for
    /// any schema, by the names of the scalars alone.
    let private specifiedScalarLiterals =
        let scalars =
            seq<ScalarDef> {
                IntType
                FloatType
                StringType
                BooleanType
                IDType
            }
        // Built once and read for each literal of a schema that is known by its introspection only
        scalars.ToFrozenDictionary ((fun scalar -> scalar.Name), (fun scalar -> scalar.AcceptedLiterals), StringComparer.Ordinal)

    type SchemaInfo = {
        SchemaTypes : Map<string, IntrospectionType>
        QueryType : IntrospectionType voption
        SubscriptionType : IntrospectionType voption
        MutationType : IntrospectionType voption
        Directives : IntrospectionDirective[]
        /// The definitions of the types, which know more than the introspection tells, such as the literals that a scalar accepts.
        /// There are none for a schema known by its introspection only, such as the schema of a server on its client.
        TypeMap : TypeMap voption
    } with

        member x.TryGetTypeByRef (tref : IntrospectionTypeRef) = tryGetSchemaTypeByRef x.SchemaTypes tref

        /// <summary>
        /// The kinds of literals that a type accepts, if it defines the form of its values itself, as a scalar or a custom input
        /// type does. There are none for the other types, whose introspection describes their values.
        /// </summary>
        member internal x.TryGetAcceptedLiterals (tref : IntrospectionTypeRef) =
            let declaredLiterals = voption {
                let! typeMap = x.TypeMap
                let! name = tref.Name
                match! typeMap.TryFind name with
                | :? ScalarDef as scalar -> return scalar.AcceptedLiterals
                | :? InputCustomDef as customInput -> return customInput.AcceptedLiterals
                | _ -> return! ValueNone
            }
            match declaredLiterals, tref.Kind with
            | ValueSome _, _ -> declaredLiterals
            // Without the definition of a custom scalar only its server can tell which literals it accepts
            | ValueNone, TypeKind.SCALAR ->
                tref.Name
                |> ValueOption.bind (fun name ->
                    match specifiedScalarLiterals.TryGetValue name with
                    | true, literals -> ValueSome literals
                    | false, _ -> ValueNone
                )
                |> ValueOption.defaultValue InputLiteralKinds.Any
                |> ValueSome
            // An input object has at least one field, so a type without fields is a custom input type, such as ObjectListFilter as
            // earlier versions of this library publish it
            | ValueNone, TypeKind.INPUT_OBJECT ->
                match x.TryGetTypeByRef tref |> ValueOption.bind _.InputFields with
                | ValueNone
                | ValueSome [||] -> ValueSome InputLiteralKinds.Any
                | ValueSome _ -> ValueNone
            | ValueNone, _ -> ValueNone

        /// <summary>
        /// Whether the type is a custom input type, which reads its values by itself as a scalar does, though its literals hold
        /// the fields of an input. Its introspection tells a scalar, so only its definition tells the two apart. Without the
        /// definitions, a type that takes such a literal and is published as an input object is one.
        /// </summary>
        member internal x.IsCustomInput (tref : IntrospectionTypeRef) =
            match x.TypeMap, tref.Name with
            | ValueSome typeMap, ValueSome name ->
                match typeMap.TryFind name with
                | ValueSome (:? InputCustomDef) -> true
                | _ -> false
            | _ -> tref.Kind = TypeKind.INPUT_OBJECT

        /// Gets the information about a schema that only the introspection tells, so any literal of a custom scalar is accepted.
        static member FromIntrospectionSchema (schema : IntrospectionSchema) : SchemaInfo =
            let schemaTypes = schema.Types |> Seq.map (fun x -> x.Name, x) |> Map.ofSeq
            {
                SchemaTypes = schema.Types |> Seq.map (fun x -> x.Name, x) |> Map.ofSeq
                QueryType = tryGetSchemaTypeByRef schemaTypes schema.QueryType
                MutationType =
                    schema.MutationType
                    |> ValueOption.bind (tryGetSchemaTypeByRef schemaTypes)
                SubscriptionType =
                    schema.SubscriptionType
                    |> ValueOption.bind (tryGetSchemaTypeByRef schemaTypes)
                Directives = schema.Directives
                TypeMap = ValueNone
            }

        /// <summary>
        /// Gets the information about a schema along with the definitions of its types, so that the literals of a custom scalar
        /// are checked against the ones that it declares in <see cref="ScalarDef.AcceptedLiterals"/>.
        /// </summary>
        static member FromSchema (schema : ISchema) : SchemaInfo = SchemaInfo.FromSchema (schema.Introspected, schema.TypeMap)

        /// <summary>
        /// Does what the other overload does with an introspection and types that the caller has already read from the schema,
        /// which can return others the next time.
        /// </summary>
        static member internal FromSchema (introspection : IntrospectionSchema, typeMap : TypeMap) : SchemaInfo = {
            SchemaInfo.FromIntrospectionSchema introspection with
                TypeMap = ValueSome typeMap
        }

        member x.TryGetOperationType (ot : OperationType) =
            match ot with
            | Query -> x.QueryType
            | Mutation -> x.MutationType
            | Subscription -> x.SubscriptionType
        member x.TryGetTypeByName (name : string) = x.SchemaTypes.TryFind (name)
        member x.TryGetInputType (input : InputType) =
            match input with
            | NamedType name ->
                x.TryGetTypeByName (name)
                |> Option.bind (fun x ->
                    match x.Kind with
                    | TypeKind.INPUT_OBJECT
                    | TypeKind.SCALAR
                    | TypeKind.ENUM -> Some x
                    | _ -> None)
                |> Option.map IntrospectionTypeRef.Named
            | ListType inner ->
                x.TryGetInputType (inner)
                |> Option.map IntrospectionTypeRef.List
            | NonNullType inner ->
                x.TryGetInputType (inner)
                |> Option.map IntrospectionTypeRef.NonNull

    /// Contains information about the selection in a field or a fragment, with related GraphQL schema type information.
    and SelectionInfo = {
        /// Contains the information about the field inside the selection set of the parent type.
        Field : Field
        /// Contains the reference to tye field type in the schema.
        FieldType : IntrospectionTypeRef voption
        /// Contains the reference to the parent type of the current field in the schema.
        ParentType : IntrospectionType
        /// If the field is inside a fragment selection, gets the reference to the fragment type of the current field in the schema.
        FragmentType : IntrospectionType voption
        /// In case this field is part of a selection of a fragment spread, gets the name of the fragment spread.
        FragmentSpreadName : string voption
        /// Contains the selection info of this field, if it is an Object, Interface or Union type.
        SelectionSet : SelectionInfo list
        /// In case the schema definition fo this field has input values, gets information about the input values of the field in the schema.
        InputValues : IntrospectionInputVal[]
        /// Contains the path of the field in the document.
        Path : FieldPath
    } with

        /// If the field has an alias, return its alias. Otherwise, returns its name.
        member x.AliasOrName = x.Field.AliasOrName
        /// If the field is inside a selection of a fragment definition, returns the fragment type containing the field.
        /// Otherwise, return the parent type in the schema definition.
        member x.FragmentOrParentType = x.FragmentType |> ValueOption.defaultValue x.ParentType

    /// Contains information about an operation definition in the document, with related GraphQL schema type information.
    type OperationDefinitionInfo = {
        /// Returns the definition from the parsed document.
        Definition : OperationDefinition
        /// Returns the selection information about the operation, with related GraphQL schema type information.
        SelectionSet : SelectionInfo list
    } with

        /// Returns the name of the operation definition, if it does have a name.
        member x.Name = x.Definition.Name

    /// Contains information about a fragment definition in the document, with related GraphQL schema type information.
    type FragmentDefinitionInfo = {
        /// Returns the definition from the parsed document.
        Definition : FragmentDefinition
        /// Returns the selection information about the fragment, with related GraphQL schema type information.
        SelectionSet : SelectionInfo list
    } with

        /// Returns the name of the fragment definition, if it does have a name.
        member x.Name = x.Definition.Name

    /// Contains information about a definition in the document, with related GraphQL schema type information.
    type DefinitionInfo =
        | OperationDefinitionInfo of OperationDefinitionInfo
        | FragmentDefinitionInfo of FragmentDefinitionInfo

        /// Returns the definition from the parsed definition in the document.
        member x.Definition =
            match x with
            | OperationDefinitionInfo x -> OperationDefinition x.Definition
            | FragmentDefinitionInfo x -> FragmentDefinition x.Definition
        /// Returns the name of the definition, if it does have a name.
        member x.Name = x.Definition.Name
        /// Returns the selection information about the definition, with related GraphQL schema type information.
        member x.SelectionSet =
            match x with
            | OperationDefinitionInfo x -> x.SelectionSet
            | FragmentDefinitionInfo x -> x.SelectionSet
        /// Returns the directives from the parsed definition in the document.
        member x.Directives =
            match x with
            | OperationDefinitionInfo x -> x.Definition.Directives
            | FragmentDefinitionInfo x -> x.Definition.Directives

    /// The validation  context used to run validations against a parsed document.
    /// It should have the schema type information, the original document and the definition information about the original document.
    type ValidationContext = {
        /// Gets information about all definitions in the original document, including related GraphQL schema type information for them.
        Definitions : DefinitionInfo list
        /// Gets information about the schema which the document is validated against.
        Schema : SchemaInfo
        /// Gets the document that is being validated.
        Document : Document
        /// Gets the named fragments whose spreads are inlined, by name: all of them except the ones that form a cycle.
        InlinableFragments : IReadOnlyDictionary<string, FragmentDefinition>
    } with

        /// Gets the information about all the operations in the original document, including related GraphQL schema type information for them.
        member x.OperationDefinitions =
            x.Definitions
            |> List.vchoose (function
                | OperationDefinitionInfo x -> ValueSome x
                | _ -> ValueNone)
        /// Gets the information about all the fragments in the original document, including related GraphQL schema type information for them.
        member x.FragmentDefinitions =
            x.Definitions
            |> List.vchoose (function
                | FragmentDefinitionInfo x -> ValueSome x
                | _ -> ValueNone)

    /// Contains information about a fragment type and its related GraphQL schema type.
    type FragmentTypeInfo =
        | Inline of typeCondition : IntrospectionType
        | Spread of name : string * directives : Directive list * typeCondition : IntrospectionType

        /// Gets the schema type related to the type condition of this fragment.
        member x.TypeCondition =
            match x with
            | Inline fragType -> fragType
            | Spread (_, _, fragType) -> fragType
        /// In case this fragment is a fragment spread, get its name.
        member x.Name =
            match x with
            | Inline _ -> ValueNone
            | Spread (name, _, _) -> ValueSome name

    type SelectionInfoContext = {
        Schema : SchemaInfo
        /// The fragments whose spreads are inlined, by name
        Fragments : IReadOnlyDictionary<string, FragmentDefinition>
        ParentType : IntrospectionType
        FragmentType : FragmentTypeInfo voption
        Path : FieldPath
        SelectionSet : Selection list
    } with

        member x.FragmentOrParentType =
            x.FragmentType
            |> ValueOption.map _.TypeCondition
            |> ValueOption.defaultValue x.ParentType

    /// Whether the type is the root type of queries, the only one that has __schema and __type
    let private isQueryType (schemaInfo : SchemaInfo) (itype : IntrospectionType) =
        schemaInfo.QueryType
        |> ValueOption.exists (fun queryType -> queryType.Name = itype.Name)

    /// <summary>
    /// <para>
    /// The definition of <c>__schema</c> or <c>__type</c> on the query type. The type has these fields without declaring them,
    /// so the introspection does not list them,
    /// see <see href="https://spec.graphql.org/September2025/#sec-Schema-Introspection"/>.
    /// </para>
    /// <para>
    /// Without a definition such a field has no type and no arguments in the selection information, so no rule sees what is
    /// selected below it or passed to it. <c>__typename</c> is not here: every composite type has it, and it takes nothing
    /// and has nothing below it.
    /// </para>
    /// <para>
    /// There is none for another name or another parent type, and none when the schema lacks a type of the definition.
    /// </para>
    /// </summary>
    let private tryFindMetaField (schemaInfo : SchemaInfo) (parentType : IntrospectionType) (name : string) =
        /// A field of the introspection with the asked name, described the way the schema describes its own fields
        let metaField (fieldType : IntrospectionTypeRef) (args : IntrospectionInputVal[]) : IntrospectionField = {
            Name = name
            Description = ValueNone
            Args = args
            Type = fieldType
            IsDeprecated = false
            DeprecationReason = ValueNone
        }

        /// A reference to the type of the given name, when the schema has it
        let tryNamedRef (typeName : string) =
            schemaInfo.TryGetTypeByName typeName
            |> ValueOption.ofOption
            |> ValueOption.map IntrospectionTypeRef.Named

        match name with
        // __schema: __Schema!
        | "__schema" when isQueryType schemaInfo parentType ->
            tryNamedRef "__Schema"
            |> ValueOption.map (fun schemaType -> metaField (IntrospectionTypeRef.NonNull schemaType) [||])
        // __type (name: String!): __Type, which is nullable, as there may be no type of that name
        | "__type" when isQueryType schemaInfo parentType -> voption {
            let! typeType = tryNamedRef "__Type"
            let! stringType = tryNamedRef "String"
            let nameArgument = {
                Name = "name"
                Description = ValueNone
                Type = IntrospectionTypeRef.NonNull stringType
                DefaultValue = ValueNone
            }
            return metaField typeType [| nameArgument |]
          }
        | _ -> ValueNone

    let private tryFindInArrayOption (finder : 'T -> bool) = ValueOption.bind (Array.vtryFind finder)

    /// <summary>
    /// What identifies a selection of a field for the checks that are made once for all the selections of it: the field that is
    /// selected, the type that it is selected on, the type that a fragment which brings it is spread on, whether a fragment brings
    /// it into the selection set, and the name of that fragment, if it has one.
    /// </summary>
    /// <remarks>
    /// A struct, so that the identity of a selection takes no memory, and without equality of its own: the field has to be
    /// compared by reference, which only <see cref="selectedFieldComparer"/> does.
    /// </remarks>
    [<Struct; NoEquality; NoComparison>]
    type private SelectedField = {
        /// The field as it is written in the document
        Field : Field
        /// The name of the type that the field is selected on, which is the type condition of the fragment that brings it, if any
        TypeName : string
        /// The name of the type of the selection set that holds the field, or of the one that the fragment which brings the field
        /// is spread into. Whether a fragment can be spread there depends on it
        ParentTypeName : string
        /// Whether a fragment brings the field into the selection set
        InFragment : bool
        /// The name of the named fragment that brings the field, which an error about the fragment names
        FragmentName : string voption
    }

    /// Combines the hash codes of the parts of a key. The netstandard2.0 build has no System.HashCode, so it hashes a tuple
    /// of the parts there.
    [<AbstractClass; Sealed>]
    type private Hash =
#if NETSTANDARD2_0
        static member Combine (first : int, second : int) = (struct (first, second)).GetHashCode ()
        static member Combine (first : int, second : int, third : int) = (struct (first, second, third)).GetHashCode ()
        static member Combine (first : int, second : int, third : int, fourth : bool, fifth : int) =
            (struct (first, second, third, fourth, fifth)).GetHashCode ()
#else
        static member Combine (first : int, second : int) = HashCode.Combine (first, second)
        static member Combine (first : int, second : int, third : int) = HashCode.Combine (first, second, third)
        static member Combine (first : int, second : int, third : int, fourth : bool, fifth : int) =
            HashCode.Combine (first, second, third, fourth, fifth)
#endif

    /// <summary>
    /// Compares fields of the document along with the types that they are selected on. Selections with the same identity
    /// pass or fail a check alike, however many fragment spreads bring the field into them.
    /// </summary>
    /// <remarks>
    /// <para>
    /// The field is compared by reference, as equal fields written twice are two selections of the document. The type and the
    /// name of the fragment are part of the identity because a document built in code may select one field object on different
    /// types, or in different fragments.
    /// </para>
    /// <para>
    /// The name of the fragment is compared by reference as well: its spreads are inlined under the string of its definition,
    /// see <see cref="getSelectionSetInfo"/>, and going through a long name for each field of the fragment made validation
    /// quadratic in the size of the document. The name of the type is the string of the schema.
    /// </para>
    /// </remarks>
    let private selectedFieldComparer =
        HashIdentity.FromFunctions<SelectedField>
            (fun selected ->
                Hash.Combine (
                    LanguagePrimitives.PhysicalHash selected.Field,
                    StringComparer.Ordinal.GetHashCode selected.TypeName,
                    StringComparer.Ordinal.GetHashCode selected.ParentTypeName,
                    selected.InFragment,
                    LanguagePrimitives.PhysicalHash (ValueOption.toObj selected.FragmentName)
                )
            )
            (fun selected other ->
                LanguagePrimitives.PhysicalEquality selected.Field other.Field
                && selected.InFragment = other.InFragment
                && LanguagePrimitives.PhysicalEquality
                    (ValueOption.toObj selected.FragmentName)
                    (ValueOption.toObj other.FragmentName)
                && String.Equals (selected.TypeName, other.TypeName, StringComparison.Ordinal)
                && String.Equals (selected.ParentTypeName, other.ParentTypeName, StringComparison.Ordinal)
            )

    let private selectedField (selection : SelectionInfo) : SelectedField = {
        Field = selection.Field
        TypeName = selection.FragmentOrParentType.Name
        ParentTypeName = selection.ParentType.Name
        InFragment = selection.FragmentType.IsSome
        FragmentName = selection.FragmentSpreadName
    }

    /// The rest of the path after the prefix, when the path starts with it
    let rec private tryRemovePrefix (prefix : obj list) (path : obj list) =
        match prefix, path with
        | [], rest -> ValueSome rest
        | expected :: prefixRest, actual :: pathRest when Object.Equals (expected, actual) -> tryRemovePrefix prefixRest pathRest
        | _ -> ValueNone

    /// <summary>
    /// The result of a check that was made for the selection at the first path, as it is for the selection of the same field at
    /// the second path: the path of an error that starts with the first path starts with the second one instead.
    /// </summary>
    /// <remarks>
    /// The paths of the errors lead from the root of the document, and those of the selections lead to it. An error that is
    /// about a field inside the selection has the path of the selection at its start, so it moves with it.
    /// </remarks>
    /// <example>
    /// <para>
    /// Both operations of this document spread the fragment, which selects <c>x</c> twice with different fields inside:
    /// </para>
    /// <code>
    /// query A { ...F } query B { ...F }
    /// fragment F on Query { x: field { z: a } x: field { z: b } }
    /// </code>
    /// <para>
    /// The two selections of <c>x</c> are compared for the fragment first, and the error that <c>z</c> refers to different
    /// fields has the path <c>F.x.z</c>. The operations get the same error without comparing the selections again: the
    /// error starts with the path <c>F.x</c> of the selection that was compared, and this start is replaced with <c>A.x</c>
    /// for the operation <c>A</c> and with <c>B.x</c> for <c>B</c>, which gives the paths <c>A.x.z</c> and <c>B.x.z</c>.
    /// </para>
    /// </example>
    let private moveResult (from : FieldPath) (target : FieldPath) (result : ValidationResult<GQLProblemDetails>) =
        match result with
        | Success -> Success
        | ValidationError errors ->
            let fromPath = List.rev from
            ValidationError (
                errors
                |> List.map (fun error ->
                    match error.Path with
                    | Include path ->
                        match tryRemovePrefix fromPath path with
                        // A new error, as the extensions of an error are not for sharing
                        | ValueSome rest -> AstError.Create (error.Message, [ yield! List.rev rest; yield! target ])
                        | ValueNone -> error
                    | Skip -> error
                )
            )

    /// <summary>
    /// The results of a check, by what the check was made for, along with the path of the selection that it was made for.
    /// </summary>
    /// <remarks>
    /// <para>
    /// A check of a selection that was made already gives its result again for the selection at another path, which is all
    /// that the selections of a field on one type differ in, without making the check once more. The result of a failure
    /// is remembered as well as that of a success: the error limit stops validation after a hundred errors, yet each of those
    /// would cost a scan of the field, such as one of its arguments.
    /// </para>
    /// <para>
    /// The result is moved to the path of the selection with <see cref="moveResult"/>, so each selection reports its own errors.
    /// </para>
    /// </remarks>
    type private RememberedResults<'Key> (comparer : IEqualityComparer<'Key>) =
        let results = Dictionary<'Key, struct (FieldPath * ValidationResult<GQLProblemDetails>)> (comparer)

        /// <summary>
        /// The result of the check for the selection at the path: the remembered one if the check was made for the key,
        /// and the one that the check gives otherwise.
        /// </summary>
        member _.GetOrCheck (key : 'Key, path : FieldPath, check : 'Argument -> ValidationResult<GQLProblemDetails>, argument : 'Argument) =
            match results.TryGetValue key with
            | true, struct (rememberedPath, result) -> moveResult rememberedPath path result
            | false, _ ->
                let result = check argument
                results[key] <- struct (path, result)
                result

    /// <summary>
    /// Makes a check of a selected field run only once for a field, however many selections it has.
    /// </summary>
    /// <remarks>
    /// A fragment brings its fields into every selection set that spreads it, so checking each selection costs the number of
    /// spreads times the size of a field, such as that of its arguments, and the document limits do not bound that product. The
    /// selections of a field on one type pass or fail alike and differ only in the path that a failure reports.
    /// </remarks>
    let private checkOncePerField (ctx : ValidationContext) (check : SelectionInfo -> ValidationResult<GQLProblemDetails>) =
        if ctx.InlinableFragments.Count = 0 then
            // Only a spread brings a field into another selection set, so without fragments there is nothing to remember
            check
        else
            let remembered = RememberedResults<SelectedField> (selectedFieldComparer)
            fun (selection : SelectionInfo) -> remembered.GetOrCheck (selectedField selection, selection.Path, check, selection)

    /// <summary>
    /// Checks the selections of one definition and all the selections below them: for the checks that cost no more than
    /// remembering their results.
    /// </summary>
    /// <remarks>
    /// A single collector gathers the errors of all the selections of the definition, a field before the fields under it, so
    /// that they share the limit on errors: when the results of a field and of the fields under it are joined instead, every
    /// level can find as many errors as it allows. Nor can a collector gather results that were made before it started: once
    /// one of the collections that made them has found more errors than are reported, the others do not collect anything.
    /// </remarks>
    let private onSelectionsAndBelow (check : SelectionInfo -> ValidationResult<GQLProblemDetails>) (selectionSet : SelectionInfo list) =
        seq {
            // Not sized: how deep the walk goes is known only by the walk
            let pending = Stack<SelectionInfo list> ()
            pending.Push selectionSet
            while pending.Count > 0 do
                match pending.Pop () with
                | [] -> ()
                | selection :: rest ->
                    if not rest.IsEmpty then
                        pending.Push rest
                    yield selection
                    // The selections under the one that is checked come before those that follow it
                    if not selection.SelectionSet.IsEmpty then
                        pending.Push selection.SelectionSet
        }
        |> ValidationResult.collect check

    /// Checks every selection of the document
    let private onEverySelection (ctx : ValidationContext) (check : SelectionInfo -> ValidationResult<GQLProblemDetails>) =
        ctx.Definitions
        |> ValidationResult.collect (fun def -> def.SelectionSet |> onSelectionsAndBelow check)

    /// Checks every selected field of the document, each once however many fragment spreads select it
    let private onAllSelections (ctx : ValidationContext) (onSelection : SelectionInfo -> ValidationResult<GQLProblemDetails>) =
        onEverySelection ctx (checkOncePerField ctx onSelection)

    let rec private getFragSelectionSetInfo
        (visitedFragments : string list)
        (fragmentTypeInfo : FragmentTypeInfo)
        (fragmentSelectionSet : Selection list)
        (parentCtx : SelectionInfoContext)
        =
        match fragmentTypeInfo with
        | Inline fragType ->
            let fragCtx = {
                parentCtx with
                    ParentType = parentCtx.FragmentOrParentType
                    FragmentType = ValueSome (Inline fragType)
                    SelectionSet = fragmentSelectionSet
            }
            getSelectionSetInfo visitedFragments fragCtx
        | Spread (fragName, _, _) when List.contains fragName visitedFragments -> []
        | Spread (fragName, directives, fragType) ->
            let fragCtx = {
                parentCtx with
                    ParentType = parentCtx.FragmentOrParentType
                    FragmentType = ValueSome (Spread (fragName, directives, fragType))
                    SelectionSet = fragmentSelectionSet
            }
            getSelectionSetInfo (fragName :: visitedFragments) fragCtx

    and private getSelectionSetInfo (visitedFragments : string list) (ctx : SelectionInfoContext) : SelectionInfo list =
        // When building the selection info, we should not raise any error when a type referred by the document
        // is not found in the schema. Not found types are validated in another validation, without the need of the
        // selection info to do it. Info types are helpers to validate against their schema types when the match is found.
        // Because of that, whenever a field or fragment type does not have a matching type in the schema, we skip the selection production.
        ctx.SelectionSet
        |> List.collect (function
            | Field field ->
                let introspectionField =
                    ctx.FragmentOrParentType.Fields
                    |> tryFindInArrayOption (fun f -> f.Name = field.Name)
                    |> ValueOption.orElseWith (fun () -> tryFindMetaField ctx.Schema ctx.FragmentOrParentType field.Name)
                let inputValues = introspectionField |> ValueOption.map (fun f -> f.Args)
                let fieldTypeRef = introspectionField |> ValueOption.map (fun f -> f.Type)
                let fieldPath = box field.AliasOrName :: ctx.Path
                let fieldSelectionSet =
                    voption {
                        let! fieldTypeRef = fieldTypeRef
                        let! fieldType = ctx.Schema.TryGetTypeByRef fieldTypeRef
                        let fieldCtx = {
                            ctx with
                                ParentType = fieldType
                                FragmentType = ValueNone
                                Path = fieldPath
                                SelectionSet = field.SelectionSet
                        }
                        return getSelectionSetInfo visitedFragments fieldCtx
                    }
                    |> ValueOption.defaultValue []
                {
                    Field = field
                    SelectionSet = fieldSelectionSet
                    FieldType = fieldTypeRef
                    ParentType = ctx.ParentType
                    FragmentType = ctx.FragmentType |> ValueOption.map _.TypeCondition
                    FragmentSpreadName = ctx.FragmentType |> ValueOption.bind _.Name
                    InputValues = inputValues |> ValueOption.defaultValue [||]
                    Path = fieldPath
                }
                |> List.singleton
            | InlineFragment inlineFrag ->
                // An inline fragment without a type condition applies to its parent type
                let fragType =
                    match inlineFrag.TypeCondition with
                    | ValueSome typeCondition -> ctx.Schema.TryGetTypeByName typeCondition |> ValueOption.ofOption
                    | ValueNone -> ValueSome ctx.FragmentOrParentType
                fragType
                |> ValueOption.map (fun fragType -> getFragSelectionSetInfo visitedFragments (Inline fragType) inlineFrag.SelectionSet ctx)
                |> ValueOption.defaultValue List.empty
            | FragmentSpread fragSpread ->
                voption {
                    let! fragDef =
                        match ctx.Fragments.TryGetValue fragSpread.Name with
                        | true, fragDef -> ValueSome fragDef
                        | false, _ -> ValueNone
                    let! typeCondition = fragDef.TypeCondition
                    let! fragType = ctx.Schema.TryGetTypeByName typeCondition
                    // Named by the string of the definition, not by that of the spread: every spread then inlines the fragment
                    // under one string, which is what `selectedFieldComparer` compares
                    let! name = fragDef.Name
                    let fragType = Spread (name, fragSpread.Directives, fragType)
                    return getFragSelectionSetInfo visitedFragments fragType fragDef.SelectionSet ctx
                }
                |> ValueOption.defaultValue List.empty)

    let private getOperationDefinitions (ast : Document) =
        ast.Definitions
        |> List.vchoose (function
            | OperationDefinition x -> ValueSome x
            | _ -> ValueNone)

    let private getFragmentDefinitions (ast : Document) =
        ast.Definitions
        |> List.vchoose (function
            | FragmentDefinition x when x.Name.IsSome -> ValueSome x
            | _ -> ValueNone)

    /// The named fragments of the document by name. As in fragment spread resolution, the first definition of a name wins.
    let private getFragmentsByName (fragmentDefinitions : FragmentDefinition list) =
        // At most one entry per definition, so the dictionary never has to grow
        let fragments = Dictionary<string, FragmentDefinition> (fragmentDefinitions.Length, StringComparer.Ordinal)
        for fragment in fragmentDefinitions do
            if not (fragments.ContainsKey fragment.Name.Value) then
                fragments.Add (fragment.Name.Value, fragment)
        fragments

    /// The size of a selection set before its fragment spreads are inlined.
    [<Struct>]
    type private SelectionSetShape = {
        /// The number of fields, inline fragments and fragment spreads, nested ones included, of their directives and of the arguments of those. Counting stops once the cap that the shape is measured with is reached.
        Selections : int64
        /// The deepest nesting level, which is incomplete once the selections reach the cap; the selection set itself is level 1, and each field selection set, inline fragment, fragment spread, and list or object of an argument adds one.
        Depth : int
        /// The fragment spreads with the level of the selection set that contains each of them.
        Spreads : ResizeArray<struct (string * int)>
    }

    /// Whether the value is a list or an object, which hold other values
    let private holdsValues (value : InputValue) =
        match value with
        | ListValue _
        | ObjectValue _ -> true
        | _ -> false

    /// <summary>
    /// The list or the map that holds the items or the fields of a list or an object.
    /// </summary>
    /// <remarks>
    /// Several values can hold one list or map, so what is found in it is remembered for the list or the map and not for
    /// the value.
    /// </remarks>
    let private heldBy (value : InputValue) : obj =
        match value with
        | ListValue items -> box items
        | ObjectValue fields -> box fields
        | _ -> box value

    /// The number of the items of a list or of the fields of an object, which takes a step for each of them to count
    let private heldCount (value : InputValue) =
        match value with
        | ListValue items -> items.Length
        | ObjectValue fields -> fields.Count
        | _ -> 0

    /// The most lists, objects and items that walking a value once for each path to its lists and objects may visit
    [<Literal>]
    let private WalkBudget = 1_024

    /// <summary>
    /// The depths of the lists and objects of the values of one document that are too big to be walked once for each path to
    /// their lists and objects, by the list or the map that holds them, by reference.
    /// </summary>
    /// <remarks>
    /// Almost no document has such a value, so the dictionary is created when the first one is found.
    /// </remarks>
    [<Sealed>]
    type private ValueDepths () =
        let mutable measured : Dictionary<obj, int> voption = ValueNone

        /// The depths of the lists and objects that were measured, which is empty until a value is too big to be walked
        member _.Measured =
            match measured with
            | ValueSome depths -> depths
            | ValueNone ->
                // Not sized: how many lists and objects there are is known only once they are walked
                let depths = Dictionary<obj, int> (HashIdentity.Reference)
                measured <- ValueSome depths
                depths

        /// <summary>
        /// The depth of the list or the object when it was measured, without creating the dictionary of
        /// <see cref="Measured"/> when nothing was.
        /// </summary>
        member _.TryGetMeasured (value : InputValue) =
            match measured with
            | ValueSome depths ->
                match depths.TryGetValue (heldBy value) with
                | true, depth -> ValueSome depth
                | _ -> ValueNone
            | ValueNone -> ValueNone

    /// <summary>
    /// Counts a visit for each of the items of a list and puts the lists and objects among them on the stack, one level below
    /// the list, until the visits exceed <see cref="WalkBudget"/>, which leaves the rest of the items alone. Returns the number
    /// of the visits.
    /// </summary>
    let rec private pushItems (pending : Stack<struct (InputValue * int)>) (depth : int) (visited : int) (items : InputValue list) =
        match items with
        | item :: rest when visited <= WalkBudget ->
            if holdsValues item then
                pending.Push (struct (item, depth + 1))
            pushItems pending depth (visited + 1) rest
        | _ -> visited

    /// <summary>
    /// The number of lists and objects that hold one another in the value, found with a stack instead of by recursion, or
    /// nothing when the walk visits more than <see cref="WalkBudget"/> lists, objects and items.
    /// </summary>
    /// <remarks>
    /// <para>
    /// The walk visits a list or an object once for each path to it, which is as many times as it is held, so a value that
    /// holds the same list or object over and over takes long. Almost all values are small, and a stack is all that walking
    /// them takes.
    /// </para>
    /// <para>
    /// A list or an object that was measured already is not entered again, so a value that holds a big one costs a lookup,
    /// however many values do. A walk gives up once it exceeds the budget, and its result is then nothing, even when no list or
    /// object is left on the stack: it has not looked at the rest of the list or the object, so the depth that it found is not
    /// complete. A list is left in the middle, while the fold over the fields of an object cannot be stopped, so it only stops
    /// putting the fields on the stack.
    /// </para>
    /// </remarks>
    let private tryWalkDepth (depths : ValueDepths) (value : InputValue) =
        let mutable deepest = 0
        let mutable visited = 0
        // Only lists and objects are put on the stack, so a list of many numbers takes no memory here. Not sized, as how many
        // lists and objects the value has is known only by the walk
        let pending = Stack<struct (InputValue * int)> ()
        pending.Push (struct (value, 1))
        while pending.Count > 0 && visited <= WalkBudget do
            let struct (current, depth) = pending.Pop ()
            visited <- visited + 1
            match depths.TryGetMeasured current with
            | ValueSome measured ->
                // The levels below it were measured, so it reaches as deep as its depth says
                deepest <- max deepest (depth - 1 + measured)
            | ValueNone ->
                deepest <- max deepest depth
                match current with
                | ListValue items -> visited <- pushItems pending depth visited items
                | ObjectValue fields ->
                    // Folded, because a lambda cannot capture the mutable count of the visits
                    visited <-
                        fields
                        |> Map.fold
                            (fun count _ field ->
                                if count > WalkBudget then
                                    count
                                else
                                    if holdsValues field then
                                        pending.Push (struct (field, depth + 1))
                                    count + 1
                            )
                            visited
                | _ -> ()
        if visited <= WalkBudget then ValueSome deepest else ValueNone

    /// Every how many items of a long list the depth of the rest of the list is remembered
    [<Literal>]
    let private RestStride = 64

    /// Puts the lists and objects that a list or an object holds directly, and that are not measured yet, on the stack. The
    /// items of a list are looked at up to the first rest of it that was measured, whose items are all measured
    let private pushUnmeasured (measured : Dictionary<obj, int>) (pending : Stack<InputValue>) (value : InputValue) =
        let push (held : InputValue) =
            if holdsValues held && not (measured.ContainsKey (heldBy held)) then
                pending.Push held
        match value with
        | ListValue items ->
            let mutable rest = items
            while not (rest.IsEmpty || measured.ContainsKey (box rest)) do
                push rest.Head
                rest <- rest.Tail
        | ObjectValue fields -> fields |> Map.iter (fun _ field -> push field)
        | _ -> ()

    /// <summary>
    /// The depth of the deepest list or object that the items hold, which are all measured, remembering the depth of the rest
    /// of a long list every <see cref="RestStride"/> items, as the depth of a list of that rest.
    /// </summary>
    /// <remarks>
    /// Lists that are built in code can each start differently and go on with the same items. Such a list is then walked up to
    /// the first remembered rest, which is at most <see cref="RestStride"/> items into what it shares, and not to its end.
    /// </remarks>
    let private deepestItem (measured : Dictionary<obj, int>) (items : InputValue list) =
        // The stretches of items before the one that is walked, each with the list that it starts and its deepest item. Not
        // sized: only walking the items tells how many there are, which is what the remembered rests spare
        let stretches = Stack<struct (InputValue list * int)> ()
        let mutable start = items
        let mutable rest = items
        let mutable walked = 0
        let mutable deepest = 0
        while not rest.IsEmpty do
            match measured.TryGetValue (box rest) with
            | true, depth ->
                deepest <- max deepest (depth - 1)
                rest <- []
            | false, _ ->
                if walked = RestStride then
                    stretches.Push (struct (start, deepest))
                    start <- rest
                    walked <- 0
                    deepest <- 0
                if holdsValues rest.Head then
                    deepest <- max deepest measured[heldBy rest.Head]
                walked <- walked + 1
                rest <- rest.Tail
        // From the last stretch to the first, each rest is as deep as the deepest item from its start on. The whole list,
        // which the first stretch starts, is remembered by the caller
        while stretches.Count > 0 do
            measured[box start] <- 1 + deepest
            let struct (earlierStart, earlierDeepest) = stretches.Pop ()
            start <- earlierStart
            deepest <- max deepest earlierDeepest
        deepest

    /// The depth of the deepest list or object that a list or an object holds directly, which are all measured
    let private deepestHeld (measured : Dictionary<obj, int>) (value : InputValue) =
        match value with
        | ListValue items -> deepestItem measured items
        | ObjectValue fields ->
            fields
            |> Map.fold (fun deepest _ field -> if holdsValues field then max deepest measured[heldBy field] else deepest) 0
        | _ -> 0

    /// <summary>
    /// The number of lists and objects that hold one another in the value, found with a stack instead of by recursion, which
    /// measures each list and object once.
    /// </summary>
    /// <remarks>
    /// A document that is built in code can hold the same list or object many times over. A list of two copies of the list
    /// below it, thirty levels deep, holds the innermost list 2^29 times, yet only thirty lists exist. So the list or the map
    /// of each value is measured once, and <paramref name="measured"/> keeps its depth, by reference, for every other value
    /// that holds it, those of the other arguments of the document as well: the work is linear in the number of different
    /// lists and maps, not in the number of ways to reach them.
    /// </remarks>
    let private measureDepth (measured : Dictionary<obj, int>) (value : InputValue) =
        // Not sized: it grows with the depth of the value, which is what is measured here
        let pending = Stack<InputValue> ()
        pending.Push value
        while pending.Count > 0 do
            let current = pending.Peek ()
            if measured.ContainsKey (heldBy current) then
                // Another list or object that holds it was measured first
                pending.Pop () |> ignore
            else
                // A list or an object waits below the lists and objects that it holds until they are measured
                let waiting = pending.Count
                pushUnmeasured measured pending current
                if pending.Count = waiting then
                    measured.Add (heldBy current, 1 + deepestHeld measured current)
                    pending.Pop () |> ignore
        measured[heldBy value]

    /// The number of lists and objects that hold one another in the value
    let private valueDepth (depths : ValueDepths) (value : InputValue) =
        if not (holdsValues value) then
            0
        else
            // The argument of every field of a document that is built in code can be the same value, which is measured once
            match depths.TryGetMeasured value with
            | ValueSome depth -> depth
            | ValueNone ->
                match tryWalkDepth depths value with
                | ValueSome depth -> depth
                | ValueNone -> measureDepth depths.Measured value

    /// The depth of the deepest value of the arguments, or zero when the values are not measured
    let private argumentsDepth (depths : ValueDepths voption) (arguments : Argument list) =
        let mutable deepest = 0
        match depths with
        | ValueSome depths ->
            for argument in arguments do
                deepest <- max deepest (valueDepth depths argument.Value)
        | ValueNone -> ()
        deepest

    let private directivesDepth (depths : ValueDepths voption) (directives : Directive list) =
        let mutable deepest = 0
        for directive in directives do
            deepest <- max deepest (argumentsDepth depths directive.Arguments)
        deepest

    /// The number of list and non-null types around the named type
    let private typeDepth (inputType : InputType) =
        let mutable current = inputType
        let mutable depth = 0
        let mutable isNamed = false
        while not isNamed do
            match current with
            | ListType inner
            | NonNullType inner ->
                current <- inner
                depth <- depth + 1
            | NamedType _ -> isNamed <- true
        depth

    /// The number of selections that the directives add: one for each of them and one for each of its arguments
    let private directiveSelections (directives : Directive list) =
        let mutable selections = 0L
        for directive in directives do
            selections <- selections + 1L + int64 directive.Arguments.Length
        selections

    // Iterative, so a deeply nested document cannot overflow the stack here. It stops once the selections reach the cap, which
    // rejects the document anyway, so that a document built in code, which can hold the same selection many times over, is not
    // visited once for each path to its selections
    let private getSelectionSetShape (selectionCap : int64) (depths : ValueDepths voption) (root : Selection list) =
        let mutable selections = 0L
        let mutable depth = 0
        // Not sized, neither is the stack: the numbers of the spreads and of the nested selection sets are known only by the
        // walk
        let spreads = ResizeArray<struct (string * int)> ()
        let pending = Stack<struct (Selection list * int)> ()
        pending.Push (struct (root, 1))
        while pending.Count > 0 && selections < selectionCap do
            let struct (selectionSet, level) = pending.Pop ()
            if not selectionSet.IsEmpty && level > depth then
                depth <- level
            for selection in selectionSet do
                // The directives of a selection are validated with their arguments wherever a spread brings it, so both count
                // along with it. The arguments of a field do not: a valid field has no more of them than the schema defines
                selections <- selections + 1L + directiveSelections selection.Directives
                depth <- max depth (level + directivesDepth depths selection.Directives)
                match selection with
                | Field field ->
                    depth <- max depth (level + argumentsDepth depths field.Arguments)
                    if not field.SelectionSet.IsEmpty then
                        pending.Push (struct (field.SelectionSet, level + 1))
                | InlineFragment fragment -> pending.Push (struct (fragment.SelectionSet, level + 1))
                | FragmentSpread spread -> spreads.Add (struct (spread.Name, level))
        { Selections = selections; Depth = depth; Spreads = spreads }

    /// Adds two counts, stopping at the cap instead of overflowing
    let private addSaturated (cap : int64) (total : int64) (count : int64) =
        if count >= cap - total then cap else total + count

    /// The shape of a fragment definition: that of its selection set, together with its directives
    let private getFragmentShape (selectionCap : int64) (depths : ValueDepths voption) (fragment : FragmentDefinition) =
        let shape = getSelectionSetShape selectionCap depths fragment.SelectionSet
        // Validation reads the directives of a fragment, their arguments included, wherever it is spread, below the level
        // of the spread, so they count along with its selections and add to its depth
        { shape with
            Selections = addSaturated selectionCap shape.Selections (directiveSelections fragment.Directives)
            Depth = max shape.Depth (directivesDepth depths fragment.Directives) }

    /// <summary>
    /// The shapes of the fragments by name, and the number of selections of all of them, saturated at the cap.
    /// </summary>
    /// <remarks>
    /// Every fragment definition is validated, so the number of selections of a document is at least the number of those of
    /// its fragments. Once that reaches the cap, the fragments that are left are not measured: the document is rejected
    /// anyway, and one built in code can hold thousands of fragments that share their selections.
    /// </remarks>
    let private getFragmentShapes
        (selectionCap : int64)
        (depths : ValueDepths voption)
        (fragments : Dictionary<string, FragmentDefinition>)
        =
        let shapes = Dictionary<string, SelectionSetShape> (fragments.Count, StringComparer.Ordinal)
        let mutable total = 0L
        use enumerator = (fragments :> seq<KeyValuePair<string, FragmentDefinition>>).GetEnumerator ()
        while total < selectionCap && enumerator.MoveNext () do
            let (KeyValue (name, fragment)) = enumerator.Current
            let shape = getFragmentShape (selectionCap - total) depths fragment
            shapes.Add (name, shape)
            total <- addSaturated selectionCap total shape.Selections
        struct (shapes, total)

    /// <summary>
    /// The names of the fragments that are part of a fragment spread cycle, including fragments that spread themselves.
    /// </summary>
    /// <remarks>
    /// Iterative Tarjan's strongly connected components algorithm, linear in the number of fragment spreads.
    /// </remarks>
    let private findCyclicFragments (shapes : Dictionary<string, SelectionSetShape>) =
        let indexes = Dictionary<string, int> (shapes.Count, StringComparer.Ordinal)
        let lowLinks = Dictionary<string, int> (shapes.Count, StringComparer.Ordinal)
        let onStack = HashSet.ordinalNames shapes.Count
        let componentStack = Stack<string> (shapes.Count)
        // Not sized: it stays empty unless the document has a cycle
        let cyclic = HashSet<string> (StringComparer.Ordinal)
        // Each entry is a fragment and the position of the next of its spreads to follow
        let pending = Stack<struct (string * int)> (shapes.Count)

        let visit (name : string) =
            let index = indexes.Count
            indexes.Add (name, index)
            lowLinks.Add (name, index)
            componentStack.Push name
            onStack.Add name |> ignore
            pending.Push (struct (name, 0))

        for root in shapes.Keys do
            if not (indexes.ContainsKey root) then
                visit root
                while pending.Count > 0 do
                    let struct (name, position) = pending.Pop ()
                    let spreads = shapes[name].Spreads
                    if position < spreads.Count then
                        pending.Push (struct (name, position + 1))
                        let struct (target, _) = spreads[position]
                        if String.Equals (target, name, StringComparison.Ordinal) then
                            // A fragment that spreads itself is a cycle without any other fragment
                            cyclic.Add name |> ignore
                        elif onStack.Contains target then
                            lowLinks[name] <- min (lowLinks[name]) (indexes[target])
                        elif shapes.ContainsKey target && not (indexes.ContainsKey target) then
                            visit target
                    else
                        if pending.Count > 0 then
                            let struct (parent, _) = pending.Peek ()
                            lowLinks[parent] <- min (lowLinks[parent]) (lowLinks[name])
                        if lowLinks[name] = indexes[name] then
                            // The fragment is the root of a strongly connected component, which is on top of the stack. The
                            // component is a cycle when it has other fragments too
                            let isCycle = not (String.Equals (componentStack.Peek (), name, StringComparison.Ordinal))
                            let mutable isRoot = false
                            while not isRoot do
                                let componentName = componentStack.Pop ()
                                onStack.Remove componentName |> ignore
                                if isCycle then
                                    cyclic.Add componentName |> ignore
                                isRoot <- String.Equals (componentName, name, StringComparison.Ordinal)
        cyclic

    /// <summary>
    /// The named fragments whose spreads are inlined while the document is validated, by name: all of them except the ones that
    /// form a cycle.
    /// </summary>
    /// <remarks>
    /// Following the spreads of a cycle inlines every simple path through it, which grows factorially with the size of the cycle.
    /// The cycles themselves are reported by <see cref="validateFragmentsMustNotFormCycles"/>.
    /// </remarks>
    let private getInlinableFragments (fragmentDefinitions : FragmentDefinition list) =
        let fragments = getFragmentsByName fragmentDefinitions
        // The cycles are found in the complete shapes of the fragments, which are not too big to be traversed: the validation
        // of a document starts with measuring it. Only their spreads are needed here, so their values are not measured again
        let struct (shapes, _) = getFragmentShapes Int64.MaxValue ValueNone fragments
        for name in findCyclicFragments shapes do
            fragments.Remove name |> ignore
        fragments

    /// <summary>
    /// The number of selections, counting their directives, those of the spread fragments included, and the arguments of the
    /// directives, and the nesting depth that validating the document inlines, the number saturated at
    /// <paramref name="selectionCap"/>.
    /// </summary>
    /// <remarks>
    /// <para>
    /// Every operation and fragment definition is counted with its fragment spreads inlined, as
    /// <see cref="getValidationContext"/> builds them. Spreads of fragments that form a cycle are not inlined, but some rules
    /// follow them for each operation, visiting every fragment once, so an operation that reaches a cycle also counts all the
    /// fragments of the document once.
    /// </para>
    /// <para>
    /// The count of each fragment is computed once (as in Apollo Server's <c>RecursiveSelectionsLimit</c> rule),
    /// and the traversal is iterative, so neither an exponential fragment bomb nor a long chain of fragments can stall
    /// or overflow it.
    /// </para>
    /// <para>
    /// Each selection set is traversed only until the selections of the document reach the cap, so a document built in code
    /// that shares the same selections many times over is not traversed once for each path to them, nor once for each of the
    /// definitions that hold them. The depth of a document whose selections reach the cap is not complete, and it is rejected
    /// for its selections anyway.
    /// </para>
    /// </remarks>
    let internal measureDocument (selectionCap : int64) (ast : Document) : struct (int64 * int) =
        let fragments = getFragmentDefinitions ast |> getFragmentsByName
        let depths = ValueDepths ()
        let struct (shapes, allFragmentSelections) = getFragmentShapes selectionCap (ValueSome depths) fragments
        // Past the cap, the document is rejected however its fragments are spread
        if allFragmentSelections >= selectionCap then
            struct (selectionCap, 0)
        else

        let cyclic = findCyclicFragments shapes
        let isInlined name = shapes.ContainsKey name && not (cyclic.Contains name)
        let inlined = Dictionary<string, struct (int64 * int * bool)> (shapes.Count, StringComparer.Ordinal)

        // Requires the inlined size of every inlined spread target to be known already
        let inlineSpreads (shape : SelectionSetShape) =
            let mutable selections = shape.Selections
            let mutable depth = shape.Depth
            let mutable reachesCycle = false
            for spread in shape.Spreads do
                let struct (target, level) = spread
                if isInlined target then
                    let struct (targetSelections, targetDepth, targetReachesCycle) = inlined[target]
                    selections <- addSaturated selectionCap selections targetSelections
                    depth <- max depth (level + targetDepth)
                    reachesCycle <- reachesCycle || targetReachesCycle
                else
                    reachesCycle <- reachesCycle || cyclic.Contains target
            struct (selections, depth, reachesCycle)

        // The fragments that are still to be inlined, each above those that spread it. Not sized: it holds only the fragments
        // that wait for their targets
        let pending = Stack<string> ()

        let pushMissingTargets (shape : SelectionSetShape) =
            let mutable pushed = false
            for spread in shape.Spreads do
                let struct (target, _) = spread
                if isInlined target && not (inlined.ContainsKey target) then
                    pending.Push target
                    pushed <- true
            pushed

        let measure (shape : SelectionSetShape) =
            // Post-order over the spread targets, which form no cycle, so this terminates
            pushMissingTargets shape |> ignore
            while pending.Count > 0 do
                let name = pending.Peek ()
                if inlined.ContainsKey name then
                    pending.Pop () |> ignore
                else
                    let nameShape = shapes[name]
                    if not (pushMissingTargets nameShape) then
                        pending.Pop () |> ignore
                        inlined.Add (name, inlineSpreads nameShape)
            inlineSpreads shape

        let shapeOf (definition : Definition) (remaining : int64) =
            match definition with
            // The shapes of the fragments are known, except of one whose name an earlier fragment has
            | FragmentDefinition fragment when
                fragment.Name.IsSome
                && LanguagePrimitives.PhysicalEquality fragments[fragment.Name.Value] fragment
                ->
                shapes[fragment.Name.Value]
            | FragmentDefinition fragment -> getFragmentShape remaining (ValueSome depths) fragment
            | _ -> getSelectionSetShape remaining (ValueSome depths) definition.SelectionSet

        let mutable selections = 0L
        let mutable depth = 0
        use definitions = (ast.Definitions :> seq<Definition>).GetEnumerator ()
        // Once the selections reach the cap, the definitions that are left cannot change the outcome
        while selections < selectionCap && definitions.MoveNext () do
            let definition = definitions.Current
            let struct (definitionSelections, definitionDepth, reachesCycle) = measure (shapeOf definition (selectionCap - selections))
            selections <- addSaturated selectionCap selections definitionSelections
            depth <- max depth definitionDepth
            // Validation follows everything that can nest by recursion, not only the selections
            depth <- max depth (directivesDepth (ValueSome depths) definition.Directives)
            match definition with
            | OperationDefinition operation ->
                if reachesCycle then
                    selections <- addSaturated selectionCap selections allFragmentSelections
                for variable in operation.VariableDefinitions do
                    depth <- max depth (typeDepth variable.Type)
                    match variable.DefaultValue with
                    | Some defaultValue -> depth <- max depth (valueDepth depths defaultValue)
                    | None -> ()
            | _ -> ()
        struct (selections, depth)

    /// <summary>
    /// Rejects a document whose validation would inline more selections or nest deeper than allowed,
    /// before any validation context is built for it.
    /// </summary>
    /// <remarks>
    /// Validating and planning a document follow it by recursion, so a deeply nested one that fails this check would overflow
    /// the stack, which terminates the process. The check itself never recurses.
    /// </remarks>
    let internal checkDocumentLimits (maxRecursiveSelections : int) (maxNestingDepth : int) (ast : Document) =
        let struct (selections, depth) = measureDocument (int64 maxRecursiveSelections + 1L) ast
        if selections > int64 maxRecursiveSelections then
            AstError.AsResult $"The document recursively requests too many selections (more than %i{maxRecursiveSelections})."
        elif depth > maxNestingDepth then
            AstError.AsResult $"The document is nested too deeply once fragment spreads are inlined (more than %i{maxNestingDepth} levels)."
        else
            Success

    /// Prepare a ValidationContext for the given Document and SchemaInfo to make validation operations easier.
    let internal getValidationContext (schemaInfo : SchemaInfo) (ast : Document) =
        let fragmentDefinitions = getFragmentDefinitions ast
        let inlinableFragments = getInlinableFragments fragmentDefinitions
        let fragmentInfos =
            fragmentDefinitions
            |> List.vchoose (fun def -> voption {
                let! typeCondition = def.TypeCondition
                let! fragType = schemaInfo.TryGetTypeByName typeCondition
                let fragCtx = {
                    Schema = schemaInfo
                    Fragments = inlinableFragments
                    ParentType = fragType
                    FragmentType = ValueSome (Spread (def.Name.Value, def.Directives, fragType))
                    Path = [ def.Name.Value ]
                    SelectionSet = def.SelectionSet
                }
                return FragmentDefinitionInfo { Definition = def; SelectionSet = getSelectionSetInfo [] fragCtx }
            })
        let operationInfos =
            getOperationDefinitions ast
            |> List.vchoose (fun def -> voption {
                let! parentType = schemaInfo.TryGetOperationType def.OperationType
                let path = def.Name |> ValueOption.map box |> ValueOption.toList
                let opCtx = {
                    Schema = schemaInfo
                    Fragments = inlinableFragments
                    ParentType = parentType
                    FragmentType = ValueNone
                    Path = path
                    SelectionSet = def.SelectionSet
                }
                return OperationDefinitionInfo { Definition = def; SelectionSet = getSelectionSetInfo [] opCtx }
            })
        {
            Definitions = fragmentInfos @ operationInfos
            Schema = schemaInfo
            Document = ast
            InlinableFragments = inlinableFragments
        }

    /// <summary>
    /// Reports each name that is given more than once, in the order of their first occurrence, along with the number of its
    /// occurrences.
    /// </summary>
    /// <param name="atMost">The number of the names, or a number that it does not exceed.</param>
    /// <param name="names">The names, each as often as it is given.</param>
    /// <param name="report">The error of a name that is given more than once.</param>
    let private collectRepeatedNames
        (atMost : int)
        (names : string seq)
        (report : string -> int -> ValidationResult<GQLProblemDetails>)
        =
        // Most fields have one argument or none, which can not repeat, so nothing is built for them
        if atMost < 2 then
            Success
        else
            // Counted in one pass: counting every name against all of them is quadratic in their number
            let counts = Dictionary<string, int> (atMost, StringComparer.Ordinal)
            let firstOccurrences = ResizeArray<string> (atMost)
            for name in names do
                match counts.TryGetValue name with
                | true, count -> counts[name] <- count + 1
                | false, _ ->
                    counts.Add (name, 1)
                    firstOccurrences.Add name
            firstOccurrences
            |> ValidationResult.collect (fun name ->
                match counts[name] with
                | 1 -> Success
                | count -> report name count
            )

    /// Reports, in the order of their first definition, the operation names defined more than once.
    let internal validateOperationNameUniqueness (ctx : ValidationContext) =
        let definitions = ctx.Document.Definitions
        let names = seq {
            for definition in definitions do
                match definition with
                | OperationDefinition { Name = ValueSome name } -> name
                | _ -> ()
        }
        collectRepeatedNames definitions.Length names (fun name count ->
            AstError.AsResult $"Operation '%s{name}' has %i{count} definitions. Each operation name must be unique."
        )

    let internal validateLoneAnonymousOperation (ctx : ValidationContext) =
        let operations = ctx.OperationDefinitions |> List.map _.Definition
        let unamed = operations |> List.filter _.Name.IsNone
        if unamed.Length = 0 then
            Success
        elif unamed.Length = 1 && operations.Length = 1 then
            Success
        else
            AstError.AsResult
                "An anonymous operation must be the only operation in a document. This document has at least one anonymous operation and more than one operation."

    let internal validateSubscriptionSingleRootField (ctx : ValidationContext) =
        // Only a subscription needs them. Unlike the fragments that are inlined, they include those of a cycle, which the walk
        // below follows once
        let fragments = lazy (getFragmentDefinitions ctx.Document |> getFragmentsByName)
        ctx.Document.Definitions
        |> ValidationResult.collect (function
            | OperationDefinition def when def.OperationType = Subscription ->
                // As in CollectFields, each fragment is collected once per operation, those that form a cycle included,
                // and fields are grouped by response name.
                // The selections are walked depth first with a stack: following the spreads by recursion would nest once
                // for every fragment of a chain
                // Not sized, these collections and the stack: a valid subscription has one response name, and the numbers of
                // the fragments and of the nested selections are known only by the walk
                let visitedFragments = HashSet<string> (StringComparer.Ordinal)
                let responseNames = HashSet<string> (StringComparer.Ordinal)
                let namesInWalkOrder = ResizeArray<string> ()
                // A subscription has no source for an introspection field, whatever it is called in the response
                let mutable introspectionField = ValueNone
                let pending = Stack<Selection list> ()
                pending.Push def.SelectionSet
                while pending.Count > 0 do
                    match pending.Pop () with
                    | [] -> ()
                    | selection :: rest ->
                        pending.Push rest
                        match selection with
                        | Field field ->
                            if introspectionField.IsNone && field.Name.StartsWith ("__", StringComparison.Ordinal) then
                                introspectionField <- ValueSome field.Name
                            if responseNames.Add field.AliasOrName then
                                namesInWalkOrder.Add field.AliasOrName
                        | InlineFragment frag -> pending.Push frag.SelectionSet
                        | FragmentSpread spread when visitedFragments.Add spread.Name ->
                            match fragments.Value.TryGetValue spread.Name with
                            | true, frag -> pending.Push frag.SelectionSet
                            | false, _ -> ()
                        | FragmentSpread _ -> ()
                if namesInWalkOrder.Count <= 1 then
                    match introspectionField with
                    | ValueSome name ->
                        AstError.AsResult $"A subscription operation cannot select the introspection field '%s{name}' at its root."
                    | ValueNone -> Success
                else
                    // The message lists the names last found first
                    let fieldNames = String.Join (", ", Seq.rev namesInWalkOrder)
                    match def.Name with
                    | ValueSome operationName ->
                        AstError.AsResult
                            $"Subscription operations should have only one root field. Operation '%s{operationName}' has %i{namesInWalkOrder.Count} fields (%s{fieldNames})."
                    | ValueNone ->
                        AstError.AsResult
                            $"Subscription operations should have only one root field. Operation has %i{namesInWalkOrder.Count} fields (%s{fieldNames})."
            | _ -> Success)

    let internal validateSelectionFieldTypes (ctx : ValidationContext) =
        onAllSelections ctx (fun selection ->
            // Every composite type has __typename, only the query type has the other fields of the introspection
            let isMetaField =
                match selection.Field.Name with
                | "__schema"
                | "__type" -> isQueryType ctx.Schema selection.FragmentOrParentType
                | name -> metaTypeFields.ContainsKey name
            if isMetaField then
                Success
            else
                let exists =
                    selection.FragmentOrParentType.Fields
                    |> ValueOption.map (Array.exists (fun f -> f.Name = selection.Field.Name))
                    |> ValueOption.defaultValue false
                if not exists then
                    AstError.AsResult (
                        $"Field '%s{selection.Field.Name}' is not defined in schema type '%s{selection.FragmentOrParentType.Name}'.",
                        selection.Path
                    )
                else
                    Success)

    /// <summary>
    /// The object types of the selection sets that hold a field and the fields it is selected under, with none for a
    /// selection set of an interface or a union.
    /// </summary>
    /// <remarks>
    /// <para>
    /// Two fields have to have the same name and arguments only when no level of their paths names two different object
    /// types: fields of different object types are never part of the same object of a response.
    /// </para>
    /// <para>
    /// A path has a single instance, so that fields selected under the same object types are compared once.
    /// </para>
    /// </remarks>
    [<Sealed>]
    type private ObjectTypePath
        /// <param name="parent">The path of the field whose selection set holds the field of this path.</param>
        /// <param name="objectType">The object type of that selection set, none for an interface or a union.</param>
        (parent : ObjectTypePath voption, objectType : string voption) =

        let length =
            match parent with
            | ValueSome (parent : ObjectTypePath) -> parent.Length + 1
            | ValueNone -> 1

        member _.Parent = parent
        member _.ObjectType = objectType

        /// The number of levels of the path
        member _.Length : int = length

        /// The object types of all the levels, the outermost one first
        member this.ToImmutableArray () : ImmutableArray<string voption> =
            let objectTypes = Array.zeroCreate length
            let mutable level = ValueSome this
            while level.IsSome do
                objectTypes[level.Value.Length - 1] <- level.Value.ObjectType
                level <- level.Value.Parent
            // Wraps the new array instead of copying it: nothing else refers to it
            ImmutableCollectionsMarshal.AsImmutableArray objectTypes

    /// <summary>
    /// A field selected under a response name, as <see cref="EarlierFields"/> keeps it.
    /// </summary>
    [<Struct>]
    type private IndexedField = {
        /// The field.
        Field : SelectionInfo
        /// A number that fields with the same name and arguments share.
        Signature : int
        /// The position of the field among the fields it was added after, so that an earlier field has a lower one.
        Order : int
    }

    /// <summary>
    /// A node of <see cref="EarlierFields"/>: the fields whose paths lead to it through the same object types, outermost
    /// level first.
    /// </summary>
    /// <remarks>
    /// A node knows the first field below it and the first one below it with another signature than the first one, which
    /// is enough to tell the first field below it with a signature that is not a given one.
    /// </remarks>
    [<Sealed>]
    type private PathNode () =

        let mutable first : IndexedField voption = ValueNone
        let mutable firstWithOtherSignature : IndexedField voption = ValueNone
        let mutable objectChildren : Dictionary<string, PathNode> voption = ValueNone
        let mutable abstractChild : PathNode voption = ValueNone

        /// Remembers a field added below the node
        member _.Record (field : IndexedField) =
            match first with
            | ValueNone -> first <- ValueSome field
            | ValueSome first when firstWithOtherSignature.IsNone && first.Signature <> field.Signature ->
                firstWithOtherSignature <- ValueSome field
            | ValueSome _ -> ()

        /// The first field added below the node whose signature is not the given one
        member _.FirstWithOtherSignature (signature : int) =
            match first with
            | ValueSome first when first.Signature <> signature -> ValueSome first
            | ValueSome _ -> firstWithOtherSignature
            | ValueNone -> ValueNone

        /// The node of the fields whose next level is the object type, or an interface or a union when there is none
        member _.GetOrAddChild (objectType : string voption) =
            match objectType with
            | ValueSome objectType ->
                let children =
                    match objectChildren with
                    | ValueSome children -> children
                    | ValueNone ->
                        // Not sized: how many object types follow the node is not known
                        let children = Dictionary<string, PathNode> (StringComparer.Ordinal)
                        objectChildren <- ValueSome children
                        children
                match children.TryGetValue objectType with
                | true, child -> child
                | false, _ ->
                    let child = PathNode ()
                    children.Add (objectType, child)
                    child
            | ValueNone ->
                match abstractChild with
                | ValueSome child -> child
                | ValueNone ->
                    let child = PathNode ()
                    abstractChild <- ValueSome child
                    child

        /// <summary>
        /// The first field below the node whose path can be of the same object of a response as the rest of the path, and
        /// whose signature is not the given one, unless <paramref name="best"/> is an earlier field.
        /// </summary>
        /// <param name="path">The object types of the path, see <see cref="ObjectTypePath.ToImmutableArray"/>.</param>
        /// <param name="level">The position in the path of the first level that is left.</param>
        /// <param name="signature">The signature that the field must not have.</param>
        /// <param name="best">The earliest field found so far.</param>
        member this.FindConflict (path : ImmutableArray<string voption>, level : int, signature : int, best : IndexedField voption) =
            match this.FirstWithOtherSignature signature with
            | ValueNone -> best
            // Nothing below the node comes before the best field found
            | ValueSome earliest when best.IsSome && earliest.Order >= best.Value.Order -> best
            | ValueSome earliest when level = path.Length -> ValueSome earliest
            | ValueSome _ ->
                let mutable best = best
                // Fields of different object types are never of the same object, whereas an interface or a union
                // allows every object type
                match objectChildren, path[level] with
                | ValueSome children, ValueSome objectType ->
                    match children.TryGetValue objectType with
                    | true, child -> best <- child.FindConflict (path, level + 1, signature, best)
                    | false, _ -> ()
                | ValueSome children, ValueNone ->
                    for child in children.Values do
                        best <- child.FindConflict (path, level + 1, signature, best)
                | ValueNone, _ -> ()
                match abstractChild with
                | ValueSome child -> best <- child.FindConflict (path, level + 1, signature, best)
                | ValueNone -> ()
                best

    /// <summary>
    /// The fields of one response name found so far, indexed by the object types of their paths, so that a field is
    /// compared only with the earlier fields whose paths allow it to be of the same object of a response.
    /// </summary>
    /// <remarks>
    /// <para>
    /// Two fields can be of the same object of a response unless a level of their paths names two different object types:
    /// the index is a trie over those levels, with a node for the fields selected under an interface or a union at a level,
    /// which can be of any object type.
    /// </para>
    /// <para>
    /// Comparing a field with every earlier field instead takes time quadratic in the number of fields, even when the
    /// fields with other arguments are selected under different object types, and so cannot conflict.
    /// </para>
    /// <para>
    /// The index does not make every document linear: a field selected under an interface or a union at a level can be of
    /// the same object as the fields under any object type of that level, so finding its conflict visits all their nodes
    /// that hold a field with another signature. The levels are counted from the root of the operation, so a node stands for
    /// at least one selection of the document, and a lookup visits no more nodes than the document has selections. Counted
    /// from the innermost level, every field would have nodes of its own for all the levels above it. The selections that a
    /// document may have, see <see cref="DocumentLimitsDefaults.MaxRecursiveSelections"/>, thus bound the visits of all the
    /// lookups to a fraction of a second.
    /// </para>
    /// </remarks>
    [<Sealed>]
    type private EarlierFields () =

        let root = PathNode ()
        let mutable count = 0

        /// Adds the field with the object types of its path after those added so far
        member _.Add (field : SelectionInfo, path : ImmutableArray<string voption>, signature : int) =
            let indexed = { Field = field; Signature = signature; Order = count }
            count <- count + 1
            let mutable node = root
            node.Record indexed
            for objectType in path do
                node <- node.GetOrAddChild objectType
                node.Record indexed

        /// The earliest field added that can be of the same object as the field and has another signature
        member _.FindConflict (path : ImmutableArray<string voption>, signature : int) =
            root.FindConflict (path, 0, signature, ValueNone)

    /// Orders the names and arguments of fields. The structural comparer of F# boxes both struct tuples for every comparison.
    let private signatureComparer =
        Comparer<struct (string * Argument list)>.Create (fun struct (name, arguments) struct (otherName, otherArguments) ->
            match String.CompareOrdinal (name, otherName) with
            | 0 -> compare arguments otherArguments
            | order -> order
        )

    /// <summary>
    /// The state of the field selection merging rule for one document.
    /// </summary>
    /// <remarks>
    /// The rule stops once it has found more errors than validation reports.
    /// </remarks>
    type private FieldMergingState
        /// <param name="maxErrors">The number of errors validation reports; the rule stops once it has found more.</param>
        (maxErrors : int) =

        // Neither these nor the numbers of the signatures are sized: the distinct paths and fields are known only by the walk
        let paths = Dictionary<struct (ObjectTypePath voption * string voption), ObjectTypePath> ()
        // The structural hash of F# forgets the first items of a long list, so thousands of lists can be made to share a hash
        // code: the names and arguments of fields are numbered through a sorted dictionary instead, once for every field of
        // the document however often it is inlined
        let signatures = SortedDictionary<struct (string * Argument list), int> (signatureComparer)
        let fieldSignatures = Dictionary<Field, int> (HashIdentity.Reference)

        member val ErrorCount = 0 with get, set
        member this.IsOverBudget = this.ErrorCount > maxErrors
        member this.Report (message : string, path : FieldPath) =
            this.ErrorCount <- this.ErrorCount + 1
            AstError.AsResult (message, path)

        /// <summary>
        /// The items, up to the one after which the rule is over the budget: the items after it are not enumerated.
        /// </summary>
        /// <remarks>
        /// <see cref="ValidationResult.collect"/> counts the errors of the items it is given only, whereas the budget is
        /// that of the rule: the groups of fields that precede a group may have used it up, or nearly.
        /// </remarks>
        member this.WithinBudget (items : 'T seq) = items |> Seq.takeWhile (fun _ -> not this.IsOverBudget)

        /// The path of a field selected under the field with the parent path
        member _.PathOf (parent : ObjectTypePath voption, selection : SelectionInfo) =
            let parentType = selection.FragmentOrParentType
            let objectType =
                if parentType.Kind = TypeKind.OBJECT then ValueSome parentType.Name else ValueNone
            let key = struct (parent, objectType)
            match paths.TryGetValue key with
            | true, path -> path
            | false, _ ->
                let path = ObjectTypePath (parent, objectType)
                paths.Add (key, path)
                path

        /// A number that two fields share when they have the same name and arguments
        member _.SignatureOf (field : Field) =
            match fieldSignatures.TryGetValue field with
            | true, signature -> signature
            | false, _ ->
                // The order of arguments carries no meaning, so the same arguments in another order share a number. The
                // fields of an input object are in a map, which is ordered already
                let arguments =
                    field.Arguments
                    |> List.sortWith (fun first second -> String.CompareOrdinal (first.Name, second.Name))
                let key = struct (field.Name, arguments)
                let signature =
                    match signatures.TryGetValue key with
                    | true, signature -> signature
                    | false, _ ->
                        let signature = signatures.Count
                        signatures.Add (key, signature)
                        signature
                fieldSignatures.Add (field, signature)
                signature

    /// How a field conflicts with an earlier one, if it does
    [<Struct; RequireQualifiedAccess; NoEquality; NoComparison>]
    type private Conflict =
        | Nothing
        /// Both select the same field and differ in its arguments only, such as `x: name(a: 1)` beside `x: name(a: 2)`
        | InArguments of sameName : SelectionInfo
        /// The earlier one selects another field
        | InField of otherName : SelectionInfo

    /// The conflict of the field of this name with the one found for it. A pattern of more than one case can't return a
    /// struct, so the kinds of conflict are the cases of a struct behind a pattern of one case, which allocates nothing
    let private (|Classified|) struct (name : string, conflicting : IndexedField voption) =
        match conflicting with
        | ValueNone -> Conflict.Nothing
        | ValueSome { Field = other } when String.Equals (other.Field.Name, name, StringComparison.Ordinal) -> Conflict.InArguments other
        | ValueSome { Field = other } -> Conflict.InField other

    /// <summary>
    /// Reports the fields, all with one response name, that can be of the same object as an earlier one but select another
    /// field or other arguments.
    /// </summary>
    /// <remarks>
    /// Fields with the same name and arguments under the same object types are interchangeable here, so each such kind of
    /// field is compared once with the earlier kinds, and reported once. Comparing every pair of fields instead grows
    /// quadratically with the number of times a field is selected, and so does comparing a kind with every earlier kind,
    /// so the earlier kinds are indexed by their paths, see <see cref="EarlierFields"/>.
    /// </remarks>
    let private fieldsMustBeIdentical (state : FieldMergingState) (fields : struct (SelectionInfo * ObjectTypePath)[]) =
        let signatureOf struct (field : SelectionInfo, _ : ObjectTypePath) = state.SignatureOf field.Field

        let haveOneSignature () =
            let first = signatureOf fields[0]
            fields |> Array.forall (fun field -> signatureOf field = first)
        // The signatures are found only up to the first one that differs, and after it as far as the budget lets the rule
        // go: the fields of a document that already has too many errors are not numbered at all
        if state.IsOverBudget || haveOneSignature () then
            Success
        else
            // Not sized, as a HashSet takes no capacity in the netstandard2.0 build
            let kinds = HashSet<struct (ObjectTypePath * int)> ()
            let earlier = EarlierFields ()
            fields
            |> state.WithinBudget
            |> ValidationResult.collect (fun (struct (field, path) as selected) ->
                let signature = signatureOf selected
                if not (kinds.Add (struct (path, signature))) then
                    Success
                else
                    let objectTypes = path.ToImmutableArray ()
                    let conflicting = earlier.FindConflict (objectTypes, signature)
                    earlier.Add (field, objectTypes, signature)
                    match struct (field.Field.Name, conflicting) with
                    | Classified Conflict.Nothing -> Success
                    | Classified (Conflict.InArguments other) ->
                        state.Report (
                            $"Field name or alias '%s{other.AliasOrName}' refers to field '%s{other.Field.Name}' two times, but each reference has different argument sets.",
                            other.Path
                        )
                    | Classified (Conflict.InField other) ->
                        state.Report (
                            $"Field name or alias '%s{other.AliasOrName}' is referring to fields '%s{other.Field.Name}' and '%s{field.Field.Name}', but they are different fields in the scope of the parent type.",
                            other.Path
                        ))

    /// The return type that stands for every object, interface and union type in the shape of a response
    let private compositeShape = {
        Kind = TypeKind.OBJECT
        Name = ValueNone
        Description = ValueNone
        OfType = ValueNone
    }

    /// <summary>
    /// What fields with one response name must share of their return types: the lists and non-null wrappers, and the type
    /// of a leaf.
    /// </summary>
    /// <remarks>
    /// Which composite type a field returns does not matter here, only what the fields select from it: fields of different
    /// object types are never of the same object, so they can return different types of the same shape.
    /// </remarks>
    let rec private responseShape (typeRef : IntrospectionTypeRef) =
        match typeRef.Kind with
        | TypeKind.NON_NULL
        | TypeKind.LIST when typeRef.OfType.IsSome -> { typeRef with OfType = ValueSome (responseShape typeRef.OfType.Value) }
        | TypeKind.OBJECT
        | TypeKind.INTERFACE
        | TypeKind.UNION -> compositeShape
        | _ -> typeRef

    /// Whether two fields return the same type. The schema has one reference for the type of each field, so most comparisons
    /// end at the reference instead of going through the type.
    let private returnSameType (first : SelectionInfo) (second : SelectionInfo) =
        match first.FieldType, second.FieldType with
        | ValueSome first, ValueSome second -> obj.ReferenceEquals (first, second) || first = second
        | ValueNone, ValueNone -> true
        | _ -> false

    /// <summary>
    /// Checks fields that share a response name, and then the fields they select, all together.
    /// </summary>
    /// <remarks>
    /// <para>
    /// Checking them as one group covers every pair of them, and every field of the document is in one group only, so the
    /// rule does not revisit the fields however deep fields with the same response name are nested.
    /// </para>
    /// <para>
    /// The groups are checked one after another, and the errors of all of them count against the number that the rule
    /// reports: a group reports no more once its errors and those of the groups before it are more than that number, rather
    /// than as many as it would report on its own.
    /// </para>
    /// <para>
    /// The rule does not look at the fields under a field whose response name is selected once, although they can conflict
    /// with each other: documents in which they do have always been accepted, such as one that selects <c>id</c> from two
    /// types of a union when only one of them has a non-null <c>id</c>. Fields that return different composite types have
    /// always been rejected instead, so all the fields under them are checked.
    /// </para>
    /// </remarks>
    /// <param name="state">The state of the rule for the document.</param>
    /// <param name="checksSingleFields">Whether the fields under a field with a response name of its own are checked.</param>
    /// <param name="fields">The fields that share a response name.</param>
    let rec private fieldsCanMerge (state : FieldMergingState) (checksSingleFields : bool) (fields : struct (SelectionInfo * ObjectTypePath)[]) =
        let struct (first, _) = fields[0]
        if state.IsOverBudget then
            Success
        elif fields |> Array.forall (fun struct (field, _) -> returnSameType first field) then
            // Fields that return one type are of one shape, so there is nothing to group
            let identical = fieldsMustBeIdentical state fields
            if
                state.IsOverBudget
                || fields |> Array.forall (fun struct (field, _) -> field.SelectionSet.IsEmpty)
            then
                identical
            else
                identical @@ selectionSetsCanMerge state checksSingleFields fields
        else
            // Only the selections of fields of one shape are merged, so those of different shapes are checked apart
            let fieldsByShape = fields.ToLookup (fun struct (field, _) -> field.FieldType |> ValueOption.map responseShape)
            let sameShape =
                fieldsByShape
                |> Seq.skip 1
                |> state.WithinBudget
                |> ValidationResult.collect (fun _ ->
                    state.Report (
                        $"Field name or alias '%s{first.AliasOrName}' appears two times, but they do not have the same return types in the scope of the parent type.",
                        first.Path
                    ))
            let identical = fieldsMustBeIdentical state fields
            let selected =
                fieldsByShape
                |> state.WithinBudget
                |> ValidationResult.collect (fun fieldsOfShape ->
                    let struct (first, _) = Seq.head fieldsOfShape
                    let returnDifferentTypes =
                        fieldsOfShape
                        |> Seq.exists (fun struct (field, _) -> not (returnSameType first field))
                    selectionSetsCanMerge state (checksSingleFields || returnDifferentTypes) fieldsOfShape
                )
            // Joins the three results with one collector, which is faster than a chain of @@
            let mutable errors = ListCollector<GQLProblemDetails> ()
            match sameShape with
            | ValidationError reported -> errors.AddMany reported
            | Success -> ()
            match identical with
            | ValidationError reported -> errors.AddMany reported
            | Success -> ()
            match selected with
            // The last list is linked rather than copied
            | ValidationError reported -> ValidationError (errors.AddManyAndClose reported)
            | Success ->
                match errors.Close () with
                | [] -> Success
                | reported -> ValidationError reported

    /// Checks the fields that the fields select, all together
    and private selectionSetsCanMerge
        (state : FieldMergingState)
        (checksSingleFields : bool)
        (fields : struct (SelectionInfo * ObjectTypePath) seq)
        =
        seq {
            for struct (field, path) in fields do
                for selection in field.SelectionSet -> struct (selection, state.PathOf (ValueSome path, selection))
        }
        |> selectionsCanMerge state checksSingleFields

    /// Checks the fields of the selections that share a response name
    and private selectionsCanMerge
        (state : FieldMergingState)
        (checksSingleFields : bool)
        (selections : struct (SelectionInfo * ObjectTypePath) seq)
        =
        selections.ToLookup ((fun struct (field, _) -> field.AliasOrName), StringComparer.Ordinal)
        |> ValidationResult.collect (fun sameName ->
            // A group of a lookup knows its size, so only the fields that are compared are copied to an array
            if sameName.Count () > 1 then
                fieldsCanMerge state checksSingleFields (Seq.toArray sameName)
            elif checksSingleFields then
                // The field has nothing to be compared with, but the fields that it selects may conflict with each other
                selectionSetsCanMerge state checksSingleFields sameName
            else
                Success
        )

    /// The field selection merging rule, stopping once it has found more than the given number of errors.
    let internal validateFieldSelectionMergingWithin (maxErrors : int) (ctx : ValidationContext) =
        let state = FieldMergingState maxErrors
        ctx.Definitions
        |> ValidationResult.collect (fun def ->
            match def.SelectionSet with
            // A single selection has nothing to be merged with
            | []
            | [ _ ] -> Success
            | selectionSet ->
                selectionSet
                |> Seq.map (fun selection -> struct (selection, state.PathOf (ValueNone, selection)))
                |> selectionsCanMerge state false
        )

    let internal validateFieldSelectionMerging (ctx : ValidationContext) =
        validateFieldSelectionMergingWithin DocumentLimitsDefaults.MaxValidationErrors ctx

    let rec private checkLeafFieldSelection (selection : SelectionInfo) =
        /// Checks that the field selects something below it if its type is composite, and nothing if it is a leaf,
        /// looking through the list and non-null wrappers
        let rec validateByKind (fieldType : IntrospectionTypeRef) (selectionSetLength : int) =
            match fieldType.Kind with
            | TypeKind.NON_NULL
            | TypeKind.LIST when fieldType.OfType.IsSome -> validateByKind fieldType.OfType.Value selectionSetLength
            | TypeKind.SCALAR
            | TypeKind.ENUM when selectionSetLength > 0 ->
                AstError.AsResult (
                    $"Field '%s{selection.Field.Name}' of '%s{selection.FragmentOrParentType.Name}' type is of type kind %s{fieldType.Kind.ToString ()}, and therefore should not contain inner fields in its selection.",
                    selection.Path
                )
            | TypeKind.INTERFACE
            | TypeKind.UNION
            | TypeKind.OBJECT when selectionSetLength = 0 ->
                AstError.AsResult (
                    $"Field '%s{selection.Field.Name}' of '%s{selection.FragmentOrParentType.Name}' type is of type kind %s{fieldType.Kind.ToString ()}, and therefore should have inner fields in its selection.",
                    selection.Path
                )
            | _ -> Success

        match selection.FieldType with
        // The selection set as it is written: the inlined one is empty for a spread of a fragment that does not exist or
        // forms a cycle, which other rules report
        | ValueSome fieldType -> validateByKind fieldType selection.Field.SelectionSet.Length
        | ValueNone -> Success

    let internal validateLeafFieldSelections (ctx : ValidationContext) = onAllSelections ctx checkLeafFieldSelection

    /// How an error names the operation
    let private describeOperation (operation : OperationDefinition) =
        match operation.Name with
        | ValueSome name -> $"operation '%s{name}'"
        | ValueNone -> "the operation"

    /// The path of the errors about an operation itself, such as those about its directives
    let private operationPath (operation : OperationDefinition) : FieldPath =
        operation.Name |> ValueOption.map box |> ValueOption.toList

    /// The definition of the directive with this name, if the schema has one. The rule of the defined directives reports the others
    let private tryFindDirective (schemaInfo : SchemaInfo) (directiveName : string) =
        schemaInfo.Directives
        |> Array.vtryFind (fun definition -> definition.Name = directiveName)

    /// Checks each of the directives that the schema defines, with its definition
    let private onKnownDirectives
        (schemaInfo : SchemaInfo)
        (directives : Directive list)
        (check : IntrospectionDirective -> Directive -> ValidationResult<GQLProblemDetails>)
        =
        directives
        |> ValidationResult.collect (fun directive ->
            match tryFindDirective schemaInfo directive.Name with
            | ValueSome definition -> check definition directive
            | ValueNone -> Success
        )

    /// <summary>
    /// Checks the directives of a definition that are not on fields: those of the operation or of the fragment itself, of its
    /// inline fragments and of its spreads. The directives of fields are checked along with the selections, which know their types.
    /// </summary>
    /// <param name="followSpread">
    /// Gives the fragment of a spread whose directives are checked along with those of the definition, if they are to be.
    /// </param>
    /// <param name="check">Checks the directives of one place, with the path of its errors and the words that name it.</param>
    /// <param name="definition">The definition to check.</param>
    let private onDirectivesOutsideFields
        (followSpread : string -> FragmentDefinition voption)
        (check : FieldPath -> (unit -> string) -> Directive list -> ValidationResult<GQLProblemDetails>)
        (definition : Definition)
        =
        /// Checks the directives of the fragment itself. The errors have the path of the place that reached the fragment: of the
        /// spread that was followed, or of the definition
        let onFragment (path : FieldPath) (fragment : FragmentDefinition) =
            /// How an error names the fragment that the directive is on
            let describeTarget () =
                match fragment.Name with
                | ValueSome name -> $"on fragment '%s{name}'"
                | ValueNone -> "on a fragment"

            check path describeTarget fragment.Directives

        /// Checks the directives of the inline fragments and spreads at every depth of the selections, and of the fragments
        /// that are followed. Those of the fields are not checked here
        let onSelections (path : FieldPath) (selectionSet : Selection list) =
            // Walked depth first with a stack: following the spreads of a chain of fragments that each nest the spread of the
            // next one deeply by recursion would nest a call for every selection of the chain. Not sized: how deep the
            // selections go is known only by the walk
            let pending = Stack<struct (FieldPath * Selection list)> ()
            let mutable result = Success
            pending.Push (struct (path, selectionSet))
            while pending.Count > 0 do
                match pending.Pop () with
                | _, [] -> ()
                | selectionPath, selection :: rest ->
                    pending.Push (struct (selectionPath, rest))
                    match selection with
                    | Field field -> pending.Push (struct (box field.AliasOrName :: selectionPath, field.SelectionSet))
                    | InlineFragment fragment ->
                        result <- result @@ check selectionPath (fun () -> "on an inline fragment") fragment.Directives
                        pending.Push (struct (selectionPath, fragment.SelectionSet))
                    | FragmentSpread spread ->
                        result <-
                            result
                            @@ check selectionPath (fun () -> $"on fragment spread '%s{spread.Name}'") spread.Directives
                        match followSpread spread.Name with
                        | ValueSome fragment ->
                            result <- result @@ onFragment selectionPath fragment
                            pending.Push (struct (selectionPath, fragment.SelectionSet))
                        | ValueNone -> ()
            result

        match definition with
        | OperationDefinition operation ->
            let path = operationPath operation
            check path (fun () -> $"on %s{describeOperation operation}") operation.Directives
            @@ onSelections path operation.SelectionSet
        | FragmentDefinition fragment ->
            let path = fragment.Name |> ValueOption.map box |> ValueOption.toList
            onFragment path fragment @@ onSelections path fragment.SelectionSet

    /// Checks the directives that are not on fields, in every definition of the document. Each of them is checked once
    let private onAllDirectivesOutsideFields
        (ctx : ValidationContext)
        (check : FieldPath -> (unit -> string) -> Directive list -> ValidationResult<GQLProblemDetails>)
        =
        ctx.Document.Definitions
        |> ValidationResult.collect (onDirectivesOutsideFields (fun _ -> ValueNone) check)

    /// Checks that the definition of the directive has each of its arguments, where the errors name what the directive is on
    let private checkDirectiveArgumentNames
        (path : FieldPath)
        (describeTarget : unit -> string)
        (directiveDef : IntrospectionDirective)
        (directive : Directive)
        =
        directive.Arguments
        |> ValidationResult.collect (fun arg ->
            match
                directiveDef.Args
                |> Array.vtryFind (fun argt -> argt.Name = arg.Name)
            with
            | ValueSome _ -> Success
            | ValueNone ->
                AstError.AsResult (
                    $"Directive '%s{directiveDef.Name}' %s{describeTarget ()} does not have an argument named '%s{arg.Name}' in its definition.",
                    path
                )
        )

    let private checkFieldArgumentNames (schemaInfo : SchemaInfo) (selection : SelectionInfo) =
        let argumentsValid =
            selection.Field.Arguments
            |> ValidationResult.collect (fun arg ->
                let schemaArgumentNames =
                    metaTypeFields.TryFind (selection.Field.Name)
                    |> ValueOption.ofOption
                    |> ValueOption.map _.ArgumentNames
                    |> ValueOption.defaultWith (fun () -> selection.InputValues |> Array.map _.Name)
                match schemaArgumentNames |> Array.vtryFind (fun x -> x = arg.Name) with
                | ValueSome _ -> Success
                | ValueNone ->
                    AstError.AsResult (
                        $"Field '%s{selection.Field.Name}' of type '%s{selection.FragmentOrParentType.Name}' does not have an input named '%s{arg.Name}' in its definition.",
                        selection.Path
                    ))
        let directivesValid =
            onKnownDirectives schemaInfo selection.Field.Directives (fun directiveDef directive ->
                /// How an error names the field that the directive is on
                let describeTarget () = $"of field '%s{selection.Field.Name}' of type '%s{selection.FragmentOrParentType.Name}'"

                checkDirectiveArgumentNames selection.Path describeTarget directiveDef directive
            )
        argumentsValid @@ directivesValid

    let internal validateArgumentNames (ctx : ValidationContext) =
        onAllDirectivesOutsideFields ctx (fun path describeTarget directives ->
            onKnownDirectives ctx.Schema directives (checkDirectiveArgumentNames path describeTarget)
        )
        @@ onAllSelections ctx (checkFieldArgumentNames ctx.Schema)

    /// Checks that no argument is passed twice, where the errors name what takes the arguments
    let private checkArgumentUniqueness (fieldOrDirective : string) (path : FieldPath) (args : Argument list) =
        match args with
        // Nothing can repeat, so nothing is built for most of the fields and directives of a document
        | []
        | [ _ ] -> Success
        | _ ->
            let names = HashSet<string> (StringComparer.Ordinal)
            if args |> List.forall (fun arg -> names.Add arg.Name) then
                Success
            else
                // The arguments are grouped for the errors only
                args.ToLookup ((fun arg -> arg.Name), StringComparer.Ordinal)
                |> ValidationResult.collect (fun arguments ->
                    match arguments.Count () with
                    | 1 -> Success
                    | length ->
                        AstError.AsResult (
                            $"There are %i{length} arguments with name '%s{arguments.Key}' defined in %s{fieldOrDirective}. Field arguments must be unique.",
                            path
                        )
                )

    let private checkDirectiveArgumentUniqueness (path : FieldPath) (directives : Directive list) =
        directives
        |> ValidationResult.collect (fun directive -> checkArgumentUniqueness $"directive '%s{directive.Name}'" path directive.Arguments)

    let private validateArgumentUniquenessInSelection (selection : SelectionInfo) =
        let argsValid =
            checkArgumentUniqueness $"alias or field '%s{selection.AliasOrName}'" selection.Path selection.Field.Arguments
        let directiveArgsValid = checkDirectiveArgumentUniqueness selection.Path selection.Field.Directives
        argsValid @@ directiveArgsValid

    let internal validateArgumentUniqueness (ctx : ValidationContext) =
        onAllDirectivesOutsideFields ctx (fun path _ directives -> checkDirectiveArgumentUniqueness path directives)
        @@ onAllSelections ctx validateArgumentUniquenessInSelection

    /// Checks that the required arguments of the directive are passed, where the errors name what the directive is on
    let private checkRequiredDirectiveArguments
        (path : FieldPath)
        (describeTarget : unit -> string)
        (directiveDef : IntrospectionDirective)
        (directive : Directive)
        =
        directiveDef.Args
        |> ValidationResult.collect (fun argDef ->
            match argDef.Type.Kind with
            | TypeKind.NON_NULL when argDef.DefaultValue.IsNone ->
                match
                    directive.Arguments
                    |> List.vtryFind (fun arg -> arg.Name = argDef.Name)
                with
                | ValueSome arg when arg.Value <> NullValue -> Success
                | _ ->
                    AstError.AsResult (
                        $"Argument '%s{argDef.Name}' of directive '%s{directiveDef.Name}' %s{describeTarget ()} is required and does not have a default value.",
                        path
                    )
            | _ -> Success
        )

    let private checkRequiredArguments (schemaInfo : SchemaInfo) (selection : SelectionInfo) =
        let inputsValid =
            selection.InputValues
            |> ValidationResult.collect (fun argDef ->
                match argDef.Type.Kind with
                | TypeKind.NON_NULL when argDef.DefaultValue.IsNone ->
                    match
                        selection.Field.Arguments
                        |> List.vtryFind (fun arg -> arg.Name = argDef.Name)
                    with
                    | ValueSome arg when arg.Value <> NullValue -> Success
                    | _ ->
                        AstError.AsResult (
                            $"Argument '%s{argDef.Name}' of field '%s{selection.Field.Name}' of type '%s{selection.FragmentOrParentType.Name}' is required and does not have a default value.",
                            selection.Path
                        )
                | _ -> Success)
        let directivesValid =
            onKnownDirectives schemaInfo selection.Field.Directives (fun directiveDef directive ->
                /// How an error names the field that the directive is on
                let describeTarget () = $"of field '%s{selection.Field.Name}' of type '%s{selection.FragmentOrParentType.Name}'"

                checkRequiredDirectiveArguments selection.Path describeTarget directiveDef directive
            )
        inputsValid @@ directivesValid

    let internal validateRequiredArguments (ctx : ValidationContext) =
        onAllDirectivesOutsideFields ctx (fun path describeTarget directives ->
            onKnownDirectives ctx.Schema directives (checkRequiredDirectiveArguments path describeTarget)
        )
        @@ onAllSelections ctx (checkRequiredArguments ctx.Schema)

    let internal validateFragmentNameUniqueness (ctx : ValidationContext) =
        let counts = Dictionary<string, int> ()
        ctx.FragmentDefinitions
        |> List.iter (fun frag ->
            frag.Definition.Name
            |> ValueOption.iter (fun name -> Dictionary.addWith (+) name 1 counts))
        counts
        |> ValidationResult.collect (fun (KeyValue (name, length)) ->
            if length > 1 then
                AstError.AsResult
                    $"There are %i{length} fragments with name '%s{name}' in the document. Fragment definitions must have unique names."
            else
                Success)

    let rec private checkFragmentTypeExistence
        (fragmentDefinitions : FragmentDefinition list)
        (schemaInfo : SchemaInfo)
        (path : FieldPath)
        (frag : FragmentDefinition)
        =
        let typeConditionsValid =
            match frag.TypeCondition with
            // An inline fragment without a type condition applies to its parent type
            | ValueNone -> Success
            | ValueSome typeCondition ->
                match schemaInfo.TryGetTypeByName typeCondition with
                | Some _ -> Success
                | None ->
                    match frag.Name with
                    | ValueSome name ->
                        AstError.AsResult
                            $"Fragment '%s{name}' has type condition '%s{typeCondition}', but that type does not exist in the schema."
                    | ValueNone ->
                        AstError.AsResult (
                            $"Inline fragment has type condition '%s{typeCondition}', but that type does not exist in the schema.",
                            path
                        )
        typeConditionsValid
        @@ (frag.SelectionSet
            |> ValidationResult.collect (checkFragmentTypeExistenceInSelection fragmentDefinitions schemaInfo path))

    and private checkFragmentTypeExistenceInSelection (fragmentDefinitions : FragmentDefinition list) (schemaInfo : SchemaInfo) (path : FieldPath) =
        function
        | Field field ->
            let path = box field.AliasOrName :: path
            field.SelectionSet
            |> ValidationResult.collect (checkFragmentTypeExistenceInSelection fragmentDefinitions schemaInfo path)
        | InlineFragment frag -> checkFragmentTypeExistence fragmentDefinitions schemaInfo path frag
        | _ -> Success

    let internal validateFragmentTypeExistence (ctx : ValidationContext) =
        let fragmentDefinitions = getFragmentDefinitions ctx.Document
        ctx.Document.Definitions
        |> ValidationResult.collect (function
            | FragmentDefinition frag ->
                let path = frag.Name |> ValueOption.map box |> ValueOption.toList
                checkFragmentTypeExistence fragmentDefinitions ctx.Schema path frag
            | OperationDefinition odef ->
                let path = odef.Name |> ValueOption.map box |> ValueOption.toList
                odef.SelectionSet
                |> ValidationResult.collect (checkFragmentTypeExistenceInSelection fragmentDefinitions ctx.Schema path))

    let private checkFragmentOnCompositeType (selection : SelectionInfo) =
        match selection.FragmentType with
        | ValueSome fragType ->
            match fragType.Kind with
            | TypeKind.UNION
            | TypeKind.OBJECT
            | TypeKind.INTERFACE -> Success
            | _ when selection.FragmentSpreadName.IsSome ->
                AstError.AsResult (
                    $"Fragment '%s{selection.FragmentSpreadName.Value}' has type kind %s{fragType.Kind.ToString ()}, but fragments can only be defined in UNION, OBJECT or INTERFACE types.",
                    selection.Path
                )
            | _ ->
                AstError.AsResult (
                    $"Inline fragment has type kind %s{fragType.Kind.ToString ()}, but fragments can only be defined in UNION, OBJECT or INTERFACE types.",
                    selection.Path
                )
        | ValueNone -> Success

    let internal validateFragmentsOnCompositeTypes (ctx : ValidationContext) = onEverySelection ctx checkFragmentOnCompositeType

    let internal validateFragmentsMustBeUsed (ctx : ValidationContext) =
        /// The names of the fragments that the selection spreads, at any depth, added to the given ones
        let rec getSpreadNames (acc : Set<string>) =
            function
            | Field field ->
                field.SelectionSet
                |> Set.ofList
                |> Set.collect (getSpreadNames acc)
            | InlineFragment frag ->
                frag.SelectionSet
                |> Set.ofList
                |> Set.collect (getSpreadNames acc)
            | FragmentSpread spread -> acc.Add spread.Name

        let fragmentSpreadNames =
            Set.ofList ctx.Document.Definitions
            |> Set.collect (fun def ->
                Set.ofList def.SelectionSet
                |> Set.collect (getSpreadNames Set.empty))
        getFragmentDefinitions ctx.Document
        |> ValidationResult.collect (fun def ->
            if
                def.Name.IsSome
                && Set.contains def.Name.Value fragmentSpreadNames
            then
                Success
            else
                AstError.AsResult
                    $"Fragment '%s{def.Name.Value}' is not used in any operation in the document. Fragments must be used in at least one operation.")

    let rec private fragmentSpreadTargetDefinedInSelection (fragmentDefinitionNames : HashSet<string>) (path : FieldPath) =
        function
        | Field field ->
            let path = box field.AliasOrName :: path
            field.SelectionSet
            |> ValidationResult.collect (fragmentSpreadTargetDefinedInSelection fragmentDefinitionNames path)
        | InlineFragment frag ->
            frag.SelectionSet
            |> ValidationResult.collect (fragmentSpreadTargetDefinedInSelection fragmentDefinitionNames path)
        | FragmentSpread spread ->
            if fragmentDefinitionNames.Contains spread.Name then
                Success
            else
                AstError.AsResult ($"Fragment spread '%s{spread.Name}' refers to a non-existent fragment definition in the document.", path)

    let internal validateFragmentSpreadTargetDefined (ctx : ValidationContext) =
        let fragmentDefinitionNames =
            HashSet<string> (
                ctx.Definitions
                |> Seq.vchoose (function
                    | FragmentDefinitionInfo fragment -> fragment.Name
                    | OperationDefinitionInfo _ -> ValueNone),
                StringComparer.Ordinal
            )
        ctx.Document.Definitions
        |> ValidationResult.collect (function
            | FragmentDefinition frag ->
                let path = frag.Name |> ValueOption.map box |> ValueOption.toList
                frag.SelectionSet
                |> ValidationResult.collect (fragmentSpreadTargetDefinedInSelection fragmentDefinitionNames path)
            | OperationDefinition odef ->
                let path = odef.Name |> ValueOption.map box |> ValueOption.toList
                odef.SelectionSet
                |> ValidationResult.collect (fragmentSpreadTargetDefinedInSelection fragmentDefinitionNames path))

    /// Reports, in definition order, every fragment that is part of a fragment spread cycle, including fragments that spread themselves.
    let internal validateFragmentsMustNotFormCycles (ctx : ValidationContext) =
        // Not sized: only the fragments of cycles are added, so it stays empty for a valid document
        let reported = HashSet<string> (StringComparer.Ordinal)
        getFragmentDefinitions ctx.Document
        |> ValidationResult.collect (fun fragment ->
            let name = fragment.Name.Value
            // All the fragments are inlined, except those that are part of a cycle
            if not (ctx.InlinableFragments.ContainsKey name) && reported.Add name then
                AstError.AsResult $"Fragment '%s{name}' is making a cyclic reference."
            else
                Success
        )

    /// <summary>
    /// The names of the types that an object of a type can be taken for: the type itself and its possible types.
    /// </summary>
    /// <remarks>
    /// An interface may have thousands of possible types, so they are listed once for every type of the schema, and compared
    /// once with those of another type, instead of for every fragment.
    /// </remarks>
    [<Sealed>]
    type private PossibleTypeNames () =
        // Not sized: only the types that fragments are on are listed, and only the pairs of them are compared
        let namesByType = Dictionary<string, HashSet<string>> (StringComparer.Ordinal)
        let overlaps = Dictionary<struct (string * string), bool> ()

        let namesOf (introspectionType : IntrospectionType) =
            match namesByType.TryGetValue introspectionType.Name with
            | true, names -> names
            | false, _ ->
                let possibleTypes = introspectionType.PossibleTypes |> ValueOption.defaultValue [||]
                let names = HashSet.ordinalNames (possibleTypes.Length + 1)
                names.Add introspectionType.Name |> ignore
                for possibleType in possibleTypes do
                    possibleType.Name
                    |> ValueOption.iter (names.Add >> ignore)
                namesByType.Add (introspectionType.Name, names)
                names

        /// Whether an object can be of both types
        member _.Overlap (first : IntrospectionType, second : IntrospectionType) =
            // Two types overlap in either order, so a pair has one entry
            let pair =
                if String.CompareOrdinal (first.Name, second.Name) <= 0 then
                    struct (first.Name, second.Name)
                else
                    struct (second.Name, first.Name)
            match overlaps.TryGetValue pair with
            | true, overlap -> overlap
            | false, _ ->
                let first = namesOf first
                let second = namesOf second
                // The set given to Overlaps is gone through, so it is the smaller one
                let overlap =
                    if first.Count < second.Count then
                        second.Overlaps first
                    else
                        first.Overlaps second
                overlaps.Add (pair, overlap)
                overlap

    let private checkFragmentSpreadIsPossibleInSelection (possibleTypes : PossibleTypeNames) (selection : SelectionInfo) =
        let parentType = selection.ParentType
        match selection.FragmentType with
        | ValueSome fragmentType when
            fragmentType.Name <> parentType.Name
            && not (possibleTypes.Overlap (parentType, fragmentType))
            ->
            AstError.AsResult (
                $"Fragment type condition '%s{fragmentType.Name}' is not applicable to the parent type of the field '%s{parentType.Name}'.",
                selection.Path
            )
        | _ -> Success

    let internal validateFragmentSpreadIsPossible (ctx : ValidationContext) =
        let possibleTypes = PossibleTypeNames ()
        onAllSelections ctx (checkFragmentSpreadIsPossibleInSelection possibleTypes)

    /// Compares the value of an argument by reference, so that it is looked up without being walked, and its type structurally.
    let private valueTypeComparer =
        { new IEqualityComparer<struct (InputValue * IntrospectionTypeRef)> with
            member _.Equals (x, y) =
                let struct (xValue, xType) = x
                let struct (yValue, yType) = y
                obj.ReferenceEquals (xValue, yValue) && xType = yType
            member _.GetHashCode key =
                let struct (value, typeRef) = key
                Hash.Combine (LanguagePrimitives.PhysicalHash value, typeRef.GetHashCode ())
        }

    /// The variables of a value that uses none, shared by all such values: a set is not changed after its value is walked
    let private noVariables = HashSet<string> (StringComparer.Ordinal)

    /// What is wrong with a part of a value that is coerced to a type
    [<RequireQualifiedAccess; Struct>]
    type private DiagnosticKind =
        /// The part is null, but its type does not allow null
        | NullForNonNull
        /// The part does not match a valid literal representation for its type
        | NotCoercible
        /// An input object lacks a field that its type requires
        | MissingField
        /// An input object has a field that its type does not have
        | UnknownField
        /// The part is a variable, whose default value must be coerced to the type of the part as well
        | VariableUse

    /// Whether the scalar can hold the number. A literal is a 64-bit number, which scalars such as Long take, but an Int has
    /// 32 bits only, see https://spec.graphql.org/September2025/#sec-Int.Input-Coercion
    let private isInRangeOfScalar (tref : IntrospectionTypeRef) (value : InputValue) =
        match tref.Name, value with
        | ValueSome name, IntValue number when String.Equals (name, IntType.Name, StringComparison.Ordinal) ->
            number >= Int64.MinInt32Value
            && number <= Int64.MaxInt32Value
        | _ -> true

    /// <summary>
    /// What is wrong with a part of a value, or a use of a variable in it, found without the selection or the operation
    /// that the value is used in.
    /// </summary>
    [<Struct; NoComparison; NoEquality>]
    type private Diagnostic = {
        Kind : DiagnosticKind
        /// <summary>
        /// The argument or input field that the part belongs to, or <see langword="null"/> for the argument that the walk of
        /// the value started at: the argument is not known until the diagnostics are reported, as a default value is used by
        /// as many arguments as there are uses of its variable.
        /// </summary>
        Name : string | null
        /// The input type that lacks a field, or an empty string
        TypeName : string
        /// The field that is missing or unknown, or the variable that is used, or an empty string
        FieldName : string
    }

    /// Everything that is wrong with a value coerced to a type, in the order in which its errors are reported. A struct, so
    /// the references to its collections cost no allocation of their own for a value that has something to report. The
    /// collections are read-only, as the diagnostics of a value are shared by all the operations that use it.
    [<Struct>]
    type private ValueDiagnostics = {
        /// All the diagnostics in order
        Events : IReadOnlyList<Diagnostic>
        /// The positions of the events that are errors, that is, all but the uses of variables
        Reasons : IReadOnlyList<int>
        /// The positions of the uses of each variable in the events, so that the uses of the variables that cause errors
        /// are found without going through the others
        Uses : IReadOnlyDictionary<string, IReadOnlyList<int>>
    }

    // The collections of every value that has nothing to report, which nobody adds to
    let private noEvents = ResizeArray<Diagnostic> ()
    let private noReasons = ResizeArray<int> ()
    let private noUses = Dictionary<string, IReadOnlyList<int>> (StringComparer.Ordinal)

    /// What makes the use of a variable an error in the operation that defines it
    type private VariableErrors =
        /// The default value of the variable can not be coerced to the type of the variable, so each use is an error for
        /// everything that is wrong with it, which is found for the first use
        | InvalidDefaultValue of Lazy<ValueDiagnostics>
        /// The type of the variable is not an input type that the schema defines, so each use is an error
        | UnknownType

    /// Collects the diagnostics that the walk of a value finds
    [<Sealed>]
    type private DiagnosticsBuilder
        /// <param name="limit">The number of errors beyond which no more are reported, so the rest of the value is not walked.</param>
        (limit : int) =

        // Most values are right, so the collections are created for the first diagnostic only. Not sized: how many errors
        // and uses of variables a value has is known only by walking it
        let mutable events = noEvents
        let mutable reasons = noReasons
        let mutable uses = noUses

        // Adds the diagnostic and returns its position
        let add (diagnostic : Diagnostic) =
            if events.Count = 0 then
                events <- ResizeArray ()
                reasons <- ResizeArray ()
                uses <- Dictionary (StringComparer.Ordinal)
            events.Add diagnostic
            events.Count - 1

        /// Whether more errors are found than are reported
        member _.IsFull = reasons.Count > limit

        /// The number of errors found, the uses of variables not included
        member _.ReasonCount = reasons.Count

        /// Adds what is wrong with the part of the value that has the name
        member _.AddReason (kind : DiagnosticKind, name : string | null, typeName : string, fieldName : string) =
            let position = add { Kind = kind; Name = name; TypeName = typeName; FieldName = fieldName }
            reasons.Add position

        /// Adds the use of a variable in the part of the value that has the name
        member _.AddUse (variableName : string, name : string | null) =
            let position = add { Kind = DiagnosticKind.VariableUse; Name = name; TypeName = ""; FieldName = variableName }
            match uses.TryGetValue variableName with
            // The builder alone adds to the positions, which are given out read-only
            | true, positions -> (positions :?> ResizeArray<int>).Add position
            | false, _ ->
                // A variable is seldom used more than once in a value
                let positions = ResizeArray<int> (1)
                positions.Add position
                uses.Add (variableName, positions)

        /// The diagnostics collected
        member _.Diagnostics = { Events = events; Reasons = reasons; Uses = uses }

    /// <summary>
    /// A list or an object that a walk of a value found no errors in, as a value of a type, under the name of the argument
    /// or input field that takes it.
    /// </summary>
    /// <remarks>
    /// The name is part of the identity because the uses of the variables in the value are recorded under it.
    /// </remarks>
    [<Struct; NoEquality; NoComparison>]
    type private CoercedValue = {
        /// The list or the map that holds the items or the fields of the value, which is compared by reference
        Held : obj
        /// The type that the value was checked against, which is compared by reference
        Type : IntrospectionTypeRef
        /// <summary>
        /// The argument or input field that takes the value, or <see langword="null"/> for the argument that the walk started
        /// at, and in a walk that records no names
        /// </summary>
        ArgumentName : string | null
    }

    /// Compares the lists and objects that a walk found no errors in
    let private coercedValueComparer =
        HashIdentity.FromFunctions<CoercedValue>
            (fun coerced ->
                let name =
                    match coerced.ArgumentName with
                    | null -> 0
                    | name -> StringComparer.Ordinal.GetHashCode name
                Hash.Combine (LanguagePrimitives.PhysicalHash coerced.Held, LanguagePrimitives.PhysicalHash coerced.Type, name)
            )
            (fun coerced other ->
                LanguagePrimitives.PhysicalEquality coerced.Held other.Held
                && LanguagePrimitives.PhysicalEquality coerced.Type other.Type
                && String.Equals (coerced.ArgumentName, other.ArgumentName, StringComparison.Ordinal)
            )

    /// The type inside a non-null type
    [<return: Struct>]
    let private (|NonNullOf|_|) (typeRef : IntrospectionTypeRef) (_ : InputValue) =
        if typeRef.Kind = TypeKind.NON_NULL then ValueSome typeRef.OfType.Value else ValueNone

    /// The items of a list and the type of each, for a list type
    [<return: Struct>]
    let private (|ItemsOf|_|) (typeRef : IntrospectionTypeRef) (value : InputValue) =
        match value with
        | ListValue items when typeRef.Kind = TypeKind.LIST -> ValueSome (struct (items, typeRef.OfType.Value))
        | _ -> ValueNone

    /// The item type of a list type, for a single value, which stands for a list of one item, as execution takes it: 1 is
    /// [1] for [Int] and [[1]] for [[Int]], see https://spec.graphql.org/September2025/#sec-List.Input-Coercion
    [<return: Struct>]
    let private (|SingleItemOf|_|) (typeRef : IntrospectionTypeRef) (_ : InputValue) =
        if typeRef.Kind = TypeKind.LIST then ValueSome typeRef.OfType.Value else ValueNone

    /// The kinds of literals of a type that defines the form of its values itself
    [<return: Struct>]
    let private (|LiteralOf|_|) (schemaInfo : SchemaInfo) (typeRef : IntrospectionTypeRef) (_ : InputValue) =
        schemaInfo.TryGetAcceptedLiterals typeRef

    /// <summary>
    /// The state of the input value rule for one document: the values already found coercible, what is wrong with the
    /// others, and the input fields of the types met so far.
    /// </summary>
    /// <remarks>
    /// <para>
    /// Every operation checks the argument values of the fragments it spreads, so the values of a fragment spread by
    /// thousands of operations would be checked thousands of times. Whether a value can be coerced does not depend on
    /// the operation, except through the default values of the variables used in it, so each value is checked once,
    /// and each operation looks only for the variables whose default values are wrong in it.
    /// </para>
    /// <para>
    /// The same goes for the value that can not be coerced: what is wrong with it is found once, and each operation that
    /// reports it reads that again with its own path, instead of walking the whole value again.
    /// </para>
    /// <para>
    /// A document that is built in code can hold the same list or object many times over in one value, so lists that each
    /// hold the one below them twice have as many paths to the innermost one as two to the number of levels. So once a walk
    /// of a value has visited more than <see cref="WalkBudget"/> lists, objects and items, it remembers those it found no
    /// errors in, by the list or the map that holds them, their type and the argument or input field that takes them, and
    /// walks each of them only once.
    /// </para>
    /// </remarks>
    [<Sealed>]
    type private InputValueState
        /// <param name="schemaInfo">The schema the document is validated against.</param>
        (schemaInfo : SchemaInfo) =

        // Whether the enum type has a value of the name. Names are case-sensitive, so a value is written exactly as the
        // enum type has it
        let isEnumValue (typeRef : IntrospectionTypeRef) (name : string) =
            schemaInfo.TryGetTypeByRef typeRef
            |> ValueOption.bind _.EnumValues
            |> ValueOption.exists (Array.exists (fun value -> String.Equals (value.Name, name, StringComparison.Ordinal)))

        // These three dictionaries are not sized: how many values and input types the document has is known only by walking it
        let usedVariables = Dictionary<struct (InputValue * IntrospectionTypeRef), HashSet<string> voption> (valueTypeComparer)

        let literalDiagnostics = Dictionary<struct (InputValue * IntrospectionTypeRef), ValueDiagnostics> (valueTypeComparer)

        let inputFields = Dictionary<string, struct (Dictionary<string, IntrospectionInputVal> * ImmutableArray<string>)> (StringComparer.Ordinal)

        // The input fields of a type by name, and the names of those that must be given in the order of the schema, found
        // once for every type: finding them for every object value would take time proportional to the fields of the type
        // for each value
        let getInputFields (inputType : IntrospectionType) =
            match inputFields.TryGetValue inputType.Name with
            | true, found -> found
            | false, _ ->
                let fields = inputType.InputFields |> ValueOption.defaultValue [||]
                let byName = Dictionary<string, IntrospectionInputVal> (fields.Length, StringComparer.Ordinal)
                for field in fields do
                    // The last field of a name wins, which is how the fields of a type were found when each value built a map
                    byName[field.Name] <- field
                let required = [|
                    for field in fields do
                        // A field that is not null may still be left out if it has a default value
                        if field.Type.Kind = TypeKind.NON_NULL && field.DefaultValue.IsNone then
                            field.Name
                |]
                // Wraps the new array instead of copying it: nothing else refers to it
                let found = struct (byName, ImmutableCollectionsMarshal.AsImmutableArray required)
                inputFields.Add (inputType.Name, found)
                found

        // The variables of the value that is walked. Most values use none, so a set is created for the first variable only
        let mutable used = noVariables

        // The lists, objects and items that the walk of the current value has visited, and the lists and objects that it
        // found no errors in once it had visited more than the budget
        let mutable visited = 0
        // Not sized: how many lists and objects a value holds is known only by walking it
        let walked = HashSet<CoercedValue> (coercedValueComparer)

        // Forgets what the walk of the value before remembered
        let startWalk () =
            visited <- 0
            if walked.Count > 0 then
                walked.Clear ()

        // A variable is listed once however often the value uses it, and the set is made for the first one only. Not sized:
        // how many variables the value uses is known only by the walk
        let addUsed (variableName : string) =
            if used.Count = 0 then
                used <- HashSet<string> (StringComparer.Ordinal)
            used.Add variableName |> ignore

        // The type of a scalar or of a custom input reads a literal by itself, but the variables in it are used all the same,
        // however deep they stand: each one is handed to the action with the name that its errors are reported by, that of the
        // field that holds it for a custom input, and that of the argument or input field that takes the literal for a scalar.
        // Once the walk is over its budget, a list or an object is walked only once under each name, as in the walk of any other
        // value
        let rec forEachVariable
            (typeRef : IntrospectionTypeRef)
            (action : string -> (string | null) -> unit)
            (name : string | null)
            (value : InputValue)
            =
            let isToWalk () =
                if visited <= WalkBudget then
                    visited <- visited + 1 + heldCount value
                    true
                else
                    walked.Add { Held = heldBy value; Type = typeRef; ArgumentName = name }
            match value with
            | VariableName variableName -> action variableName name
            | ListValue items when isToWalk () -> items |> List.iter (forEachVariable typeRef action name)
            | ObjectValue fields when isToWalk () ->
                let isCustomInput = schemaInfo.IsCustomInput typeRef
                fields
                |> Map.iter (fun fieldName fieldValue ->
                    let useName : string | null = if isCustomInput then fieldName else name
                    forEachVariable typeRef action useName fieldValue
                )
            | _ -> ()

        // Whether the value can be coerced to the type apart from the variables in it, whose names are added to the used ones
        let rec isCoercible (typeRef : IntrospectionTypeRef) (value : InputValue) =
            match value with
            | ListValue _
            | ObjectValue _ -> isHeldCoercible typeRef value
            | _ -> isValueCoercible typeRef value

        // A list or an object, which is remembered when it passes, once the walk is over its budget. The items are counted
        // within the budget only: past it a list that is held many times is met as many times, and counting it each time
        // would take the product of its length and the number of the times
        and isHeldCoercible (typeRef : IntrospectionTypeRef) (value : InputValue) =
            if visited <= WalkBudget then
                visited <- visited + 1 + heldCount value
                isValueCoercible typeRef value
            else
                let coerced = { Held = heldBy value; Type = typeRef; ArgumentName = null }
                if walked.Contains coerced then
                    true
                else
                    let passed = isValueCoercible typeRef value
                    if passed then
                        walked.Add coerced |> ignore
                    passed

        and isValueCoercible (typeRef : IntrospectionTypeRef) (value : InputValue) =
            match value with
            | NullValue -> typeRef.Kind <> TypeKind.NON_NULL
            | NonNullOf typeRef innerType -> isCoercible innerType value
            | VariableName variableName ->
                // Every operation goes through the variables listed: the diagnostic of each use is left to walk
                addUsed variableName
                true
            | ItemsOf typeRef (struct (items, itemType)) -> items |> List.forall (isCoercible itemType)
            | SingleItemOf typeRef itemType -> isCoercible itemType value
            | LiteralOf schemaInfo typeRef acceptedLiterals ->
                let accepted =
                    acceptedLiterals.HasFlag value.LiteralKind
                    && isInRangeOfScalar typeRef value
                if accepted && (value.IsListValue || value.IsObjectValue) then
                    forEachVariable typeRef (fun variableName _ -> addUsed variableName) null value
                accepted
            | EnumValue enumName when typeRef.Kind = TypeKind.ENUM -> isEnumValue typeRef enumName
            | ObjectValue props when typeRef.Kind = TypeKind.INPUT_OBJECT ->
                match schemaInfo.TryGetTypeByRef typeRef with
                | ValueSome inputType ->
                    let struct (fieldsByName, requiredFields) = getInputFields inputType
                    requiredFields.All (fun field -> props.ContainsKey field)
                    && props
                       |> Map.forall (fun fieldName fieldValue ->
                           match fieldsByName.TryGetValue fieldName with
                           | true, field -> isCoercible field.Type fieldValue
                           | false, _ -> false
                       )
                | ValueNone -> false
            | _ -> false

        // Finds in order what is wrong with the value, as the errors of the value are reported, and the variables used in it:
        // the rest of the value is not walked once more errors are found than are reported
        let rec walk
            (inDefaultValue : bool)
            (typeRef : IntrospectionTypeRef)
            (name : string | null)
            (value : InputValue)
            (builder : DiagnosticsBuilder)
            : unit =
            match value with
            | ListValue _
            | ObjectValue _ -> walkHeld inDefaultValue typeRef name value builder
            | _ -> walkValue inDefaultValue typeRef name value builder

        // A list or an object, which is remembered when it has no errors, once the walk is over its budget. One with errors is
        // walked again wherever it occurs, as each of its places reports them
        and walkHeld
            (inDefaultValue : bool)
            (typeRef : IntrospectionTypeRef)
            (name : string | null)
            (value : InputValue)
            (builder : DiagnosticsBuilder)
            : unit =
            if visited <= WalkBudget then
                visited <- visited + 1 + heldCount value
                walkValue inDefaultValue typeRef name value builder
            else
                let coerced = { Held = heldBy value; Type = typeRef; ArgumentName = name }
                if not (walked.Contains coerced) then
                    let errorsBefore = builder.ReasonCount
                    walkValue inDefaultValue typeRef name value builder
                    if builder.ReasonCount = errorsBefore then
                        walked.Add coerced |> ignore

        // The items of a list in order, while there is room for more errors
        and walkItems
            (inDefaultValue : bool)
            (itemType : IntrospectionTypeRef)
            (name : string | null)
            (items : InputValue list)
            (builder : DiagnosticsBuilder)
            : unit =
            let mutable rest = items
            while not builder.IsFull && not rest.IsEmpty do
                walk inDefaultValue itemType name rest.Head builder
                rest <- rest.Tail

        and walkValue
            (inDefaultValue : bool)
            (typeRef : IntrospectionTypeRef)
            (name : string | null)
            (value : InputValue)
            (builder : DiagnosticsBuilder)
            : unit =
            let notCoercible () = builder.AddReason (DiagnosticKind.NotCoercible, name, "", "")
            match value with
            | NullValue when typeRef.Kind = TypeKind.NON_NULL -> builder.AddReason (DiagnosticKind.NullForNonNull, name, "", "")
            | NullValue -> ()
            | NonNullOf typeRef innerType -> walk inDefaultValue innerType name value builder
            // A default value must be a constant, so a variable in it is reported by validateVariableDefaultsAreConstant
            // instead of followed: following it could loop forever, as in query ($a: Int = $a)
            | VariableName _ when inDefaultValue -> ()
            | VariableName variableName -> builder.AddUse (variableName, name)
            | ItemsOf typeRef (struct (items, itemType)) -> walkItems inDefaultValue itemType name items builder
            | SingleItemOf typeRef itemType -> walk inDefaultValue itemType name value builder
            | LiteralOf schemaInfo typeRef acceptedLiterals ->
                if not (acceptedLiterals.HasFlag value.LiteralKind && isInRangeOfScalar typeRef value) then
                    notCoercible ()
                elif not inDefaultValue && (value.IsListValue || value.IsObjectValue) then
                    forEachVariable typeRef (fun variableName useName -> builder.AddUse (variableName, useName)) name value
            | EnumValue enumName when typeRef.Kind = TypeKind.ENUM ->
                if not (isEnumValue typeRef enumName) then
                    notCoercible ()
            | ObjectValue props when typeRef.Kind = TypeKind.INPUT_OBJECT ->
                match schemaInfo.TryGetTypeByRef typeRef with
                | ValueSome inputType ->
                    let struct (fieldsByName, requiredFields) = getInputFields inputType
                    // The fields that are missing, in the order of the schema, come before the fields given
                    let mutable index = 0
                    while not builder.IsFull && index < requiredFields.Length do
                        let field = requiredFields[index]
                        if not (props.ContainsKey field) then
                            builder.AddReason (DiagnosticKind.MissingField, name, typeRef.Name.Value, field)
                        index <- index + 1
                    use fields = (props :> seq<KeyValuePair<string, InputValue>>).GetEnumerator ()
                    while not builder.IsFull && fields.MoveNext () do
                        let (KeyValue (fieldName, fieldValue)) = fields.Current
                        match fieldsByName.TryGetValue fieldName with
                        | true, field -> walk inDefaultValue field.Type fieldName fieldValue builder
                        | false, _ -> builder.AddReason (DiagnosticKind.UnknownField, name, "", fieldName)
                | ValueNone -> notCoercible ()
            | _ -> notCoercible ()

        let findDiagnostics (limit : int) (inDefaultValue : bool) (typeRef : IntrospectionTypeRef) (value : InputValue) =
            let builder = DiagnosticsBuilder limit
            startWalk ()
            walk inDefaultValue typeRef null value builder
            builder.Diagnostics

        /// The names of the variables used in a value, when the value can be coerced to the type apart from them, and nothing
        /// when it cannot.
        member _.TryGetUsedVariables (typeRef : IntrospectionTypeRef, value : InputValue) =
            let key = struct (value, typeRef)
            match usedVariables.TryGetValue key with
            | true, found -> found
            | false, _ ->
                used <- noVariables
                startWalk ()
                let found = if isCoercible typeRef value then ValueSome used else ValueNone
                usedVariables.Add (key, found)
                found

        /// <summary>
        /// What is wrong with the value, apart from the default values of the variables used in it, which are reported
        /// where the variables are used.
        /// </summary>
        /// <remarks>
        /// The value is walked once for each type that it is coerced to, whichever arguments use it: the errors are made
        /// up of the diagnostics when they are reported.
        /// </remarks>
        member _.GetDiagnostics (typeRef : IntrospectionTypeRef, value : InputValue) =
            let key = struct (value, typeRef)
            match literalDiagnostics.TryGetValue key with
            | true, found -> found
            | false, _ ->
                let found = findDiagnostics (ErrorLimit.current ()) false typeRef value
                literalDiagnostics.Add (key, found)
                found

        /// <summary>
        /// What makes the use of a variable an error in the operation that defines it, or nothing when a value may use it.
        /// </summary>
        member _.TryGetVariableErrors (definition : VariableDefinition) =
            match definition.DefaultValue with
            | Some defaultValue ->
                match schemaInfo.TryGetInputType definition.Type with
                | Some variableType ->
                    // A default value must be a constant: the variables in it are reported by
                    // validateVariableDefaultsAreConstant and never followed, so only the rest of the value is checked
                    // The first error tells a wrong default value from a right one. The others are found when a value first uses
                    // the variable: an operation can define many variables with wrong default values and use none of them
                    let firstError = findDiagnostics 0 true variableType defaultValue
                    if firstError.Reasons.Count > 0 then
                        let limit = ErrorLimit.current ()
                        ValueSome (InvalidDefaultValue (lazy (findDiagnostics limit true variableType defaultValue)))
                    else
                        ValueNone
                | None -> ValueSome UnknownType
            | None -> ValueNone

    /// Whether a value uses none of the variables whose use is an error in an operation
    let private usesNoneOf (invalidVariables : IReadOnlyDictionary<string, VariableErrors>) (used : HashSet<string>) =
        // The variables of most operations are all right. Otherwise the smaller of the two sets is walked: an operation
        // spreading a fragment that uses thousands of variables would walk all of them to find the few that are wrong in it
        invalidVariables.Count = 0
        || (if invalidVariables.Count <= used.Count then
                invalidVariables.Keys
                |> Seq.forall (fun name -> not (used.Contains name))
            else
                used
                |> Seq.forall (fun name -> not (invalidVariables.ContainsKey name)))

    /// The message of the error that a diagnostic is reported as, for the argument that the walk of the value started at
    let private describe (argumentName : string) (diagnostic : Diagnostic) =
        let name =
            match diagnostic.Name with
            | null -> argumentName
            | name -> name
        match diagnostic.Kind with
        | DiagnosticKind.NullForNonNull ->
            $"Argument '%s{name}' value can not be coerced. It's type is non-nullable but the argument has a null value."
        | DiagnosticKind.MissingField ->
            $"Can not coerce argument '%s{name}'. Argument definition '%s{diagnostic.TypeName}' have a required field '%s{diagnostic.FieldName}', but that field does not exist in the literal value for the argument."
        | DiagnosticKind.UnknownField ->
            $"Can not coerce argument '%s{name}'. The field '%s{diagnostic.FieldName}' is not a valid field in the argument definition."
        // The use of a variable is only an error when the type of the variable is not known, and then the value can not
        // be coerced like any other
        | DiagnosticKind.NotCoercible
        | DiagnosticKind.VariableUse ->
            $"Argument field or value named '%s{name}' can not be coerced. It does not match a valid literal representation for the type."

    /// <summary>
    /// A cursor over the positions, in order, of the events of a value that are errors in an operation: either the errors of
    /// the value apart from the variables in it, or the uses of a single variable.
    /// </summary>
    [<Sealed>]
    type private ErrorPositions
        /// <param name="positions">The positions in the events of the value, in order, of at least one event.</param>
        /// <param name="variableErrors">
        /// What makes each use an error, for the uses of a variable, or nothing for the errors of the value.
        /// </param>
        (positions : IReadOnlyList<int>, variableErrors : VariableErrors voption) =

        let mutable index = 0

        /// What makes each use an error, for the uses of a variable, or nothing for the errors of the value apart from the
        /// variables in it
        member _.VariableErrors = variableErrors

        /// The position of the event that is next
        member _.Current = positions[index]

        /// Moves on to the next event, and whether there is one
        member _.MoveNext () =
            index <- index + 1
            index < positions.Count

    /// Orders the cursors by the position each is at. No two are at the same position, as an event is an error of the value
    /// or a use of one variable, so a sorted set of them keeps every one.
    let private byCurrentPosition =
        Comparer<ErrorPositions>.Create (fun first second -> first.Current.CompareTo second.Current)

    /// <summary>
    /// Checks the values of the arguments of a selected field or of a directive in an operation.
    /// </summary>
    /// <param name="state">What is known about the values of the document.</param>
    /// <param name="invalidVariables">The variables of the operation whose use is an error, by name.</param>
    /// <param name="path">The path that the errors are reported at.</param>
    /// <param name="inputs">The inputs that take the arguments, by their names.</param>
    /// <param name="arguments">The arguments to check.</param>
    let private checkArgumentValues
        (state : InputValueState)
        (invalidVariables : IReadOnlyDictionary<string, VariableErrors>)
        (path : FieldPath)
        (inputs : IntrospectionInputVal[])
        (arguments : Argument list)
        =
        let report (message : string) = AstError.AsResult (message, path)
        // Reports every error of the value in order, from what was found in the value once: run only once the value is known
        // not to coerce, or to use a variable whose use is an error, so that a valid value is walked once per document
        // instead of once per operation, and an invalid value is walked once instead of once per operation reporting it
        let reportDiagnostics (argumentName : string) (diagnostics : ValueDiagnostics) =
            // The errors of the value apart from the variables in it, and the uses of the variables whose use is an error: the
            // other uses are not gone through
            let pending = SortedSet<ErrorPositions> (byCurrentPosition)
            if diagnostics.Reasons.Count > 0 then
                pending.Add (ErrorPositions (diagnostics.Reasons, ValueNone)) |> ignore

            let consider (usePositions : IReadOnlyList<int>) (variableErrors : VariableErrors) =
                pending.Add (ErrorPositions (usePositions, ValueSome variableErrors))
                |> ignore
            // The smaller of the invalid variables of the operation and those of the value is walked, as in usesNoneOf
            let uses = diagnostics.Uses
            if invalidVariables.Count <= uses.Count then
                for KeyValue (variableName, variableErrors) in invalidVariables do
                    match uses.TryGetValue variableName with
                    | true, usePositions -> consider usePositions variableErrors
                    | false, _ -> ()
            else
                for KeyValue (variableName, usePositions) in uses do
                    match invalidVariables.TryGetValue variableName with
                    | true, variableErrors -> consider usePositions variableErrors
                    | false, _ -> ()
            // The errors are made one at a time, in the order of the value, and handed to a single collector, so the replay
            // stops at the limit even when a single use of a variable adds more errors than that, and the uses that follow are
            // not looked at.
            seq {
                while pending.Count > 0 do
                    let source = pending.Min
                    pending.Remove source |> ignore
                    let diagnostic = diagnostics.Events[source.Current]
                    if source.MoveNext () then
                        pending.Add source |> ignore
                    match source.VariableErrors with
                    | ValueSome (InvalidDefaultValue defaults) ->
                        // The default value is reported for the argument or input field that uses the variable
                        let useName =
                            match diagnostic.Name with
                            | null -> argumentName
                            | useName -> useName
                        for reason in defaults.Value.Events do
                            yield report (describe useName reason)
                    | ValueSome UnknownType
                    | ValueNone -> yield report (describe argumentName diagnostic)
            }
            |> ValidationResult.collect id
        arguments
        |> ValidationResult.collect (fun arg ->
            match inputs |> Array.vtryFind (fun x -> x.Name = arg.Name) with
            | ValueSome input ->
                match state.TryGetUsedVariables (input.Type, arg.Value) with
                | ValueSome used when used |> usesNoneOf invalidVariables -> Success
                | _ -> reportDiagnostics arg.Name (state.GetDiagnostics (input.Type, arg.Value))
            | ValueNone -> Success
        )

    /// Checks the values of the arguments of a selected field in an operation
    let private checkInputValue
        (state : InputValueState)
        (invalidVariables : IReadOnlyDictionary<string, VariableErrors>)
        (selection : SelectionInfo)
        =
        checkArgumentValues state invalidVariables selection.Path selection.InputValues selection.Field.Arguments

    /// The variables whose use is an error in a fragment, or in an operation that has no variables
    // Not sized: it stays empty
    let private noInvalidVariables : IReadOnlyDictionary<string, VariableErrors> =
        Dictionary<string, VariableErrors> (StringComparer.Ordinal)

    /// <summary>
    /// The variables of an operation whose use is an error, by name, the first definition of a name winning as in the rest of
    /// validation.
    /// </summary>
    /// <remarks>
    /// Every operation looks for these variables in each field of the fragments it spreads, so the variables that values may
    /// use, which are all of them in most operations, are left out.
    /// </remarks>
    let private invalidVariablesOf
        (state : InputValueState)
        (definitions : VariableDefinition list)
        : IReadOnlyDictionary<string, VariableErrors> =
        match definitions with
        | [] -> noInvalidVariables
        | _ ->
            let names = HashSet.ordinalNames definitions.Length
            // Almost every variable is right, so these are not sized for all of them
            let invalidVariables = Dictionary<string, VariableErrors> (StringComparer.Ordinal)
            for definition in definitions do
                if names.Add definition.VariableName then
                    state.TryGetVariableErrors definition
                    |> ValueOption.iter (fun variableErrors -> invalidVariables.Add (definition.VariableName, variableErrors))
            invalidVariables

    /// The variables that the arguments of the field use, each once however many of the arguments use it
    let private variablesUsedBy (state : InputValueState) (selection : SelectionInfo) =
        let mutable names = noVariables
        for arg in selection.Field.Arguments do
            match selection.InputValues |> Array.vtryFind (fun x -> x.Name = arg.Name) with
            | ValueSome input ->
                match state.TryGetUsedVariables (input.Type, arg.Value) with
                | ValueSome used when used.Count > 0 ->
                    if names.Count = 0 then
                        names <- HashSet.ordinalNames used.Count
                    names.UnionWith used
                | _ -> ()
            | ValueNone -> ()
        names

    /// <summary>
    /// The input value rule.
    /// </summary>
    /// <remarks>
    /// Like every rule, it stops collecting errors once it has found more than <see cref="ErrorLimit"/> allows, however
    /// the errors are nested in the value that causes them.
    /// </remarks>
    let internal validateInputValues (ctx : ValidationContext) =
        let state = InputValueState ctx.Schema
        // The literal values of a field are the same in every definition that selects it, so once they pass, only the
        // variables that the field uses are left to check in the definitions that follow
        // Not sized: how many distinct fields there are is known only by walking the definitions
        let usedVariables = Dictionary<SelectedField, HashSet<string>> (selectedFieldComparer)
        let checkField (invalidVariables : IReadOnlyDictionary<string, VariableErrors>) (selection : SelectionInfo) =
            let field = selectedField selection
            match usedVariables.TryGetValue field with
            | true, used when used |> usesNoneOf invalidVariables -> Success
            | _ ->
                let result = checkInputValue state invalidVariables selection
                if result.IsSuccess then
                    usedVariables[field] <- variablesUsedBy state selection
                result
        // Without fragments a field is of one definition only, so nothing has to be remembered for the others
        let checkField = if ctx.InlinableFragments.Count = 0 then checkInputValue state else checkField
        /// Checks the argument values of each of the directives that the schema defines
        let checkDirectives (invalidVariables : IReadOnlyDictionary<string, VariableErrors>) (path : FieldPath) directives =
            onKnownDirectives ctx.Schema directives (fun directiveDef directive ->
                checkArgumentValues state invalidVariables path directiveDef.Args directive.Arguments
            )
        ctx.Definitions
        |> ValidationResult.collect (fun def ->
            let variableDefinitions =
                match def with
                | OperationDefinitionInfo odef -> odef.Definition.VariableDefinitions
                | FragmentDefinitionInfo _ -> []
            // The variables, and so the outcome of the check, are those of one definition
            let invalidVariables = invalidVariablesOf state variableDefinitions
            /// Checks the argument values of a field and of its directives
            let checkSelection (selection : SelectionInfo) =
                let argumentsValid =
                    if selection.Field.Arguments.IsEmpty then
                        Success
                    else
                        checkField invalidVariables selection
                argumentsValid @@ checkDirectives invalidVariables selection.Path selection.Field.Directives
            let checkSelectionOnce = checkOncePerField ctx checkSelection
            // The directives that are not on fields: those of an operation come before its selection set in the document
            let directivesValid =
                def.Definition
                |> onDirectivesOutsideFields (fun _ -> ValueNone) (fun path _ directives ->
                    checkDirectives invalidVariables path directives
                )
            directivesValid
            @@ (def.SelectionSet
                |> onSelectionsAndBelow (fun selection ->
                    // A field without arguments and directives has no values to check, so it is not remembered either
                    if selection.Field.Arguments.IsEmpty && selection.Field.Directives.IsEmpty then
                        Success
                    else
                        checkSelectionOnce selection
                ))
        )

    let rec private getDistinctDirectiveNamesInSelection (path : FieldPath) (selection : Selection) : (FieldPath * Set<string>) list =
        match selection with
        | Field field ->
            let path = box field.AliasOrName :: path
            let fieldDirectives = [ path, field.Directives |> Seq.map _.Name |> Set.ofSeq ]
            let selectionSetDirectives =
                field.SelectionSet
                |> List.collect (getDistinctDirectiveNamesInSelection path)
            fieldDirectives |> List.append selectionSetDirectives
        | InlineFragment frag -> getDistinctDirectiveNamesInDefinition path (FragmentDefinition frag)
        | FragmentSpread spread -> [
            path,
            spread.Directives
            |> Seq.map _.Name
            |> Set.ofSeq
          ]

    and private getDistinctDirectiveNamesInDefinition (path : FieldPath) (frag : Definition) : (FieldPath * Set<string>) list =
        let fragDirectives = [ path, frag.Directives |> Seq.map _.Name |> Set.ofSeq ]
        let selectionSetDirectives =
            frag.SelectionSet
            |> List.collect (getDistinctDirectiveNamesInSelection path)
        fragDirectives @ selectionSetDirectives

    let internal validateDirectivesDefined (ctx : ValidationContext) =
        ctx.Definitions
        |> List.collect (fun def ->
            let path =
                match def.Name with
                | ValueSome name -> [ box name ]
                | ValueNone -> []
            getDistinctDirectiveNamesInDefinition path def.Definition)
        |> ValidationResult.collect (fun (path, names) ->
            names
            |> ValidationResult.collect (fun name ->
                if
                    ctx.Schema.Directives
                    |> Array.exists (fun x -> x.Name = name)
                then
                    Success
                else
                    AstError.AsResult ($"Directive '%s{name}' is not defined in the schema.", path)))

    let private validateDirective
        (schemaInfo : SchemaInfo)
        (path : FieldPath)
        (location : DirectiveLocation)
        (onError : Directive -> string)
        (directive : Directive)
        =
        schemaInfo.Directives
        |> ValidationResult.collect (fun d ->
            if d.Name = directive.Name then
                if d.Locations |> Array.contains location then
                    Success
                else
                    AstError.AsResult (onError directive, path)
            else
                Success)

    type private InlineFragmentContext = {
        Schema : SchemaInfo
        FragmentDefinitions : FragmentDefinition list
        Path : FieldPath
        Directives : Directive list
        SelectionSet : Selection list
    }

    let rec private checkDirectivesInValidLocationOnInlineFragment (ctx : InlineFragmentContext) =
        let directivesValid =
            ctx.Directives
            |> ValidationResult.collect (
                validateDirective ctx.Schema ctx.Path DirectiveLocation.INLINE_FRAGMENT (fun d ->
                    $"An inline fragment has a directive '%s{d.Name}', but this directive location is not supported by the schema definition.")
            )
        let directivesValidInSelectionSet =
            ctx.SelectionSet
            |> ValidationResult.collect (checkDirectivesInValidLocationOnSelection ctx.Schema ctx.FragmentDefinitions ctx.Path)
        directivesValid @@ directivesValidInSelectionSet

    and private checkDirectivesInValidLocationOnSelection
        (schemaInfo : SchemaInfo)
        (fragmentDefinitions : FragmentDefinition list)
        (path : FieldPath)
        =
        function
        | Field field ->
            let path = box field.AliasOrName :: path
            let directivesValid =
                field.Directives
                |> ValidationResult.collect (
                    validateDirective schemaInfo path DirectiveLocation.FIELD (fun directiveDef ->
                        $"Field or alias '%s{field.AliasOrName}' has a directive '%s{directiveDef.Name}', but this directive location is not supported by the schema definition.")
                )
            let directivesValidInSelectionSet =
                field.SelectionSet
                |> ValidationResult.collect (checkDirectivesInValidLocationOnSelection schemaInfo fragmentDefinitions path)
            directivesValid @@ directivesValidInSelectionSet
        | InlineFragment frag ->
            let fragCtx = {
                Schema = schemaInfo
                FragmentDefinitions = fragmentDefinitions
                Path = path
                Directives = frag.Directives
                SelectionSet = frag.SelectionSet
            }
            checkDirectivesInValidLocationOnInlineFragment fragCtx
        | _ -> Success // We don't validate spreads here, they are being validated in another function

    type private FragmentSpreadContext = {
        Schema : SchemaInfo
        FragmentDefinitions : FragmentDefinition list
        Path : FieldPath
        FragmentName : string
        Directives : Directive list
        SelectionSet : Selection list
    }

    let rec private checkDirectivesInValidLocationOnFragmentSpread (ctx : FragmentSpreadContext) =
        let directivesValid =
            ctx.Directives
            |> ValidationResult.collect (
                validateDirective ctx.Schema ctx.Path DirectiveLocation.FRAGMENT_SPREAD (fun d ->
                    $"Fragment '%s{ctx.FragmentName}' has a directive '%s{d.Name}', but this directive location is not supported by the schema definition.")
            )
        let directivesValidInSelectionSet =
            ctx.SelectionSet
            |> ValidationResult.collect (checkDirectivesInValidLocationOnSelection ctx.Schema ctx.FragmentDefinitions ctx.Path)
        directivesValid @@ directivesValidInSelectionSet

    let private checkDirectivesInOperation
        (schemaInfo : SchemaInfo)
        (fragmentDefinitions : FragmentDefinition list)
        (path : FieldPath)
        (operation : OperationDefinition)
        =
        let expectedLocation =
            match operation.OperationType with
            | Query -> DirectiveLocation.QUERY
            | Mutation -> DirectiveLocation.MUTATION
            | Subscription -> DirectiveLocation.SUBSCRIPTION
        let directivesValid =
            operation.Directives
            |> ValidationResult.collect (
                validateDirective schemaInfo path expectedLocation (fun directiveDef ->
                    match operation.Name with
                    | ValueSome operationName ->
                        $"%s{operation.OperationType.ToString ()} operation '%s{operationName}' has a directive '%s{directiveDef.Name}', but this directive location is not supported by the schema definition."
                    | ValueNone ->
                        $"This %s{operation.OperationType.ToString ()} operation has a directive '%s{directiveDef.Name}', but this directive location is not supported by the schema definition.")
            )
        let directivesValidInSelectionSet =
            operation.SelectionSet
            |> ValidationResult.collect (checkDirectivesInValidLocationOnSelection schemaInfo fragmentDefinitions path)
        directivesValid @@ directivesValidInSelectionSet

    let internal validateDirectivesAreInValidLocations (ctx : ValidationContext) =
        let fragmentDefinitions = ctx.FragmentDefinitions |> List.map _.Definition
        ctx.Document.Definitions
        |> ValidationResult.collect (fun def ->
            let path = def.Name |> ValueOption.map box |> ValueOption.toList
            match def with
            | OperationDefinition odef -> checkDirectivesInOperation ctx.Schema fragmentDefinitions path odef
            | FragmentDefinition frag when frag.Name.IsSome ->
                let fragCtx = {
                    Schema = ctx.Schema
                    FragmentDefinitions = fragmentDefinitions
                    Path = path
                    FragmentName = frag.Name.Value
                    Directives = frag.Directives
                    SelectionSet = frag.SelectionSet
                }
                checkDirectivesInValidLocationOnFragmentSpread fragCtx
            | _ -> Success)

    let rec private getDirectiveNamesInSelection (path : FieldPath) (selection : Selection) : (FieldPath * string list) list =
        match selection with
        | Field field ->
            let path = box field.AliasOrName :: path
            let fieldDirectives = [ path, field.Directives |> List.map _.Name ]
            let selectionSetDirectives =
                field.SelectionSet
                |> List.collect (getDirectiveNamesInSelection path)
            fieldDirectives |> List.append selectionSetDirectives
        | InlineFragment frag -> getDirectiveNamesInDefinition path (FragmentDefinition frag)
        | FragmentSpread spread -> [ path, spread.Directives |> List.map _.Name ]

    and private getDirectiveNamesInDefinition (path : FieldPath) (frag : Definition) : (FieldPath * string list) list =
        let fragDirectives = [ path, frag.Directives |> List.map _.Name ]
        let selectionSetDirectives =
            frag.SelectionSet
            |> List.collect (getDirectiveNamesInSelection path)
        fragDirectives |> List.append selectionSetDirectives

    let internal validateUniqueDirectivesPerLocation (ctx : ValidationContext) =
        ctx.Definitions
        |> List.collect (fun def ->
            let path =
                match def.Name with
                | ValueSome name -> [ box name ]
                | ValueNone -> []
            let defDirectives = path, def.Directives |> List.map _.Name
            let selectionSetDirectives =
                def.Definition.SelectionSet
                |> List.collect (getDirectiveNamesInSelection path)
            defDirectives :: selectionSetDirectives)
        |> ValidationResult.collect (fun (path, directives) ->
            directives
            |> Seq.countBy id
            |> ValidationResult.collect (fun (name, count) ->
                if count <= 1 then
                    Success
                else
                    match tryFindDirective ctx.Schema name with
                    | ValueSome definition when definition.IsRepeatable -> Success
                    | _ ->
                        AstError.AsResult (
                            $"Directive '%s{name}' appears %i{count} times in the location it is used. Directives must be unique in their locations.",
                            path
                        )))

    let internal validateVariableUniqueness (ctx : ValidationContext) =
        ctx.Document.Definitions
        |> ValidationResult.collect (function
            | OperationDefinition def ->
                // Two variables of one name are duplicates whatever their types and default values are. Counting the whole
                // definitions would also compare each with every other one of the same hash code, which is easy to forge
                let names = def.VariableDefinitions |> Seq.map _.VariableName
                collectRepeatedNames def.VariableDefinitions.Length names (fun variableName count ->
                    match def.Name with
                    | ValueSome operationName ->
                        AstError.AsResult
                            $"A variable '$%s{variableName}' in operation '%s{operationName}' is declared %i{count} times. Variables must be unique in their operations."
                    | ValueNone ->
                        AstError.AsResult
                            $"A variable '$%s{variableName}' is declared %i{count} times in the operation. Variables must be unique in their operations."
                )
            | _ -> Success
        )

    let internal validateVariablesAsInputTypes (ctx : ValidationContext) =
        ctx.Document.Definitions
        |> ValidationResult.collect (function
            | OperationDefinition def ->
                def.VariableDefinitions
                |> ValidationResult.collect (fun var ->
                    match def.Name, ctx.Schema.TryGetInputType (var.Type) with
                    | ValueSome operationName, None ->
                        AstError.AsResult (
                            $"A variable '$%s{var.VariableName}' in operation '%s{operationName}' has a type that is not an input type defined by the schema (%s{var.Type.ToString ()})."
                        )
                    | ValueNone, None ->
                        AstError.AsResult (
                            $"A variable '$%s{var.VariableName}' has a type is not an input type defined by the schema (%s{var.Type.ToString ()})."
                        )
                    | _ -> Success)
            | _ -> Success)

    /// Whether the value is a variable or has one among its items or fields, at any depth
    let private refersToVariable (value : InputValue) =
        // A document that is built in code can hold the same list or object many times over, so each of them is entered once
        let rec refers (entered : HashSet<obj>) (value : InputValue) =
            match value with
            | VariableName _ -> true
            | ListValue items -> entered.Add (heldBy value) && items |> List.exists (refers entered)
            | ObjectValue props -> entered.Add (heldBy value) && props |> Map.exists (fun _ item -> refers entered item)
            | _ -> false
        // The set of the entered lists and objects is not sized: how many the value holds is known only by the walk
        match value with
        | VariableName _ -> true
        | ListValue _
        | ObjectValue _ -> refers (HashSet<obj> (HashIdentity.Reference)) value
        | _ -> false

    /// <summary>
    /// Reports a default value of a variable that refers to a variable, as a default value is a constant: it is used when no
    /// value is passed for the variable, so there are no values of variables to take.
    /// </summary>
    /// <remarks>
    /// The grammar of GraphQL only allows constants as default values, but the parser accepts variables in them. The other
    /// rules never follow such a variable: following it could loop forever, as in <c>query ($a: Int = $a)</c>.
    /// </remarks>
    let internal validateVariableDefaultsAreConstant (ctx : ValidationContext) =
        ctx.Document.Definitions
        |> ValidationResult.collect (function
            | OperationDefinition def ->
                def.VariableDefinitions
                |> ValidationResult.collect (fun var ->
                    let isConstant =
                        match var.DefaultValue with
                        | Some defaultValue -> not (refersToVariable defaultValue)
                        | None -> true
                    match def.Name, isConstant with
                    | _, true -> Success
                    | ValueSome operationName, false ->
                        AstError.AsResult (
                            $"A variable '$%s{var.VariableName}' in operation '%s{operationName}' has a default value that refers to a variable. A default value must be a constant."
                        )
                    | ValueNone, false ->
                        AstError.AsResult (
                            $"A variable '$%s{var.VariableName}' has a default value that refers to a variable. A default value must be a constant."
                        )
                )
            | _ -> Success
        )

    /// <summary>
    /// Looks for the variables that a value refers to, those that are items of its lists and fields of its input objects at any
    /// depth as well, and gives the error that <paramref name="reportUndefined"/> creates for each one that the operation does not
    /// define.
    /// </summary>
    /// <remarks>
    /// A variable that the request omits is not an error, so the coercion of the value takes it as no value. The coercion cannot
    /// tell such a variable from one that the operation does not declare, so this is the place to reject the latter.
    /// </remarks>
    let private checkVariablesDefinedInValue
        (variableDefinitions : Set<string>)
        (reportUndefined : string -> ValidationResult<'Err>)
        (value : InputValue)
        =
        let checkName (varName : string) =
            if variableDefinitions |> Set.contains varName then
                Success
            else
                reportUndefined varName
        // A document that is built in code can hold the same list or object many times over, so each of them is walked once
        let rec walk (walked : HashSet<obj>) (value : InputValue) =
            match value with
            | VariableName varName -> checkName varName
            | ListValue items when walked.Add (heldBy value) -> items |> ValidationResult.collect (walk walked)
            | ObjectValue fields when walked.Add (heldBy value) -> fields.Values |> ValidationResult.collect (walk walked)
            | _ -> Success
        match value with
        | VariableName varName -> checkName varName
        // The set of the walked lists and objects is created for a value that holds them: most arguments do not
        | ListValue _
        | ObjectValue _ -> walk (HashSet<obj> (HashIdentity.Reference)) value
        | _ -> Success

    /// The variables that the values of the arguments of a field or of a directive refer to, at any depth
    type private ReferencedVariables = {
        /// Each reference, with the name of the argument that holds it, in the order of the values
        References : struct (string * string)[]
        /// The name of each referenced variable, once
        Names : string[]
    }

    /// Finds the variables that the values of the arguments refer to
    let private findReferencedVariables (arguments : Argument list) =
        // Not sized: how many references the values hold is known only by walking them
        let references = ResizeArray<struct (string * string)> ()
        for argument in arguments do
            // With no variable defined, the walk reports each reference, which is recorded here
            argument.Value
            |> checkVariablesDefinedInValue Set.empty (fun varName ->
                references.Add (struct (argument.Name, varName))
                Success
            )
            |> ignore
        {
            References = references.ToArray ()
            Names =
                references
                |> Seq.map (fun (struct (_, varName)) -> varName)
                |> Seq.distinct
                |> Seq.toArray
        }

    /// <summary>
    /// Gives the error that <paramref name="reportUndefined"/> creates from the names of the argument and of the variable for
    /// each reference of the arguments to a variable that the operation does not define.
    /// </summary>
    /// <remarks>
    /// A fragment is looked into by every operation that spreads it, while the values of its arguments are the same for all of
    /// them, so they are walked once: <paramref name="referenced"/> keeps what was found, by the list of the arguments.
    /// </remarks>
    let private checkVariablesDefinedInArguments
        (referenced : Dictionary<Argument list, ReferencedVariables>)
        (variableDefinitions : Set<string>)
        (reportUndefined : string -> string -> ValidationResult<GQLProblemDetails>)
        (arguments : Argument list)
        =
        if arguments.IsEmpty then
            Success
        else
            let variables =
                match referenced.TryGetValue arguments with
                | true, variables -> variables
                | false, _ ->
                    let variables = findReferencedVariables arguments
                    referenced.Add (arguments, variables)
                    variables
            // The references can be many more than the names, so they are gone through only when one of the names is undefined,
            // which gives an error
            if variables.Names |> Array.forall variableDefinitions.Contains then
                Success
            else
                variables.References
                |> ValidationResult.collect (fun (struct (argumentName, varName)) ->
                    if variableDefinitions.Contains varName then
                        Success
                    else
                        reportUndefined argumentName varName
                )

    /// What a directive is on, which the error of a variable that the directive refers to names
    [<Struct>]
    type private DirectiveOwner =
        | OfField of field : string
        | OfInlineFragment
        | OfFragmentSpread of spread : string
        | OfFragmentDefinition of fragment : string

    let private checkVariablesDefinedInDirective
        (referenced : Dictionary<Argument list, ReferencedVariables>)
        (variableDefinitions : Set<string>)
        (path : FieldPath)
        (owner : DirectiveOwner)
        (directive : Directive)
        =
        directive.Arguments
        |> checkVariablesDefinedInArguments referenced variableDefinitions (fun argumentName varName ->
            // The path cannot name the owner: it is empty for an inline fragment at the root of an anonymous operation
            let ownerDescription =
                match owner with
                | OfField field -> $"field with alias or name '%s{field}'"
                | OfInlineFragment -> "an inline fragment"
                | OfFragmentSpread spread -> $"fragment spread '%s{spread}'"
                | OfFragmentDefinition fragment -> $"fragment '%s{fragment}'"
            AstError.AsResult (
                $"A variable '%s{varName}' is referenced in an argument '%s{argumentName}' of directive '%s{directive.Name}' of %s{ownerDescription}, but that variable is not defined in the operation.",
                path
            )
        )

    /// What is left to look into of the walk of an operation for the variables that it has to define
    [<Struct>]
    type private PendingVariableCheck =
        | PendingSelections of selections : Selection list * selectionsPath : FieldPath
        | PendingDirectives of directives : Directive list * owner : DirectiveOwner * directivesPath : FieldPath

    /// <summary>
    /// The checks of the variables that the selections and the fragments that they spread refer to, in the order of the document:
    /// each gives an error for each variable that it looks at and the operation does not define.
    /// </summary>
    /// <remarks>
    /// <para>
    /// A variable that a fragment refers to has to be defined by every operation that spreads the fragment, so the fragments are
    /// looked into where they are spread, with the path of the spread. A fragment is looked into once for the operation, whatever
    /// the number of spreads that name it, and the fragments that spread one another in a cycle end there.
    /// </para>
    /// <para>
    /// What is left to look into is kept in a stack of its own, not in the call stack, which a long chain or ring of fragments
    /// would overflow.
    /// </para>
    /// </remarks>
    let private getVariableDefinitionChecks
        (fragments : IReadOnlyDictionary<string, FragmentDefinition>)
        (referenced : Dictionary<Argument list, ReferencedVariables>)
        (variableDefinitions : Set<string>)
        (path : FieldPath)
        (selections : Selection list)
        : (unit -> ValidationResult<GQLProblemDetails>) seq =
        let checkDirectives (path : FieldPath) (owner : DirectiveOwner) (directives : Directive list) () =
            directives
            |> ValidationResult.collect (checkVariablesDefinedInDirective referenced variableDefinitions path owner)
        let checkArguments (path : FieldPath) (field : Field) () =
            field.Arguments
            |> checkVariablesDefinedInArguments referenced variableDefinitions (fun argumentName varName ->
                AstError.AsResult (
                    $"A variable '$%s{varName}' is referenced in argument '%s{argumentName}' of field with alias or name '%s{field.AliasOrName}', but that variable is not defined in the operation.",
                    path
                )
            )
        seq {
            let spreadFragments = HashSet<string> (StringComparer.Ordinal)
            // Not sized: how deep the selections and the spreads of an operation go is known only by the walk
            let pending = Stack<PendingVariableCheck> ()
            pending.Push (PendingSelections (selections, path))
            while pending.Count > 0 do
                // What is pushed last is looked into first, so what follows is pushed below what comes before it
                match pending.Pop () with
                | PendingSelections ([], _) -> ()
                | PendingSelections (selection :: following, path) ->
                    pending.Push (PendingSelections (following, path))
                    match selection with
                    | Field field ->
                        let path = box field.AliasOrName :: path
                        pending.Push (PendingDirectives (field.Directives, OfField field.AliasOrName, path))
                        pending.Push (PendingSelections (field.SelectionSet, path))
                        yield checkArguments path field
                    | InlineFragment frag ->
                        pending.Push (PendingDirectives (frag.Directives, OfInlineFragment, path))
                        pending.Push (PendingSelections (frag.SelectionSet, path))
                    | FragmentSpread spread ->
                        yield checkDirectives path (OfFragmentSpread spread.Name) spread.Directives
                        match fragments.TryGetValue spread.Name with
                        | true, fragment when spreadFragments.Add spread.Name ->
                            pending.Push (PendingDirectives (fragment.Directives, OfFragmentDefinition spread.Name, path))
                            pending.Push (PendingSelections (fragment.SelectionSet, path))
                        // A fragment that the document does not define is reported by the rule of the spreads
                        | _ -> ()
                | PendingDirectives (directives, owner, path) -> yield checkDirectives path owner directives
        }

    /// <summary>
    /// Adds the names of the variables that the values of one document hold, walking a list or an object that is too big to be
    /// walked along every path to it once for each set of names that it is added to.
    /// </summary>
    /// <remarks>
    /// <para>
    /// A document that is built in code can hold the same list or object many times over, in one value and in the values of many
    /// operations, so walking a value along every path to its lists and objects can take exponential time, and walking it for
    /// every operation that has it takes the product of their numbers. The names of a list or an object that an earlier walk met
    /// are therefore collected and remembered, by the list or the map that holds them, by reference.
    /// </para>
    /// <para>
    /// A document that is parsed from text holds each of them once, so only its references are kept. A set of names for each of
    /// them would take the names times the levels of the lists and objects that are nested into each other.
    /// </para>
    /// <para>
    /// Almost no document has such a value, so the collections are created when the first one is found. The walks recurse as deep
    /// as the values nest, which validation limits to <see cref="DocumentLimitsDefaults.MaxNestingDepth"/> levels.
    /// </para>
    /// <para>
    /// The walks return no set of their own: they add to a set that the caller has created and reads afterwards, the same one for
    /// all the values whose names it wants together, such as those of all the arguments of an operation. A set for each value that
    /// is then merged into the one above it would copy the names once for each level of the lists and objects.
    /// </para>
    /// </remarks>
    [<Sealed>]
    type private ValueVariables () =

        /// The lists and objects that the walks over the budget have met, by reference: the names of one that is met again are remembered
        let mutable met : HashSet<obj> voption = ValueNone

        /// The names of the variables in the lists and objects that were met again. A set is not changed once it is in here
        let mutable collected : Dictionary<obj, HashSet<string>> voption = ValueNone

        let tryFind (value : InputValue) =
            match collected with
            | ValueSome sets ->
                match sets.TryGetValue (heldBy value) with
                | true, names -> ValueSome names
                | false, _ -> ValueNone
            | ValueNone -> ValueNone

        /// Whether no earlier walk met the list or the object, which is met from now on
        let isMetFirst (value : InputValue) =
            let values =
                match met with
                | ValueSome values -> values
                | ValueNone ->
                    // Not sized: how many lists and objects the walks meet is known only by walking them
                    let values = HashSet<obj> (HashIdentity.Reference)
                    met <- ValueSome values
                    values
            values.Add (heldBy value)

        /// <summary>
        /// Adds the names of the variables in the value to <paramref name="names"/>, walking each list and object once.
        /// </summary>
        /// <param name="remembering">
        /// Whether this walk collects names that are going to be remembered, and so walks everything itself. Any other walk
        /// remembers the names of a list or an object that an earlier walk has met, and adds them from there.
        /// </param>
        /// <param name="walked">The lists and objects that this walk has entered, by reference. The walk adds to it.</param>
        /// <param name="names">
        /// The set that the walk fills: the one that the caller of <see cref="ValueVariables.AddTo"/> gave, or a new one that is
        /// going to be remembered.
        /// </param>
        /// <param name="value">The value to look for variables in.</param>
        let rec add (remembering : bool) (walked : HashSet<obj>) (names : HashSet<string>) (value : InputValue) : unit =
            match value with
            | VariableName name -> names.Add name |> ignore
            | ListValue _
            | ObjectValue _ when walked.Add (heldBy value) ->
                match tryFind value with
                | ValueSome found -> names.UnionWith found
                | ValueNone when not (remembering || isMetFirst value) -> names.UnionWith (remember value)
                | ValueNone ->
                    match value with
                    | ListValue items -> List.iter (add remembering walked names) items
                    | ObjectValue fields -> fields |> Map.iter (fun _ field -> add remembering walked names field)
                    | _ -> ()
            | _ -> ()

        /// <summary>
        /// Collects the names of the variables in the list or the object, and remembers them for the walks that meet it later.
        /// </summary>
        /// <param name="value">The list or the object.</param>
        /// <returns>The remembered set, which is only read from now on, to add its names to other sets.</returns>
        and remember (value : InputValue) : HashSet<string> =
            // Not sized, neither is the set of the walked: the names, lists and objects of the value are known only by walking it
            let names = HashSet<string> (StringComparer.Ordinal)
            add true (HashSet<obj> (HashIdentity.Reference)) names value
            let sets =
                match collected with
                | ValueSome sets -> sets
                | ValueNone ->
                    // Not sized: only the lists and objects that several walks meet are remembered
                    let sets = Dictionary<obj, HashSet<string>> (HashIdentity.Reference)
                    collected <- ValueSome sets
                    sets
            sets.Add (heldBy value, names)
            names

        /// <summary>
        /// Adds the names of the variables in the value to <paramref name="names"/>, walking a list or an object along every path
        /// to it, unless its names are remembered.
        /// </summary>
        /// <remarks>
        /// This is the cheap attempt that is enough for almost every value, as it keeps no record of where it has been. Once the
        /// steps exceed <see cref="WalkBudget"/> it leaves the rest alone, and <paramref name="names"/> may lack some of the names.
        /// The value is then walked from its start by <c>add</c>. The names that are in the set by then do no harm, as adding one
        /// again changes nothing.
        /// </remarks>
        /// <param name="names">
        /// The set that the walk fills, which is the one that the caller of <see cref="ValueVariables.AddTo"/> gave. It is changed in
        /// place, and nothing else changes it during the walk.
        /// </param>
        /// <param name="steps">The number of the steps made before this value.</param>
        /// <param name="value">The value to look for variables in.</param>
        /// <returns>
        /// The number of the steps made so far, those of this value included. It exceeds <see cref="WalkBudget"/> if the walk has
        /// left something alone.
        /// </returns>
        let rec walk (names : HashSet<string>) (steps : int) (value : InputValue) : int =
            if steps > WalkBudget then
                steps
            else
                match value with
                | VariableName name ->
                    names.Add name |> ignore
                    steps + 1
                | ListValue _
                | ObjectValue _ ->
                    match tryFind value with
                    | ValueSome found ->
                        names.UnionWith found
                        steps + 1
                    | ValueNone ->
                        match value with
                        | ListValue items -> List.fold (walk names) (steps + 1) items
                        | ObjectValue fields -> Map.fold (fun steps _ field -> walk names steps field) (steps + 1) fields
                        | _ -> steps + 1
                | _ -> steps + 1

        /// <summary>Adds the names of the variables that the value holds, at any depth, to a set of the caller.</summary>
        /// <param name="names">
        /// The set to add to, which is changed in place. It may hold names already: a caller that wants the names of several values
        /// together passes the same set for each of them.
        /// </param>
        /// <param name="value">The value to look for variables in.</param>
        member _.AddTo (names : HashSet<string>, value : InputValue) =
            if walk names 0 value > WalkBudget then
                // The set of the walked is not sized: how many lists and objects the value holds is known only by the walk
                add false (HashSet<obj> (HashIdentity.Reference)) names value

    /// <summary>
    /// Checks the variables that a directive of the operation itself uses, at any depth of its lists and input objects, such as
    /// <c>@tag(values: [$v])</c> in <c>query Q($v: Int) @tag(values: [$v])</c>.
    /// </summary>
    let private checkVariablesDefinedInOperationDirective
        (values : ValueVariables)
        (variableDefinitions : Set<string>)
        (operation : OperationDefinition)
        (path : FieldPath)
        (directive : Directive)
        =
        directive.Arguments
        |> ValidationResult.collect (fun arg ->
            let report varName =
                AstError.AsResult (
                    $"A variable '$%s{varName}' is referenced in an argument '%s{arg.Name}' of directive '%s{directive.Name}' on %s{describeOperation operation}, but that variable is not defined in the operation.",
                    path
                )
            match arg.Value with
            | VariableName varName when not (variableDefinitions.Contains varName) -> report varName
            | ListValue _
            | ObjectValue _ ->
                // Not sized: how many variables the value uses is known only by walking it
                let used = HashSet<string> (StringComparer.Ordinal)
                values.AddTo (used, arg.Value)
                used
                |> ValidationResult.collect (fun varName -> if variableDefinitions.Contains varName then Success else report varName)
            | _ -> Success
        )

    let internal validateVariablesUsesDefined (ctx : ValidationContext) =
        let fragmentDefinitions = getFragmentDefinitions ctx.Document
        // At most one entry per definition, so the dictionary never has to grow. The first definition of a name is the one that a
        // spread gets, as everywhere that a fragment is looked up
        let fragments = Dictionary<string, FragmentDefinition> (fragmentDefinitions.Length, StringComparer.Ordinal)
        for fragment in fragmentDefinitions do
            if not (fragments.ContainsKey fragment.Name.Value) then
                fragments.Add (fragment.Name.Value, fragment)
        // Not sized: how many lists of arguments the operations reach is known only by going through them
        let referenced = Dictionary<Argument list, ReferencedVariables> (HashIdentity.Reference)
        let values = ValueVariables ()
        ctx.Document.Definitions
        |> ValidationResult.collect (function
            | OperationDefinition def ->
                let path = operationPath def
                let varNames =
                    def.VariableDefinitions
                    |> Seq.map _.VariableName
                    |> Set.ofSeq
                // The directives of the operation come before its selection set in the document
                (def.Directives
                 |> ValidationResult.collect (checkVariablesDefinedInOperationDirective values varNames def path))
                @@ (def.SelectionSet
                    |> getVariableDefinitionChecks fragments referenced varNames path
                    |> ValidationResult.collect (fun check -> check ()))
            | _ -> Success
        )

    /// <summary>
    /// The names of the variables a selection set uses itself, in the arguments and directives of its selections and in
    /// the given directives, and the names of the fragments it spreads, whose variables are not followed.
    /// </summary>
    /// <remarks>
    /// One pass, which does not depend on the number of variables: searching for each variable separately is quadratic in
    /// the size of the document. It recurses as deep as the document nests, which validation limits to
    /// <see cref="DocumentLimitsDefaults.MaxNestingDepth"/> levels, the lists and objects of arguments included, before any
    /// rule runs.
    /// <para>
    /// <paramref name="expectedNames"/> sizes the set of the names: the number of the variables that the operation declares,
    /// which bounds them in a valid document, or zero for a fragment, where nothing tells it before the walk.
    /// </para>
    /// </remarks>
    let private getOwnVariableUsages
        (values : ValueVariables)
        (expectedNames : int)
        (directives : Directive list)
        (selectionSet : Selection list)
        =
        let used = HashSet.ordinalNames expectedNames
        // Not sized: how many spreads the selections hold is known only by the walk
        let spreads = ResizeArray<string> ()

        let addArguments (arguments : Argument list) =
            arguments |> List.iter (fun argument -> values.AddTo (used, argument.Value))

        let addDirectives (directives : Directive list) =
            directives |> List.iter (fun directive -> addArguments directive.Arguments)

        let rec addSelection (selection : Selection) =
            addDirectives selection.Directives
            match selection with
            | Field field ->
                addArguments field.Arguments
                field.SelectionSet |> List.iter addSelection
            | InlineFragment fragment -> fragment.SelectionSet |> List.iter addSelection
            | FragmentSpread spread -> spreads.Add spread.Name
        addDirectives directives
        selectionSet |> List.iter addSelection
        struct (used, spreads)

    /// Removes the names the set of used names holds from the set of names, enumerating the smaller of the two sets
    let private removeUsed (names : HashSet<string>) (used : HashSet<string>) =
        if used.Count < names.Count then
            names.ExceptWith used
        else
            names.RemoveWhere (Predicate<string> used.Contains) |> ignore

    /// <summary>
    /// The variables that each of the fragments uses itself, for the fragments that the spreads name and for the fragments
    /// that those spread, each of them once even when it is part of a cycle.
    /// </summary>
    /// <remarks>
    /// The last spread is followed first. This does not recurse, and a fragment is looked at only when the next one is asked
    /// for, so a caller that stops early pays for the fragments that it reached only.
    /// </remarks>
    let private followFragments
        (summary : string -> struct (HashSet<string> * ResizeArray<string>) voption)
        (spreads : ResizeArray<string>)
        =
        seq {
            let followed = HashSet.ordinalNames spreads.Count
            let pending = Stack<string> (spreads)
            while pending.Count > 0 do
                let name = pending.Pop ()
                if followed.Add name then
                    match summary name with
                    | ValueSome (struct (used, fragmentSpreads)) ->
                        for spread in fragmentSpreads do
                            pending.Push spread
                        yield used
                    | ValueNone -> ()
        }

    /// Whether the lists have the same names in the same order
    let private areSameSpreadList (list : ResizeArray<string>) (otherList : ResizeArray<string>) =
        let mutable index = 0
        let mutable same = list.Count = otherList.Count
        while same && index < list.Count do
            same <- String.Equals (list[index], otherList[index], StringComparison.Ordinal)
            index <- index + 1
        same

    /// Compares the exact lists of the fragments that operations spread themselves, by the names in their order
    let private spreadListComparer =
        HashIdentity.FromFunctions<ResizeArray<string>>
            (fun list ->
                let mutable hash = list.Count
                for name in list do
                    hash <- Hash.Combine (hash, StringComparer.Ordinal.GetHashCode name)
                hash
            )
            areSameSpreadList

    /// What is known about one list of fragments that operations spread
    type private SpreadListUsage = {
        /// How many times an operation asked for the variables of the fragments of the list
        mutable Requests : int
        /// The steps that walking the fragments of the list has taken for the operations
        mutable WalkSteps : int64
        /// The steps of a walk that collecting the variables of all the fragments of the list is worth, once it is known
        mutable CollectSteps : int64 voption
        /// The variables that all the fragments of the list use, once walking the list has cost enough to collect them
        mutable Variables : HashSet<string> voption
        /// The number of the variables that all the fragments of the list use once they were collected, and before that the
        /// number of those of the biggest fragment, which it is at least
        mutable Size : int
    }

    /// How many different lists of spread fragments are known. The operations that spread any list beyond them walk its fragments.
    [<Literal>]
    let internal MaxRememberedLists = 256

    /// <summary>
    /// How many steps of a walk the collecting of one name is worth when the two are compared.
    /// </summary>
    /// <remarks>
    /// A walk looks up the few names of an operation in the sets of the fragments, while collecting hashes every name of every
    /// fragment, mostly one that is not in the cache of the processor, and adds it to a set that grows. That takes several
    /// times as long for a step, so a list is collected only once its walks have cost this many times the steps of collecting.
    /// Lists that operations spread only a few times, and operations with few variables to find, then take no longer than
    /// without remembering anything.
    /// </remarks>
    [<Literal>]
    let internal CollectedNameSteps = 4L

    /// <summary>
    /// Finds the variables that the fragments spread by operations use, and remembers them for the lists of fragments that
    /// several operations spread.
    /// </summary>
    /// <remarks>
    /// <para>
    /// Each fragment is followed once, even when it is part of a cycle, without recursion, and only while a variable is
    /// left to find. The variables a fragment uses itself are found once per document: walking the values of a fragment
    /// for every operation that spreads it is multiplicative in the number of operations and the size of the fragment.
    /// </para>
    /// <para>
    /// A walk still takes the smaller of the variables left to find and those of the fragment for each fragment, so
    /// operations that spread the same many fragments take the product of their number and that of the fragments. The
    /// variables that all the fragments of an exact list use together are therefore remembered, by the names of the spreads
    /// in their order, once the walks of the list have cost <see cref="CollectedNameSteps"/> times as much as collecting
    /// them. Collecting is paid for by those walks, so the time that the list takes is at most doubled, and each later
    /// operation with the list takes the size of its own variables only.
    /// </para>
    /// <para>
    /// What is remembered is bounded whatever the operations spread: no more than <see cref="MaxRememberedLists"/> lists are
    /// known, and the variables of all the remembered lists together are no more than those that the fragments use themselves.
    /// A list that does not fit is collected again only once the fragments that the walks have reached use enough more variables
    /// for it to fit.
    /// </para>
    /// </remarks>
    type internal FragmentVariableUsages
        /// <param name="summarize">
        /// The variables that the fragment of the name uses itself with the names of the fragments that it spreads, or nothing
        /// when the document does not define the fragment.
        /// </param>
        (summarize : string -> struct (HashSet<string> * ResizeArray<string>) voption) =
        // Not sized: these dictionaries hold only the fragments that the operations reach and the lists of their spreads
        let summaries = Dictionary<string, struct (HashSet<string> * ResizeArray<string>)> (StringComparer.Ordinal)
        let lists = Dictionary<ResizeArray<string>, SpreadListUsage> (spreadListComparer)
        let mutable summarizedNames = 0
        let mutable rememberedNames = 0
        let mutable steps = 0L

        let summary (name : string) =
            match summaries.TryGetValue name with
            | true, found -> ValueSome found
            | false, _ ->
                match summarize name with
                | ValueSome (struct (used, _) as found) ->
                    summaries.Add (name, found)
                    summarizedNames <- summarizedNames + used.Count
                    ValueSome found
                | ValueNone -> ValueNone

        /// Removes the variables that the fragments use as the walk reaches them, and returns the steps that it took
        let walk (unused : HashSet<string>) (spreads : ResizeArray<string>) =
            let mutable walked = 0L
            let mutable slots = unused.Count
            use fragments = (followFragments summary spreads).GetEnumerator ()
            while unused.Count > 0 && fragments.MoveNext () do
                let used = fragments.Current
                walked <- walked + int64 (min unused.Count used.Count) + 1L
                // The names that the fragments remove leave their slots in the set as well, so it is compacted again
                if unused.Count < slots / 2 then
                    unused.TrimExcess ()
                    slots <- unused.Count
                removeUsed unused used
            steps <- steps + walked
            walked

        /// The steps that collecting the variables of the fragments of the list takes, and the number of the variables of the
        /// biggest of them
        let measureCollecting (spreads : ResizeArray<string>) =
            let mutable cost = 0L
            let mutable largest = 0
            for used in followFragments summary spreads do
                cost <- cost + int64 used.Count + 1L
                largest <- max largest used.Count
            struct (cost, largest)

        // The variables of the biggest of the fragments are among those of all of them, so as many are expected at the least
        let collect (expectedNames : int) (spreads : ResizeArray<string>) =
            let variables = HashSet.ordinalNames expectedNames
            for used in followFragments summary spreads do
                steps <- steps + int64 used.Count + 1L
                variables.UnionWith used
            variables

        let removeRemembered (unused : HashSet<string>) (variables : HashSet<string>) =
            steps <- steps + int64 (min unused.Count variables.Count)
            removeUsed unused variables

        /// The variables of all the fragments of the list, when walking the list has cost enough to collect them
        let tryRemember (usage : SpreadListUsage) (spreads : ResizeArray<string>) =
            // The list is collected for its second operation at the earliest: there is nothing to save when it is spread once
            if usage.Requests < 2 then
                ValueNone
            else
                let cost =
                    match usage.CollectSteps with
                    | ValueSome cost -> cost
                    | ValueNone ->
                        let struct (collectingSteps, largest) = measureCollecting spreads
                        let cost = CollectedNameSteps * collectingSteps
                        usage.CollectSteps <- ValueSome cost
                        usage.Size <- largest
                        cost
                if usage.WalkSteps < cost || rememberedNames + usage.Size > summarizedNames then
                    ValueNone
                else
                    let variables = collect usage.Size spreads
                    usage.Size <- variables.Count
                    if rememberedNames + variables.Count > summarizedNames then
                        ValueNone
                    else
                        rememberedNames <- rememberedNames + variables.Count
                        ValueSome variables

        /// The number of lists of spread fragments that are known
        member _.KnownLists = lists.Count

        /// The number of variables that are remembered, counted for each list that has them
        member _.RememberedNames = rememberedNames

        /// The number of set operations that the walks, the collecting and the removal of the remembered variables have taken
        member _.Steps = steps

        /// <summary>
        /// Removes the variables that any of the fragments spread by an operation uses, directly or through the fragments that
        /// those spread, from the variables of the operation that are not used yet.
        /// </summary>
        /// <remarks>
        /// Enumerating a set takes its empty slots as well, so the set of the variables should not hold many of them.
        /// </remarks>
        member _.RemoveUsed (unused : HashSet<string>, spreads : ResizeArray<string>) =
            let usage =
                match lists.TryGetValue spreads with
                | true, usage -> ValueSome usage
                | false, _ when lists.Count < MaxRememberedLists ->
                    let usage = { Requests = 0; WalkSteps = 0L; CollectSteps = ValueNone; Variables = ValueNone; Size = 0 }
                    lists.Add (spreads, usage)
                    ValueSome usage
                | false, _ -> ValueNone
            match usage with
            | ValueNone -> walk unused spreads |> ignore
            | ValueSome usage ->
                match usage.Variables with
                | ValueSome variables -> removeRemembered unused variables
                | ValueNone ->
                    usage.Requests <- usage.Requests + 1
                    match tryRemember usage spreads with
                    | ValueSome variables ->
                        usage.Variables <- ValueSome variables
                        removeRemembered unused variables
                    | ValueNone -> usage.WalkSteps <- usage.WalkSteps + walk unused spreads

    /// <summary>
    /// The defined variables that an operation does not use in its directives and its selection set, following its
    /// fragment spreads.
    /// </summary>
    /// <remarks>
    /// The fragments are asked about only when the operation does not use all of its variables itself.
    /// </remarks>
    let private getUnusedVariables
        (values : ValueVariables)
        (usages : FragmentVariableUsages)
        (directives : Directive list)
        (selectionSet : Selection list)
        (variableDefinitions : VariableDefinition list)
        =
        let unused = HashSet.ordinalNames variableDefinitions.Length
        for definition in variableDefinitions do
            unused.Add definition.VariableName |> ignore
        let declared = unused.Count
        let struct (used, spreads) = getOwnVariableUsages values declared directives selectionSet
        removeUsed unused used
        if unused.Count > 0 && spreads.Count > 0 then
            // A name that is removed leaves its slot in the set, and enumerating the set passes the empty slots as well: those
            // of all the variables that the operation uses itself, for every fragment. The set is therefore compacted once most
            // of its slots are empty, which takes less time in total than removing the names did
            if unused.Count < declared / 2 then
                unused.TrimExcess ()
            usages.RemoveUsed (unused, spreads)
        unused

    let internal validateAllVariablesUsed (ctx : ValidationContext) =
        let fragments =
            getFragmentDefinitions ctx.Document
            |> getFragmentsByName
        let values = ValueVariables ()
        let usages =
            FragmentVariableUsages (fun name ->
                match fragments.TryGetValue name with
                | true, fragment -> ValueSome (getOwnVariableUsages values 0 fragment.Directives fragment.SelectionSet)
                | false, _ -> ValueNone
            )
        ctx.Document.Definitions
        |> ValidationResult.collect (function
            | OperationDefinition def ->
                match def.VariableDefinitions with
                // There is nothing to report, so the selections are not walked
                | [] -> Success
                | variableDefinitions ->
                    let unusedVariables = getUnusedVariables values usages def.Directives def.SelectionSet variableDefinitions
                    variableDefinitions
                    |> ValidationResult.collect (fun varDef ->
                        let isUsed = not (unusedVariables.Contains varDef.VariableName)
                        match def.Name, isUsed with
                        | _, true -> Success
                        | ValueSome operationName, _ ->
                            AstError.AsResult
                                $"A variable '$%s{varDef.VariableName}' is not used in operation '%s{operationName}'. Every variable must be used."
                        | ValueNone, _ ->
                            AstError.AsResult $"A variable '$%s{varDef.VariableName}' is not used in operation. Every variable must be used."
                    )
            | _ -> Success)

    let rec private areTypesCompatible (variableTypeRef : IntrospectionTypeRef) (locationTypeRef : IntrospectionTypeRef) =
        if
            locationTypeRef.Kind = TypeKind.NON_NULL
            && locationTypeRef.OfType.IsSome
        then
            if variableTypeRef.Kind <> TypeKind.NON_NULL then
                false
            elif variableTypeRef.OfType.IsSome then
                areTypesCompatible variableTypeRef.OfType.Value locationTypeRef.OfType.Value
            else
                false
        elif
            variableTypeRef.Kind = TypeKind.NON_NULL
            && variableTypeRef.OfType.IsSome
        then
            areTypesCompatible variableTypeRef.OfType.Value locationTypeRef
        elif
            locationTypeRef.Kind = TypeKind.LIST
            && locationTypeRef.OfType.IsSome
        then
            if variableTypeRef.Kind <> TypeKind.LIST then
                false
            elif variableTypeRef.OfType.IsSome then
                areTypesCompatible variableTypeRef.OfType.Value locationTypeRef.OfType.Value
            else
                false
        elif variableTypeRef.Kind = TypeKind.LIST then
            false
        else
            variableTypeRef.Name = locationTypeRef.Name
            && variableTypeRef.Kind = locationTypeRef.Kind

    /// Checks that the variable can be used at the place of the given type, which has a default value of its own if so told
    let private checkVariableUsageAllowed
        (varNamesAndTypeRefs : Map<string, VariableDefinition * IntrospectionTypeRef>)
        (path : FieldPath)
        (locationTypeRef : IntrospectionTypeRef)
        (hasLocationDefaultValue : bool)
        (varName : string)
        =
        match varNamesAndTypeRefs.TryFind (varName) with
        | Some (varDef, variableTypeRef) ->
            /// The error of a usage that is not allowed, built only when there is one
            let err () =
                AstError.AsResult (
                    $"A variable '$%s{varName}' can not be used in its reference. The type of the variable definition is not compatible with the type of its reference.",
                    path
                )

            if
                locationTypeRef.Kind = TypeKind.NON_NULL
                && locationTypeRef.OfType.IsSome
                && variableTypeRef.Kind <> TypeKind.NON_NULL
            then
                // A default of null is no default for a place that takes no null
                let hasNonNullVariableDefaultValue =
                    match varDef.DefaultValue with
                    | Some NullValue
                    | None -> false
                    | Some _ -> true
                if
                    not hasNonNullVariableDefaultValue
                    && not hasLocationDefaultValue
                then
                    err ()
                else
                    let nullableLocationType = locationTypeRef.OfType.Value
                    if not (areTypesCompatible variableTypeRef nullableLocationType) then
                        err ()
                    else
                        Success
            elif not (areTypesCompatible variableTypeRef locationTypeRef) then
                err ()
            else
                Success
        | None -> Success

    /// <summary>
    /// Passes each variable that stands where an argument value does, or in its lists and input objects, to
    /// <paramref name="checkUse"/> with the type of its place and whether the place has a default value. A literal at a place
    /// of another type is left to the rule of input values.
    /// </summary>
    /// <remarks>
    /// A document that is built in code can hold the same list or object many times over, so each of them is walked once for
    /// each type and name that it stands at. The set of those is built for the first of them: most arguments have none.
    /// </remarks>
    let private checkVariableUses
        (schemaInfo : SchemaInfo)
        (checkUse : string -> IntrospectionTypeRef -> bool -> ValidationResult<GQLProblemDetails>)
        (argumentName : string)
        (argumentTypeRef : IntrospectionTypeRef)
        (hasArgumentDefaultValue : bool)
        (argumentValue : InputValue)
        =
        let rec check
            (checkedValues : HashSet<CoercedValue> voption)
            (name : string)
            (locationTypeRef : IntrospectionTypeRef)
            (hasLocationDefaultValue : bool)
            (value : InputValue)
            =
            match value with
            | VariableName varName -> checkUse varName locationTypeRef hasLocationDefaultValue
            | ListValue _
            | ObjectValue _ ->
                let checkedValues =
                    match checkedValues with
                    | ValueSome checkedValues -> checkedValues
                    | ValueNone -> HashSet<CoercedValue> (coercedValueComparer)
                if checkedValues.Add { Held = heldBy value; Type = locationTypeRef; ArgumentName = name } then
                    checkHeld checkedValues name locationTypeRef value
                else
                    Success
            | _ -> Success

        /// Checks what a list or an object literal holds against the types of the items of the list or of the fields of the
        /// input object
        and checkHeld
            (checkedValues : HashSet<CoercedValue>)
            (name : string)
            (locationTypeRef : IntrospectionTypeRef)
            (value : InputValue)
            =
            match locationTypeRef.Kind, value with
            | TypeKind.NON_NULL, _ when locationTypeRef.OfType.IsSome ->
                checkHeld checkedValues name locationTypeRef.OfType.Value value
            | TypeKind.LIST, ListValue items when locationTypeRef.OfType.IsSome ->
                items
                |> ValidationResult.collect (check (ValueSome checkedValues) name locationTypeRef.OfType.Value false)
            // A single object stands for a list of one item
            | TypeKind.LIST, _ when locationTypeRef.OfType.IsSome ->
                check (ValueSome checkedValues) name locationTypeRef.OfType.Value false value
            | TypeKind.INPUT_OBJECT, ObjectValue fields ->
                let inputFields =
                    schemaInfo.TryGetTypeByRef locationTypeRef
                    |> ValueOption.bind _.InputFields
                    |> ValueOption.defaultValue [||]
                fields
                |> ValidationResult.collect (fun (KeyValue (fieldName, field)) ->
                    match inputFields |> Array.vtryFind (fun x -> x.Name = fieldName) with
                    | ValueSome input -> check (ValueSome checkedValues) fieldName input.Type input.DefaultValue.IsSome field
                    | ValueNone -> Success
                )
            | _ -> Success

        check ValueNone argumentName argumentTypeRef hasArgumentDefaultValue argumentValue

    /// A variable that a literal holds, with the type of its place and whether the place has a default value
    [<Struct>]
    type private VariableUse = {
        VariableName : string
        LocationType : IntrospectionTypeRef
        HasLocationDefaultValue : bool
    }

    /// Checks that each variable in the arguments can be used where it is: as an argument, as an item of a list or as a field of
    /// an input object, against the type of that place
    let private checkVariableUsageAllowedOnArguments
        (schemaInfo : SchemaInfo)
        // The uses of variables in the lists and objects of literals, each of which every operation that reaches it checks
        (literalUses : Dictionary<struct (InputValue * IntrospectionTypeRef), VariableUse[]>)
        (inputs : IntrospectionInputVal[])
        (varNamesAndTypeRefs : Map<string, VariableDefinition * IntrospectionTypeRef>)
        (path : FieldPath)
        (args : Argument list)
        =
        let checkUse (varName : string) (locationTypeRef : IntrospectionTypeRef) (hasLocationDefaultValue : bool) =
            checkVariableUsageAllowed varNamesAndTypeRefs path locationTypeRef hasLocationDefaultValue varName

        /// The distinct uses of variables in a literal at a place of the type, found once for all the operations: going through
        /// every item of a long list for each of them takes the product of its length and their number
        let usesOf (name : string) (typeRef : IntrospectionTypeRef) (hasDefaultValue : bool) (value : InputValue) =
            let key = struct (value, typeRef)
            match literalUses.TryGetValue key with
            | true, uses -> uses
            | false, _ ->
                // Not sized: how many variables the literal holds is known only by walking it
                let found = HashSet<VariableUse> ()
                let record (varName : string) (locationTypeRef : IntrospectionTypeRef) (hasLocationDefaultValue : bool) =
                    found.Add {
                        VariableName = varName
                        LocationType = locationTypeRef
                        HasLocationDefaultValue = hasLocationDefaultValue
                    }
                    |> ignore
                    Success
                checkVariableUses schemaInfo record name typeRef hasDefaultValue value
                |> ignore
                let uses = Seq.toArray found
                literalUses.Add (key, uses)
                uses

        args
        |> ValidationResult.collect (fun arg ->
            match inputs |> Array.vtryFind (fun x -> x.Name = arg.Name) with
            | ValueSome input ->
                let hasDefaultValue = input.DefaultValue.IsSome
                match arg.Value with
                // A literal whose variables can all be used where they stand has nothing to report. One with a variable that
                // cannot is walked again, as each of its uses is reported
                | ListValue _
                | ObjectValue _ when
                    usesOf arg.Name input.Type hasDefaultValue arg.Value
                    |> Array.forall (fun usage ->
                        (checkUse usage.VariableName usage.LocationType usage.HasLocationDefaultValue).IsSuccess
                    )
                    ->
                    Success
                | _ -> checkVariableUses schemaInfo checkUse arg.Name input.Type hasDefaultValue arg.Value
            | ValueNone -> Success
        )

    let rec private checkVariableUsageAllowedOnSelection
        (schemaInfo : SchemaInfo)
        (literalUses : Dictionary<struct (InputValue * IntrospectionTypeRef), VariableUse[]>)
        (varNamesAndTypeRefs : Map<string, VariableDefinition * IntrospectionTypeRef>)
        (visitedFragments : string list)
        (selection : SelectionInfo)
        =
        match selection.FragmentSpreadName with
        | ValueSome spreadName when List.contains spreadName visitedFragments -> Success
        | _ ->
            let visitedFragments =
                match selection.FragmentSpreadName with
                | ValueSome _ -> selection.FragmentSpreadName.Value :: visitedFragments
                | ValueNone -> visitedFragments
            let directivesValid =
                onKnownDirectives schemaInfo selection.Field.Directives (fun directiveDef directive ->
                    directive.Arguments
                    |> checkVariableUsageAllowedOnArguments schemaInfo literalUses directiveDef.Args varNamesAndTypeRefs selection.Path
                )
            match selection.FieldType with
            | ValueSome _ ->
                let argumentsValid =
                    selection.Field.Arguments
                    |> checkVariableUsageAllowedOnArguments schemaInfo literalUses selection.InputValues varNamesAndTypeRefs selection.Path
                let selectionValid =
                    selection.SelectionSet
                    |> ValidationResult.collect (checkVariableUsageAllowedOnSelection schemaInfo literalUses varNamesAndTypeRefs visitedFragments)
                argumentsValid @@ selectionValid @@ directivesValid
            // The directives of a field that the schema does not list, such as __typename, take variables as well
            | ValueNone -> directivesValid

    let internal validateVariableUsagesAllowed (ctx : ValidationContext) =
        let fragments = getFragmentDefinitions ctx.Document |> getFragmentsByName
        // Not sized: how many lists and objects the literals of the document hold is known only by walking them
        let literalUses = Dictionary<struct (InputValue * IntrospectionTypeRef), VariableUse[]> (valueTypeComparer)
        ctx.OperationDefinitions
        |> ValidationResult.collect (fun def ->
            let varNamesAndTypeRefs =
                def.Definition.VariableDefinitions
                |> List.vchoose (fun varDef -> voption {
                    let! t = ctx.Schema.TryGetInputType (varDef.Type)
                    return varDef.VariableName, (varDef, t)
                })
                |> Map.ofList
            // Without variables there is nothing to report
            if varNamesAndTypeRefs.IsEmpty then
                Success
            else
                // The variables are those of the operation, so the fragments that it reaches are followed, each of them once
                let followed = HashSet<string> (StringComparer.Ordinal)

                /// The fragment of a spread that has not been followed for this operation yet
                let followSpread (name : string) =
                    if followed.Add name then
                        match fragments.TryGetValue name with
                        | true, fragment -> ValueSome fragment
                        | false, _ -> ValueNone
                    else
                        ValueNone

                let directivesValid =
                    OperationDefinition def.Definition
                    |> onDirectivesOutsideFields followSpread (fun path _ directives ->
                        onKnownDirectives ctx.Schema directives (fun directiveDef directive ->
                            directive.Arguments
                            |> checkVariableUsageAllowedOnArguments ctx.Schema literalUses directiveDef.Args varNamesAndTypeRefs path
                        )
                    )
                directivesValid
                @@ (def.SelectionSet
                    |> ValidationResult.collect (checkVariableUsageAllowedOnSelection ctx.Schema literalUses varNamesAndTypeRefs []))
        )
    let private isIncrementalDirective (directive : Directive) = directive.Name = "defer" || directive.Name = "stream"

    /// <summary>
    /// An <c>@defer</c> or <c>@stream</c> disabled with a literal <c>if: false</c> is allowed anywhere, since it never applies.
    /// </summary>
    let private isDisabledIncrementalDirective (directive : Directive) =
        directive.Arguments
        |> List.exists (fun argument -> argument.Name = "if" && argument.Value = BooleanValue false)

    /// <summary>
    /// Adds the <c>@defer</c> and <c>@stream</c> directives used in the selection set to the usages, each with the (reversed)
    /// path of the selection carrying it; fragment spreads are followed only when asked to, so a fragment definition
    /// validated on its own is not counted twice.
    /// </summary>
    let rec private addIncrementalDirectiveUsages
        (usages : ResizeArray<struct (FieldPath * Directive)>)
        (fragments : IReadOnlyDictionary<string, FragmentDefinition>)
        (followSpreads : bool)
        (visitedFragments : string list)
        (path : FieldPath)
        (selectionSet : Selection list)
        : unit =
        for selection in selectionSet do
            // The path is needed for the directives of a field and for the selections under it only, and most fields have neither
            let selectionPath =
                match selection with
                | Field field when not (field.Directives.IsEmpty && field.SelectionSet.IsEmpty) -> box field.AliasOrName :: path
                | _ -> path
            for directive in selection.Directives do
                if isIncrementalDirective directive then
                    usages.Add (struct (selectionPath, directive))
            match selection with
            | Field field -> addIncrementalDirectiveUsages usages fragments followSpreads visitedFragments selectionPath field.SelectionSet
            | InlineFragment fragment ->
                addIncrementalDirectiveUsages usages fragments followSpreads visitedFragments path fragment.SelectionSet
            | FragmentSpread spread when followSpreads && not (visitedFragments |> List.contains spread.Name) ->
                match fragments.TryGetValue spread.Name with
                | true, fragment ->
                    addIncrementalDirectiveUsages usages fragments followSpreads (spread.Name :: visitedFragments) path fragment.SelectionSet
                | false, _ -> ()
            | FragmentSpread _ -> ()

    /// <summary>
    /// The <c>@defer</c> and <c>@stream</c> directives applied to the root fields of the selection set, through the
    /// fragments spread at its root, and to the fragments at its root themselves, which have an empty path.
    /// </summary>
    let rec private rootIncrementalDirectiveUsages
        (fragments : IReadOnlyDictionary<string, FragmentDefinition>)
        (visitedFragments : string list)
        (selectionSet : Selection list)
        : seq<struct (FieldPath * Directive)> =
        /// The @defer and @stream among the directives, each with the path of the place that has them
        let usagesOf (directives : Directive list) (path : FieldPath) =
            directives
            |> Seq.filter isIncrementalDirective
            |> Seq.map (fun directive -> struct (path, directive))

        selectionSet
        |> Seq.collect (function
            | Field field -> usagesOf field.Directives [ box field.AliasOrName ]
            | InlineFragment fragment ->
                seq {
                    yield! usagesOf fragment.Directives []
                    yield! rootIncrementalDirectiveUsages fragments visitedFragments fragment.SelectionSet
                }
            | FragmentSpread spread when not (visitedFragments |> List.contains spread.Name) ->
                match fragments.TryGetValue spread.Name with
                | true, fragment ->
                    seq {
                        yield! usagesOf spread.Directives []
                        yield! rootIncrementalDirectiveUsages fragments (spread.Name :: visitedFragments) fragment.SelectionSet
                    }
                | false, _ -> usagesOf spread.Directives []
            | FragmentSpread spread -> usagesOf spread.Directives [])

    /// <summary>
    /// The <c>@stream</c> directive may only be applied to list fields
    /// (<see href="https://github.com/graphql/graphql-spec/pull/1110">Stream Directives Are Used On List Fields</see>).
    /// </summary>
    let internal validateStreamDirectiveOnListFields (ctx : ValidationContext) =
        /// Whether the type is a list, non-null or not
        let rec isList (typeRef : IntrospectionTypeRef) =
            match typeRef.Kind with
            | TypeKind.LIST -> true
            | TypeKind.NON_NULL -> typeRef.OfType |> ValueOption.exists isList
            | _ -> false
        onEverySelection ctx (fun selection ->
            if selection.Field.Directives |> List.exists (fun directive -> directive.Name = "stream") then
                match selection.FieldType with
                | ValueSome fieldType when isList fieldType -> Success
                | _ ->
                    AstError.AsResult (
                        $"Directive 'stream' on field '%s{selection.Field.Name}' of type '%s{selection.FragmentOrParentType.Name}' must be applied to a list field.",
                        selection.Path
                    )
            else
                Success)

    /// <summary>
    /// <c>@defer</c> and <c>@stream</c> are not allowed in subscription operations, unless disabled with <c>if: false</c>
    /// (<see href="https://github.com/graphql/graphql-spec/pull/1110">Defer And Stream Directives Are Used On Valid Operations</see>).
    /// </summary>
    let internal validateDeferStreamDirectivesOnValidOperations (ctx : ValidationContext) =
        ctx.Document.Definitions
        |> ValidationResult.collect (function
            | OperationDefinition def when def.OperationType = Subscription ->
                let usages = ResizeArray<struct (FieldPath * Directive)> ()
                addIncrementalDirectiveUsages usages ctx.InlinableFragments true [] [] def.SelectionSet
                usages
                |> Seq.filter (fun struct (_, directive) -> not (isDisabledIncrementalDirective directive))
                |> ValidationResult.collect (fun struct (path, directive) ->
                    AstError.AsResult (
                        $"Directive '%s{directive.Name}' is not allowed in a subscription operation. Disable it with `if: false` instead.",
                        path
                    )
                )
            | _ -> Success)

    /// <summary>
    /// <c>@defer</c> and <c>@stream</c> cannot be applied to the root fields of a mutation, which are executed serially,
    /// nor to the fragments selecting them, whose fields would otherwise be executed after the rest of the mutation and
    /// concurrently
    /// (<see href="https://github.com/graphql/graphql-spec/pull/1110">Defer And Stream Directives Are Used On Valid Root Field</see>).
    /// </summary>
    let internal validateDeferStreamDirectivesOnRootFields (ctx : ValidationContext) =
        let mutationTypeName =
            ctx.Schema.MutationType
            |> ValueOption.map _.Name
            |> ValueOption.defaultValue "Mutation"
        ctx.Document.Definitions
        |> ValidationResult.collect (function
            | OperationDefinition def when def.OperationType = Mutation ->
                rootIncrementalDirectiveUsages ctx.InlinableFragments [] def.SelectionSet
                |> Seq.filter (fun struct (_, directive) -> not (isDisabledIncrementalDirective directive))
                |> ValidationResult.collect (fun struct (path, directive) ->
                    match path with
                    // Only a fragment at the root has no path of its own
                    | [] ->
                        AstError.AsResult (
                            $"Directive '%s{directive.Name}' cannot be applied to a fragment selecting root fields of the mutation type '%s{mutationTypeName}'.",
                            path
                        )
                    | _ ->
                        AstError.AsResult (
                            $"Directive '%s{directive.Name}' cannot be applied to a root field of the mutation type '%s{mutationTypeName}'.",
                            path
                        ))
            | _ -> Success)

    /// <summary>
    /// The <c>label</c> of <c>@defer</c> and <c>@stream</c> must be a string literal, and unique within each operation,
    /// counting the fragments the operation spreads
    /// (<see href="https://github.com/graphql/graphql-spec/pull/1110">Defer And Stream Directive Labels Are Unique</see>).
    /// </summary>
    let internal validateDeferStreamDirectiveLabels (ctx : ValidationContext) =
        /// The value of the label argument of the directive, when it has one
        let labelOf (directive : Directive) =
            directive.Arguments
            |> List.vtryFind (fun argument -> argument.Name = "label")
            |> ValueOption.map _.Value

        // A variable label is rejected wherever it is written, a fragment definition included
        let literalErrors =
            let usages = ResizeArray<struct (FieldPath * Directive)> ()
            for def in ctx.Document.Definitions do
                addIncrementalDirectiveUsages usages ctx.InlinableFragments false [] [] def.SelectionSet
            usages
            |> ValidationResult.collect (fun struct (path, directive) ->
                match labelOf directive with
                | ValueSome (VariableName _) ->
                    AstError.AsResult ($"Argument 'label' of directive '%s{directive.Name}' must be a string literal, not a variable.", path)
                | _ -> Success
            )
        // Labels are unique per operation, over the fragments the operation reaches: two operations may reuse a label
        let uniquenessErrors =
            ctx.Document.Definitions
            |> ValidationResult.collect (function
                | OperationDefinition def ->
                    let seenLabels = HashSet<string> ()
                    let usages = ResizeArray<struct (FieldPath * Directive)> ()
                    addIncrementalDirectiveUsages usages ctx.InlinableFragments true [] [] def.SelectionSet
                    usages
                    |> ValidationResult.collect (fun struct (path, directive) ->
                        match labelOf directive with
                        | ValueSome (StringValue label) when not (seenLabels.Add label) ->
                            AstError.AsResult (
                                $"Label '%s{label}' of directive '%s{directive.Name}' is used more than once. Defer and stream labels must be unique in an operation.",
                                path
                            )
                        | _ -> Success
                    )
                | _ -> Success)
        literalErrors @@ uniquenessErrors

    /// <summary>
    /// The rules, in the order they run. Each of them stops collecting errors once it has found more than
    /// <see cref="ErrorLimit"/> allows, the field selection merging rule included, which counts its errors itself.
    /// </summary>
    let private allValidations = [
        validateFragmentsMustNotFormCycles
        validateOperationNameUniqueness
        validateLoneAnonymousOperation
        validateSubscriptionSingleRootField
        validateSelectionFieldTypes
        (fun ctx -> validateFieldSelectionMergingWithin (ErrorLimit.current ()) ctx)
        validateLeafFieldSelections
        validateArgumentNames
        validateArgumentUniqueness
        validateRequiredArguments
        validateFragmentNameUniqueness
        validateFragmentTypeExistence
        validateFragmentsOnCompositeTypes
        validateFragmentsMustBeUsed
        validateFragmentSpreadTargetDefined
        validateFragmentSpreadIsPossible
        validateInputValues
        validateDirectivesDefined
        validateDirectivesAreInValidLocations
        validateUniqueDirectivesPerLocation
        validateStreamDirectiveOnListFields
        validateDeferStreamDirectivesOnValidOperations
        validateDeferStreamDirectivesOnRootFields
        validateDeferStreamDirectiveLabels
        validateVariableUniqueness
        validateVariablesAsInputTypes
        validateVariableDefaultsAreConstant
        validateVariablesUsesDefined
        validateAllVariablesUsed
        validateVariableUsagesAllowed
    ]

    /// <summary>
    /// Runs all validations against the document, unless the document exceeds the size limits,
    /// and stops once more than <paramref name="maxErrors"/> errors are found. The information about the schema is built only
    /// for a document within the limits.
    /// </summary>
    /// <remarks>
    /// Like graphql-js, the result then holds the first <paramref name="maxErrors"/> errors followed by an error saying
    /// that validation was aborted.
    /// </remarks>
    let private validateWithinLimits
        (maxRecursiveSelections : int)
        (maxNestingDepth : int)
        (maxErrors : int)
        (getSchemaInfo : unit -> SchemaInfo)
        (ast : Document)
        =
        match checkDocumentLimits maxRecursiveSelections maxNestingDepth ast with
        | ValidationError _ as limitExceeded -> limitExceeded
        | Success ->
            let context = getValidationContext (getSchemaInfo ()) ast
            // Both a rule and the collection of the errors of all the rules stop once more errors are found than are reported, so
            // that the thousands of errors that a small document can cause are not built, as in a field with many unknown
            // arguments selected by many fragment spreads
            use _ = ErrorLimit.within maxErrors
            match allValidations |> ValidationResult.collect (fun validate -> validate context) with
            | ValidationError errors when errors.Length > maxErrors ->
                ValidationError [
                    yield! List.take maxErrors errors
                    AstError.Create ErrorLimit.AbortedMessage
                ]
            | result -> result

    /// <summary>
    /// Runs all validations against the document, unless the document exceeds the size limits,
    /// and stops once more than <paramref name="maxErrors"/> errors are found.
    /// </summary>
    let internal validateDocumentWithLimits
        (maxRecursiveSelections : int)
        (maxNestingDepth : int)
        (maxErrors : int)
        (schema : IntrospectionSchema)
        (ast : Document)
        =
        validateWithinLimits maxRecursiveSelections maxNestingDepth maxErrors (fun () -> SchemaInfo.FromIntrospectionSchema schema) ast

    /// <summary>
    /// Runs all validations against the document, unless the document exceeds the default size limits,
    /// and stops once more than <paramref name="maxErrors"/> errors are found.
    /// </summary>
    let internal validateDocumentWithMaxErrors (maxErrors : int) (schema : IntrospectionSchema) (ast : Document) =
        validateDocumentWithLimits
            DocumentLimitsDefaults.MaxRecursiveSelections
            DocumentLimitsDefaults.MaxNestingDepth
            maxErrors
            schema
            ast

    /// <summary>
    /// Does what <see cref="validateDocumentWithMaxErrors"/> does and also checks the literals of a custom scalar against the
    /// ones that it declares in <see cref="ScalarDef.AcceptedLiterals"/>. The caller reads the introspection and the types from
    /// the schema, so that it knows what the result is for, even if the schema changes before the validation runs.
    /// </summary>
    let internal validateDocumentAgainstSchemaWithMaxErrors
        (maxErrors : int)
        (introspection : IntrospectionSchema)
        (typeMap : TypeMap)
        (ast : Document)
        =
        validateWithinLimits
            DocumentLimitsDefaults.MaxRecursiveSelections
            DocumentLimitsDefaults.MaxNestingDepth
            maxErrors
            (fun () -> SchemaInfo.FromSchema (introspection, typeMap))
            ast

    /// <summary>
    /// Run all available Ast validations against the given Document and IntrospectionSchema, unless the document exceeds the
    /// default size limits. The introspection does not tell which literals a custom scalar accepts, so any literal of one is
    /// valid. Use <see cref="validateDocumentAgainstSchema"/> where the schema itself is available.
    /// </summary>
    let validateDocument (schema : IntrospectionSchema) (ast : Document) =
        validateDocumentWithMaxErrors DocumentLimitsDefaults.MaxValidationErrors schema ast

    /// <summary>
    /// Run all available Ast validations against the given Document and schema, unless the document exceeds the default size
    /// limits, checking the literals of a custom scalar against the ones that it declares in
    /// <see cref="ScalarDef.AcceptedLiterals"/>.
    /// </summary>
    let validateDocumentAgainstSchema (schema : ISchema) (ast : Document) =
        validateDocumentAgainstSchemaWithMaxErrors DocumentLimitsDefaults.MaxValidationErrors schema.Introspected schema.TypeMap ast
