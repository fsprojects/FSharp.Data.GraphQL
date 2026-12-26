// The MIT License (MIT)
// Copyright (c) 2016 Bazinga Technologies Inc

namespace FSharp.Data.GraphQL

open FSharp.Data.GraphQL.Types
open FSharp.Data.GraphQL.Types.Patterns
open FSharp.Data.GraphQL.Types.Introspection
open FSharp.Data.GraphQL.Introspection
open FSharp.Data.GraphQL.Helpers
open FSharp.Control.Reactive
open System.Collections.Generic
open System.Reactive.Linq
open System.Reactive.Subjects
open System.Text.Json
open System.Text.Json.Serialization

type private Channel = ISubject<obj>

type private ChannelBag() =
    let untagged = List<Channel>()
    let tagged = Dictionary<Tag, List<Channel>>()
    member _.AddNew(tags : Tag seq) : Channel =
        let channel = new Subject<obj>()
        untagged.Add(channel)
        let adder tag =
            match tagged.TryGetValue(tag) with
            | true, channels ->
                channels.Add(channel)
            | false, _ ->
                let channels = List<Channel>()
                channels.Add(channel)
                tagged.Add(tag, channels)
        tags |> Seq.iter adder
        upcast channel
    member _.GetAll() =
        untagged |> Seq.map id
    member _.GetByTag(tag) =
        match tagged.TryGetValue(tag) with
        | false, _ -> Seq.empty
        | true, channels -> channels |> Seq.map id

type private SubscriptionManager() =
    let subscriptions = Dictionary<string, Subscription * ChannelBag>()
    member _.Add(subscription : Subscription) =
        subscriptions.Add(subscription.Name, (subscription, new ChannelBag()))
    member _.TryGet(subscriptionName) =
        match subscriptions.TryGetValue(subscriptionName) with
        | true, sub -> Some sub
        | _ -> None

/// A configuration object fot the GraphQL server schema.
type SchemaConfig =
    { /// List of types that couldn't be resolved from schema query root
      /// tree traversal, but should be included anyway.
      Types : NamedDef list
      /// List of custom directives that should be included as known to the schema.
      Directives : DirectiveDef list
      /// Function called when errors occurred during query execution.
      /// It's used to retrieve messages shown as output to the client.
      /// May be also used to log messages before returning them.
      ParseError : FieldPath -> exn -> IGQLError list
      /// Provider for the back-end of the subscription system.
      SubscriptionProvider : ISubscriptionProvider
      /// Provider for the back-end of the live query subscription system.
      LiveFieldSubscriptionProvider : ILiveFieldSubscriptionProvider
      /// JSON serialization options
      JsonOptions : JsonSerializerOptions
    }
    /// Returns the default Subscription Provider, backed by Observable streams.
    static member DefaultSubscriptionProvider() =
        let subscriptionManager = new SubscriptionManager()
        { new ISubscriptionProvider with
            member _.AsyncRegister (subscription : Subscription) = async {
                return subscriptionManager.Add(subscription) }

            member _.Add (ctx: ResolveFieldContext) (root: obj) (subdef: SubscriptionFieldDef) =
                let tags = subdef.TagsResolver ctx
                match subscriptionManager.TryGet(subdef.Name) with
                | Some (sub, channels) ->
                    channels.AddNew(tags)
                    // TODO: See notes on flatmapAsync in ObservableExtensionsTests.
                    |> Observable.flatmapAsync (fun o -> sub.Filter ctx root o)
                    |> Observable.choose id
                | None -> Observable.Empty()

            member _.AsyncPublish<'T> (name: string) (value: 'T) = async {
                match subscriptionManager.TryGet(name) with
                | Some (_, channels) -> channels.GetAll() |> Seq.iter (fun channel -> channel.OnNext(value))
                | None -> () }

            member _.AsyncPublishTag<'T> (name: string) (tag : Tag) (value: 'T) = async {
                match subscriptionManager.TryGet(name) with
                | Some (_, channels) -> channels.GetByTag(tag) |> Seq.iter (fun channel -> channel.OnNext(value))
                | None -> () } }

    /// Returns the default live field Subscription Provider, backed by Observable streams.
    static member DefaultLiveFieldSubscriptionProvider() =
        let registeredSubscriptions = new Dictionary<string * string, ILiveFieldSubscription * Subject<obj>>()
        { new ILiveFieldSubscriptionProvider with
            member _.HasSubscribers (typeName : string) (fieldName : string) =
                let key = typeName, fieldName
                match registeredSubscriptions.TryGetValue(key) with
                | true, (_, channel) -> channel.HasObservers
                | _ -> false
            member _.IsRegistered (typeName : string) (fieldName : string) =
                let key = typeName, fieldName
                registeredSubscriptions.ContainsKey(key)
            member _.AsyncRegister (subscription : ILiveFieldSubscription) = async {
                let key = subscription.TypeName, subscription.FieldName
                let value = subscription, new Subject<obj>()
                registeredSubscriptions.Add(key, value) }
            member _.TryFind (typeName : string) (fieldName : string) =
                let key = typeName, fieldName
                match registeredSubscriptions.TryGetValue(key) with
                | (true, (sub, _)) -> Some sub
                | _ -> None
            member _.Add filterFn (typeName : string) (fieldName : string) =
                let key = typeName, fieldName
                match registeredSubscriptions.TryGetValue(key) with
                | true, (sub, channel) -> channel |> Observable.choose (fun x -> if filterFn x then Some (sub.Project x) else None)
                | false, _ -> Observable.Empty()
            member _.AsyncPublish<'T> (typeName : string) (fieldName : string) (value : 'T) = async {
                let key = typeName, fieldName
                match registeredSubscriptions.TryGetValue(key) with
                | true, (_, channel) -> channel.OnNext(box value)
                | false, _ -> () } }
    /// Default SchemaConfig used by Schema when no config is provided.
    static member Default =
        { Types = []
          Directives = [ IncludeDirective; SkipDirective; DeferDirective; StreamDirective; LiveDirective ]
          ParseError =
            fun path ex ->
                match ex with
                | :? GQLMessageException as ex -> [ex]
                | ex -> [{ new IGQLExceptionError with
                            member _.Message = ex.Message
                            member _.Exception = ex }]
          SubscriptionProvider = SchemaConfig.DefaultSubscriptionProvider()
          LiveFieldSubscriptionProvider = SchemaConfig.DefaultLiveFieldSubscriptionProvider()
          JsonOptions = JsonFSharpOptions.Default().ToJsonSerializerOptions() }
    /// <summary>
    /// Default SchemaConfig with buffered stream support.
    /// This config modifies the stream directive to have two optional arguments: 'interval' and 'preferredBatchSize'.
    /// This argument will allow the user to buffer streamed results in a query by timing and/or batch size preferences.
    /// </summary>
    /// <param name="streamOptions">
    /// The way the buffered stream will behavior by default - standard values for the 'interval' and 'preferredBatchSize' arguments.
    /// </param>
    static member DefaultWithBufferedStream(streamOptions : BufferedStreamOptions) =
        let streamDirective =
            let args = [|
                Define.Input(
                    "interval",
                    Nullable IntType,
                    defaultValue = ValueOption.toOption streamOptions.Interval,
                    description = "An optional argument used to buffer stream results. " +
                        "When it's value is greater than zero, stream results will be buffered for milliseconds equal to the value, then sent to the client. " +
                        "After that, starts buffering again until all results are streamed.")
                Define.Input(
                    "preferredBatchSize",
                    Nullable IntType,
                    defaultValue = ValueOption.toOption streamOptions.PreferredBatchSize,
                    description = "An optional argument used to buffer stream results. " +
                        "When it's value is greater than zero, stream results will be buffered until item count reaches this value, then sent to the client. " +
                        "After that, starts buffering again until all results are streamed.") |]
            { StreamDirective with Args = Array.append StreamDirective.Args args }
        { SchemaConfig.Default with
            Directives = [ IncludeDirective; SkipDirective; DeferDirective; streamDirective; LiveDirective ] }

/// Renders the default values of inputs for introspection.
/// `__InputValue.defaultValue` is a GraphQL-formatted string, so a default value is converted to a GraphQL literal and printed with the query printer.
/// JSON has no enum literals and quotes object keys, so an enum value would come out as its CLR representation.
[<RequireQualifiedAccess>]
module private DefaultValues =

    open System
    open System.Reflection
    open Microsoft.FSharp.Reflection
    open FSharp.Data.GraphQL.Ast
    open FSharp.Data.GraphQL.Ast.Extensions

    /// A default value converted to a GraphQL literal.
    /// Lists and objects are not kept as InputValue, because its object literal is a Map, which sorts the fields by name,
    /// while a default value lists them in declaration order, as other GraphQL servers do.
    type private DefaultLiteral =
        /// A value without nested values, printed with the query printer.
        | Leaf of value : InputValue
        /// A list literal.
        | ListLiteral of items : DefaultLiteral list
        /// An object literal, with its fields in declaration order.
        | ObjectLiteral of fields : (string * DefaultLiteral) list

    /// Appends the GraphQL literal to the builder, using the query printer for leaves and its list and object formatting.
    let rec private printLiteral (sb : PaddedStringBuilder) (literal : DefaultLiteral) =
        match literal with
        | Leaf value -> sb.Append (inputValueToQueryString value)
        | ListLiteral items -> printCompound sb "[]" (printLiteral sb) items
        | ObjectLiteral fields -> printCompound sb "{}" (printObjectField sb (printLiteral sb)) fields

    /// Converts a JSON scalar representation to the GraphQL literal with the same meaning.
    /// JSON strings, numbers, booleans and null are written the same way in GraphQL, so this keeps scalars as they were.
    let rec private jsonElementToLiteral (element : JsonElement) : DefaultLiteral =
        match element.ValueKind with
        | JsonValueKind.String -> Leaf (StringValue (element.GetString () |> nonNull))
        | JsonValueKind.Number ->
            match element.TryGetInt64 () with
            | true, value -> Leaf (IntValue value)
            | false, _ -> Leaf (FloatValue (element.GetDouble ()))
        | JsonValueKind.True -> Leaf (BooleanValue true)
        | JsonValueKind.False -> Leaf (BooleanValue false)
        | JsonValueKind.Array -> ListLiteral [ for item in element.EnumerateArray () -> jsonElementToLiteral item ]
        | JsonValueKind.Object ->
            ObjectLiteral [ for property in element.EnumerateObject () -> property.Name, jsonElementToLiteral property.Value ]
        | _ -> Leaf NullValue

    /// Reads the value of an input object field from the CLR object that holds it.
    /// Fields are matched to properties ignoring case, as input objects match fields to constructor parameters when they are built.
    /// Returns ValueNone when the object has no such property or the property holds a skipped Skippable value.
    let private tryGetFieldValue (inputObject : obj) (fieldName : string) : objnull voption =
        inputObject.GetType().GetProperties (BindingFlags.Public ||| BindingFlags.Instance)
        |> Array.tryFind (fun property -> String.Equals (property.Name, fieldName, StringComparison.OrdinalIgnoreCase))
        |> Option.map (fun property ->
            let value = property.GetValue inputObject
            if property.PropertyType.FullName.StartsWith (ReflectionHelper.SkippableTypeName, StringComparison.Ordinal) then
                match FSharpValue.GetUnionFields (value, property.PropertyType) with
                | case, [| included |] when String.Equals (case.Name, "Include", StringComparison.Ordinal) -> ValueSome included
                | _ -> ValueNone
            else
                ValueSome value)
        |> Option.defaultValue ValueNone

    /// Converts a default value to the GraphQL literal it stands for, following the input type definition.
    let rec private defaultValueToLiteral
        (jsonOptions : JsonSerializerOptions)
        (inputName : string)
        (typeDef : TypeDef)
        (value : objnull)
        : DefaultLiteral =
        match typeDef with
        | Nullable innerDef ->
            match Helpers.toValueOption value with
            | ValueSome innerValue -> defaultValueToLiteral jsonOptions inputName innerDef innerValue
            | ValueNone -> Leaf NullValue
        | _ ->
            match value with
            | null -> Leaf NullValue
            | value ->
                match typeDef with
                | List itemDef ->
                    match value with
                    | :? System.Collections.IEnumerable as items ->
                        ListLiteral [ for item in items -> defaultValueToLiteral jsonOptions inputName itemDef item ]
                    // A single value is accepted where a list is expected, as GraphQL input coercion does
                    | item -> ListLiteral [ defaultValueToLiteral jsonOptions inputName itemDef item ]
                | Enum enumDef ->
                    match enumDef.Options |> Array.tryFind (fun option -> Object.Equals (option.Value, value)) with
                    | Some option -> Leaf (EnumValue option.Name)
                    | None ->
                        invalidOp
                            $"Default value '%O{value}' of input '%s{inputName}' is not a value of enum '%s{enumDef.Name}'."
                | InputObject objectDef ->
                    if not (System.Runtime.CompilerServices.RuntimeHelpers.TryEnsureSufficientExecutionStack ()) then
                        invalidOp $"Default value of input '%s{inputName}' is cyclic or too deeply nested to render."

                    ObjectLiteral [
                        for field in objectDef.Fields do
                            match tryGetFieldValue value field.Name with
                            | ValueSome fieldValue -> field.Name, defaultValueToLiteral jsonOptions inputName field.TypeDef fieldValue
                            | ValueNone -> ()
                    ]
                // Scalars and custom inputs are written as JSON, which GraphQL reads the same way
                | _ -> JsonSerializer.SerializeToElement (value, jsonOptions) |> jsonElementToLiteral

    /// Renders the default value of an input as the GraphQL-formatted string introspection reports.
    let toGraphQLString (jsonOptions : JsonSerializerOptions) (inputDef : InputFieldDef) (value : obj) : string =
        let sb = PaddedStringBuilder ()
        defaultValueToLiteral jsonOptions inputDef.Name inputDef.TypeDef value |> printLiteral sb
        sb.ToString ()

/// GraphQL server schema. Defines the complete type system to be used by GraphQL queries.
type Schema<'Root> (query: ObjectDef<'Root>, [<Struct>] ?mutation: ObjectDef<'Root>, [<Struct>] ?subscription: SubscriptionObjectDef<'Root>, [<Struct>] ?config: SchemaConfig) =

    let schemaConfig = defaultValueArg config SchemaConfig.Default

    let typeMap : TypeMap =

        let initialTypes: NamedDef list =
            [ IntType
              StringType
              BooleanType
              FloatType
              IDType
              DateTimeOffsetType
              DateOnlyType
              TimeOnlyType
              UriType
              __Schema
              query ]

        // A type that only the arguments of directives use is not reached from the fields, but the introspection and the
        // compilation of the schema need it. These types come last, as the type map keeps the first type of a name
        let directiveArgumentTypes =
            schemaConfig.Directives
            |> Seq.collect _.Args
            |> Seq.vchoose (fun arg ->
                match arg.TypeDef :> TypeDef with
                | Named namedDef -> ValueSome namedDef
                | _ -> ValueNone
            )
        seq {
            yield! initialTypes
            match subscription with
            | ValueSome def -> yield def
            | ValueNone -> ()
            match mutation with
            | ValueSome def -> yield def
            | ValueNone -> ()
            yield! schemaConfig.Types
            yield! directiveArgumentTypes
        }
        |> TypeMap.FromSeq

    let getImplementations (typeMap : TypeMap) =
        typeMap.ToSeq()
        |> Seq.choose (fun (_, v) ->
            match v with
            | Object odef -> Some odef
            | _ -> None)
        |> Seq.fold (fun acc objdef ->
            objdef.Implements
            |> Array.fold (fun acc' iface ->
                match Map.tryFind iface.Name acc' with
                | Some list -> Map.add iface.Name (objdef::list) acc'
                | None -> Map.add iface.Name [objdef] acc') acc) Map.empty

    let implementations = lazy (getImplementations typeMap)

    let getPossibleTypes abstractDef =
        match abstractDef with
        | Union u -> u.Options
        | Interface i -> implementations.Force() |> Map.vtryFind i.Name |> ValueOption.defaultValue [] |> Array.ofList
        | _ -> [||]

    let rec introspectTypeRef isNullable (namedTypes: Map<string, IntrospectionTypeRef>) typedef =
        match typedef with
        | Nullable inner -> introspectTypeRef true namedTypes inner
        | List inner ->
            if isNullable
            then IntrospectionTypeRef.List(introspectTypeRef false namedTypes inner)
            else IntrospectionTypeRef.NonNull(introspectTypeRef true namedTypes typedef)
        | Named named ->
            if isNullable
            then Map.find named.Name namedTypes
            else IntrospectionTypeRef.NonNull(introspectTypeRef true namedTypes typedef)
        | _ -> failwithf "Unexpected value of typedef: %O" typedef

    let introspectInput (namedTypes: Map<string, IntrospectionTypeRef>) (inputDef: InputFieldDef) : IntrospectionInputVal =
        let defaultValue = inputDef.DefaultValue |> ValueOption.map (DefaultValues.toGraphQLString schemaConfig.JsonOptions inputDef)
        { Name = inputDef.Name
          Description = inputDef.Description
          // The default value makes the input optional, but not nullable
          Type = introspectTypeRef false namedTypes inputDef.TypeDef
          DefaultValue = defaultValue }

    let introspectField (namedTypes: Map<string, IntrospectionTypeRef>) (fdef: FieldDef) =
        { Name = fdef.Name
          Description = fdef.Description
          Args = fdef.Args |> Array.map (introspectInput namedTypes)
          Type = introspectTypeRef false namedTypes fdef.TypeDef
          IsDeprecated = ValueOption.isSome fdef.DeprecationReason
          DeprecationReason = fdef.DeprecationReason }

    let instrospectSubscriptionField (namedTypes: Map<string, IntrospectionTypeRef>) (subdef: SubscriptionFieldDef) =
        { Name = subdef.Name
          Description = subdef.Description
          Args = subdef.Args |> Array.map (introspectInput namedTypes)
          Type = introspectTypeRef false namedTypes subdef.OutputTypeDef
          IsDeprecated = ValueOption.isSome subdef.DeprecationReason
          DeprecationReason = subdef.DeprecationReason }

    let introspectEnumVal (enumVal: EnumVal) : IntrospectionEnumVal =
        { Name = enumVal.Name
          Description = enumVal.Description
          IsDeprecated = ValueOption.isSome enumVal.DeprecationReason
          DeprecationReason = enumVal.DeprecationReason }

    let locationToList location =
        System.Enum.GetValues(typeof<DirectiveLocation>)
        |> Seq.cast<DirectiveLocation>
        |> Seq.filter (fun v -> int(location) &&& int(v) <> 0)
        |> Seq.toArray

    let introspectDirective (namedTypes: Map<string, IntrospectionTypeRef>) (directive: DirectiveDef) : IntrospectionDirective =
        { Name = directive.Name
          Description = directive.Description
          Locations = locationToList directive.Locations
          Args = directive.Args |> Array.map (introspectInput namedTypes) }

    let introspectType (namedTypes: Map<string, IntrospectionTypeRef>) typedef =
        match typedef with
        | Scalar scalardef ->
            IntrospectionType.Scalar(scalardef.Name, scalardef.Description)
        | SubscriptionObject subdef ->
            let fields =
                subdef.Fields
                |> Map.toArray
                |> Array.map (snd >> instrospectSubscriptionField namedTypes)
            let interfaces =
                subdef.Implements
                |> Array.map (fun idef -> Map.find idef.Name namedTypes)
            IntrospectionType.Object(subdef.Name, subdef.Description, fields, interfaces)
        | Object objdef ->
            let fields =
                objdef.Fields
                |> Map.toArray
                |> Array.map (snd >> introspectField namedTypes)
            let interfaces =
                objdef.Implements
                |> Array.map (fun idef -> Map.find idef.Name namedTypes)
            IntrospectionType.Object(objdef.Name, objdef.Description, fields, interfaces)
        | InputObject inObjDef ->
            let inputs =
                inObjDef.Fields
                |> Array.map (introspectInput namedTypes)
            IntrospectionType.InputObject(inObjDef.Name, inObjDef.Description, inputs)
        | Union uniondef ->
            let possibleTypes =
                getPossibleTypes uniondef
                |> Array.map (fun tdef -> Map.find tdef.Name namedTypes)
            IntrospectionType.Union(uniondef.Name, uniondef.Description, possibleTypes)
        | Enum enumdef ->
            let enumVals =
                enumdef.Options
                |> Array.map introspectEnumVal
            IntrospectionType.Enum(enumdef.Name, enumdef.Description, enumVals)
        | Interface idef ->
            let fields =
                idef.Fields
                |> Array.map (introspectField namedTypes)
            let possibleTypes =
                getPossibleTypes idef
                |> Array.map (fun tdef -> Map.find tdef.Name namedTypes)
            IntrospectionType.Interface(idef.Name, idef.Description, fields, possibleTypes)
        | InputCustom inCustDef ->
            IntrospectionType.InputObject(inCustDef.Name, inCustDef.Description, [||])
        | _ -> failwithf "Unexpected value of typedef: %O" typedef

    let introspectSchema (types : TypeMap) : IntrospectionSchema =
        let inamed =
            types.ToSeq()
            |> Seq.map (fun (typeName, typedef) ->
                match typedef with
                | Scalar x -> typeName, { Kind = TypeKind.SCALAR; Name = ValueSome typeName; Description = x.Description; OfType = ValueNone }
                | Object x -> typeName, { Kind = TypeKind.OBJECT; Name = ValueSome typeName; Description = x.Description; OfType = ValueNone }
                | InputObject x -> typeName, { Kind = TypeKind.INPUT_OBJECT; Name = ValueSome typeName; Description = x.Description; OfType = ValueNone }
                | Union x -> typeName, { Kind = TypeKind.UNION; Name = ValueSome typeName; Description = x.Description; OfType = ValueNone }
                | Enum x -> typeName, { Kind = TypeKind.ENUM; Name = ValueSome typeName; Description = x.Description; OfType = ValueNone }
                | Interface x -> typeName, { Kind = TypeKind.INTERFACE; Name = ValueSome typeName; Description = x.Description; OfType = ValueNone }
                | InputCustom x -> typeName, { Kind = TypeKind.INPUT_OBJECT; Name = ValueSome typeName; Description = x.Description; OfType = ValueNone }
                | _ -> failwithf "Unexpected value of typedef: %O" typedef)
            |> Map.ofSeq
        let itypes =
            types.ToSeq()
            |> Seq.toArray
            |> Array.map (snd >> (introspectType inamed))
        let idirectives =
            schemaConfig.Directives
            |> List.map (introspectDirective inamed)
            |> List.toArray
        { QueryType = Map.find query.Name inamed
          MutationType = mutation |> ValueOption.map (fun m -> Map.find m.Name inamed)
          SubscriptionType = subscription |> ValueOption.map (fun s -> Map.find s.Name inamed)
          Types = itypes
          Directives = idirectives }

    let validateSchemaAbstractions() =
        let errors = ResizeArray<GQLProblemDetails>()

        // Validate that all interfaces have at least one implementing type
        typeMap.ToSeq()
        |> Seq.iter (fun (_, typedef) ->
            match typedef with
            | Interface idef ->
                let possibleTypes = getPossibleTypes typedef
                if Array.isEmpty possibleTypes then
                    errors.Add(
                        GQLProblemDetails.CreateWithKind (
                            $"Interface '%s{idef.Name}' has no implementing object types",
                            Validation
                        )
                    )
            | _ -> ())

        errors.ToArray()

    let introspected = lazy (introspectSchema typeMap)

    interface ISchema with
        member _.TypeMap = typeMap
        member _.Directives = schemaConfig.Directives |> List.toArray
        member _.Introspected = introspected.Force()
        member _.Query = upcast query
        member _.Mutation = mutation |> ValueOption.map (fun x -> upcast x)
        member _.Subscription = subscription |> ValueOption.map (fun x -> upcast x)
        member _.TryFindType typeName = typeMap.TryFind(typeName, includeDefaultTypes = true)
        member _.GetPossibleTypes typedef = getPossibleTypes typedef
        member _.ParseError path exn = schemaConfig.ParseError path exn
        member x.IsPossibleType abstractdef (possibledef: ObjectDef) =
            match (x :> ISchema).GetPossibleTypes abstractdef with
            | [||] -> false
            | possibleTypes -> possibleTypes |> Array.exists (fun t -> t.Name = possibledef.Name)
        member _.SubscriptionProvider = schemaConfig.SubscriptionProvider
        member _.LiveFieldSubscriptionProvider = schemaConfig.LiveFieldSubscriptionProvider

    interface ISchema<'Root> with
        member _.Query = query
        member _.Mutation = mutation
        member _.Subscription = subscription

    interface System.Collections.Generic.IEnumerable<NamedDef> with
        member _.GetEnumerator() = (typeMap.ToSeq() |> Seq.map snd).GetEnumerator()

    interface System.Collections.IEnumerable with
        member _.GetEnumerator() = (typeMap.ToSeq() |> Seq.map snd :> System.Collections.IEnumerable).GetEnumerator()

    /// Validates the schema abstractions for GraphQL compliance
    /// Returns array of validation errors, empty if schema is valid
    member _.Validate() = validateSchemaAbstractions()
