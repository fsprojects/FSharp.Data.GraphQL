// The MIT License (MIT)
// Copyright (c) 2016 Bazinga Technologies Inc

namespace FSharp.Data.GraphQL

open System
open FSharp.Data.GraphQL.Types
open FSharp.Data.GraphQL.Types.Patterns
open FSharp.Data.GraphQL.Types.Introspection
open FSharp.Data.GraphQL.Introspection
open FSharp.Control.Reactive
open System.Collections.Generic
open System.Linq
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
                // A later registration replaces the subscription of the field and keeps its subscribers, so that one's
                // own subscription can replace the one that LiveQueryMiddleware registers for every field. The new one
                // applies to the queries that subscribe afterwards, a stream that already runs keeps the one it began with
                match registeredSubscriptions.TryGetValue(key) with
                | true, (_, channel) -> registeredSubscriptions[key] <- (subscription, channel)
                | false, _ -> registeredSubscriptions.Add(key, (subscription, new Subject<obj>())) }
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

    /// The JSON serialization options of a schema that has no others
    static member internal DefaultJsonOptions () = JsonFSharpOptions.Default().ToJsonSerializerOptions()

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
          JsonOptions = SchemaConfig.DefaultJsonOptions() }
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

/// GraphQL server schema. Defines the complete type system to be used by GraphQL queries.
type Schema<'Root>
    /// <summary>
    /// Creates a schema, or what an executor sees of one, whose types the middlewares of the executor can have changed.
    /// </summary>
    /// <param name="query">The type of the query root object.</param>
    /// <param name="mutation">The type of the mutation root object, if the schema has mutations.</param>
    /// <param name="subscription">The type of the subscription root object, if the schema has subscriptions.</param>
    /// <param name="schemaConfig">The configuration of the schema.</param>
    /// <param name="types">The types of the schema, if they are known; otherwise they are found from the root objects.</param>
    /// <param name="introspection">The introspection of the schema, if it is known; otherwise it is made of the types.</param>
    internal
    (
        query : ObjectDef<'Root>,
        mutation : ObjectDef<'Root> voption,
        subscription : SubscriptionObjectDef<'Root> voption,
        schemaConfig : SchemaConfig,
        types : TypeMap voption,
        introspection : IntrospectionSchema voption
    ) =

    let findTypes () : TypeMap =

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

    let typeMap = types |> ValueOption.defaultWith findTypes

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

    // The arrays are made once, as the possible types are asked for at every value of an interface that is executed
    let implementations = lazy (getImplementations typeMap |> Map.map (fun _ objectDefs -> Array.ofList objectDefs))

    let getPossibleTypes abstractDef =
        match abstractDef with
        | Union u -> (typeMap.CurrentOf u).Options
        | Interface i -> implementations.Force() |> Map.vtryFind i.Name |> ValueOption.defaultValue [||]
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
        // The spec requires a GraphQL literal, which clients parse while building the schema from introspection
        let defaultValue =
            inputDef.DefaultValue
            |> ValueOption.bind (ValueLiterals.tryPrint schemaConfig.JsonOptions inputDef.TypeDef)
        { Name = inputDef.Name
          Description = inputDef.Description
          // The default value makes the input optional, but not nullable. Without a literal of the default value to publish,
          // only as nullable does the input stay optional for clients
          Type = introspectTypeRef (inputDef.DefaultValue.IsSome && defaultValue.IsNone) namedTypes inputDef.TypeDef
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
          IsRepeatable = directive.IsRepeatable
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
        // A custom input type reads its values by itself. It has no fields, which an input object must have, so it is a scalar
        | InputCustom inCustDef ->
            IntrospectionType.Scalar(inCustDef.Name, inCustDef.Description)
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
                | InputCustom x -> typeName, { Kind = TypeKind.SCALAR; Name = ValueSome typeName; Description = x.Description; OfType = ValueNone }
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

    let introspected = lazy (introspection |> ValueOption.defaultWith (fun () -> introspectSchema typeMap))

    /// <summary>
    /// Creates a schema.
    /// </summary>
    /// <param name="query">The type of the query root object.</param>
    /// <param name="mutation">The type of the mutation root object, if the schema has mutations.</param>
    /// <param name="subscription">The type of the subscription root object, if the schema has subscriptions.</param>
    /// <param name="config">The configuration of the schema. If not supplied, it is <see cref="SchemaConfig.Default"/>.</param>
    new
        (
            query : ObjectDef<'Root>,
            [<Struct>] ?mutation : ObjectDef<'Root>,
            [<Struct>] ?subscription : SubscriptionObjectDef<'Root>,
            [<Struct>] ?config : SchemaConfig
        ) =
        Schema<'Root> (query, mutation, subscription, defaultValueArg config SchemaConfig.Default, ValueNone, ValueNone)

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

    member internal _.JsonOptions = schemaConfig.JsonOptions

    /// The same schema with other types, among them its root types, whose introspection is made of them if it is not given
    member internal _.WithTypes (types : TypeMap, introspection : IntrospectionSchema voption) =
        Schema<'Root> (
            types.CurrentOf query,
            mutation |> ValueOption.map types.CurrentOf,
            subscription |> ValueOption.map types.CurrentOf,
            schemaConfig,
            ValueSome types,
            introspection
        )

/// <summary>
/// Carries what the middlewares of an executor have changed in the types of a custom schema over to the introspection that the
/// schema returns. The rest of it stays as it is: the schema can hide types and fields, and describe them in its own way.
/// </summary>
module internal CustomIntrospection =

    /// Takes a value of the custom schema, unless the middlewares have changed what the types say
    let private merge own before after = if before = after then own else after

    let private mergeArrays (nameOf : 'T -> string) (mergeItem : 'T -> 'T -> 'T -> 'T) (own : 'T[]) (before : 'T[]) (after : 'T[]) =
        let toLookup (items : 'T[]) = items.ToLookup ((fun item -> nameOf item), StringComparer.Ordinal)
        let ownByName = toLookup own
        let beforeByName = toLookup before
        let afterByName = toLookup after
        [|
            for item in own do
                let name = nameOf item
                match beforeByName[name] |> Seq.vtryHead, afterByName[name] |> Seq.vtryHead with
                | ValueSome itemBefore, ValueSome itemAfter -> mergeItem item itemBefore itemAfter
                | ValueSome _, ValueNone -> () // A middleware has removed it
                | ValueNone, _ -> item
            for item in after do
                let name = nameOf item
                // One that was there before the middlewares is hidden by the schema
                if not (beforeByName.Contains name || ownByName.Contains name) then
                    item
        |]

    let private mergeOptional (mergeValue : 'T -> 'T -> 'T -> 'T) (own : 'T voption) (before : 'T voption) (after : 'T voption) =
        match own, before, after with
        | ValueSome own, ValueSome before, ValueSome after -> ValueSome (mergeValue own before after)
        // The schema hides what its types have
        | ValueNone, ValueSome _, _ -> ValueNone
        | _ -> merge own before after

    let private mergeOptionalArrays nameOf mergeItem = mergeOptional (mergeArrays nameOf mergeItem)

    let rec private namedReferenceOf (reference : IntrospectionTypeRef) =
        match reference.OfType with
        | ValueSome inner -> namedReferenceOf inner
        | ValueNone -> reference

    /// Puts the reference to a named type inside the lists and the non-null types of the other reference
    let rec private wrapAs (wrapped : IntrospectionTypeRef) (named : IntrospectionTypeRef) =
        match wrapped.OfType with
        | ValueSome inner -> { wrapped with OfType = ValueSome (wrapAs inner named) }
        | ValueNone -> named

    /// The named type and what wraps it are merged apart, as a middleware can change one of them, while the schema has its own
    /// version of the other
    let private mergeReference (own : IntrospectionTypeRef) (before : IntrospectionTypeRef) (after : IntrospectionTypeRef) =
        let namedOwn = namedReferenceOf own
        let namedBefore = namedReferenceOf before
        let namedAfter = namedReferenceOf after
        let named =
            if namedBefore.Name = namedAfter.Name then
                {
                    namedOwn with
                        Kind = merge namedOwn.Kind namedBefore.Kind namedAfter.Kind
                        Description = merge namedOwn.Description namedBefore.Description namedAfter.Description
                }
            else
                namedAfter
        let wrapped = merge own before (namedBefore |> wrapAs after)
        named |> wrapAs wrapped

    let private mergeInput (own : IntrospectionInputVal) (before : IntrospectionInputVal) (after : IntrospectionInputVal) = {
        own with
            Description = merge own.Description before.Description after.Description
            Type = mergeReference own.Type before.Type after.Type
            DefaultValue = merge own.DefaultValue before.DefaultValue after.DefaultValue
    }

    let private mergeField (own : IntrospectionField) (before : IntrospectionField) (after : IntrospectionField) = {
        own with
            Description = merge own.Description before.Description after.Description
            Args = mergeArrays _.Name mergeInput own.Args before.Args after.Args
            Type = mergeReference own.Type before.Type after.Type
            IsDeprecated = merge own.IsDeprecated before.IsDeprecated after.IsDeprecated
            DeprecationReason = merge own.DeprecationReason before.DeprecationReason after.DeprecationReason
    }

    let private mergeEnumValue (own : IntrospectionEnumVal) (before : IntrospectionEnumVal) (after : IntrospectionEnumVal) = {
        own with
            Description = merge own.Description before.Description after.Description
            IsDeprecated = merge own.IsDeprecated before.IsDeprecated after.IsDeprecated
            DeprecationReason = merge own.DeprecationReason before.DeprecationReason after.DeprecationReason
    }

    let private mergeType (own : IntrospectionType) (before : IntrospectionType) (after : IntrospectionType) =
        let mergeReferences = mergeOptionalArrays (fun (reference : IntrospectionTypeRef) -> reference.Name.Value) mergeReference
        {
            own with
                Kind = merge own.Kind before.Kind after.Kind
                Description = merge own.Description before.Description after.Description
                Fields = mergeOptionalArrays _.Name mergeField own.Fields before.Fields after.Fields
                Interfaces = mergeReferences own.Interfaces before.Interfaces after.Interfaces
                PossibleTypes = mergeReferences own.PossibleTypes before.PossibleTypes after.PossibleTypes
                EnumValues = mergeOptionalArrays _.Name mergeEnumValue own.EnumValues before.EnumValues after.EnumValues
                InputFields = mergeOptionalArrays _.Name mergeInput own.InputFields before.InputFields after.InputFields
        }

    /// The middlewares cannot change a directive, only the types of its arguments
    let private mergeDirective (own : IntrospectionDirective) (before : IntrospectionDirective) (after : IntrospectionDirective) = {
        own with
            Args = mergeArrays _.Name mergeInput own.Args before.Args after.Args
    }

    /// <summary>
    /// Updates the introspection of a custom schema.
    /// </summary>
    /// <param name="own">The introspection that the schema returns.</param>
    /// <param name="before">The introspection made of the types of the schema.</param>
    /// <param name="after">The introspection made of the types that the middlewares have left.</param>
    let update (own : IntrospectionSchema) (before : IntrospectionSchema) (after : IntrospectionSchema) = {
        QueryType = mergeReference own.QueryType before.QueryType after.QueryType
        MutationType = mergeOptional mergeReference own.MutationType before.MutationType after.MutationType
        SubscriptionType = mergeOptional mergeReference own.SubscriptionType before.SubscriptionType after.SubscriptionType
        Types = mergeArrays _.Name mergeType own.Types before.Types after.Types
        Directives = mergeArrays _.Name mergeDirective own.Directives before.Directives after.Directives
    }

/// <summary>
/// What an executor sees of its schema: the validation, the planning, the execution and the introspection of an executor all use
/// the same types, which the middlewares of this executor can change without changing those of the other executors of the schema.
/// </summary>
module internal ExecutorSchema =

    /// What an executor has to know about the origin of its schema
    [<Struct>]
    type private SchemaOrigin =
        /// A schema of the library itself, which never returns anything else
        | LibrarySchema
        /// Any other schema, which can return something else later, with the introspection that it had when the executor was created
        | CustomSchema of introspection : IntrospectionSchema

    /// Finds out the origin of the schema. This reads the introspection of a custom schema, but not the one of a library schema,
    /// which is expensive to make and can turn out not to be needed
    let private originOf (schema : ISchema<'Root>) =
        // A type derived from the schema of the library can return something else as well, so only the type itself counts
        if Type.(=) (schema.GetType (), typeof<Schema<'Root>>) then
            LibrarySchema
        else
            CustomSchema schema.Introspected

    /// A copy of the schema with the given types. A custom schema is asked for the rest of it only here
    let private copy (schema : ISchema<'Root>) (types : TypeMap) (origin : SchemaOrigin) =
        let introspection =
            match origin with
            | LibrarySchema -> ValueNone
            | CustomSchema own -> ValueSome own
        let config = {
            // They are among the given types already
            Types = []
            Directives = schema.Directives |> List.ofArray
            ParseError = schema.ParseError
            SubscriptionProvider = schema.SubscriptionProvider
            LiveFieldSubscriptionProvider = schema.LiveFieldSubscriptionProvider
            JsonOptions =
                match schema with
                | :? Schema<'Root> as schema -> schema.JsonOptions
                | _ -> SchemaConfig.DefaultJsonOptions ()
        }
        Schema<'Root> (schema.Query, schema.Mutation, schema.Subscription, config, ValueSome types, introspection)

    /// <summary>
    /// Compiles the schema for one executor and returns what this executor sees of it.
    /// </summary>
    /// <remarks>
    /// The executors whose middlewares change no type get the instances of the types and of the introspection that the schema
    /// has. The cache of validation results knows a schema by them, so these executors share their results.
    /// </remarks>
    /// <param name="compile">Compiles the schema that it gets, whose types it can change.</param>
    /// <param name="schema">The schema of the executor.</param>
    let compile (compile : ISchema<'Root> -> unit) (schema : ISchema<'Root>) : ISchema<'Root> =
        // The types and the introspection of a custom schema are read one right after the other, for both to be of one state of it
        let types = schema.TypeMap
        let origin = originOf schema

        let compiled = copy schema (types.Copy ()) origin
        compile compiled

        // The schema is created anew, as a middleware can have asked the compiled one for what it makes of its types only once
        let compiledTypes = (compiled :> ISchema).TypeMap
        let isChanged = not (compiledTypes.HasSameTypes types)
        match struct (origin, isChanged) with
        | struct (LibrarySchema, false) -> schema
        | struct (LibrarySchema, true) -> compiled.WithTypes (compiledTypes, ValueNone)
        | struct (CustomSchema own, false) -> compiled.WithTypes (types, ValueSome own)
        | struct (CustomSchema own, true) ->
            let introspect types = (compiled.WithTypes (types, ValueNone) :> ISchema).Introspected
            let introspection = CustomIntrospection.update own (introspect types) (introspect compiledTypes)
            compiled.WithTypes (compiledTypes, ValueSome introspection)
