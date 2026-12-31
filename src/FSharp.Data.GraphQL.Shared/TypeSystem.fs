// The MIT License (MIT)
// Copyright (c) 2016 Bazinga Technologies Inc
namespace FSharp.Data.GraphQL.Types

open System
open System.Reflection
open System.Collections
open System.Collections.Concurrent
open System.Collections.Generic
open System.Collections.Immutable
open System.Runtime.InteropServices
open System.Text.Json

open FsToolkit.ErrorHandling

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Ast
open FSharp.Data.GraphQL.Extensions
open FSharp.Data.GraphQL.Validation
open FSharp.Quotations
open FSharp.Quotations.Patterns
open FSharp.Reflection
open FSharp.Linq.RuntimeHelpers

/// Enum describing parts of the GraphQL query document AST, where
/// related directive is valid to be used.
[<Flags>]
type DirectiveLocation =
    | QUERY = 1
    | MUTATION = 2
    | SUBSCRIPTION = 4
    | FIELD = 8
    | FRAGMENT_DEFINITION = 16
    | FRAGMENT_SPREAD = 32
    | INLINE_FRAGMENT = 64
    | SCHEMA = 128
    | SCALAR = 256
    | OBJECT = 512
    | FIELD_DEFINITION = 1024
    | ARGUMENT_DEFINITION = 2048
    | INTERFACE = 4096
    | UNION = 8192
    | ENUM = 16384
    | ENUM_VALUE = 32768
    | INPUT_OBJECT = 65536
    | INPUT_FIELD_DEFINITION = 131072

/// <summary>
/// The kinds of literals that a query document can give as a value of a type which defines the form of its values itself,
/// such as a scalar.
/// </summary>
/// <remarks>
/// <para>
/// A scalar declares the kinds that it accepts in <see cref="ScalarDef.AcceptedLiterals"/>, and a document with a literal of
/// another kind is rejected by the validation, before anything is executed.
/// </para>
/// <para>
/// <see langword="null"/> is not among the kinds, because the nullability of the type decides on it, and neither is a variable,
/// because its value is not a part of the document.
/// </para>
/// </remarks>
[<Flags>]
type InputLiteralKinds =
    /// No literal at all: a value can be given through a variable only.
    | None = 0
    /// An integer number, such as 1.
    | Int = 1
    /// A number with a fractional part or an exponent, such as 1.5.
    | Float = 2
    /// A string, such as "text".
    | String = 4
    /// Either true or false.
    | Boolean = 8
    /// A name without quotes, such as NORTH.
    | Enum = 16
    /// A list, such as [1, 2], of any items.
    | List = 32
    /// An object, such as { x: 1 }, of any fields.
    | Object = 64
    /// A literal of any kind.
    | Any = 127

[<AutoOpen>]
module internal InputValueExtensions =

    type InputValue with

        /// The kind of the literal. Null and a variable have none: neither is a literal that a scalar can declare.
        member value.LiteralKind =
            match value with
            | IntValue _ -> InputLiteralKinds.Int
            | FloatValue _ -> InputLiteralKinds.Float
            | StringValue _ -> InputLiteralKinds.String
            | BooleanValue _ -> InputLiteralKinds.Boolean
            | EnumValue _ -> InputLiteralKinds.Enum
            | ListValue _ -> InputLiteralKinds.List
            | ObjectValue _ -> InputLiteralKinds.Object
            | NullValue
            | VariableName _ -> InputLiteralKinds.None

module Introspection =

    /// Type kind. GraphQL type system puts all types into one of eight categories.
    type TypeKind =
        | SCALAR = 1
        | OBJECT = 2
        | INTERFACE = 3
        | UNION = 4
        | ENUM = 5
        | INPUT_OBJECT = 6
        | LIST = 7
        | NON_NULL = 8

    /// Introspection descriptor of a directive (i.e. @skip(if:...), @include(if:...) etc).
    type IntrospectionDirective = {
        /// Directive name.
        Name : string
        /// Description of a target directive.
        Description : string voption
        /// If true, the directive may be used repeatedly at a single location.
        IsRepeatable : bool
        /// Array of AST locations, where it's valid to place target directive.
        Locations : DirectiveLocation[]
        /// Array of arguments, current directive can be parametrized with.
        Args : IntrospectionInputVal[]
    }

    /// Introspection descriptor of a GraphQL type definition.
    and IntrospectionType = {
        /// Which kind category current type belongs to.
        Kind : TypeKind
        /// Type name. Must be unique in scope of the defined schema.
        Name : string
        /// Optional type description.
        Description : string voption
        /// Array of field descriptors defined within current type.
        /// Only present for Object and Interface types.
        Fields : IntrospectionField[] voption
        /// Array of interfaces implemented by output object type definition.
        Interfaces : IntrospectionTypeRef[] voption
        /// Array of type references being possible implementation of current type.
        /// Only present for Union types (list of union cases) and Interface types
        /// (list of all objects implementing interface in scope of the schema).
        PossibleTypes : IntrospectionTypeRef[] voption
        /// Array of enum values defined by current Enum type.
        EnumValues : IntrospectionEnumVal[] voption
        /// Array of input fields defined by current InputObject type.
        InputFields : IntrospectionInputVal[] voption
        /// Type param reference - used only by List and NonNull types.
        OfType : IntrospectionTypeRef voption
    } with

        /// <summary>
        /// Constructs an introspection descriptor for a <see cref="TypeKind.SCALAR"/> types.
        /// </summary>
        /// <param name="name">Type name (unique in the scope of current schema).</param>
        /// <param name="description">Optional type description.</param>
        static member Scalar (name : string, description : string voption) = {
            Kind = TypeKind.SCALAR
            Name = name
            Description = description
            Fields = ValueNone
            Interfaces = ValueNone
            PossibleTypes = ValueNone
            EnumValues = ValueNone
            InputFields = ValueNone
            OfType = ValueNone
        }

        /// <summary>
        /// Constructs an introspection descriptor for a <see cref="TypeKind.OBJECT"/> types.
        /// </summary>
        /// <param name="name">Type name (unique in the scope of current schema).</param>
        /// <param name="description">Optional type description.</param>
        /// <param name="fields">Array of fields defined in current object.</param>
        /// <param name="interfaces">Array of interfaces, current object implements.</param>
        static member Object (name : string, description : string voption, fields : IntrospectionField[], interfaces : IntrospectionTypeRef[]) = {
            Kind = TypeKind.OBJECT
            Name = name
            Description = description
            Fields = ValueSome fields
            Interfaces = ValueSome interfaces
            PossibleTypes = ValueNone
            EnumValues = ValueNone
            InputFields = ValueNone
            OfType = ValueNone
        }

        /// <summary>
        /// Constructs an introspection descriptor for a <see cref="TypeKind.INPUT_OBJECT"/> types.
        /// </summary>
        /// <param name="name">Type name (unique in the scope of current schema).</param>
        /// <param name="description">Optional type description.</param>
        /// <param name="inputFields">Array of input fields defined in current input object.</param>
        static member InputObject (name : string, description : string voption, inputFields : IntrospectionInputVal[]) = {
            Kind = TypeKind.INPUT_OBJECT
            Name = name
            Description = description
            Fields = ValueNone
            Interfaces = ValueNone
            PossibleTypes = ValueNone
            EnumValues = ValueNone
            InputFields = ValueSome inputFields
            OfType = ValueNone
        }

        /// <summary>
        /// Constructs an introspection descriptor for a <see cref="TypeKind.UNION"/> types.
        /// </summary>
        /// <param name="name">Type name (unique in the scope of current schema).</param>
        /// <param name="description">Optional type description.</param>
        /// <param name="possibleTypes">Array of union case types. They can be any type defined in GraphQL schema.</param>
        static member Union (name : string, description : string voption, possibleTypes : IntrospectionTypeRef[]) = {
            Kind = TypeKind.UNION
            Name = name
            Description = description
            Fields = ValueNone
            Interfaces = ValueNone
            PossibleTypes = ValueSome possibleTypes
            EnumValues = ValueNone
            InputFields = ValueNone
            OfType = ValueNone
        }

        /// <summary>
        /// Constructs an introspection descriptor for a <see cref="TypeKind.ENUM"/> types.
        /// </summary>
        /// <param name="name">Type name (unique in the scope of current schema).</param>
        /// <param name="description">Optional type description.</param>
        /// <param name="enumValues">Array of enum value descriptors.</param>
        static member Enum (name : string, description : string voption, enumValues : IntrospectionEnumVal[]) = {
            Kind = TypeKind.ENUM
            Name = name
            Description = description
            Fields = ValueNone
            Interfaces = ValueNone
            PossibleTypes = ValueNone
            EnumValues = ValueSome enumValues
            InputFields = ValueNone
            OfType = ValueNone
        }

        /// <summary>
        /// Constructs an introspection descriptor for a <see cref="TypeKind.INTERFACE"/> types.
        /// </summary>
        /// <param name="name">Type name (unique in the scope of current schema).</param>
        /// <param name="description">Optional type description.</param>
        /// <param name="fields">Array of fields being part of the interface contract.</param>
        /// <param name="possibleTypes">Array of schema objects implementing target interface.</param>
        static member Interface (name : string, description : string voption, fields : IntrospectionField[], possibleTypes : IntrospectionTypeRef[]) = {
            Kind = TypeKind.INTERFACE
            Name = name
            Description = description
            Fields = ValueSome fields
            Interfaces = ValueNone
            PossibleTypes = ValueSome possibleTypes
            EnumValues = ValueNone
            InputFields = ValueNone
            OfType = ValueNone
        }

    /// Introspection type reference. Used to navigate between type dependencies inside introspected schema.
    and IntrospectionTypeRef = {
        /// Referenced type kind.
        Kind : TypeKind
        /// Type name. None if referenced type is List or NonNull.
        Name : string voption
        /// Optional type description.
        Description : string voption
        /// Type param reference. Used only by List and NonNull types.
        OfType : IntrospectionTypeRef voption
    } with

        /// <summary>
        /// Constructs an introspection type reference for List types.
        /// </summary>
        /// <param name="inner">Type reference for type used as List's type param.</param>
        static member List (inner : IntrospectionTypeRef) = {
            Kind = TypeKind.LIST
            Name = ValueNone
            Description = ValueNone
            OfType = ValueSome inner
        }

        /// <summary>
        /// Constructs an introspection type reference for NonNull types.
        /// </summary>
        /// <param name="inner">Type reference for type used as NonNull's type param.</param>
        static member NonNull (inner : IntrospectionTypeRef) = {
            Kind = TypeKind.NON_NULL
            Name = ValueNone
            Description = ValueNone
            OfType = ValueSome inner
        }

        /// <summary>
        /// Constructs an introspection type reference for any named type definition
        /// (any type other than List or NonNull) with unique name included.
        /// </summary>
        /// <param name="inner">Introspection type descriptor to construct reference from.</param>
        static member Named (inner : IntrospectionType) = {
            Kind = inner.Kind
            Name = ValueSome inner.Name
            Description = inner.Description
            OfType = ValueNone
        }

    /// Introspection descriptor for input values (InputObject fields or field arguments).
    and IntrospectionInputVal = {
        /// Input argument name.
        Name : string
        /// Optional input argument description.
        Description : string voption
        /// Introspection reference to argument's type.
        Type : IntrospectionTypeRef
        /// Default arguments value, if provided.
        DefaultValue : string voption
    }

    /// Introspection descriptor for enum values.
    and IntrospectionEnumVal = {
        /// Enum value name - must be unique in scope of defining enum.
        Name : string
        /// Optional enum value description.
        Description : string voption
        /// If true, marks current value as deprecated, but still
        /// available for compatibility reasons.
        IsDeprecated : bool
        /// If value is deprecated this field may describe a deprecation reason.
        DeprecationReason : string voption
    }

    /// Introspection descriptor for Object and Interface fields.
    and IntrospectionField = {
        /// Field name. Must be unique in scope of the definin object/interface.
        Name : string
        /// Optional field description.
        Description : string voption
        /// Array of field arguments. In GraphQL fields can be parametrized,
        /// working effectively like methods.
        Args : IntrospectionInputVal[]
        /// Introspection reference to field's type.
        Type : IntrospectionTypeRef
        /// If true, marks current field as deprecated, but still
        /// available for compatibility reasons.
        IsDeprecated : bool
        /// If field is deprecated here a deprecation reason may be set.
        DeprecationReason : string voption
    }

    /// Introspection descriptor for target schema. Contains informations about
    /// all types defined within current schema.
    and IntrospectionSchema = {
        /// Introspection reference to schema's query root.
        QueryType : IntrospectionTypeRef
        /// Introspection reference to schema's mutation root.
        MutationType : IntrospectionTypeRef voption
        /// Introspection reference to schema's subscription root.
        SubscriptionType : IntrospectionTypeRef voption
        /// Array of all introspection types defined within current schema.
        /// Includes types for queries, mutations and subscriptions.
        Types : IntrospectionType array
        /// Array of all directives supported by current schema.
        Directives : IntrospectionDirective array
    }

type Variables = IReadOnlyDictionary<string, obj>

/// Represents a subscription as described in the schema.
type Subscription = {
    /// The name of the subscription type in the schema.
    Name : string
    /// Filter function, used to determine what events we will propagate.
    /// The first object is the boxed root value, the second is the boxed value of the input object.
    Filter : ResolveFieldContext -> obj -> obj -> Async<obj option>
}

/// Describes the backing implementation for a subscription system.
and ISubscriptionProvider =
    interface
        /// Registers a new subscription type, called at schema compilation time.
        abstract member AsyncRegister : Subscription -> Async<unit>
        /// Creates an active subscription, and returns the IObservable stream of POCO objects that will be projected on.
        abstract member Add : ResolveFieldContext -> obj -> SubscriptionFieldDef -> IObservable<obj>
        /// Publishes an event to the subscription system given the identifier of the subscription type.
        abstract member AsyncPublish<'T> : string -> 'T -> Async<unit>
        /// Publishes an event to the subscription system given the identifier of the subscription type
        /// and a filter identity that can be used to choose which filter functions will be applied.
        abstract member AsyncPublishTag<'T> : string -> Tag -> 'T -> Async<unit>
    end

/// Represents a subscription of a field in a live query.
and ILiveFieldSubscription =
    interface
        /// Determine if we should propagate the event
        abstract member Filter : obj -> obj -> bool
        /// Project out the field marked with the @live directive
        abstract member Project : obj -> obj
        /// The type name of the object that is ready for live query in this subscription.
        abstract member TypeName : string
        /// The field name of the object that is ready for live query in this subscription.
        abstract member FieldName : string
    end

/// Represents a generic typed, subscription field in a live query.
and ILiveFieldSubscription<'Object, 'Field> =
    interface
        inherit ILiveFieldSubscription
        /// Determine if we should propagate the event
        abstract member Filter : 'Object -> 'Object -> bool
        /// Project out the field marked with the @live directive
        abstract member Project : 'Object -> 'Field
    end

/// Represents a subscription of a field in a live query.
and LiveFieldSubscription = {
    /// Determine if we should propagate the event
    Filter : obj -> obj -> bool
    /// Project out the field marked with the @live directive
    Project : obj -> obj
    /// The type name of the object that is ready for live query in this subscription.
    TypeName : string
    /// The field name of the object that is ready for live query in this subscription.
    FieldName : string
} with

    interface ILiveFieldSubscription with
        member this.Filter x y = this.Filter x y
        member this.Project x = this.Project x
        member this.TypeName = this.TypeName
        member this.FieldName = this.FieldName

/// Represents a generic typed, subscription field in a live query.
and LiveFieldSubscription<'Object, 'Field> = {
    /// Determine if we should propagate the event
    Filter : 'Object -> 'Object -> bool
    /// Project out the field marked with the @live directive
    Project : 'Object -> 'Field
    /// The type name of the object that is ready for live query in this subscription.
    TypeName : string
    /// The field name of the object that is ready for live query in this subscription.
    FieldName : string
} with

    interface ILiveFieldSubscription<'Object, 'Field> with
        member this.Filter x y = this.Filter x y
        member this.Project x = this.Project x
    interface ILiveFieldSubscription with
        member this.Filter x y = this.Filter (downcast x) (downcast y)
        member this.Project x = upcast this.Project (downcast x)
        member this.TypeName = this.TypeName
        member this.FieldName = this.FieldName

/// Describes the backing implementation of a live query subscription system.
and ILiveFieldSubscriptionProvider =
    interface
        /// Checks if a live field subscription has subscribers.
        abstract member HasSubscribers : string -> string -> bool
        /// Checks if a type and a field is registered in the provider.
        abstract member IsRegistered : string -> string -> bool
        /// Registers a new live query subscription type, called at schema compilation time. Registering a field again replaces its subscription for the queries that subscribe afterwards.
        abstract member AsyncRegister : ILiveFieldSubscription -> Async<unit>
        /// Tries to find a subscription based on the type name and field name.
        abstract member TryFind : string -> string -> ILiveFieldSubscription option
        /// Creates an active subscription, and returns the IObservable stream of projected POCO objects
        abstract member Add : (obj -> bool) -> string -> string -> IObservable<obj>
        /// Publishes an event to the subscription system, given the key of the subscription type.
        abstract member AsyncPublish<'T> : string -> string -> 'T -> Async<unit>
    end

/// Interface used for receiving information about a whole
/// schema and type system defined within it.
/// An executor takes everything that it needs from a schema once, when it is created, so a schema that has changed needs a new
/// executor. It finds the types by their names, and those that an abstract type can be of, in the type map. The middlewares of
/// an executor get a copy of the type map: what they change in it is not seen by the schema and its other executors. The executor
/// carries their changes over to the introspection that the schema returns, and keeps the rest of it: what the schema hides stays
/// hidden, and what it describes in its own way stays so.
/// A schema that has changed must also return new instances of its introspection and of its type map instead of changing the
/// ones that it has returned: validation results are cached for these instances, and executors can share a cache.
and ISchema =
    interface
        inherit seq<NamedDef>

        /// Map of defined types by their names.
        abstract TypeMap : TypeMap

        /// A query root object. Defines all top level fields,
        /// that can be accessed from GraphQL queries.
        abstract Query : ObjectDef

        /// A mutation root object. Defines all top level operations,
        /// that can be performed from GraphQL mutations.
        abstract Mutation : ObjectDef voption

        // A subscription root object. Defines all top level operations,
        // that can be performed from GraphQL subscriptions.
        abstract Subscription : SubscriptionObjectDef voption

        /// List of all directives supported by the current schema.
        abstract Directives : DirectiveDef[]

        /// Method which, given type name, returns Some if provided
        /// type has been defined in current schema. Otherwise None.
        abstract TryFindType : string -> NamedDef voption

        /// Returns array of all possible types for provided abstract
        /// type. For Union types, it's the array of all union options.
        /// For Interface types, it's an array of all types - within
        /// schema - implementing target interface.
        abstract GetPossibleTypes : TypeDef -> ObjectDef[]

        /// Checks if provided object is a possible type type (case
        /// for Unions and implementation for Interfaces) of provided
        /// abstract type.
        abstract IsPossibleType : AbstractDef -> ObjectDef -> bool

        /// Returns an introspected representation of current schema.
        abstract Introspected : Introspection.IntrospectionSchema

        /// Returns a function called when errors occurred during query execution.
        /// It's used to retrieve messages shown as output to the client.
        /// May be also used to log messages before returning them.
        abstract ParseError : FieldPath -> exn -> IGQLError list

        /// Returns the subscription provider implementation for this schema.
        abstract SubscriptionProvider : ISubscriptionProvider

        /// Returns the live query subscription provider implementation for this schema.
        abstract LiveFieldSubscriptionProvider : ILiveFieldSubscriptionProvider

    end

and ISchema<'Root> =
    interface
        inherit ISchema
        abstract Query : ObjectDef<'Root>
        abstract Mutation : ObjectDef<'Root> voption
        abstract Subscription : SubscriptionObjectDef<'Root> voption
    end

/// A type alias for a field execute compiler function.
and FieldExecuteCompiler = FieldDef -> ExecuteField

/// A field execute map object.
/// Field execute maps are mutable objects built to compile fields at runtime.
and FieldExecuteMap (compiler : FieldExecuteCompiler) =
    let map = new Dictionary<string * string, ExecuteField * InputFieldDef[]> ()

    let getKey typeName fieldName =
        if List.exists ((=) fieldName) [ "__schema"; "__type"; "__typename" ] then
            "", fieldName
        else
            typeName, fieldName

    /// <summary>
    /// Sets an execute function for a field of a named type of the schema.
    /// </summary>
    /// <param name="typeName">The type name of the parent object that has the field that needs to be executed.</param>
    /// <param name="def">The FieldDef that will have its execute function configured into the FieldExecuteMap.</param>
    /// <param name="overwrite">
    /// If set to true, and an exists an entry with the <paramref name="typeName"/> and the name of the FieldDef,
    /// then it will be overwritten.
    /// </param>
    member _.SetExecute (typeName : string, def : FieldDef, [<Struct>] ?overwrite : bool) =
        let overwrite = defaultValueArg overwrite false
        let key = typeName, def.Name
        let compiled = compiler def
        let args = def.Args
        match map.ContainsKey (key), overwrite with
        | true, true ->
            map.Remove (key) |> ignore
            map.Add (key, (compiled, args))
        | false, _ -> map.Add (key, (compiled, args))
        | _ -> ()

    /// <summary>
    /// Sets an execute function for a field of an unamed type in the schema.
    /// </summary>
    /// <param name="def">The FieldDef that will have its execute function configured into the FieldExecuteMap.</param>
    /// <param name="overwrite">If set to true, and an exists an entry with the FieldDef name, then it will be overwritten.</param>
    member this.SetExecute (def : FieldDef, [<Struct>] ?overwrite : bool) =
        let overwrite = defaultValueArg overwrite false
        this.SetExecute ("", def, overwrite)

    /// <summary>
    /// Gets an ExecuteField based on the name of the type and the name of the field.
    /// </summary>
    /// <param name="typeName">The type name of the parent object that has the field that needs to be executed.</param>
    /// <param name="fieldName">The field name of the object that has the field that needs to be executed.</param>
    member _.GetExecute (typeName : string, fieldName : string) =
        let key = getKey typeName fieldName
        match map.TryGetValue key with
        | true, mapv -> fst mapv
        | false, _ ->
            Unchecked.defaultof<ExecuteField>

    /// <summary>
    /// Gets the field arguments based on the name of the type and the name of the field.
    /// </summary>
    /// <param name="typeName">The type name of the parent object that has the field that needs to be executed.</param>
    /// <param name="fieldName">The field name of the object that has the field that needs to be executed.</param>
    member _.GetArgs (typeName : string, fieldName : string) =
        let key = getKey typeName fieldName
        if map.ContainsKey (key) then
            snd map.[key]
        else
            Unchecked.defaultof<InputFieldDef[]>

    interface IEnumerable<string * string * ExecuteField> with
        member _.GetEnumerator () =
            let seq =
                map
                |> Seq.map (fun kvp -> fst kvp.Key, snd kvp.Key, fst kvp.Value)
            seq.GetEnumerator ()

    interface IEnumerable with
        member _.GetEnumerator () =
            let seq = map |> Seq.map (fun kvp -> fst kvp.Value)
            upcast seq.GetEnumerator ()

/// Root of GraphQL type system. All type definitions use TypeDef as
/// a common root.
and TypeDef =
    interface

        /// Return .NET CLR type associated with current type definition.
        abstract Type : Type

        /// INTERNAL API: creates a List definition of a current type.
        abstract MakeList : unit -> ListOfDef

        /// INTERNAL API: creates a Nullable definition of a current type.
        abstract MakeNullable : unit -> NullableDef
    end

/// Root of GraphQL type system. Constrained to represent .NET type
/// provided as generic parameter.
and TypeDef<'Val> =
    interface
        inherit TypeDef
    end

/// Representation of all type definitions, that can be uses as inputs.
/// By default only scalars, enums, lists, nullables and input objects
/// are valid input types.
and InputDef =
    interface
        inherit TypeDef
    end

/// Representation of all type definitions, that can be uses as inputs.
/// By default only scalars, enums, lists, nullables and input objects
/// are valid input types. Constrained to represent .NET type provided
/// as generic parameter.
and InputDef<'Val> =
    interface
        inherit InputDef
        inherit TypeDef<'Val>
    end

/// Representation of all type definitions, that can be uses as outputs.
/// By default only scalars, enums, lists, nullables, unions, interfaces
/// and objects are valid output types.
and OutputDef =
    interface
        inherit TypeDef
    end

/// Representation of all type definitions, that can be uses as outputs.
/// By default only scalars, enums, lists, nullables, unions, interfaces
/// and objects are valid input types. Constrained to represent .NET type
/// provided as generic parameter.
and OutputDef<'Val> =
    interface
        inherit OutputDef
        inherit TypeDef<'Val>
    end

/// Representation of type definitions that can be used as both inputs and outputs
/// (for example scalars and enums). This marker is also used by SRTP wrapper dispatch.
and InputOutputDef =
    interface
        inherit InputDef
        inherit OutputDef
    end

/// Representation of all type definitions, that can be used as both inputs and outputs
/// and are constrained to represent the provided .NET type.
and InputOutputDef<'Val> =
    interface
        inherit InputOutputDef
        inherit TypeDef<'Val>
        inherit InputDef<'Val>
        inherit OutputDef<'Val>
    end

/// Representation of leaf type definitions. Leaf types represents leafs
/// of the GraphQL query tree. Each query path must end with a leaf.
/// By default only scalars and enums are valid leaf types.
and LeafDef =
    interface
        inherit TypeDef
    end

/// Representation of composite types. Composites are non-leaf nodes of
/// the GraphQL query tree. Query path cannot end with a composite.
/// Composite type defines list of fields, it consists of. By default
/// only interfaces, unions and objects are valid composite types.
and CompositeDef =
    interface
        inherit TypeDef
    end

/// Representation of abstract types: interfaces and unions. Each abstract
/// type contains a collection of possible object types, which can be resolved
/// from schema.
and AbstractDef =
    interface
        inherit TypeDef
        //NOTE: only abstract types are Interface and Union, which are both composite defs too
        inherit CompositeDef
    end

/// Representation of named types. All named types are registered in
/// a schema. By default only non-named types are nullables and lists.
and NamedDef =
    interface
        inherit TypeDef

        /// Returns a name of the current named type. It must be unique
        /// in scope of the defining schema.
        abstract Name : string
    end

/// A context holding all the information needed for planning an operation.
and PlanningContext = {
    Schema : ISchema
    RootDef : ObjectDef
    Document : Document
    Operation : OperationDefinition
    DocumentId : int
    Metadata : Metadata
}

/// A function type, which upon execution returns true if related field should
/// be included in result set for the query.
and Includer = ImmutableDictionary<string, obj> -> Result<bool, IGQLError list>

/// A node representing part of the current GraphQL query execution plan.
/// It contains info about both document AST fragment of incoming query as well,
/// as field definition and type info of related fields, defined in schema.
and ExecutionInfo = {
    /// Field identifier, which may be either field name or alias. For top level execution plan it will be None.
    Identifier : string
    /// Field definition of corresponding type found in current schema.
    Definition : FieldDef
    /// AST node of the parsed query document.
    Ast : Field
    /// A type of execution plan.
    Kind : ExecutionInfoKind
    /// Logic describing, if correlated field should be included in result set.
    Include : Includer
    /// Composite definition being the parent of the current field, execution plan refers to.
    ParentDef : OutputDef
    /// Type definition marking returned type.
    ReturnDef : OutputDef
    /// Flag determining if flag allows to have nullable output.
    IsNullable : bool
} with

    /// Get a nested info recognized by path provided as parameter. Path may consist of fields names or aliases.
    member this.GetPath (keys : string list) : ExecutionInfo voption =
        // The fields of a deferred fragment belong to the selection of the object containing it
        let rec flattenDeferredFragments (fields : ExecutionInfo list) =
            fields
            |> Seq.collect (fun f ->
                match f.Kind with
                | ResolveDeferredFragment (_, _, _, fragmentFields) -> flattenDeferredFragments fragmentFields
                | _ -> Seq.singleton f)
        let rec path info segments =
            match segments with
            | [] ->
                match info.Kind with
                | ResolveCollection inner -> ValueSome inner
                | _ -> ValueSome info
            | head :: tail ->
                match info.Kind with
                | ResolveDeferred inner -> path inner segments
                | ResolveLive inner -> path inner segments
                | ResolveStreamed (inner, _) -> path inner segments
                | ResolveValue -> ValueNone
                | ResolveCollection inner -> path inner segments
                | SelectFields fields
                | ResolveDeferredFragment (_, _, _, fields) ->
                    fields
                    |> flattenDeferredFragments
                    |> Seq.vtryFind (fun f -> f.Identifier = head)
                    |> ValueOption.bind (fun f -> path f tail)
                | ResolveAbstraction typeMap ->
                    typeMap
                    |> Map.toSeq
                    |> Seq.map snd
                    |> Seq.collect flattenDeferredFragments
                    |> Seq.vtryFind (fun f -> f.Identifier = head)
                    |> ValueOption.bind (fun f -> path f tail)
        path this keys

    override this.ToString () =
        let pad indent (sb : Text.StringBuilder) =
            for i = 0 to indent do
                sb.Append '\t' |> ignore
        let nameAs info =
            match info.Ast.Alias with
            | ValueSome alias -> $"""{info.Ast.Name} as {alias} of {info.ReturnDef}{(if info.IsNullable then "" else "!")}"""
            | ValueNone -> $"""{info.Ast.Name} of {info.ReturnDef}{(if info.IsNullable then "" else "!")}"""
        let rec str indent sb info =
            match info.Kind with
            | ResolveValue ->
                pad indent sb
                sb.Append("ResolveValue: ").AppendLine (nameAs info)
                |> ignore
            | ResolveDeferred inner ->
                pad indent sb
                sb.Append("ResolveDeferred: ").AppendLine (nameAs info)
                |> ignore
                str (indent + 1) sb inner
            | ResolveLive inner ->
                pad indent sb
                sb.Append("ResolveLive: ").AppendLine (nameAs info)
                |> ignore
                str (indent + 1) sb inner
            | ResolveDeferredFragment (label, fragmentId, _, fields) ->
                pad indent sb
                let labelText =
                    match label with
                    | ValueSome label -> $" (label: {label})"
                    | ValueNone -> ""
                sb
                |> _.Append("ResolveDeferredFragment: ")
                |> _.AppendLine($"#{fragmentId}{labelText}")
                |> ignore
                fields |> List.iter (str (indent + 1) sb)
            | ResolveStreamed (inner, mode) ->
                pad indent sb
                sb.Append("ResolveStreamed: ").AppendLine (nameAs info)
                |> ignore
                str (indent + 1) sb inner
            | SelectFields fields ->
                pad indent sb
                sb.Append("SelectFields: ").AppendLine (nameAs info)
                |> ignore
                fields |> List.iter (str (indent + 1) sb)
            | ResolveCollection inner ->
                pad indent sb
                sb.Append("ResolveCollection: ").AppendLine (nameAs info)
                |> ignore
                str (indent + 1) sb inner
            | ResolveAbstraction types ->
                pad indent sb
                sb.Append("ResolveAbstraction: ").AppendLine (nameAs info)
                |> ignore
                types
                |> Map.iter (fun tname fields ->
                    pad (indent + 1) sb
                    sb.Append("Case: ").AppendLine (tname) |> ignore
                    fields |> List.iter (str (indent + 2) sb))

        let sb = Text.StringBuilder ()
        str 0 sb this
        sb.ToString ()

/// Kind of ExecutionInfo, marking a reduction operations, that should be applied to it.
and ExecutionInfoKind =
    /// Reduce scalar or enum to a returned value.
    | ResolveValue
    /// Reduce result set by selecting provided set of fields,
    /// defined inside composite type, current execution info
    /// refers to.
    | SelectFields of fields : ExecutionInfo list
    /// Reduce current field as a collection, applying provided
    /// execution info on each of the collection's element.
    | ResolveCollection of elementPlan : ExecutionInfo
    /// Reduce union or interface types by applying provided set of
    /// field infos depending on what concrete object implementation
    /// will be found.
    | ResolveAbstraction of typeFields : Map<string, ExecutionInfo list>
    /// Reduce result set as a deferred result.
    | ResolveDeferred of ExecutionInfo
    /// Reduce the current field as a stream, applying
    /// the provided execution info on each of the
    /// collection's elements.
    | ResolveStreamed of ExecutionInfo * BufferedStreamOptions
    /// Reduce the current field as a live query.
    | ResolveLive of ExecutionInfo
    /// <summary>
    /// Reduce a fragment deferred with <c>@defer</c>: its fields are delivered later, as one payload of the object
    /// containing them, identified within that object's selection by the id. When the directive's <c>if</c> argument
    /// evaluates to <see langword="false"/> with the variables of the request, the fields are resolved with the object
    /// instead, as if the directive were absent.
    /// </summary>
    | ResolveDeferredFragment of label : string voption * fragmentId : int * enabled : Includer * fields : ExecutionInfo list

/// Buffered stream options. Used to specify how the buffer will behavior in a stream.
and BufferedStreamOptions = {
    /// The maximum time in milliseconds that the buffer will be filled before being sent to the subscriber.
    Interval : int voption
    /// The maximum number of items that will be buffered before being sent to the subscriber.
    PreferredBatchSize : int voption
}

/// <summary>
/// Untyped batching policy of a <see cref="Resolve.TaskSeq"/> field, applied to its items
/// when the field is requested with the <c>@stream</c> directive.
/// </summary>
and [<RequireQualifiedAccess>] StreamBatchingPolicy =
    /// Items are delivered as soon as they are produced, unless the query requests buffering.
    | NoBatching
    /// Items are delivered in batches of the fixed size.
    | FixedBatch of size : int
    /// The batch size is computed from the resolved sequence.
    /// A delegate is used instead of an F# function to keep equality on the containing types.
    | BatchFromSource of getBatchSize : Func<obj, int voption>

/// <summary>
/// Untyped options of a <see cref="Resolve.TaskSeq"/> field, applied when the field is requested with the
/// <c>@stream</c> directive.
/// </summary>
and TaskSeqStreamingOptions = {
    /// Batching policy applied to streamed items.
    Batching : StreamBatchingPolicy
    /// Maximum number of items resolved, and pulled from the sequence, at the same time.
    MaxConcurrency : int
}

/// Wrapper for a resolve method defined by the user or generated by a runtime.
and Resolve =
    /// Resolve function hasn't been defined. Valid only for interface fields.
    | Undefined

    /// Resolve field value in synchronous way.
    /// input defines .NET type of the provided object
    /// output defines .NET type of the returned value
    /// expr is untyped version of Expr<ResolveFieldContext->'Input->'Output>
    | Sync of input : Type * output : Type * expr : Expr

    /// Resolve field value as part of Async computation.
    /// input defines .NET type of the provided object
    /// output defines .NET type of the returned value
    /// expr is untyped version of Expr<ResolveFieldContext->'Input->Async<'Output>>
    | Async of input : Type * output : Type * expr : Expr

    /// Resolves the filter function of a subscription.
    /// root defines the .NET type of the root object
    /// input defines the .NET type of the value being subscribed to
    /// expr is the untyped version of Expr<ResolveFieldContext -> 'Root -> 'Input -> bool>
    | Filter of root : Type * input : Type * output : Type * expr : Expr

    /// Resolves the filter function of a subscription that has asyncronous fields.
    /// root defines the .NET type of the root object
    /// input defines the .NET type of the value being subscribed to
    /// expr is the untyped version of Expr<ResolveFieldContext -> 'Root -> 'Input -> bool>
    | AsyncFilter of root : Type * input : Type * output : Type * expr : Expr

    | ResolveExpr of expr : Expr

    /// Resolve field value as an asynchronous sequence of items.
    /// input defines .NET type of the provided object
    /// output defines .NET type of the sequence items
    /// expr is untyped version of Expr<ResolveFieldContext->'Input->IAsyncEnumerable<'Output>>
    /// or Expr<ResolveFieldContext->'Input->IAsyncEnumerable<'Output> option>
    /// or Expr<ResolveFieldContext->'Input->IAsyncEnumerable<'Output> voption>
    /// streaming defines how items are grouped and how many are resolved concurrently when the field is streamed
    | TaskSeq of input : Type * output : Type * expr : Expr * streaming : TaskSeqStreamingOptions


    /// Returns an expression defining resolver function.
    member x.Expr =
        match x with
        | Sync (_, _, e) -> e
        | Async (_, _, e) -> e
        | ResolveExpr (e) -> e
        | TaskSeq (_, _, e, _) -> e
        | Undefined -> failwith "Resolve function was not defined"
        | x -> failwith <| sprintf "Unexpected resolve function %A" x

/// Execution strategy for provided queries. Defines if object fields should
/// be resolved either sequentially one-by-one or in parallel.
and ExecutionStrategy =
    /// Object fields will be resolved one-by-one. This is default option
    /// for mutations.
    | Sequential
    /// Object fields will be reslved in parallel. It's only valid for
    /// read-only operations like queries. It's not valid for mutations.
    | Parallel

/// Type representing a variable definition inside GraphQL query.
and VarDef = {
    /// Variable name without prefixed '$'.
    Name : string
    /// Type definition in corresponding GraphQL schema.
    TypeDef : InputDef
    /// Optional default value.
    DefaultValue : InputValue option
}


/// The context used to hold all the information for a schema compiling proccess.
and SchemaCompileContext = {
    /// The schema that the executor compiles. Its type map is the one of this context.
    Schema : ISchema
    /// The types of the schema. They belong to the executor that is created: a type that a middleware adds or overwrites is not
    /// seen by the other executors of the schema.
    TypeMap : TypeMap
    FieldExecuteMap : FieldExecuteMap
    GetInputContext : InputExecutionContextProvider
}

/// A planning of an execution phase.
/// It is used by the execution process to execute an operation.
and ExecutionPlan = {
    /// The hash code of the document that the plan was made for. Different documents can share one, so it identifies
    /// neither a document nor its execution plan.
    DocumentId : int
    /// AST definition of current operation.
    Operation : OperationDefinition
    /// Definition of the root type (either query or mutation) used by the
    /// current operation.
    RootDef : ObjectDef
    /// Execution strategy applied on the underlying object's fields.
    Strategy : ExecutionStrategy
    /// List of fields of top level query/mutation object to be resolved.
    Fields : ExecutionInfo list
    /// List of variables defined within executed query.
    Variables : VarDef list
    /// A dictionary of metadata associated with custom operations on the planning of this plan.
    Metadata : Metadata
    /// The number of fields that planning the operation was allowed to put into selection sets. Executing the operation may
    /// put fields into them again, when it applies the variables of a request to the plan, and is allowed as many.
    MaxPlannedFields : int
} with

    member x.Item
        with get (id) = x.Fields |> List.find (fun f -> f.Identifier = id)


/// Execution context of the current GraphQL operation. It contains a full
/// knowledge about which fields will be accessed, what types are associated
/// with them and what variable values have been set by incoming query.
and ExecutionContext = {
    /// GraphQL schema definition.
    Schema : ISchema
    /// Boxed value of the top level type, root query/mutation.
    RootValue : obj
    /// <summary>
    /// Execution plan describing, what fields are going to be resolved. The variables of the request are applied to it: it
    /// holds neither the selections that <c>@skip</c> or <c>@include</c> excludes nor the deferred fragments that the variables
    /// disable, whose fields stand among those of their object. The conditions that a middleware puts into the plan are applied
    /// before the plan is executed.
    /// </summary>
    ExecutionPlan : ExecutionPlan
    ///Get input execution context
    GetInputContext : InputExecutionContextProvider
    /// Collection of variables provided to execute a current operation.
    Variables : ImmutableDictionary<string, obj>
    /// Collection of errors that occurred while executing a current operation.
    Errors : ConcurrentDictionary<ResolveFieldContext, ConcurrentBag<IGQLError>>
    /// A map of all fields of the query and their respective execution operations.
    FieldExecuteMap : FieldExecuteMap
    /// A simple dictionary to hold metadata that can be used by execution customizations.
    Metadata : Metadata
} with

    /// Remembers an error, so it can be included in the final response.
    member this.AddError (fieldContext, error : IGQLError) : unit =
        this.Errors.AddOrUpdate(
            fieldContext,
            addValueFactory = (fun _ -> ConcurrentBag (Seq.singleton error)),
            updateValueFactory = (fun _ bag -> bag.Add error; bag)
        )
        |> ignore

/// An execution context for the particular field, applied as the first
/// parameter for target resolve function.
and ResolveFieldContext = {
    /// Fragment of the overall execution plan related to current field.
    ExecutionInfo : ExecutionInfo
    /// Current operation execution context.
    Context : ExecutionContext
    /// GraphQL type definition for the returned value.
    ReturnType : TypeDef
    /// GraphQL type definition for a parent object, current value needs
    /// to be resolved from.
    ParentType : ObjectDef
    /// Current GraphQL schema.
    Schema : ISchema
    /// Untyped map of all argument values used for as current field's
    /// parametrized inputs.
    Args : Map<string, obj>
    /// Variables provided by the operation caller.
    Variables : ImmutableDictionary<string, obj>
    /// Field path
    Path : FieldPath
} with

    /// Remembers an error, so it can be included in the final response.
    member this.AddError (error : IGQLError) =
        this.Context.AddError (this, error)

    /// Remembers an error, so it can be included in the final response.
    member this.AddError (errorMessage : string) =
        this.Context.AddError (this, { new IGQLError with member _.Message = errorMessage } )

    /// <summary>
    /// Tries to find an argument by provided name.
    /// </summary>
    /// <remarks>
    /// An argument that the query gives <see langword="null"/> has an entry among <see cref="ResolveFieldContext.Args"/>, which
    /// holds the <see langword="null"/>, but there is no value to find: the result is <see cref="ValueNone"/> for it, as for an
    /// argument that is not there. The entry tells them apart.
    /// </remarks>
    member this.TryArg (name : string) : 't voption =
        match Map.tryFind name this.Args with
        | Some null -> ValueNone
        | Some o -> ValueSome (o :?> 't) // TODO: Use Convert.ChangeType
        | None -> ValueNone

/// Function type for the compiled field executor.
and ExecuteField = ResolveFieldContext -> obj -> AsyncVal<obj>

/// Untyped representation of the GraphQL field definition.
/// Can be used only withing object and interface definitions.
and FieldDef =
    interface
        /// Name of the field.
        abstract Name : string
        /// Optional field description.
        abstract Description : string voption
        /// Optional field deprecation warning.
        abstract DeprecationReason : string voption
        /// Field's GraphQL type definition.
        abstract TypeDef : OutputDef
        /// Field's arguments list.
        abstract Args : InputFieldDef[]
        /// Field's metadata.
        abstract Metadata : Metadata
        /// Field resolution function.
        abstract Resolve : Resolve
        // INTERNAL API: Compiled field executor. To be set only by the runtime.
        inherit IEquatable<FieldDef>
    end

/// A paritally typed representation of the GraphQL field definition.
/// Contains type parameter describing .NET type used as it's container.
/// Can be used only withing object and interface definitions.
and FieldDef<'Val> =
    interface
        inherit FieldDef
    end

and FieldDef<'Val, 'Res> =
    interface
        inherit FieldDef<'Val>
    end

and [<CustomEquality; NoComparison>] internal FieldDefinition<'Val, 'Res> =
    { /// Name of the field.
      Name : string
      /// Optional field description.
      Description : string voption
      /// Field's GraphQL type definition.
      TypeDef : OutputDef<'Res>
      /// Field resolution function.
      Resolve : Resolve
      /// Field's arguments list.
      Args : InputFieldDef []
      /// Optional field deprecation warning.
      DeprecationReason : string voption
      /// Field metadata definition.
      Metadata : Metadata }

    interface FieldDef with
        member x.Name = x.Name
        member x.Description = x.Description
        member x.DeprecationReason = x.DeprecationReason
        member x.TypeDef = x.TypeDef :> OutputDef
        member x.Args = x.Args
        member x.Resolve = x.Resolve
        member x.Metadata = x.Metadata

    interface FieldDef<'Val, 'Res>

    interface IEquatable<FieldDef> with
        member x.Equals f =
            x.Name = f.Name
            && x.TypeDef :> OutputDef = f.TypeDef
            && x.Args = f.Args

    override x.Equals y =
        match y with
        | :? FieldDef as f -> (x :> IEquatable<FieldDef>).Equals (f)
        | _ -> false

    override x.GetHashCode () =
        let mutable hash = x.Name.GetHashCode ()
        hash <- (hash * 397) ^^^ (x.TypeDef.GetHashCode ())
        hash <- (hash * 397) ^^^ (x.Args.GetHashCode ())
        hash

    override x.ToString () =
        if not (Array.isEmpty x.Args) then
            x.Name
            + "("
            + String.Join (", ", x.Args)
            + "): "
            + x.TypeDef.ToString ()
        else
            x.Name + ": " + x.TypeDef.ToString ()

and InputParameterValue =
    | InlineConstant of InputValue
    | Variable of JsonElement

/// An untyped representation of GraphQL scalar type.
and ScalarDef =
    interface
        /// Name of the scalar type.
        abstract Name : string
        /// Optional scalar type description.
        abstract Description : string voption
        /// A function used to retrieve a .NET object from provided GraphQL query or JsonElement variable.
        abstract CoerceInput : InputParameterValue -> Result<obj, IGQLError list>
        /// A function used to serialize a .NET object and coerce its value to JSON compatible if needed.
        abstract CoerceOutput : obj -> obj option
        /// <summary>
        /// The kinds of literals that <see cref="CoerceInput"/> can accept. The validation rejects a document that gives a
        /// literal of another kind as a value of the scalar.
        /// </summary>
        abstract AcceptedLiterals : InputLiteralKinds
        inherit TypeDef
        inherit NamedDef
        inherit InputOutputDef
        inherit LeafDef
    end

/// Concrete representation of the scalar types wrapped into a value object.
and [<CustomEquality; NoComparison>] ScalarDefinition<'Primitive, 'Val> = {
    /// Name of the scalar type.
    Name : string
    /// Optional type description.
    Description : string voption
    /// A function used to retrieve a .NET object from provided GraphQL query or JsonElement variable.
    CoerceInput : InputParameterValue -> Result<'Val, IGQLError list>
    /// A function used to set a surrogate representation to be
    /// returned as a query result.
    CoerceOutput : objnull -> 'Primitive option
    /// <summary>
    /// The kinds of literals that <see cref="CoerceInput"/> can accept. The validation rejects a document that gives a
    /// literal of another kind as a value of the scalar.
    /// </summary>
    AcceptedLiterals : InputLiteralKinds
} with

    interface TypeDef with
        member _.Type = typeof<'Val>

        member x.MakeNullable () =
            let nullable : NullableDefinition<_> = { OfType = x }
            upcast nullable

        member x.MakeList () =
            let list : ListOfDefinition<_, _> = { OfType = x }
            upcast list

    interface InputDef
    interface OutputDef
    interface InputOutputDef

    interface ScalarDef with
        member x.Name = x.Name
        member x.Description = x.Description
        member x.CoerceInput input = x.CoerceInput input |> Result.map box
        member x.CoerceOutput value = (x.CoerceOutput value) |> Option.map box
        member x.AcceptedLiterals = x.AcceptedLiterals

    interface InputDef<'Val>
    interface OutputDef<'Val>
    interface InputOutputDef<'Val>
    interface LeafDef

    interface NamedDef with
        member x.Name = x.Name

    override x.Equals y =
        match y with
        | :? ScalarDefinition<'Primitive, 'Val> as s -> x.Name = s.Name
        | _ -> false

    override x.GetHashCode () = x.Name.GetHashCode ()
    override x.ToString () = x.Name + "!"

and ScalarDefinition<'Val> = ScalarDefinition<'Val, 'Val>

and FileDef =
    interface
        /// Name of the file type.
        abstract Name : string
        /// Optional scalar type description.
        abstract Description : string voption
        /// A function used to retrieve a .NET object from provided GraphQL query or JsonElement variable.
        abstract Coerce : IInputExecutionContext -> InputParameterValue -> Result<obj, string>
        inherit TypeDef
        inherit NamedDef
        inherit InputDef
    end

/// A GraphQL representation for a single value of the enum type.
/// Enum value return value is always represented as string.
and EnumVal =
    interface
        /// Identifier of the enum value.
        abstract Name : string
        /// Optional enum value description.
        abstract Description : string voption
        /// Value to be stringified as a result to the user.
        abstract Value : obj
        /// Optional description of the deprecation reason.
        abstract DeprecationReason : string voption
    end

/// A GraphQL representation of a single case of the enum type.
/// Enum value return value is always represented as string.
and EnumValue<'Val> = {
    /// Identifier of the enum value.
    Name : string
    /// Value to be stringified as a result to the user.
    Value : 'Val
    /// Optional enum value description.
    Description : string voption
    /// Optional description of the deprecation reason.
    DeprecationReason : string voption
} with

    interface EnumVal with
        member x.Name = x.Name
        member x.Description = x.Description
        member x.DeprecationReason = x.DeprecationReason
        member x.Value = upcast x.Value

    override x.ToString () = x.Name

/// A GraphQL representation of the enum type. Enums are leaf types.
/// They have a well-defined set of all possible cases that
/// can be returned to caller.
and EnumDef =
    interface
        /// Enum type name.
        abstract Name : string
        /// Optional enum type description.
        abstract Description : string voption
        /// List of available enum cases.
        abstract Options : EnumVal[]
        inherit TypeDef
        inherit InputOutputDef
        inherit LeafDef
        inherit NamedDef
    end

/// A GraphQL representation of the enum type. Enums are leaf types.
/// They have a well-defined set of all possible cases that
/// can be returned to caller.
and EnumDef<'Val> =
    interface
        /// List of available enum cases (typed).
        abstract Options : EnumValue<'Val>[]
        inherit EnumDef
        inherit TypeDef<'Val>
        inherit InputOutputDef<'Val>
    end

and internal EnumDefinition<'Val> = {
    /// Enum type name.
    Name : string
    /// Optional enum type description.
    Description : string voption
    /// List of available enum cases.
    Options : EnumValue<'Val>[]
} with

    interface InputDef
    interface OutputDef
    interface InputOutputDef

    interface TypeDef with
        member _.Type = typeof<'Val>

        member x.MakeNullable () =
            let nullable : NullableDefinition<_> = { OfType = x }
            upcast nullable

        member x.MakeList () =
            let list : ListOfDefinition<_, _> = { OfType = x }
            upcast list

    interface EnumDef<'Val> with
        member x.Options = x.Options

    interface EnumDef with
        member x.Name = x.Name
        member x.Description = x.Description
        member x.Options = x.Options |> Seq.ofArray |> Seq.cast<EnumVal> |> Seq.toArray

    interface NamedDef with
        member x.Name = x.Name

    override x.ToString () = x.Name + "!"

/// GraphQL type definition for objects. Objects are composite output
/// types with set of fields. They can implement GraphQL interfaces
/// and be cases of the GraphQL unions.
and ObjectDef =
    interface
        /// Name of the object type definition.
        abstract Name : string
        /// Optional object definition description.
        abstract Description : string voption
        /// Collection of fields defined by the current object.
        abstract Fields : Map<string, FieldDef>
        /// Collection of interfaces implemented by the current object.
        abstract Implements : InterfaceDef[]
        /// Optional function used to recognize of provided
        /// .NET object is valid for this GraphQL object definition.
        abstract IsTypeOf : (obj -> bool) voption
        inherit TypeDef
        inherit NamedDef
        inherit OutputDef
        inherit CompositeDef
    end

/// GraphQL type definition for objects. Objects are composite output
/// types with set of fields. They can implement GraphQL interfaces
/// and be cases of the GraphQL unions.
and ObjectDef<'Val> =
    interface
        /// Collection of fields defined by the current object.
        abstract Fields : Map<string, FieldDef<'Val>>
        inherit ObjectDef
        inherit TypeDef<'Val>
        inherit OutputDef<'Val>
    end

and [<CustomEquality; NoComparison>] internal ObjectDefinition<'Val> = {
    /// Name of the object type definition.
    Name : string
    /// Optional object definition description.
    Description : string voption
    /// Lazy resolver for the object fields. It must be lazy in
    /// order to allow self-recursive type references.
    FieldsFn : Lazy<Map<string, FieldDef<'Val>>>
    /// The same fields for the code that does not know the type of the object, such as planning, which looks every
    /// selected field up in them. The map is converted once, as a conversion makes a new map with all the fields.
    UntypedFields : Lazy<Map<string, FieldDef>>
    /// Collection of interfaces implemented by the current object.
    Implements : InterfaceDef[]
    /// Optional function used to recognize of provided
    /// .NET object is valid for this GraphQL object definition.
    IsTypeOf : (obj -> bool) voption
} with

    interface TypeDef with
        member _.Type = typeof<'Val>

        member x.MakeNullable () =
            let nullable : NullableDefinition<_> = { OfType = x }
            upcast nullable

        member x.MakeList () =
            let list : ListOfDefinition<_, _> = { OfType = x }
            upcast list

    interface OutputDef

    interface ObjectDef with
        member x.Name = x.Name
        member x.Description = x.Description
        member x.Fields = x.UntypedFields.Force ()
        member x.Implements = x.Implements
        member x.IsTypeOf = x.IsTypeOf

    interface ObjectDef<'Val> with
        member x.Fields = x.FieldsFn.Force ()

    interface NamedDef with
        member x.Name = x.Name

    override x.Equals y =
        match y with
        // Any other implementation as well, such as a type whose fields a middleware has changed
        | :? ObjectDef<'Val> as f -> f.Name = x.Name
        | _ -> false

    override x.GetHashCode () =
        let mutable hash = x.Name.GetHashCode ()
        hash

    override x.ToString () = x.Name + "!"

/// A GraphQL interface type definition. Interfaces are composite
/// output types, that can be implemented by GraphQL objects.
and InterfaceDef =
    interface
        /// Name of the interface type definition.
        abstract Name : string
        /// Optional interface description.
        abstract Description : string voption
        /// List of fields to be defined by implementing object
        /// definition in order to satisfy current interface.
        abstract Fields : FieldDef[]
        /// Optional funciton used to determine, which object
        /// definition is a concrete implementation of the current
        /// interface for provided .NET object.
        abstract ResolveType : (obj -> ObjectDef) voption
        inherit TypeDef
        inherit OutputDef
        inherit CompositeDef
        inherit AbstractDef
        inherit NamedDef
    end

/// A GraphQL interface type definition. Interfaces are composite
/// output types, that can be implemented by GraphQL objects.
and InterfaceDef<'Val> =
    interface
        /// List of fields to be defined by implementing object
        /// definition in order to satisfy current interface.
        abstract Fields : FieldDef<'Val>[]
        inherit TypeDef<'Val>
        inherit OutputDef<'Val>
        inherit InterfaceDef
    end

and [<CustomEquality; NoComparison>] internal InterfaceDefinition<'Val> = {
    /// Name of the interface type definition.
    Name : string
    /// Optional interface description.
    Description : string voption
    /// Lazy definition of fields to be defined by implementing
    /// object definition in order to satisfy current interface.
    /// Must be lazy in order to allow self-referencing types.
    FieldsFn : unit -> FieldDef<'Val>[]
    /// Optional funciton used to determine, which object
    /// definition is a concrete implementation of the current
    /// interface for provided .NET object.
    ResolveType : (obj -> ObjectDef) voption
} with

    interface TypeDef with
        member _.Type = typeof<'Val>

        member x.MakeNullable () =
            let nullable : NullableDefinition<_> = { OfType = x }
            upcast nullable

        member x.MakeList () =
            let list : ListOfDefinition<_, _> = { OfType = x }
            upcast list

    interface OutputDef

    interface InterfaceDef with
        member x.Name = x.Name
        member x.Description = x.Description
        member x.Fields = x.FieldsFn () |> Array.map (fun fdef -> upcast fdef)
        member x.ResolveType = x.ResolveType

    interface InterfaceDef<'Val> with
        member x.Fields = x.FieldsFn ()

    interface NamedDef with
        member x.Name = x.Name

    override x.Equals y =
        match y with
        | :? InterfaceDefinition<'Val> as f -> x.Name = f.Name
        | _ -> false

    override x.GetHashCode () =
        let mutable hash = x.Name.GetHashCode ()
        hash

    override x.ToString () = x.Name + "!"

/// A GraphQL union definition. Unions are composite output types,
/// that can return one of the defined case objects as outputs.
and UnionDef =
    interface
        /// Name of the union type definition.
        abstract Name : string
        /// Optiona union type description.
        abstract Description : string voption
        /// Collection of object cases represented by this union.
        abstract Options : ObjectDef[]
        /// Optional funciton used to determine, which object
        /// definition is a concrete implementation of the current
        /// union for provided .NET object.
        abstract ResolveType : (obj -> ObjectDef) voption
        /// Helper function which provides ability to retrieve
        /// specific values, that are wrapped in F# discriminated unions.
        abstract ResolveValue : obj -> obj
        inherit TypeDef
        inherit OutputDef
        inherit CompositeDef
        inherit AbstractDef
        inherit NamedDef
    end

/// A GraphQL union definition. Unions are composite output types,
/// that can return one of the defined case objects as outputs.
and UnionDef<'In> =
    interface
        /// Optional funciton used to determine, which object
        /// definition is a concrete implementation of the current
        /// union for provided .NET object.
        abstract ResolveType : ('In -> ObjectDef) voption
        /// Helper function which provides ability to retrieve
        /// specific values, that are wrapped in F# discriminated unions.
        abstract ResolveValue : 'In -> obj
        inherit UnionDef
        inherit TypeDef<'In>
        inherit OutputDef<'In>
    end

/// 3.1.4 Unions
and [<CustomEquality; NoComparison>] internal UnionDefinition<'In, 'Out> = {
    /// Name of the union type definition.
    Name : string
    /// Optiona union type description.
    Description : string voption
    /// Collection of object cases represented by this union.
    Options : ObjectDef[]
    /// Optional funciton used to determine, which object
    /// definition is a concrete implementation of the current
    /// union for provided .NET object.
    ResolveType : ('In -> ObjectDef) voption
    /// Helper function which provides ability to retrieve
    /// specific values, that are wrapped in F# discriminated unions.
    ResolveValue : 'In -> 'Out
} with

    interface TypeDef with
        member _.Type = typeof<'Out>

        member x.MakeNullable () =
            let nullable : NullableDefinition<_> = { OfType = x }
            upcast nullable

        member x.MakeList () =
            let list : ListOfDefinition<_, _> = { OfType = x }
            upcast list

    interface OutputDef

    interface UnionDef with
        member x.Name = x.Name
        member x.Description = x.Description
        member x.Options = x.Options
        member x.ResolveType =
            x.ResolveType
            |> ValueOption.map (fun fn -> (fun value -> fn (value :?> 'In)))
        member x.ResolveValue value = upcast x.ResolveValue (value :?> 'In)

    interface UnionDef<'In> with
        member x.ResolveType = x.ResolveType
        member x.ResolveValue value = upcast x.ResolveValue value

    interface NamedDef with
        member x.Name = x.Name

    override x.Equals y =
        match y with
        | :? UnionDefinition<'In, 'Out> as f -> x.Name = f.Name
        | _ -> false

    override x.GetHashCode () =
        let mutable hash = x.Name.GetHashCode ()
        hash <- (hash * 397) ^^^ (x.Options.GetHashCode ())
        hash

    override x.ToString () = x.Name + "!"

/// GraphQL type definition for collection types. Lists are both
/// valid input and output types.
and ListOfDef =
    interface
        /// GraphQL type definition of the container element type.
        abstract OfType : TypeDef
        inherit InputDef
        inherit OutputDef
    end

/// GraphQL type definition for collection types. Lists are both
/// valid input and output types.
and ListOfDef<'Val, 'Seq when 'Seq :> 'Val seq> =
    interface
        /// GraphQL type definition of the container element type.
        abstract OfType : TypeDef<'Val>
        inherit TypeDef<'Seq>
        inherit InputOutputDef<'Seq>
        inherit ListOfDef
    end

and internal ListOfDefinition<'Val, 'Seq when 'Seq :> 'Val seq> = {
    OfType : TypeDef<'Val>
} with

    interface InputDef

    interface TypeDef with
        member _.Type = typeof<'Seq>
        member x.MakeNullable () =
            let nullable : NullableDefinition<_> = { OfType = x }
            upcast nullable

        member x.MakeList () =
            let list : ListOfDefinition<_, _> = { OfType = x }
            upcast list

    interface OutputDef

    interface ListOfDef with
        member x.OfType = upcast x.OfType

    interface ListOfDef<'Val, 'Seq> with
        member x.OfType = x.OfType

    override x.ToString () = "[" + x.OfType.ToString () + "]!"

/// GraphQL type definition for nullable/optional types.
/// By default all GraphQL types in this library are considered
/// to be NonNull. This definition applies reversed mechanics,
/// allowing them to take null as a valid value.
and NullableDef =
    interface
        /// GraphQL type definition of the nested type.
        abstract OfType : TypeDef
        inherit InputDef
        inherit OutputDef
    end

/// GraphQL type definition for nullable/optional types.
/// By default all GraphQL types in this library are considered
/// to be NonNull. This definition applies reversed mechanics,
/// allowing them to take null as a valid value.
and NullableDef<'Val> =
    interface
        /// GraphQL type definition of the nested type.
        abstract OfType : TypeDef<'Val>
        inherit InputOutputDef<'Val option>
        inherit NullableDef
    end

and internal NullableDefinition<'Val> = {
    OfType : TypeDef<'Val>
} with

    interface InputDef

    interface TypeDef with
        member _.Type = typeof<'Val option>
        member x.MakeNullable () = upcast x
        member x.MakeList () =
            let list : ListOfDefinition<_, _> = { OfType = x }
            upcast list

    interface OutputDef

    interface NullableDef with
        member x.OfType = upcast x.OfType

    interface NullableDef<'Val> with
        member x.OfType = x.OfType

    override x.ToString () =
        match x.OfType with
        | :? NamedDef as named -> named.Name
        | :? ListOfDef as list -> "[" + list.OfType.ToString () + "]"
        | other -> other.ToString ()

/// GraphQL type definition for nullable/optional types.
/// By default all GraphQL types in this library are considered
/// to be NonNull. This definition applies reversed mechanics,
/// allowing them to take null as a valid value.
and StructNullableDef<'Val> =
    interface
        /// GraphQL type definition of the nested type.
        abstract OfType : TypeDef<'Val>
        inherit InputOutputDef<'Val voption>
        inherit NullableDef
    end

and internal StructNullableDefinition<'Val> = {
    OfType : TypeDef<'Val>
} with

    interface InputDef

    interface TypeDef with
        member _.Type = typeof<'Val voption>
        member x.MakeNullable () = upcast x
        member x.MakeList () =
            let list : ListOfDefinition<_, _> = { OfType = x }
            upcast list

    interface OutputDef

    interface NullableDef with
        member x.OfType = upcast x.OfType

    interface StructNullableDef<'Val> with
        member x.OfType = x.OfType

    override x.ToString () =
        match x.OfType with
        | :? NamedDef as named -> named.Name
        | :? ListOfDef as list -> "[" + list.OfType.ToString () + "]"
        | other -> other.ToString ()

/// GraphQL tye definition for input objects. They are different
/// from object types (which can be used only as outputs).
and InputObjectDef =
    interface
        /// Name of the input object.
        abstract Name : string
        /// Optional input object description.
        abstract Description : string voption
        /// Collection of input object fields.
        abstract Fields : InputFieldDef[]
        /// Validates if input object has a a valid combination of filed values.
        abstract Validator : GQLValidator<obj>
        /// INTERNAL API: input execution function -
        /// compiled by the runtime.
        abstract ExecuteInput : ExecuteInput with get, set
        inherit NamedDef
        inherit InputDef
    end

/// GraphQL tye definition for input objects. They are different
/// from object types (which can be used only as outputs).
and InputObjectDefinition<'Val> = {
    /// Name of the input object.
    Name : string
    /// Optional input object description.
    Description : string voption
    /// Lazy resolver for the input object fields. It must be lazy in
    /// order to allow self-recursive type references.
    Fields : Lazy<InputFieldDef[]>
    /// Validates if input object has a a valid combination of filed values.
    Validator : GQLValidator<'Val>
    /// INTERNAL API: input execution function -
    /// compiled by the runtime.
    mutable ExecuteInput : ExecuteInput
} with

    interface InputDef

    interface InputObjectDef with
        member x.Name = x.Name
        member x.Description = x.Description
        member x.Fields = x.Fields.Force ()
        member x.Validator = unbox >> x.Validator
        member x.ExecuteInput
            with get () = x.ExecuteInput
            and set v = x.ExecuteInput <- v

    interface TypeDef<'Val>
    interface InputDef<'Val>

    interface NamedDef with
        member x.Name = x.Name

    interface TypeDef with
        member _.Type = typeof<'Val>

        member x.MakeNullable () =
            let nullable : NullableDefinition<_> = { OfType = x }
            upcast nullable

        member x.MakeList () =
            let list : ListOfDefinition<_, _> = { OfType = x }
            upcast list

    override x.ToString () = x.Name + "!"

/// Function type used for resolving input object field values.
and ExecuteInput = InputExecutionContextProvider -> InputValue -> Variables -> Result<obj, IGQLError list>

/// GraphQL field input definition. Can be used as fields for
/// input objects or as arguments for any ordinary field definition.
and InputFieldDef =
    interface
        /// Name of the input field / argument.
        abstract Name : string
        /// Optional input field / argument description.
        abstract Description : string voption
        /// Not applied to input object if field is missing but does not allow null.
        abstract IsSkippable : bool
        /// GraphQL type definition of the input type.
        abstract TypeDef : InputDef
        /// Optional default input value - used when no input was provided.
        abstract DefaultValue : obj voption
        /// INTERNAL API: input execution function -
        /// compiled by the runtime.
        abstract ExecuteInput : ExecuteInput with get, set

        inherit IEquatable<InputFieldDef>
    end

/// INTERNAL API: 3.1.2.1 Object Field Arguments
and [<CustomEquality; NoComparison>] InputFieldDefinition<'In> = {
    /// Name of the input field / argument.
    Name : string
    /// Optional input field / argument description.
    Description : string voption
    /// Not applied to input object if field is missing but does not allow null.
    IsSkippable : bool
    /// GraphQL type definition of the input type.
    TypeDef : InputDef<'In>
    /// Optional default input value - used when no input was provided.
    DefaultValue : 'In voption
    /// INTERNAL API: input execution function -
    /// compiled by the runtime.
    mutable ExecuteInput : ExecuteInput
} with

    interface InputFieldDef with
        member x.Name = x.Name
        member x.Description = x.Description
        member x.IsSkippable = x.IsSkippable
        member x.TypeDef = upcast x.TypeDef
        member x.DefaultValue = x.DefaultValue |> ValueOption.map (fun x -> upcast x)

        member x.ExecuteInput
            with get () = x.ExecuteInput
            and set v = x.ExecuteInput <- v

    interface IEquatable<InputFieldDef> with
        member x.Equals f = x.Name = f.Name && x.TypeDef :> InputDef = f.TypeDef

    override x.Equals y =
        match y with
        | :? InputFieldDef as f -> (x :> IEquatable<InputFieldDef>).Equals (f)
        | _ -> false

    override x.GetHashCode () =
        let mutable hash = x.Name.GetHashCode ()
        hash <- (hash * 397) ^^^ (x.TypeDef.GetHashCode ())
        hash

    override x.ToString () = x.Name + ": " + x.TypeDef.ToString ()

and internal InputCustomDef =
    interface
        /// Name of the input field / argument.
        abstract Name : string
        /// Optional input field / argument description.
        abstract Description : string voption
        /// A function used to retrieve a .NET object from provided GraphQL query or JsonElement variable.
        abstract CoerceInput : InputExecutionContextProvider -> InputParameterValue -> Variables -> Result<obj, IGQLError list>
        /// <summary>The kinds of literals that <see cref="CoerceInput"/> can accept.</summary>
        abstract AcceptedLiterals : InputLiteralKinds
        inherit TypeDef
        inherit NamedDef
        inherit InputDef
        inherit LeafDef
    end

and InputCustomDefinition<'Val> = internal {
    Name : string
    Description : string voption
    CoerceInput : InputExecutionContextProvider -> InputParameterValue -> Variables -> Result<'Val, IGQLError list>
    AcceptedLiterals : InputLiteralKinds
} with
    interface TypeDef with
        member _.Type = typeof<'Val>

        member x.MakeNullable () =
            let nullable : NullableDefinition<_> = { OfType = x }
            upcast nullable

        member x.MakeList () =
            let list : ListOfDefinition<_, _> = { OfType = x }
            upcast list

    interface InputDef
    interface InputDef<'Val>
    interface LeafDef

    interface InputCustomDef with
        member x.Name = x.Name
        member x.Description = x.Description
        member x.CoerceInput input variables context = x.CoerceInput input variables context |> Result.map box
        member x.AcceptedLiterals = x.AcceptedLiterals

    interface NamedDef with
        member x.Name = x.Name

    override x.Equals y =
        match y with
        | :? InputCustomDefinition<'Val> as f -> x.Name = f.Name
        | _ -> false

    override x.GetHashCode () = x.Name.GetHashCode ()
    override x.ToString () = x.Name + "!"

and Tag = System.IComparable

and TagsResolver = ResolveFieldContext -> Tag seq

and SubscriptionFieldDef =
    interface
        abstract OutputTypeDef : OutputDef
        abstract TagsResolver : TagsResolver
        inherit FieldDef
    end

and SubscriptionFieldDef<'Val> =
    interface
        inherit SubscriptionFieldDef
        inherit FieldDef<'Val>
    end

and SubscriptionFieldDef<'Root, 'Input, 'Output> =
    interface
        inherit SubscriptionFieldDef<'Root>
    end

and [<CustomEquality; NoComparison>] SubscriptionFieldDefinition<'Root, 'Input, 'Output> = {
    Name : string
    Description : string voption
    DeprecationReason : string voption
    // The type of the value that the subscription consumes, used to make sure that our filter function is properly typed
    OutputTypeDef : OutputDef<'Output>
    // The type of the root value, we need to thread this into our filter function
    RootTypeDef : OutputDef<'Root>
    Filter : Resolve
    Args : InputFieldDef[]
    Metadata : Metadata
    TagsResolver : TagsResolver
} with

    interface FieldDef with
        member x.Name = x.Name
        member x.Description = x.Description
        member x.DeprecationReason = x.DeprecationReason
        member x.TypeDef = x.RootTypeDef :> OutputDef
        member x.Resolve = x.Filter
        member x.Args = x.Args
        member x.Metadata = x.Metadata
    interface SubscriptionFieldDef with
        member x.OutputTypeDef = x.OutputTypeDef :> OutputDef
        member x.TagsResolver = x.TagsResolver
    interface FieldDef<'Root, 'Output>
        member x.TypeDef = x.RootTypeDef
    interface SubscriptionFieldDef<'Root, 'Input, 'Output>
    interface IEquatable<FieldDef> with
        member x.Equals f =
            x.Name = f.Name
            && x.TypeDef :> OutputDef = f.TypeDef
            && x.Args = f.Args
            && f :? SubscriptionFieldDef<'Root>
    override x.Equals y =
        match y with
        | :? SubscriptionFieldDef as f -> (x :> IEquatable<FieldDef>).Equals (f)
        | _ -> false

    override x.GetHashCode () =
        let mutable hash = x.Name.GetHashCode ()
        hash <- (hash * 397) ^^^ (x.TypeDef.GetHashCode ())
        hash <- (hash * 397) ^^^ (x.Args.GetHashCode ())
        hash

    override x.ToString () =
        if not (Array.isEmpty x.Args) then
            x.Name
            + "("
            + String.Join (", ", x.Args)
            + "): "
            + x.TypeDef.ToString ()
        else
            x.Name + ": " + x.TypeDef.ToString ()

and SubscriptionObjectDef =
    interface
        abstract Fields : Map<string, SubscriptionFieldDef>
        inherit ObjectDef
    end

and SubscriptionObjectDef<'Val> =
    interface
        inherit SubscriptionObjectDef
        abstract Fields : Map<string, SubscriptionFieldDef<'Val>>
        inherit ObjectDef<'Val>
    end

and [<CustomEquality; NoComparison>] SubscriptionObjectDefinition<'Val> = {
    Name : string
    Description : string voption
    Fields : Map<string, SubscriptionFieldDef<'Val>>
} with

    interface TypeDef with
        member _.Type = typeof<'Val>

        member x.MakeNullable () =
            let nullable : NullableDefinition<_> = { OfType = x }
            upcast nullable

        member x.MakeList () =
            let list : ListOfDefinition<_, _> = { OfType = x }
            upcast list
    interface ObjectDef with
        member x.Name = x.Name
        member x.Description = x.Description
        member x.Fields = x.Fields |> Map.map (fun _ f -> f :> FieldDef)
        member x.Implements = Array.empty : InterfaceDef[]
        // TODO: Actually add istypeof
        member x.IsTypeOf = ValueNone
    interface ObjectDef<'Val> with
        member x.Fields = x.Fields |> Map.map (fun _ f -> f :> FieldDef<'Val>)

    interface NamedDef with
        member x.Name = x.Name
    interface SubscriptionObjectDef with
        member x.Fields = x.Fields |> Map.map (fun _ f -> upcast f)
    interface SubscriptionObjectDef<'Val> with
        member x.Fields = x.Fields
    override x.Equals y =
        match y with
        // The same rule as that of the other object types, for the equality to hold in both directions
        | :? ObjectDef<'Val> as f -> f.Name = x.Name
        | _ -> false

    override x.GetHashCode () =
        let mutable hash = x.Name.GetHashCode ()
        hash

    override x.ToString () = x.Name + "!"

/// GraphQL directive definition.
and DirectiveDef = {
    /// Directive's name - it's NOT '@' prefixed.
    Name : string
    /// Optional directive description.
    Description : string voption
    /// If true, the directive may be used repeatedly at a single location, possibly with different arguments.
    /// Otherwise the validation rejects a document that repeats it there.
    IsRepeatable : bool
    /// Directive location - describes, which part's of the query AST
    /// are valid places to include current directive to.
    Locations : DirectiveLocation
    /// Array of arguments defined within that directive.
    Args : InputFieldDef[]
}

/// Metadata object.
/// Metadata objects are used to hold custom information inside fields and contexts
/// used by the GraphQL executor and ISchema.
and Metadata (data : Map<string, obj>) =
    new () = Metadata (Map.empty)

    /// <summary>
    /// Adds (or overwrites) an information to the metadata object, generating a new instance of it.
    /// </summary>
    /// <param name="key">The key to be used to search information for.</param>
    /// <param name="value">The value to be stored inside the metadata.</param>
    member _.Add (key : string, value : obj) = Metadata (data.Add (key, value))

    /// <summary>
    /// Generates a new Metadata instance, filled with items of a string * obj list.
    /// </summary>
    /// <param name="l">A list of string * obj tuples to be used to fill the Metadata object.</param>
    static member FromList (l : (string * obj) list) =
        let rec add (m : Metadata) (l : (string * obj) list) =
            match l with
            | [] -> m
            | (k, v) :: xs -> add (m.Add (k, v)) xs
        add (Metadata ()) l

    /// Creates an empty Metadata object.
    static member Empty = Metadata.FromList []

    /// <summary>
    /// Tries to find an value inside the metadata by it's key.
    /// </summary>
    /// <param name="key">The key to be used to search information for.</param>
    member _.Contains (key : string) = data.ContainsKey key

    /// <summary>
    /// Tries to find an value inside the metadata by it's key.
    /// </summary>
    /// <param name="key">The key to be used to search information for.</param>
    member _.TryFind<'Value> (key : string) =
        match data.TryGetValue key with
        | true, v -> ValueSome (v :?> 'Value)
        | _ -> ValueNone

    override _.ToString () = sprintf "%A" data

/// Map of types of an ISchema.
/// The map of types is used to plan and execute queries.
and TypeMap () =
    let map = Dictionary<string, NamedDef> ()
    let isDefaultType name =
        let defaultTypes = [
            "__Schema"
            "__Directive"
            "__InputValue"
            "__Type"
            "__EnumValue"
            "__Field"
            "__TypeKind"
            "__DirectiveLocation"
        ]
        defaultTypes |> List.exists (fun x -> x = name)

    let rec named (tdef : TypeDef) =
        match tdef with
        | :? NamedDef as n -> ValueSome n
        | :? NullableDef as n -> named n.OfType
        | :? ListOfDef as l -> named l.OfType
        | _ -> ValueNone

    /// <summary>
    /// Adds (or optionally overwrites) a type to the type map.
    /// </summary>
    /// <param name="def">The NamedDef to be added to the type map. It's name will be used as the key.</param>
    /// <param name="overwrite">If set to true, and another NamedDef exists with the same name, it will be overwritten.</param>
    member _.AddType (def : NamedDef, [<Struct>] ?overwrite : bool) =
        let overwrite = defaultValueArg overwrite false
        let add name def overwrite =
            if not (map.ContainsKey (name)) then
                map.Add (name, def)
            elif overwrite then
                map.[name] <- def
        let asNamed x =
            match named x with
            | ValueSome n -> n
            | _ -> failwith "Expected a Named type!"
        let rec insert (def : NamedDef) =
            match def with
            | :? ScalarDef as sdef -> add sdef.Name def overwrite
            | :? EnumDef as edef -> add edef.Name def overwrite
            | :? SubscriptionObjectDef as sdef ->
                add sdef.Name def overwrite
                sdef.Fields
                |> Map.toSeq
                |> Seq.map snd
                |> Seq.collect (fun x -> Array.append [| x.OutputTypeDef :> TypeDef |] (x.Args |> Array.map (fun a -> upcast a.TypeDef)))
                |> Seq.map asNamed
                |> Seq.filter (fun x -> not (map.ContainsKey (x.Name)))
                |> Seq.iter insert
            | :? ObjectDef as odef ->
                add odef.Name def overwrite
                odef.Fields
                |> Map.toSeq
                |> Seq.map snd
                |> Seq.collect (fun x -> Seq.append (x.TypeDef :> TypeDef |> Seq.singleton) (x.Args |> Seq.map (fun a -> upcast a.TypeDef)))
                |> Seq.map asNamed
                |> Seq.filter (fun x -> not (map.ContainsKey (x.Name)))
                |> Seq.iter insert
                odef.Implements |> Seq.iter insert
            | :? InterfaceDef as idef ->
                add idef.Name def overwrite
                idef.Fields
                |> Seq.map (fun x -> asNamed x.TypeDef)
                |> Seq.filter (fun x -> not (map.ContainsKey (x.Name)))
                |> Seq.iter insert
            | :? UnionDef as udef ->
                add udef.Name def overwrite
                udef.Options |> Seq.iter insert
            | :? ListOfDef as ldef ->
                match named ldef.OfType with
                | ValueSome innerdef -> insert innerdef
                | ValueNone -> ()
            | :? NullableDef as ndef ->
                match named ndef.OfType with
                | ValueSome innerdef -> insert innerdef
                | ValueNone -> ()
            | :? InputObjectDef as iodef ->
                add iodef.Name def overwrite
                iodef.Fields
                |> Seq.collect (fun x -> (x.TypeDef :> TypeDef) |> Seq.singleton)
                |> Seq.map (fun x ->
                    match named x with
                    | ValueSome n -> n
                    | _ -> failwith "Expected a Named type!")
                |> Seq.filter (fun x -> not (map.ContainsKey (x.Name)))
                |> Seq.iter insert
            | :? InputCustomDef as icdef -> add icdef.Name def overwrite
            | _ -> failwith "Unexpected type!"
        insert def

    /// <summary>
    /// Adds (or optionally overwrites) types to the type map.
    /// </summary>
    /// <param name="defs">The NamedDef sequence to be added to the type map. Their names will be used as keys.</param>
    /// <param name="overwrite">If set to true, and another NamedDef exists with the same name on the sequence, it will be overwritten.</param>
    member this.AddTypes (defs : NamedDef seq, [<Struct>] ?overwrite : bool) =
        let overwrite = defaultValueArg overwrite false
        defs |> Seq.iter (fun def -> this.AddType (def, overwrite))

    /// The entries of the map itself, which are enumerated without allocating a tuple for each of them, unlike those of ToSeq
    member internal _.Entries = map

    /// A type map with the same definitions, which can get other ones without changing this map
    member internal _.Copy () =
        let copy = TypeMap ()
        for KeyValue (name, def) in map do
            copy.Entries.Add (name, def)
        copy

    /// Whether both maps have the very same definitions, the same instances under the same names
    member internal _.HasSameTypes (other : TypeMap) =
        map.Count = other.Entries.Count
        && map
           |> Seq.forall (fun (KeyValue (name, def)) ->
               match other.Entries.TryGetValue name with
               | true, otherDef -> obj.ReferenceEquals (def, otherDef)
               | false, _ -> false
           )

    /// Converts this type map to a sequence of string * NamedDef values, with the first item being the key.
    member _.ToSeq ([<Struct>] ?includeDefaultTypes : bool) =
        let includeDefaultTypes = defaultValueArg includeDefaultTypes true
        let result = map |> Seq.map (fun kvp -> (kvp.Key, kvp.Value))
        if not includeDefaultTypes then
            result |> Seq.filter (fun (k, _) -> not (isDefaultType k))
        else
            result

    /// Converts this type map to a list of string * NamedDef values, with the first item being the key.
    member this.ToList ([<Optional; DefaultParameterValue true>]includeDefaultTypes : bool) =
        this.ToSeq (includeDefaultTypes) |> List.ofSeq

    member _.Item (name : string) = map[name]

    /// <summary>
    /// Tries to find a NamedDef in the map by it's key (the name).
    /// </summary>
    /// <param name="name">The name of the NamedDef to be searched for.</param>
    /// <param name="includeDefaultTypes">If set to true, it will search for the NamedDef among the default types.</param>
    member _.TryFind (name : string, [<Struct>] ?includeDefaultTypes : bool) =
        let includeDefaultTypes = defaultValueArg includeDefaultTypes false
        if not includeDefaultTypes && isDefaultType name then
            ValueNone
        else
            match map.TryGetValue (name) with
            | (true, item) -> ValueSome item
            | _ -> ValueNone

    /// <summary>
    /// Tries to find a NamedDef of a specific type in the map by it's key (the name).
    /// </summary>
    /// <param name="name">The name of the NamedDef to be searched for.</param>
    /// <param name="includeDefaultTypes">If set to true, it will search for the NamedDef among the default types.</param>
    member this.TryFind<'Type when 'Type :> NamedDef> (name : string, [<Struct>] ?includeDefaultTypes : bool) =
        let includeDefaultTypes = defaultValueArg includeDefaultTypes false
        match this.TryFind (name, includeDefaultTypes) with
        | ValueSome item ->
            match item with
            | :? 'Type as item -> ValueSome item
            | _ -> ValueNone
        | _ -> ValueNone

    /// The definition that the map has under the name of the given one, as other types can still refer to a definition that a
    /// middleware has overwritten. It is the given one if the map has no such type
    member internal this.CurrentOf<'Type when 'Type :> NamedDef> (def : 'Type) =
        this.TryFind<'Type> (def.Name, includeDefaultTypes = true)
        |> ValueOption.defaultValue def

    /// <summary>
    /// Gets all NamedDef's inside the map that are, or implements the specified type.
    /// </summary>
    /// <param name="includeDefaultTypes">If set to true, it will search for the NamedDef among the default types.</param>
    member this.OfType<'Type when 'Type :> NamedDef> ([<Struct>] ?includeDefaultTypes : bool) =
        let includeDefaultTypes = defaultValueArg includeDefaultTypes false
        this.ToSeq ()
        |> Seq.filter (fun (name, _) -> not includeDefaultTypes && not (isDefaultType name))
        |> Seq.map (
            snd
            >> (fun x ->
                match x with
                | :? 'Type as x -> ValueSome x
                | _ -> ValueNone)
        )
        |> Seq.vchoose id
        |> Seq.toList

    /// <summary>
    /// Tries to find a FieldDef inside an ObjectDef by the object name and the field name.
    /// If the map has no ObjectDef types, it won't find anything.
    /// </summary>
    /// <param name="objname">The name of the ObjectDef that has the field that are being searched.</param>
    /// <param name="fname">The name of the FieldDef to be searched for.</param>
    member this.TryFindField (objname : string, fname : string) = voption {
        let! odef = this.TryFind<ObjectDef> (objname)
        return! odef.Fields |> Map.vtryFind fname
    }

    /// <summary>
    /// Tries to find a FieldDef inside an ObjectDef by its type, the object name and the field name.
    /// </summary>
    /// <param name="objname">The name of the ObjectDef that has the field that are being searched.</param>
    /// <param name="fname">The name of the FieldDef to be searched for.</param>
    member this.TryFindField<'Type when 'Type :> OutputDef> (objname : string, fname : string) = voption {
        let! fdef = this.TryFindField (objname, fname)
        match fdef.TypeDef with
        | :? 'Type as x -> return x
        | _ -> return! ValueNone
    }

    /// <summary>
    /// Tries to find ObjectDef&lt;&apos;Val&gt; types inside the map, that have fields that are lists of &apos;Res type.
    /// </summary>
    /// <param name="includeDefaultTypes">If set to true, it will search for the NamedDef among the default types.</param>
    member this.GetTypesWithListFields<'Val, 'Res> ([<Struct>] ?includeDefaultTypes : bool) =
        let includeDefaultTypes = defaultValueArg includeDefaultTypes false
        let toSeq map = map |> Map.toSeq |> Seq.map snd
        let map (f : FieldDef<'Val>) =
            let rec isList (fieldTypeDef : TypeDef) =
                match fieldTypeDef with
                | :? NullableDef as x -> isList x.OfType
                | :? ListOfDef<'Res, 'Res seq> -> true
                | _ -> false
            if isList f.TypeDef then Some f else None
        this.OfType<ObjectDef<'Val>> (includeDefaultTypes)
        |> Seq.map (fun x ->
            x,
            (x.Fields
             |> toSeq
             |> Seq.map map
             |> Seq.choose id
             |> Seq.toList))
        |> Seq.toList

    /// <summary>
    /// Creates a new TypeMap instance, using a sequence of NamedDef's to fill it.
    /// </summary>
    /// <param name="defs">The NamedDef sequence that has the NamedDef's that will be filled into the TypeMap.</param>
    static member FromSeq (defs : NamedDef seq) =
        let map = TypeMap ()
        defs |> Seq.iter (fun def -> map.AddType (def))
        map

module Tags =
    let from (x : #Tag) : Tag seq = Seq.singleton (upcast x)
    let fromSeq x : Tag seq = x |> Seq.map (fun t -> upcast t)

[<AutoOpen>]
module SubscriptionExtensions =
    type ISubscriptionProvider with

        member this.Register subscription = this.AsyncRegister subscription |> Async.RunSynchronously

        member this.Publish<'T> name subType = this.AsyncPublish name subType |> Async.RunSynchronously

        member this.PublishTag<'T> name index subType =
            this.AsyncPublishTag name index subType
            |> Async.RunSynchronously

    type ILiveFieldSubscriptionProvider with

        member this.Register subscription = this.AsyncRegister subscription |> Async.RunSynchronously

        member this.Publish<'T> typeName fieldName subType =
            this.AsyncPublish typeName fieldName subType
            |> Async.RunSynchronously

/// <summary>
/// Defines how items of a field created with <see cref="Define.TaskSeqField"/> are grouped into batches
/// when the field is requested with the <c>@stream</c> directive.
/// </summary>
/// <remarks>
/// The <c>preferredBatchSize</c> argument of the <c>@stream</c> directive takes precedence over this definition.
/// </remarks>
[<RequireQualifiedAccess>]
type StreamBatching<'Item> =
    /// Items are delivered in batches of the fixed size.
    | Fixed of size : int
    /// <summary>
    /// The batch size is computed from the resolved sequence, for example from the page size of a paged SDK sequence.
    /// Returning <see langword="ValueNone"/> delivers items as soon as they are produced.
    /// </summary>
    | FromSource of getBatchSize : (IAsyncEnumerable<'Item> -> int voption)

    /// <summary>Converts the typed batching definition into the untyped policy stored in <see cref="Resolve.TaskSeq"/>.</summary>
    static member internal ToPolicy (batching : StreamBatching<'Item> voption) : StreamBatchingPolicy =
        match batching with
        | ValueNone -> StreamBatchingPolicy.NoBatching
        | ValueSome (StreamBatching.Fixed size) when size < 1 -> invalidArg (nameof batching) $"Batch size must be greater than zero, but was %i{size}."
        | ValueSome (StreamBatching.Fixed size) -> StreamBatchingPolicy.FixedBatch size
        | ValueSome (StreamBatching.FromSource getBatchSize) ->
            StreamBatchingPolicy.BatchFromSource (Func<obj, int voption> (fun source -> getBatchSize (source :?> IAsyncEnumerable<'Item>)))

    /// <summary>
    /// Converts the typed batching definition and the field's <c>maxConcurrency</c> into the untyped options stored
    /// in <see cref="Resolve.TaskSeq"/>. A missing <paramref name="maxConcurrency"/> defaults to
    /// <see cref="Environment.ProcessorCount"/>.
    /// </summary>
    static member internal ToStreamingOptions (batching : StreamBatching<'Item> voption, maxConcurrency : int voption) : TaskSeqStreamingOptions =
        let maxConcurrency =
            match maxConcurrency with
            | ValueNone -> Environment.ProcessorCount
            | ValueSome c when c < 1 -> invalidArg (nameof maxConcurrency) $"Max concurrency must be greater than zero, but was %i{c}."
            | ValueSome c -> c
        { Batching = StreamBatching<'Item>.ToPolicy batching; MaxConcurrency = maxConcurrency }

/// Gives the executor access to a resolved asynchronous sequence field value without knowing its item type.
type internal IAsyncEnumerableFieldValue =
    /// Items of the sequence returned by the field resolver.
    abstract Items : IAsyncEnumerable<obj>
    /// Maximum number of items resolved, and pulled from the sequence, at the same time when the field is streamed.
    abstract MaxConcurrency : int
    /// <summary>
    /// Computes the batch size from the batching policy declared on the field, applied to this resolved sequence.
    /// </summary>
    /// <remarks>
    /// Evaluated lazily: only when the field is requested with the <c>@stream</c> directive and the query does not
    /// specify its own <c>preferredBatchSize</c>, so a batching callback never runs for an ordinary or deferred query.
    /// </remarks>
    abstract GetPreferredBatchSize : unit -> int voption

/// <summary>
/// Wraps a typed asynchronous sequence returned by a field resolver.
/// Items are boxed one by one, because an asynchronous sequence of a value type is not an asynchronous sequence of <see cref="obj"/>.
/// </summary>
type internal AsyncEnumerableFieldValue<'Item> (source : IAsyncEnumerable<'Item>, streaming : TaskSeqStreamingOptions) =

    let items =
        { new IAsyncEnumerable<obj> with
            member _.GetAsyncEnumerator (cancellationToken) =
                let enumerator = source.GetAsyncEnumerator cancellationToken
                { new IAsyncEnumerator<obj> with
                    member _.Current = box enumerator.Current
                    member _.MoveNextAsync () = enumerator.MoveNextAsync ()
                  interface IAsyncDisposable with
                    member _.DisposeAsync () = enumerator.DisposeAsync ()
                }
        }

    interface IAsyncEnumerableFieldValue with
        /// <inheritdoc/>
        member _.Items = items
        /// <inheritdoc/>
        member _.MaxConcurrency = streaming.MaxConcurrency
        /// <inheritdoc/>
        member _.GetPreferredBatchSize () =
            match streaming.Batching with
            | StreamBatchingPolicy.NoBatching -> ValueNone
            | StreamBatchingPolicy.FixedBatch size -> ValueSome size
            | StreamBatchingPolicy.BatchFromSource getBatchSize ->
                // A non-positive size cannot be used for buffering, so such items are delivered as they are produced
                match getBatchSize.Invoke (box source) with
                | ValueSome size when size > 0 -> ValueSome size
                | _ -> ValueNone

[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module Resolve =
    type private Marker =
        class
        end

    [<return: Struct>]
    let private (|FSharpFunc|_|) (typ : Type) =
        if FSharpType.IsFunction typ then
            let d, c = FSharpType.GetFunctionElements typ
            ValueSome (d, c)
        else
            ValueNone

    [<return: Struct>]
    let private (|FSharpOption|_|) (typ : Type) =
        if
            typ.GetTypeInfo().IsGenericType
            && typ.GetGenericTypeDefinition () = typedefof<option<_>>
        then
            ValueSome (typ.GenericTypeArguments |> Array.head)
        else
            ValueNone

    [<return: Struct>]
    let private (|FSharpValueOption|_|) (typ : Type) =
        if
            typ.GetTypeInfo().IsGenericType
            && typ.GetGenericTypeDefinition () = typedefof<voption<_>>
        then
            ValueSome (typ.GenericTypeArguments |> Array.head)
        else
            ValueNone

    [<return: Struct>]
    let private (|FSharpAsync|_|) (typ : Type) =
        if
            typ.GetTypeInfo().IsGenericType
            && typ.GetGenericTypeDefinition () = typedefof<Async<_>>
        then
            ValueSome (typ.GenericTypeArguments |> Array.head)
        else
            ValueNone

    [<return: Struct>]
    let private (|AsyncEnumerable|_|) (typ : Type) =
        if
            typ.GetTypeInfo().IsGenericType
            && typ.GetGenericTypeDefinition () = typedefof<IAsyncEnumerable<_>>
        then
            ValueSome (typ.GenericTypeArguments |> Array.head)
        else
            ValueNone

    let private boxify<'T, 'U> (f : ResolveFieldContext -> 'T -> 'U) : ResolveFieldContext -> obj -> obj =
        <@@ fun ctx (x : obj) -> f ctx (x :?> 'T) |> box @@>
        |> LeafExpressionConverter.EvaluateQuotation
        |> unbox

    let private boxifyAsync<'T, 'U> (f : ResolveFieldContext -> 'T -> Async<'U>) : ResolveFieldContext -> obj -> Async<obj> =
        <@@ fun ctx (x : obj) -> async.Bind (f ctx (x :?> 'T), async.Return << box) @@>
        |> LeafExpressionConverter.EvaluateQuotation
        |> unbox

    let private boxifyFilter<'Root, 'Input, 'Output>
        (f : ResolveFieldContext -> 'Root -> 'Input -> 'Output option)
        : ResolveFieldContext -> obj -> obj -> obj option =
        <@@ fun ctx (r : obj) (i : obj) -> f ctx (r :?> 'Root) (i :?> 'Input) |> Option.map (box) @@>
        |> LeafExpressionConverter.EvaluateQuotation
        |> unbox

    let private boxifyAsyncFilter<'Root, 'Input, 'Output>
        (f : ResolveFieldContext -> 'Root -> 'Input -> Async<'Output option>)
        : ResolveFieldContext -> obj -> obj -> Async<obj option> =
        <@@ fun ctx (r : obj) (i : obj) -> async.Bind (f ctx (r :?> 'Root) (i :?> 'Input), async.Return << Option.map (box)) @@>
        |> LeafExpressionConverter.EvaluateQuotation
        |> unbox

    let private wrapAsyncEnumerable<'U> (streaming : TaskSeqStreamingOptions) (source : IAsyncEnumerable<'U>) : obj =
        match box source with
        // A null sequence is reported by the executor the same way as any other null value
        | null -> null
        | _ -> AsyncEnumerableFieldValue<'U> (source, streaming) |> box

    // The resolve function is returned from a let binding instead of a lambda body, so the compiled method
    // keeps exactly two parameters, which the reflection-based invocation in boxifyExprTaskSeq relies on.
    let private boxifyTaskSeq<'T, 'U> (streaming : TaskSeqStreamingOptions) (f : ResolveFieldContext -> 'T -> IAsyncEnumerable<'U>) : ResolveFieldContext -> obj -> obj =
        let resolve (ctx : ResolveFieldContext) (x : obj) = f ctx (x :?> 'T) |> wrapAsyncEnumerable streaming
        resolve

    let private boxifyTaskSeqOption<'T, 'U> (streaming : TaskSeqStreamingOptions) (f : ResolveFieldContext -> 'T -> IAsyncEnumerable<'U> option) : ResolveFieldContext -> obj -> obj =
        let resolve (ctx : ResolveFieldContext) (x : obj) =
            match f ctx (x :?> 'T) with
            | Some source ->
                match wrapAsyncEnumerable streaming source with
                | null -> null
                | wrapped -> box (Some wrapped)
            | None -> null
        resolve

    let private boxifyTaskSeqValueOption<'T, 'U> (streaming : TaskSeqStreamingOptions) (f : ResolveFieldContext -> 'T -> IAsyncEnumerable<'U> voption) : ResolveFieldContext -> obj -> obj =
        let valueNone : obj voption = ValueNone
        let resolve (ctx : ResolveFieldContext) (x : obj) =
            match f ctx (x :?> 'T) with
            | ValueSome source ->
                match wrapAsyncEnumerable streaming source with
                | null -> null
                | wrapped -> box (ValueSome wrapped)
            | ValueNone -> box valueNone
        resolve

    let private getRuntimeMethod name =
        let methods = typeof<Marker>.DeclaringType.GetRuntimeMethods ()
        methods |> Seq.find (fun m -> m.Name.Equals name)

    let private runtimeBoxify = getRuntimeMethod (nameof boxify)

    let private runtimeBoxifyAsync = getRuntimeMethod (nameof boxifyAsync)

    let private runtimeBoxifyFilter = getRuntimeMethod (nameof boxifyFilter)

    let private runtimeBoxifyAsyncFilter = getRuntimeMethod (nameof boxifyAsyncFilter)

    let private runtimeBoxifyTaskSeq = getRuntimeMethod (nameof boxifyTaskSeq)

    let private runtimeBoxifyTaskSeqOption = getRuntimeMethod (nameof boxifyTaskSeqOption)

    let private runtimeBoxifyTaskSeqValueOption = getRuntimeMethod (nameof boxifyTaskSeqValueOption)

    let private unwrapExpr =
        function
        | WithValue (resolver, _, _) -> (resolver, resolver.GetType ())
        | expr -> failwithf "Could not extract resolver from Expr: '%A'" expr

    let inline private resolveUntyped f d c (methodInfo : MethodInfo) =
        let result =
            methodInfo
                .GetGenericMethodDefinition()
                .MakeGenericMethod(d, c)
                .Invoke (null, [| f |])
        result |> unbox

    let inline private resolveUntypedFilter f r i o (methodInfo : MethodInfo) =
        let result =
            methodInfo
                .GetGenericMethodDefinition()
                .MakeGenericMethod(r, i, o)
                .Invoke (null, [| f |])
        result |> unbox

    let private boxifyExpr expr : ResolveFieldContext -> obj -> obj =
        match unwrapExpr expr with
        | resolver, FSharpFunc (_, FSharpFunc (d, c)) -> resolveUntyped resolver d c runtimeBoxify
        | resolver, _ -> failwithf "Unsupported signature for Resolve %A" (resolver.GetType ())

    let private boxifyExprAsync expr : ResolveFieldContext -> obj -> Async<obj> =
        match unwrapExpr expr with
        | resolver, FSharpFunc (_, FSharpFunc (d, FSharpAsync (c))) -> resolveUntyped resolver d c runtimeBoxifyAsync
        | resolver, _ -> failwithf "Unsupported signature for Async Resolve %A" (resolver.GetType ())

    let private boxifyFilterExpr expr : ResolveFieldContext -> obj -> obj -> obj option =
        match unwrapExpr expr with
        | resolver, FSharpFunc (_, FSharpFunc (r, FSharpFunc (i, FSharpOption (o)))) -> resolveUntypedFilter resolver r i o runtimeBoxifyFilter
        | resolver, _ -> failwithf "Unsupported signature for Subscription Filter Resolve %A" (resolver.GetType ())

    let private boxifyAsyncFilterExpr expr : ResolveFieldContext -> obj -> obj -> Async<obj option> =
        match unwrapExpr expr with
        | resolver, FSharpFunc (_, FSharpFunc (r, FSharpFunc (i, FSharpAsync (FSharpOption (o))))) ->
            resolveUntypedFilter resolver r i o runtimeBoxifyAsyncFilter
        | resolver, _ -> failwithf "Unsupported signature for Async Subscription Filter Resolve %A" (resolver.GetType ())

    let private boxifyExprTaskSeq (streaming : TaskSeqStreamingOptions) expr : ResolveFieldContext -> obj -> obj =
        let invoke (methodInfo : MethodInfo) (input : Type) (item : Type) (resolver : obj) =
            methodInfo
                .GetGenericMethodDefinition()
                .MakeGenericMethod(input, item)
                .Invoke (null, [| box streaming; resolver |])
            |> unbox
        match unwrapExpr expr with
        | resolver, FSharpFunc (_, FSharpFunc (d, AsyncEnumerable (c))) -> invoke runtimeBoxifyTaskSeq d c resolver
        | resolver, FSharpFunc (_, FSharpFunc (d, FSharpOption (AsyncEnumerable (c)))) -> invoke runtimeBoxifyTaskSeqOption d c resolver
        | resolver, FSharpFunc (_, FSharpFunc (d, FSharpValueOption (AsyncEnumerable (c)))) ->
            invoke runtimeBoxifyTaskSeqValueOption d c resolver
        | resolver, _ -> failwithf "Unsupported signature for TaskSeq Resolve %A" (resolver.GetType ())

    let (|BoxedSync|_|) =
        function
        | Sync (d, c, expr) -> ValueSome (d, c, boxifyExpr expr)
        | _ -> ValueNone

    let (|BoxedAsync|_|) =
        function
        | Async (d, c, expr) -> ValueSome (d, c, boxifyExprAsync expr)
        | _ -> ValueNone

    let (|BoxedExpr|_|) =
        function
        | ResolveExpr (e) -> ValueSome (boxifyExpr e)
        | _ -> ValueNone

    let (|BoxedFilterExpr|_|) =
        function
        | Filter (r, i, o, expr) -> ValueSome (r, i, o, boxifyFilterExpr expr)
        | _ -> ValueNone

    let (|BoxedAsyncFilterExpr|_|) =
        function
        | AsyncFilter (r, i, o, expr) -> ValueSome (r, i, o, boxifyAsyncFilterExpr expr)
        | _ -> ValueNone

    /// Matches a resolver of an asynchronous sequence field and compiles it into an untyped resolve function.
    let (|BoxedTaskSeq|_|) =
        function
        | TaskSeq (d, c, expr, streaming) -> ValueSome (d, c, boxifyExprTaskSeq streaming expr)
        | _ -> ValueNone

    let private genMethodResolve<'Val, 'Res> (typeInfo : TypeInfo) (methodInfo : MethodInfo) =
        let argInfo = typeof<ResolveFieldContext>.GetTypeInfo().GetDeclaredMethod ("Arg")
        let valueVar = Var ("value", typeof<'Val>)
        let ctxVar = Var ("ctx", typeof<ResolveFieldContext>)
        let argExpr (arg : ParameterInfo) =
            Expr.Call (Expr.Var (ctxVar), argInfo.MakeGenericMethod (arg.ParameterType), [ Expr.Value (arg.Name) ])
        let args =
            methodInfo.GetParameters ()
            |> Array.map argExpr
            |> Array.toList
        let expr =
            Expr.Lambda (
                ctxVar,
                Expr<'Val -> 'Res>
                    .Lambda (valueVar, Expr.Call (Expr.Var (valueVar), methodInfo, args))
            )
        let compiled = expr |> LeafExpressionConverter.EvaluateQuotation
        let exprWithVal = Expr.WithValue (compiled, typeof<ResolveFieldContext -> 'Val -> 'Res>, expr)
        Sync (typeof<'Val>, typeof<'Res>, exprWithVal)

    let private genPropertyResolve<'Val, 'Res> (typeInfo : TypeInfo) property =
        let valueVar = Var ("value", typeof<'Val>)
        let ctxVar = Var ("ctx", typeof<ResolveFieldContext>)
        let expr =
            Expr.Lambda (
                ctxVar,
                Expr<'Val -> 'Res>
                    .Lambda (valueVar, Expr.PropertyGet (Expr.Var (valueVar), property))
            )
        let compiled = expr |> LeafExpressionConverter.EvaluateQuotation
        let exprWithVal = Expr.WithValue (compiled, typeof<ResolveFieldContext -> 'Val -> 'Res>, expr)
        Sync (typeof<'Val>, typeof<'Res>, exprWithVal)

    let internal defaultResolve<'Val, 'Res> (fieldName : string) : Resolve =
        let typeInfo = typeof<'Val>.GetTypeInfo ()
        let property = typeInfo.GetDeclaredProperty (fieldName, ignoreCase = true)
        match property with
        | null ->
            let methodInfo = typeInfo.GetDeclaredMethod (fieldName, ignoreCase = true)
            genMethodResolve<'Val, 'Res> typeInfo methodInfo
        | p -> genPropertyResolve<'Val, 'Res> typeInfo p

module Patterns =

    /// Active pattern to match GraphQL type definition with Scalar.
    let (|Scalar|_|) (tdef : TypeDef) =
        match tdef with
        | :? ScalarDef as x -> ValueSome x
        | _ -> ValueNone

    /// Active pattern to match GraphQL type definition with Object.
    let (|Object|_|) (tdef : TypeDef) =
        match tdef with
        | :? ObjectDef as x -> ValueSome x
        | _ -> ValueNone

    /// Active pattern to match GraphQL type definition with Interface.
    let (|Interface|_|) (tdef : TypeDef) =
        match tdef with
        | :? InterfaceDef as x -> ValueSome x
        | _ -> ValueNone

    /// Active pattern to match GraphQL type definition with Union.
    let (|Union|_|) (tdef : TypeDef) =
        match tdef with
        | :? UnionDef as x -> ValueSome x
        | _ -> ValueNone

    /// Active pattern to match GraphQL type definition with Enum.
    let (|Enum|_|) (tdef : TypeDef) =
        match tdef with
        | :? EnumDef as x -> ValueSome x
        | _ -> ValueNone

    /// Active pattern to match GraphQL type definition with input object.
    let (|InputObject|_|) (tdef : TypeDef) =
        match tdef with
        | :? InputObjectDef as x -> ValueSome x
        | _ -> ValueNone

    /// Active pattern to match GraphQL type definition with custom object.
    let internal (|InputCustom|_|) (tdef : TypeDef) =
        match tdef with
        | :? InputCustomDef as x -> ValueSome x
        | _ -> ValueNone

    /// Active patter to match GraphQL subscription object definitions

    let (|SubscriptionObject|_|) (tdef : TypeDef) =
        match tdef with
        | :? SubscriptionObjectDef as x -> ValueSome x
        | _ -> ValueNone

    /// Active pattern to match GraphQL type definition with List.
    let (|List|_|) (tdef : TypeDef) =
        match tdef with
        | :? ListOfDef as x -> ValueSome x.OfType
        | _ -> ValueNone

    /// Active pattern to match GraphQL type definition with nullable / optional types.
    let (|Nullable|_|) (tdef : TypeDef) =
        match tdef with
        | :? NullableDef as x -> ValueSome x.OfType
        | _ -> ValueNone

    /// Active pattern to match GraphQL type definition with non-null types.
    let (|NonNull|_|) (tdef : TypeDef) =
        match tdef with
        | :? NullableDef -> ValueNone
        | other -> ValueSome other

    /// Active pattern to match GraphQL type definition with valid input types.
    let (|Input|_|) (tdef : TypeDef) =
        match tdef with
        | :? InputDef as i -> ValueSome i
        | _ -> ValueNone

    /// Active pattern to match GraphQL type definition with valid output types.
    let (|Output|_|) (tdef : TypeDef) =
        match tdef with
        | :? OutputDef as o -> ValueSome o
        | _ -> ValueNone

    /// Active pattern to match GraphQL type definition with valid leaf types.
    let (|Leaf|_|) (tdef : TypeDef) =
        match tdef with
        | :? LeafDef as ldef -> ValueSome ldef
        | _ -> ValueNone

    /// Active pattern to match GraphQL type definition with valid composite types.
    let (|Composite|_|) (tdef : TypeDef) =
        match tdef with
        | :? ObjectDef
        | :? InterfaceDef
        | :? UnionDef -> ValueSome tdef
        | _ -> ValueNone

    /// Active pattern to match GraphQL type definition with valid abstract types.
    let (|Abstract|_|) (tdef : TypeDef) =
        match tdef with
        | :? InterfaceDef
        | :? UnionDef -> ValueSome (tdef :?> AbstractDef)
        | _ -> ValueNone

    let rec private named (tdef : TypeDef) =
        match tdef with
        | :? NamedDef as n -> ValueSome n
        | Nullable inner -> named inner
        | List inner -> named inner
        | _ -> ValueNone

    /// Active pattern to match GraphQL type definition with named types.
    let rec (|Named|_|) (tdef : TypeDef) = named tdef
