// The MIT License (MIT)
// Copyright (c) 2016 Bazinga Technologies Inc

namespace FSharp.Data.GraphQL

open System
open System.Reflection
open FSharp.Reflection
open System.Collections.Generic
open System.Collections.Immutable
open System.Linq
open System.Runtime.CompilerServices
open FSharp.Data.GraphQL.Types
open FSharp.Quotations

type internal Methods =
    interface
        abstract member Type: Type
        abstract member Select : MethodInfo
        abstract member Where : MethodInfo
        abstract member Skip : MethodInfo
        abstract member Take : MethodInfo
        abstract member OrderBy : MethodInfo
        abstract member OrderByDesc : MethodInfo
    end

module internal Gen =

    [<return: Struct>]
    let (|List|_|) (t: Type) =
        let typeParam = t.GetGenericArguments().[0]
        let tList = typedefof<_ list>.MakeGenericType [| typeParam |]
        if t = tList then ValueSome typeParam
        else ValueNone

    [<return: Struct>]
    let (|Array|_|) (t: Type) =
        if t.IsArray then ValueSome (t.GetGenericArguments().[0])
        else ValueNone

    [<return: Struct>]
    let (|Set|_|) (t: Type) =
        let typeParam = t.GetGenericArguments().[0]
        let tArray = typedefof<Set<_>>.MakeGenericType [| typeParam |]
        if t = tArray then ValueSome typeParam
        else ValueNone

    let inline defaultArgOnNull a b = if isNull a |> not then a else b
    let private optionType = typedefof<option<_>>
    [<return: Struct>]
    let (|Option|_|) (t: Type) =
        if t.IsGenericType && t.GetGenericTypeDefinition() = optionType
        then ValueSome (t.GetGenericArguments().[0])
        else ValueNone

    [<return: Struct>]
    let (|Enumerable|_|) t =
        if typeof<System.Collections.IEnumerable>.IsAssignableFrom t
        then
            let e = defaultArgOnNull (t.GetInterface("IEnumerable`1")) t
            ValueSome (e.GetGenericArguments().[0])
        else ValueNone

    [<return: Struct>]
    let (|Queryable|_|) t =
        if typeof<IQueryable>.IsAssignableFrom t
        then ValueSome (Queryable (t.GetInterface("IQueryable`1").GetGenericArguments().[0]))
        else ValueNone

    let genericType<'t> typeParams = typedefof<'t>.MakeGenericType typeParams

    let genericMethod<'t> methodName typeParams =
        let methods = typeof<'t>.GetMethods().Where(System.Func<MethodInfo,bool>(fun x -> x.Name = methodName))
        methods.First().MakeGenericMethod typeParams

    let private getCallInfo = function
        | Patterns.Call(_, info, _) -> info
        | _ -> failwith "Unexpected Quotation!"

    let listOfSeq =
        let info = getCallInfo <@ List.ofSeq<_> Seq.empty @>
        info.GetGenericMethodDefinition()

    let arrayOfSeq =
        let info = getCallInfo <@ Array.ofSeq<_> Seq.empty @>
        info.GetGenericMethodDefinition()

    let setOfSeq =
        let info = getCallInfo <@ Set.ofSeq<_> Seq.empty @>
        info.GetGenericMethodDefinition()

    let private em = typeof<Enumerable>.GetMethods()
    let private qm = typeof<Queryable>.GetMethods()

    let enumerableMethods = { new Methods with
        member _.Type = typedefof<IEnumerable<_>>
        member _.Select =
            let methods = em.Where(System.Func<MethodInfo,bool>(fun x -> x.Name = "Select"))
            methods.First()
        member _.Where =
            let methods = em.Where(System.Func<MethodInfo,bool>(fun x -> x.Name = "Where"))
            methods.First()
        member _.Skip =
            let methods = em.Where(System.Func<MethodInfo,bool>(fun x -> x.Name = "Skip"))
            methods.First()
        member _.Take =
            let methods = em.Where(System.Func<MethodInfo,bool>(fun x -> x.Name = "Take"))
            methods.First()
        member _.OrderBy =
            let methods = em.Where(System.Func<MethodInfo,bool>(fun x -> x.Name = "OrderBy"))
            methods.First()
        member _.OrderByDesc =
            let methods = em.Where(System.Func<MethodInfo,bool>(fun x -> x.Name = "OrderByDescending"))
            methods.First()
        }

    let queryableMethods = { new Methods with
        member _.Type = typedefof<IQueryable<_>>
        member _.Select =
            let methods = qm.Where(System.Func<MethodInfo,bool>(fun x -> x.Name = "Select"))
            methods.First()
        member _.Where =
            let methods = qm.Where(System.Func<MethodInfo,bool>(fun x -> x.Name = "Where"))
            methods.First()
        member _.Skip =
            let methods = qm.Where(System.Func<MethodInfo,bool>(fun x -> x.Name = "Skip"))
            methods.First()
        member _.Take =
            let methods = qm.Where(System.Func<MethodInfo,bool>(fun x -> x.Name = "Take"))
            methods.First()
        member _.OrderBy =
            let methods = qm.Where(System.Func<MethodInfo,bool>(fun x -> x.Name = "OrderBy"))
            methods.First()
        member _.OrderByDesc =
            let methods = qm.Where(System.Func<MethodInfo,bool>(fun x -> x.Name = "OrderByDescending"))
            methods.First()
        }

module internal ReflectionHelper =

    let private genericEnumerableTypeDefinition = typedefof<IEnumerable<_>>
    let private keyValuePairTypeDefinition = typedefof<KeyValuePair<_, _>>

    let rec isTypeOptional (t: Type) =
        ReflectionHelper.isOptionType t
        || ReflectionHelper.isValueOptionType t
        || (ReflectionHelper.isSkippableType t && isTypeOptional (t.GetGenericArguments().[0]))

    let isParameterOptional (p: ParameterInfo) =
        p.IsOptional || isTypeOptional p.ParameterType

    let isPrameterMandatory = not << isParameterOptional

    let isParameterSkippable (p: ParameterInfo) = ReflectionHelper.isSkippableType p.ParameterType

    let unwrapOptions (ty : Type) =
        if ReflectionHelper.isOptionType ty || ReflectionHelper.isValueOptionType ty then
            ty.GetGenericArguments().[0]
        else ty

    /// <summary>
    /// The types of the items of a collection type: the element type of a vector, or the type arguments of every
    /// <see cref="T:System.Collections.Generic.IEnumerable`1"/> it is or implements, as it can implement more than one.
    /// Neither a string, which is a sequence of characters, nor a rectangular array is a collection a GraphQL list builds.
    /// </summary>
    let getItemTypes (collectionType : Type) : Type array =
        if collectionType.IsSZArray then
            [| collectionType.GetElementType () |]
        elif Type.(=) (collectionType, typeof<string>) then
            [||]
        else
            [| collectionType; yield! collectionType.GetInterfaces () |]
            |> Array.filter (ReflectionHelper.isConstructedFrom genericEnumerableTypeDefinition)
            |> Array.map (fun enumerableType -> enumerableType.GenericTypeArguments[0])

    /// The types of the items of a collection type that take the items of a list: their own type first when the collection
    /// has it, and then the other item types that they are assignable to.
    let private getCompatibleItemTypes (collectionType : Type) (listItemType : Type) : Type array =
        let exact, wider =
            getItemTypes collectionType
            |> Array.filter (fun itemType -> listItemType.IsAssignableTo itemType)
            |> Array.partition (fun itemType -> Type.(=) (itemType, listItemType))
        [| yield! exact; yield! wider |]

    /// <summary>
    /// Creates the function that lists the items of a collection the way its <see cref="T:System.Collections.Generic.IEnumerable`1"/>
    /// of the item type enumerates them. A collection that implements more than one of them may enumerate other items through
    /// the <see cref="T:System.Collections.IEnumerable"/> that is not generic.
    /// </summary>
    let createItemReader (itemType : Type) : System.Collections.IEnumerable -> list<obj> =
        let itemsType = genericEnumerableTypeDefinition.MakeGenericType itemType
        let listOfItems = Gen.listOfSeq.MakeGenericMethod itemType
        fun collection ->
            let items =
                if itemsType.IsInstanceOfType collection then
                    listOfItems.Invoke (null, [| collection |]) :?> System.Collections.IEnumerable
                else
                    collection
            items |> Seq.cast<obj> |> Seq.toList

    /// Whether the items of a collection are the entries of a dictionary.
    let private isEntryType (itemType : Type) = ReflectionHelper.isConstructedFrom keyValuePairTypeDefinition itemType

    /// <summary>
    /// The type whose static <c>CreateRange</c> method builds the collection type: the builder type that the
    /// <see cref="T:System.Runtime.CompilerServices.CollectionBuilderAttribute"/> of the collection type names,
    /// as the immutable collections and their interfaces do, or the one that goes with an immutable dictionary type
    /// that names none.
    /// </summary>
    let private tryFindBuilderType (collectionType : Type) : Type voption =
        match collectionType.GetCustomAttribute<CollectionBuilderAttribute> () with
        | null when ReflectionHelper.isConstructedFrom typedefof<ImmutableSortedDictionary<_, _>> collectionType ->
            ValueSome typeof<ImmutableSortedDictionary>
        | null when ReflectionHelper.isConstructedFrom typedefof<IImmutableDictionary<_, _>> collectionType ->
            ValueSome typeof<ImmutableDictionary>
        | null -> ValueNone
        | attribute -> ValueSome attribute.BuilderType

    /// Closes a generic builder method over the items: a method with one type parameter over their type, and a method
    /// with two, as the builder of a dictionary has, over the types of the keys and the values of the entries.
    /// A builder can have a method whose constraints rule the items out, which does not build a collection of them.
    let private tryCloseOverItems (itemType : Type) (method : MethodInfo) : MethodInfo voption =
        try
            match method.GetGenericArguments().Length with
            | 1 -> ValueSome (method.MakeGenericMethod itemType)
            | 2 when isEntryType itemType -> ValueSome (method.MakeGenericMethod itemType.GenericTypeArguments)
            | _ -> ValueNone
        with :? ArgumentException ->
            // Reflection has no way to ask whether types meet the constraints of a method but to close it over them
            ValueNone

    /// <summary>
    /// Builds a collection through the <c>CreateRange</c> method of its builder type. The method that a collection builder
    /// attribute names takes a <see cref="T:System.ReadOnlySpan`1"/>, which reflection cannot pass.
    /// </summary>
    let private tryCollectionBuilderFactory (collectionType : Type) (itemType : Type) (items : obj list -> obj) =
        let itemsType = genericEnumerableTypeDefinition.MakeGenericType itemType
        tryFindBuilderType collectionType
        |> ValueOption.bind (fun builderType ->
            builderType.GetMethods (BindingFlags.Public ||| BindingFlags.Static)
            |> Array.where (fun method ->
                String.Equals (method.Name, "CreateRange", StringComparison.Ordinal)
                && method.GetParameters().Length = 1)
            // The builder of one collection type, unlike one of a generic collection type, has a method that is not generic
            |> Array.vchoose (fun method ->
                if method.IsGenericMethodDefinition then
                    tryCloseOverItems itemType method
                else
                    ValueSome method)
            |> Array.vtryFind (fun method ->
                Type.(=) (method.GetParameters().[0].ParameterType, itemsType)
                && collectionType.IsAssignableFrom method.ReturnType))
        |> ValueOption.map (fun method -> fun values -> method.Invoke (null, [| items values |]))

    /// <summary>
    /// Builds a collection through its public constructor that takes the items as an <see cref="T:System.Collections.Generic.IEnumerable`1"/>.
    /// </summary>
    let private tryEnumerableConstructorFactory (collectionType : Type) (itemType : Type) (items : obj list -> obj) =
        match collectionType.GetConstructor [| genericEnumerableTypeDefinition.MakeGenericType itemType |] with
        | null -> ValueNone
        | constructor -> ValueSome (fun values -> constructor.Invoke [| items values |])

    /// <summary>
    /// The public instance <c>Add</c> method of the parameter types that fills a collection. A static one adds nothing
    /// to the instance, and one that returns the collection type, as an immutable collection's does, leaves it unchanged,
    /// so only one that returns nothing or a <see cref="T:System.Boolean"/> counts. A generic one does not count either:
    /// nothing tells its type arguments, and it must not make the choice of another one ambiguous.
    /// </summary>
    let private tryFindAdd (collectionType : Type) (parameterTypes : Type array) : MethodInfo voption =
        let visibility = BindingFlags.Public ||| BindingFlags.Instance
        let candidates =
            collectionType.GetMethods visibility
            |> Array.filter (fun method ->
                String.Equals (method.Name, "Add", StringComparison.Ordinal)
                && not method.IsGenericMethodDefinition)
        // The binder refuses to choose from nothing
        if Array.isEmpty candidates then
            ValueNone
        else
            match Type.DefaultBinder.SelectMethod (visibility, candidates |> Array.map (fun add -> add :> MethodBase), parameterTypes, null) with
            | :? MethodInfo as add when
                Type.(=) (add.ReturnType, typeof<Void>)
                || Type.(=) (add.ReturnType, typeof<bool>)
                ->
                ValueSome add
            | _ -> ValueNone

    /// The Add method that a collection initializer calls for every item, with the function that gets its arguments
    /// from the item: the item itself, or the key and the value of a dictionary entry.
    let private tryFindItemAdd (collectionType : Type) (itemType : Type) : struct (MethodInfo * (obj -> obj array)) voption =
        match tryFindAdd collectionType [| itemType |] with
        | ValueSome add -> ValueSome (struct (add, Array.singleton))
        | ValueNone when isEntryType itemType ->
            tryFindAdd collectionType itemType.GenericTypeArguments
            |> ValueOption.map (fun add ->
                let key = nonNull (itemType.GetProperty "Key")
                let value = nonNull (itemType.GetProperty "Value")
                struct (add, fun entry -> [| key.GetValue entry; value.GetValue entry |]))
        | ValueNone -> ValueNone

    /// Builds a collection the way a collection initializer does: through its public parameterless constructor and
    /// an Add method for every item.
    let private tryCollectionInitializerFactory (collectionType : Type) (itemType : Type) =
        match collectionType.GetConstructor Type.EmptyTypes with
        | null -> ValueNone
        | constructor ->
            tryFindItemAdd collectionType itemType
            |> ValueOption.map (fun struct (add, getArguments) ->
                fun (values : obj list) ->
                    let collection = constructor.Invoke [||]
                    for value in values do
                        add.Invoke (collection, getArguments value) |> ignore
                    collection)

    /// The mutable list, set or dictionary that implements an interface or an abstract class.
    let private tryFindImplementation (collectionType : Type) (itemType : Type) : Type voption =
        [|
            typedefof<List<_>>.MakeGenericType itemType
            typedefof<HashSet<_>>.MakeGenericType itemType
            if isEntryType itemType then
                typedefof<Dictionary<_, _>>.MakeGenericType itemType.GenericTypeArguments
        |]
        |> Array.vtryFind (fun implementation -> collectionType.IsAssignableFrom implementation)

    /// Creates the function that builds a collection of the type from items of one of its item types.
    let private tryCreateFactoryOf (collectionType : Type) (itemType : Type) : voption<list<obj> -> obj> =
        let toArray (values : obj list) = ReflectionHelper.arrayOfList itemType values
        // The array that it builds is a vector, so a rectangular array or an array with another lower bound is not built
        if collectionType.IsSZArray then
            ValueSome toArray
        elif collectionType.IsAssignableFrom (typedefof<_ list>.MakeGenericType itemType) then
            let cons, nil = ReflectionHelper.listOfType itemType
            ValueSome (fun values -> List.foldBack cons values nil)
        else
            // The declared type comes first, as an interface like IImmutableList<T> names its builder itself
            tryCollectionBuilderFactory collectionType itemType toArray
            |> ValueOption.orElseWith (fun () ->
                let concreteType =
                    if collectionType.IsInterface || collectionType.IsAbstract then
                        tryFindImplementation collectionType itemType
                    else
                        ValueSome collectionType
                concreteType
                |> ValueOption.bind (fun concreteType ->
                    tryEnumerableConstructorFactory concreteType itemType toArray
                    |> ValueOption.orElseWith (fun () -> tryCollectionInitializerFactory concreteType itemType)))

    /// <summary>
    /// Creates the function that builds a collection of the type from the coerced items of a GraphQL list, which are of
    /// the list item type. A collection that has several item types is built for the first of those that take the items
    /// and that it can be built from.
    /// </summary>
    /// <remarks>
    /// It supports, in this order: vectors; the types an F# list is assignable to, such as
    /// <see cref="T:System.Collections.Generic.IReadOnlyList`1"/>, which get an F# list; types with a collection builder,
    /// such as the immutable collections and their interfaces; interfaces that
    /// <see cref="T:System.Collections.Generic.List`1"/>, <see cref="T:System.Collections.Generic.HashSet`1"/>
    /// or <see cref="T:System.Collections.Generic.Dictionary`2"/> implement, such as
    /// <see cref="T:System.Collections.Generic.IList`1"/>, <see cref="T:System.Collections.Generic.ISet`1"/>
    /// or <see cref="T:System.Collections.Generic.IDictionary`2"/>, which get one of them; types with a constructor
    /// that takes an <see cref="T:System.Collections.Generic.IEnumerable`1"/>, such as F# sets; and types with
    /// a collection initializer.
    /// </remarks>
    let tryCreateCollectionFactory (collectionType : Type) (listItemType : Type) : voption<list<obj> -> obj> =
        getCompatibleItemTypes collectionType listItemType
        |> Array.vtryPick (tryCreateFactoryOf collectionType)

    /// Whether a value of a type can be passed to a constructor parameter of another type. For the value of a list,
    /// the list item type names the items to copy, which a collection of several item types cannot tell by itself.
    let rec isAssignableWithUnwrap (listItemType : Type voption) (from: Type) (``to``: Type) =

        // A GraphQL list builds a collection of its own type, which input coercion then copies into
        // a constructor parameter of another collection type that it can build
        let checkCollections (``to``: Type) =
            listItemType
            |> ValueOption.exists (fun listItemType -> (tryCreateCollectionFactory ``to`` listItemType).IsSome)

        let actualFrom = unwrapOptions from
        let actualTo =
            if ReflectionHelper.isOptionType ``to`` ||
               ReflectionHelper.isValueOptionType ``to`` ||
               ReflectionHelper.isSkippableType ``to``
            then
                ``to``.GetGenericArguments()[0]
            else ``to``

        let result = actualFrom.IsAssignableTo actualTo || checkCollections actualTo
        if result then true
        elif actualFrom <> from || actualTo <> ``to`` then isAssignableWithUnwrap listItemType actualFrom actualTo
        else false

    let matchConstructor (t: Type) (fields: string []) =
        if FSharpType.IsRecord(t, true) then FSharpValue.PreComputeRecordConstructorInfo(t, true)
        else
            let constructors = t.GetConstructors(BindingFlags.NonPublic|||BindingFlags.Public|||BindingFlags.Instance)
            let inputFieldNames =
                fields
                |> Set.ofArray

            let constructorsWithParameters =
                constructors
                |> Seq.map (fun ctor -> struct(ctor, ctor.GetParameters()))
                // start from most complete constructors
                |> Seq.sortBy (fun struct(_, parameters) -> -parameters.Length)

            let getMandatoryParammeters = Seq.where isPrameterMandatory

            let struct(ctor, _) =
                seq {
                    // match all constructors with all parameters
                    yield! constructorsWithParameters |> Seq.map (fun struct(ctor, parameters) -> struct(ctor, parameters |> Seq.map (fun p -> p.Name)))
                    // match all constructors with non optional parameters
                    yield! constructorsWithParameters |> Seq.map (fun struct(ctor, parameters) -> struct(ctor, parameters |> getMandatoryParammeters |> Seq.map (fun p -> p.Name)))
                }
                // try match field with params by name
                // at last, default constructor should be used if defined
                |> Seq.find (fun struct(_, ctorParamsNames) -> Set.isSubset (Set.ofSeq ctorParamsNames) inputFieldNames)
            ctor

    let parseUnion (t: Type) (u: string) =
        if t.IsEnum then Enum.Parse(t, u, ignoreCase = true)
        else
            try
                match FSharpType.GetUnionCases(t, (BindingFlags.NonPublic ||| BindingFlags.Public))|> Array.filter(fun case -> case.Name.ToLower() = u.ToLower()) with
                | [|case|] -> FSharpValue.MakeUnion(case, [||], (BindingFlags.NonPublic ||| BindingFlags.Public))
                | _ -> null
            with _ -> null

