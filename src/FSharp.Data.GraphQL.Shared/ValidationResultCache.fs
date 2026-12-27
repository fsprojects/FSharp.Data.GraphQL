namespace FSharp.Data.GraphQL.Validation

open System
open System.Collections.Concurrent
open System.Collections.Generic
open System.Runtime.CompilerServices
open System.Security.Cryptography
open System.Text.Json.Serialization
open System.Threading
open Microsoft.Extensions.Caching.Memory

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Ast
open FSharp.Data.GraphQL.Types.Introspection

/// <summary>
/// Computes the hash codes by which validation results are cached, and the size of documents.
/// </summary>
/// <remarks>
/// <para>
/// The structural hash code of a document cannot be used: it is the same in every process and its literals collide
/// trivially, as <c>0</c> and <c>4294967297</c> do, so a client could send many different documents sharing one hash code
/// and make every cache lookup compare the document with all of them. Here every value is mixed into the hash code in
/// full, together with a secret seed chosen once per process.
/// </para>
/// <para>
/// <see cref="T:System.HashCode"/> has a random seed too, but it takes values by their own 32-bit hash codes, which are the same
/// for these two literals, and .NET Standard 2.0, which the client provider is built for, does not have it.
/// </para>
/// <para>
/// What is mixed in has to tell documents apart whatever their values are, so every list is preceded by its length: with
/// the length at the end, the items of one list could be taken for the items and the length of another.
/// </para>
/// </remarks>
module internal DocumentHashing =

    let private seed =
        let bytes = Array.zeroCreate<byte> 8
        use random = RandomNumberGenerator.Create ()
        random.GetBytes bytes
        BitConverter.ToUInt64 (bytes, 0)

    /// <summary>
    /// Mixes a value into a hash state.
    /// </summary>
    /// <remarks>
    /// The finalizer of SplitMix64 is a bijection in which every bit of the result depends on every bit of the state and
    /// of the value, so which documents share a hash code depends on the secret seed the state starts from.
    /// </remarks>
    let mix (state : uint64) (value : uint64) =
        let mutable z = (state ^^^ value) * 0x9E3779B97F4A7C15UL
        z <- (z ^^^ (z >>> 30)) * 0xBF58476D1CE4E5B9UL
        z <- (z ^^^ (z >>> 27)) * 0x94D049BB133111EBUL
        z ^^^ (z >>> 31)

    /// The average memory of a node of a parsed document, without the characters of its strings, in bytes. On .NET 10,
    /// parsed documents take between 0.6 and 1.2 times the estimate it gives: more for plain fields, less for arguments
    /// and directives
    [<Literal>]
    let private NodeBytes = 128L

    [<Sealed>]
    type private Accumulator () =
        let mutable state = seed
        let mutable size = 0L

        member _.State = state
        member _.Size = size

        member _.Add (value : uint64) = state <- mix state value

        // String hash codes are themselves randomized per process on .NET; .NET Framework does not randomize them, but
        // only the client provider runs there, hashing documents written by the developer rather than sent by clients.
        // A string takes two bytes per character, which the size counts: a single literal can be as large as the document
        member this.Add (value : string) =
            size <- size + 2L * int64 value.Length
            this.Add (uint64 (StringComparer.Ordinal.GetHashCode value))

        /// Adds a node of the document, identified by its kind, and counts its memory
        member this.Node (kind : uint64) =
            size <- size + NodeBytes
            this.Add kind

    let private addOptional (acc : Accumulator) (value : string voption) =
        match value with
        | ValueSome value ->
            acc.Add 1UL
            acc.Add value
        | ValueNone -> acc.Add 0UL

    // Inlined together with the function it is given, which otherwise is a closure allocated for every list of the document
    let inline private addList (acc : Accumulator) ([<InlineIfLambda>] add : 'T -> unit) (items : 'T list) =
        acc.Add (uint64 items.Length)
        for item in items do
            add item

    let rec private addType (acc : Accumulator) (inputType : InputType) =
        match inputType with
        | NamedType name ->
            acc.Node 1UL
            acc.Add name
        | ListType inner ->
            acc.Node 2UL
            addType acc inner
        | NonNullType inner ->
            acc.Node 3UL
            addType acc inner

    let rec private addValue (acc : Accumulator) (value : InputValue) =
        match value with
        | IntValue value ->
            acc.Node 4UL
            acc.Add (uint64 value)
        | FloatValue value ->
            acc.Node 5UL
            // Document equality holds 0.0 equal to -0.0, so they must hash alike; it never holds a document with a NaN
            // equal to any other, so hashing every NaN alike only saves telling their payloads apart
            let bits =
                if value = 0.0 then 0L
                elif Double.IsNaN value then BitConverter.DoubleToInt64Bits Double.NaN
                else BitConverter.DoubleToInt64Bits value
            acc.Add (uint64 bits)
        | BooleanValue value ->
            acc.Node 6UL
            acc.Add (if value then 1UL else 0UL)
        | StringValue value ->
            acc.Node 7UL
            acc.Add value
        | NullValue -> acc.Node 8UL
        | EnumValue name ->
            acc.Node 9UL
            acc.Add name
        | ListValue items ->
            acc.Node 10UL
            addList acc (addValue acc) items
        | ObjectValue fields ->
            acc.Node 11UL
            acc.Add (uint64 fields.Count)
            fields
            |> Map.iter (fun name field ->
                acc.Add name
                addValue acc field
            )
        | VariableName name ->
            acc.Node 12UL
            acc.Add name

    let private addArgument (acc : Accumulator) (argument : Argument) =
        acc.Node 13UL
        acc.Add argument.Name
        addValue acc argument.Value

    let private addDirective (acc : Accumulator) (directive : Directive) =
        acc.Node 14UL
        acc.Add directive.Name
        addList acc (addArgument acc) directive.Arguments

    let rec private addSelection (acc : Accumulator) (selection : Selection) =
        match selection with
        | Field field ->
            acc.Node 15UL
            addOptional acc field.Alias
            acc.Add field.Name
            addList acc (addArgument acc) field.Arguments
            addList acc (addDirective acc) field.Directives
            addList acc (addSelection acc) field.SelectionSet
        | FragmentSpread spread ->
            acc.Node 16UL
            acc.Add spread.Name
            addList acc (addDirective acc) spread.Directives
        | InlineFragment fragment ->
            acc.Node 17UL
            addFragment acc fragment

    and private addFragment (acc : Accumulator) (fragment : FragmentDefinition) =
        addOptional acc fragment.Name
        addOptional acc fragment.TypeCondition
        addList acc (addDirective acc) fragment.Directives
        addList acc (addSelection acc) fragment.SelectionSet

    let private addVariable (acc : Accumulator) (variable : VariableDefinition) =
        acc.Node 18UL
        acc.Add variable.VariableName
        addType acc variable.Type
        match variable.DefaultValue with
        | Some value ->
            acc.Add 1UL
            addValue acc value
        | None -> acc.Add 0UL

    let private addDefinition (acc : Accumulator) (definition : Definition) =
        match definition with
        | OperationDefinition operation ->
            acc.Node 19UL
            acc.Add (
                match operation.OperationType with
                | OperationType.Query -> 0UL
                | OperationType.Mutation -> 1UL
                | OperationType.Subscription -> 2UL
            )
            addOptional acc operation.Name
            addList acc (addVariable acc) operation.VariableDefinitions
            addList acc (addDirective acc) operation.Directives
            addList acc (addSelection acc) operation.SelectionSet
        | FragmentDefinition fragment ->
            acc.Node 20UL
            addFragment acc fragment

    /// Returns the hash code of the document, seeded per process, and its size: the estimated memory of the parsed
    /// document, in bytes
    let hashAndMeasure (document : Document) =
        let acc = Accumulator ()
        acc.Node 0UL
        addList acc (addDefinition acc) document.Definitions
        struct (acc.State, acc.Size)

/// <summary>
/// Gives each instance of an introspection and of a type map a number, by which a <see cref="ValidationResultKey"/>
/// identifies what a document is validated against.
/// </summary>
/// <remarks>
/// A cache holds a key until its entry expires or is evicted, and a schema takes far more memory than the documents and
/// errors whose size a cache bounds. A key that referred to its schema would keep alive every schema that an application has
/// replaced, per tenant or when reloading it, with memory that the cache does not count. The numbers are never given
/// again, so two keys have the same number only for the same instance.
/// </remarks>
module private SchemaNumbering =

    let private numbers = ConditionalWeakTable<obj, obj> ()

    let mutable private last = 0L

    let private createNumber =
        ConditionalWeakTable<obj, obj>.CreateValueCallback (fun _ -> box (Interlocked.Increment &last))

    /// Returns the number of the instance, which it keeps for as long as the instance lives
    let numberOf (instance : obj) = unbox<int64> (numbers.GetValue (instance, createNumber))

/// <summary>
/// Identifies the result of validating a GraphQL document against a schema.
/// </summary>
/// <remarks>
/// <para>
/// Two keys are equal only when they are for the same instances of the introspection and of the types of a schema, hold
/// structurally equal documents and are for the same number of reported errors, so a cache never serves the result of one
/// document for another, nor the result for one schema for another, nor the errors that one executor reports for those of
/// another. Two schemas can share an introspection while their types differ in what it does not tell, such as the literals
/// that a scalar accepts.
/// </para>
/// <para>
/// These two are all that a validation reads from a schema. The schema itself is not a part of the key, because it can
/// change: a request can read the introspection before a change and the types after it. The result for that combination has
/// a key of its own, so it is not served to the requests that read both before the change or both after it.
/// </para>
/// <para>
/// Hash codes only bucket the keys: to find a key, a cache compares it with every key of the same hash code. If clients
/// could craft documents sharing one, each request would be compared with all of their documents, and a few thousand of
/// them would take more time than the validation that the cache saves. The hash code is therefore computed from every
/// value of the document and from a secret seed chosen per process, which a client cannot know. It is computed once, when
/// the key is created.
/// </para>
/// <para>
/// A key keeps its document alive for as long as a cache holds the key; <see cref="ValidationResultKey.DocumentSize"/>
/// measures it, so that a cache can bound the memory it holds. It does not keep its schema alive, which a cache does not
/// measure and an application may replace while the cache still holds the key.
/// </para>
/// <para>
/// It is a class, because an <see cref="IMemoryCache"/> takes its keys as objects and would box a struct at every use.
/// </para>
/// </remarks>
[<Sealed>]
type ValidationResultKey =
    /// The number of the introspection the document is validated against, which identifies its instance: hashing or
    /// comparing its structure would take time proportional to the size of the whole schema on every request, and holding
    /// the instance would keep a schema alive that the application has dropped.
    val private introspectionNumber : int64

    /// The number of the instance of the types the document is validated against, or zero for a schema that is known by its
    /// introspection only
    val private typeMapNumber : int64

    /// The number of errors that the validation of the document reports, which its result depends on. It is not a part of the
    /// hash code: a server uses a few such numbers at most, so it only has to tell a few keys of one document apart.
    val private maxValidationErrors : int

    /// The validated document, compared structurally.
    val Document : Document

    /// The estimated memory of the parsed document, in bytes: a fixed amount for each of its definitions, selections,
    /// arguments, directives, values, variables and type references, and two bytes for each character of its names and
    /// strings.
    val DocumentSize : int64

    val private hashCode : int

    private new (introspection : IntrospectionSchema, typeMapNumber : int64, document : Document, maxValidationErrors : int) =
        let struct (documentHash, documentSize) = DocumentHashing.hashAndMeasure document
        let introspectionNumber = SchemaNumbering.numberOf introspection
        let hash = DocumentHashing.mix (DocumentHashing.mix documentHash (uint64 introspectionNumber)) (uint64 typeMapNumber)
        {
            introspectionNumber = introspectionNumber
            typeMapNumber = typeMapNumber
            maxValidationErrors = maxValidationErrors
            Document = document
            DocumentSize = documentSize
            hashCode = int hash ^^^ int (hash >>> 32)
        }

    /// <summary>Creates the key of the result of validating the document against the schema.</summary>
    /// <param name="introspection">
    /// The introspection of the schema that the validation uses. A schema that changes returns another one, so it is read from
    /// <see cref="Types.ISchema.Introspected"/> once, for both the key and the validation.
    /// </param>
    /// <param name="typeMap">
    /// The types of the schema that the validation uses, read from <see cref="Types.ISchema.TypeMap"/> once for the same reason.
    /// </param>
    /// <param name="document">The validated document.</param>
    /// <param name="maxValidationErrors">The number of errors that the validation of the document reports.</param>
    new (introspection : IntrospectionSchema, typeMap : Types.TypeMap, document : Document, maxValidationErrors : int) =
        ValidationResultKey (introspection, SchemaNumbering.numberOf typeMap, document, maxValidationErrors)

    /// <summary>
    /// Creates the key of the result of validating the document against a schema that is known by its introspection only,
    /// such as the schema of a server on its client. That validation reports
    /// <see cref="DocumentLimitsDefaults.MaxValidationErrors"/> errors.
    /// </summary>
    /// <param name="schema">The introspection of the schema the document is validated against.</param>
    /// <param name="document">The validated document.</param>
    new (schema : IntrospectionSchema, document : Document) =
        ValidationResultKey (schema, 0L, document, DocumentLimitsDefaults.MaxValidationErrors)

    /// <summary>Creates a key with the given hash code, so that tests can make the keys of different documents collide.</summary>
    /// <param name="schema">The introspection of the schema the document is validated against.</param>
    /// <param name="document">The validated document.</param>
    /// <param name="hashCode">The hash code of the key.</param>
    internal new (schema : IntrospectionSchema, document : Document, hashCode : int) =
        let struct (_, documentSize) = DocumentHashing.hashAndMeasure document
        {
            introspectionNumber = SchemaNumbering.numberOf schema
            typeMapNumber = 0L
            maxValidationErrors = DocumentLimitsDefaults.MaxValidationErrors
            Document = document
            DocumentSize = documentSize
            hashCode = hashCode
        }

    /// <summary>
    /// Indicates whether both keys are for the same instances of the introspection and of the types and for the same number of
    /// reported errors, and hold structurally equal documents.
    /// </summary>
    /// <param name="other">The key to compare with.</param>
    member key.Equals (other : ValidationResultKey | null) =
        match other with
        | null -> false
        | other ->
            key.hashCode = other.hashCode
            && key.introspectionNumber = other.introspectionNumber
            && key.typeMapNumber = other.typeMapNumber
            && key.maxValidationErrors = other.maxValidationErrors
            // Requests with the same query text usually parse it again, which makes equal documents that are not the same instance
            && (obj.ReferenceEquals (key.Document, other.Document)
                || EqualityComparer<Document>.Default.Equals (key.Document, other.Document))

    /// <inheritdoc />
    override key.Equals (other : obj) =
        match other with
        | :? ValidationResultKey as other -> key.Equals other
        | _ -> false

    /// <inheritdoc />
    override key.GetHashCode () = key.hashCode

    interface IEquatable<ValidationResultKey> with
        /// <inheritdoc />
        member key.Equals other = key.Equals other

/// Measures the validation results that a cache holds
module private ValidationResultSize =

    /// The average memory of an error without the characters of its message and the segments of its path, in bytes. Measured
    /// on .NET 10
    [<Literal>]
    let private ErrorBytes = 360L

    /// The memory of a segment of a path without the characters of its name, in bytes
    [<Literal>]
    let private PathSegmentBytes = 32L

    /// Returns the estimated memory of the path, in bytes. It returns nothing if a segment is neither a name nor an index, as
    /// the size of a value of another type is not known
    let private measurePath (path : FieldPath) =
        let rec sum total (segments : FieldPath) =
            match segments with
            | [] -> ValueSome total
            // Validation shares its names with the document, but a producer of a caller can put any string here
            | (:? string as name) :: others -> sum (total + PathSegmentBytes + 2L * int64 name.Length) others
            | (:? int) :: others -> sum (total + PathSegmentBytes) others
            | _ -> ValueNone
        sum 0L path

    /// Indicates whether the extensions of an error hold nothing but its kind, which the memory of an error counts
    let private isKindOnly (extensions : IReadOnlyDictionary<string, obj> Skippable) =
        match extensions with
        | Skip -> true
        | Include extensions ->
            match extensions.TryGetValue CustomErrorFields.Kind with
            | true, (:? ErrorKind) -> extensions.Count = 1
            | _ -> false

    /// Returns the estimated memory of the errors of the result, in bytes. It returns nothing if an error holds more than
    /// validation reports, which is a message, a path of names and indexes and the kind of the error: an exception, locations,
    /// other extensions or other values in a path have no size that can be estimated, as they are of any type and number
    let measure (result : ValidationResult<GQLProblemDetails>) =
        let rec sum total (errors : GQLProblemDetails list) =
            match errors with
            | [] -> ValueSome total
            | error :: others when error.Exception.IsNone && error.Locations.IsSkip && isKindOnly error.Extensions ->
                match error.Path |> Skippable.defaultValue [] |> measurePath with
                | ValueSome pathBytes -> sum (total + ErrorBytes + 2L * int64 error.Message.Length + pathBytes) others
                | ValueNone -> ValueNone
            | _ -> ValueNone

        match result with
        | Success -> ValueSome 0L
        | ValidationError errors -> sum 0L errors

/// Produces the result of a validation for a cache that holds no result for its key.
type ValidationResultProducer = unit -> ValidationResult<GQLProblemDetails>

/// <summary>
/// A cache of the results of validating documents against schemas.
/// </summary>
/// <remarks>
/// An implementation must serve a result only for a key equal to the one it was produced for, by
/// <see cref="ValidationResultKey.Equals(ValidationResultKey)"/>; a hash code alone never identifies a document.
/// </remarks>
type IValidationResultCache =
    /// <summary>Returns the cached result for the key, or caches and returns the result of the producer.</summary>
    /// <param name="producer">Validates the document of the key against its schema.</param>
    /// <param name="key">The document, the schema and the number of reported errors to get the validation result for.</param>
    abstract GetOrAdd : producer : ValidationResultProducer -> key : ValidationResultKey -> ValidationResult<GQLProblemDetails>

/// <summary>
/// A cache of validation results held in an <see cref="IMemoryCache"/>.
/// </summary>
/// <remarks>
/// <para>
/// An entry expires once it was not used for the sliding expiration, counted from when its validation finished.
/// Concurrent requests for a key that is not cached share a single validation, whether its result ends up cached or not;
/// a validation that throws is run again by the next request.
/// </para>
/// <para>
/// The cache holds the documents of its keys and the errors found in them, so every entry declares their estimated memory
/// in bytes as its size. A cache created without an <see cref="IMemoryCache"/> owns one that limits the total of those
/// sizes, which bounds the memory that clients can make it hold by sending distinct documents. An entry that does not fit
/// is not cached, but makes the memory cache evict the least recently used entries in the background, so that the next one
/// fits.
/// </para>
/// <para>
/// An entry larger than <see cref="MemoryValidationResultCache.MaximumEntryShare"/> of the size limit is never cached, and
/// its document is validated on every request. Otherwise a few large documents could push out all the others. A full cache
/// evicts that share of its limit at a time too, so an entry that is allowed has room after one eviction.
/// </para>
/// <para>
/// The size of the errors covers what validation reports in them: a message, a path and the kind of the error. A result
/// that a producer fills with more, such as an exception, locations or other extensions, is returned to the requests for it
/// but never cached, as its memory is not known, and the size limit would not bound it.
/// </para>
/// <para>
/// An <see cref="IMemoryCache"/> passed in is used as it is configured, so give it a
/// <see cref="MemoryCacheOptions.SizeLimit"/> in bytes: without one it grows with every distinct document clients send.
/// Set its <see cref="MemoryCacheOptions.CompactionPercentage"/> to
/// <see cref="MemoryValidationResultCache.MaximumEntryShare"/> as well: with the smaller default, large entries may find no
/// room in a full cache. A memory cache with a size limit requires every entry to declare its size, and in the same unit,
/// so pass one that holds validation results only, such as a keyed service, rather than the cache the rest of the
/// application shares. Pass its size limit to the constructor too, as the memory cache does not tell it, so that the
/// entries that are too large are not offered to it.
/// </para>
/// </remarks>
type MemoryValidationResultCache private (cache : IMemoryCache, slidingExpiration : TimeSpan, sizeLimit : int64 voption) =

    static let maximumEntryShare = 0.25

    static let createOwnCache (sizeLimit : int64) : IMemoryCache =
        // A compaction makes room for the largest entry that is allowed
        new MemoryCache (MemoryCacheOptions (SizeLimit = Nullable sizeLimit, CompactionPercentage = maximumEntryShare))

    do
        nullArgCheck (nameof cache) cache |> ignore
        if slidingExpiration <= TimeSpan.Zero then
            raise (ArgumentOutOfRangeException (nameof slidingExpiration, slidingExpiration, "The sliding expiration must be positive."))
        match sizeLimit with
        | ValueSome limit when limit <= 0L ->
            raise (ArgumentOutOfRangeException (nameof sizeLimit, limit, "The size limit must be positive."))
        | _ -> ()

    /// The validations running now. A memory cache does not run the factory of a key once for concurrent requests, so the
    /// requests for a key share its validation here, and only a finished result is put into the memory cache: a
    /// validation in flight can neither expire nor be evicted, however long it takes and however full the cache is.
    let flights = ConcurrentDictionary<ValidationResultKey, Lazy<ValidationResult<GQLProblemDetails>>> ()

    /// Lets tests know that a request holds the validation it is about to run or to wait for.
    let mutable flightJoined : unit -> unit = ignore

    let tryGet (key : ValidationResultKey) =
        match cache.TryGetValue key with
        | true, (:? ValidationResult<GQLProblemDetails> as result) -> ValueSome result
        | _ -> ValueNone

    let maximumEntrySize =
        sizeLimit
        |> ValueOption.map (fun limit -> int64 (float limit * maximumEntryShare))

    let store (key : ValidationResultKey) (result : ValidationResult<GQLProblemDetails>) =
        match ValidationResultSize.measure result with
        // The size limit would not bound the memory that such a result takes, so it is not cached
        | ValueNone -> ()
        | ValueSome errorsSize ->
            let size = key.DocumentSize + errorsSize
            // A memory cache compacts itself whenever an entry does not fit, so an entry that is too large is not offered at
            // all: it would evict other entries on every request
            if maximumEntrySize |> ValueOption.forall (fun maximum -> size <= maximum) then
                // The entry is added when it is disposed
                use entry = cache.CreateEntry key
                entry.SlidingExpiration <- Nullable slidingExpiration
                entry.Size <- Nullable size
                entry.Value <- result

    let validate (producer : ValidationResultProducer) (key : ValidationResultKey) =
        let flight =
            Lazy<ValidationResult<GQLProblemDetails>> (
                (fun () ->
                    try
                        // A flight that finished after this request looked the key up, and before it started its own,
                        // has stored the result already
                        match tryGet key with
                        | ValueSome result -> result
                        | ValueNone ->
                            let result = producer ()
                            store key result
                            result
                    finally
                        // The evaluation ends its flight, whichever request runs it, after the result is stored, so
                        // that a request finding no flight finds the result instead. The flight of a validation that
                        // threw ends too: the requests sharing it get its exception, and the next one validates again.
                        // No flight can have replaced this one, as only this removes it
                        flights.TryRemove key |> ignore
                ),
                LazyThreadSafetyMode.ExecutionAndPublication
            )
        let shared = flights.GetOrAdd (key, flight)
        flightJoined ()
        shared.Value

    /// The sliding expiration of a cache created without one: 30 seconds.
    static member DefaultSlidingExpiration = TimeSpan.FromSeconds 30.0

    /// The size limit of a cache created without arguments: 16 MiB of estimated memory, a few thousand typical documents.
    static member DefaultSizeLimit = 16L * 1024L * 1024L

    /// The largest part of the size limit that the entry of one document can take: a quarter.
    static member MaximumEntryShare = maximumEntryShare

    /// Called by each request once it holds the validation it is about to run or to wait for
    member internal _.FlightJoined
        with set (value : unit -> unit) = flightJoined <- value

    /// <summary>
    /// Creates a cache that owns its memory cache, with the <see cref="MemoryValidationResultCache.DefaultSlidingExpiration"/>
    /// and the <see cref="MemoryValidationResultCache.DefaultSizeLimit"/>.
    /// </summary>
    new () = MemoryValidationResultCache (MemoryValidationResultCache.DefaultSlidingExpiration, MemoryValidationResultCache.DefaultSizeLimit)

    /// <summary>Creates a cache that owns its memory cache.</summary>
    /// <param name="slidingExpiration">How long an entry stays cached after it was last used.</param>
    /// <param name="sizeLimit">The maximum total size of the cached documents and their errors, in bytes of estimated memory.</param>
    new (slidingExpiration : TimeSpan, sizeLimit : int64) =
        MemoryValidationResultCache (createOwnCache sizeLimit, slidingExpiration, ValueSome sizeLimit)

    /// <summary>
    /// Creates a cache that holds its entries in the given memory cache, with the
    /// <see cref="MemoryValidationResultCache.DefaultSlidingExpiration"/>.
    /// </summary>
    /// <param name="cache">The memory cache to hold the validation results in, which should have a size limit in bytes.</param>
    new (cache : IMemoryCache) = MemoryValidationResultCache (cache, MemoryValidationResultCache.DefaultSlidingExpiration, ValueNone)

    /// <summary>Creates a cache that holds its entries in the given memory cache.</summary>
    /// <param name="cache">The memory cache to hold the validation results in, which should have a size limit in bytes.</param>
    /// <param name="slidingExpiration">How long an entry stays cached after it was last used.</param>
    new (cache : IMemoryCache, slidingExpiration : TimeSpan) = MemoryValidationResultCache (cache, slidingExpiration, ValueNone)

    /// <summary>
    /// Creates a cache that holds its entries in the given memory cache, and does not offer it the entries that exceed
    /// <see cref="MemoryValidationResultCache.MaximumEntryShare"/> of its size limit.
    /// </summary>
    /// <param name="cache">The memory cache to hold the validation results in.</param>
    /// <param name="slidingExpiration">How long an entry stays cached after it was last used.</param>
    /// <param name="sizeLimit">The size limit of <paramref name="cache"/>, in bytes of estimated memory.</param>
    new (cache : IMemoryCache, slidingExpiration : TimeSpan, sizeLimit : int64) =
        MemoryValidationResultCache (cache, slidingExpiration, ValueSome sizeLimit)

    interface IValidationResultCache with
        /// <inheritdoc />
        member _.GetOrAdd producer key =
            match tryGet key with
            | ValueSome result -> result
            | ValueNone -> validate producer key
