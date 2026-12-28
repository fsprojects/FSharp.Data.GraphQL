/// The keys of the cache: when two of them are equal, and the memory that their documents take
module FSharp.Data.GraphQL.Tests.ValidationCacheTests.KeyTests

open System
open System.Runtime.CompilerServices
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Ast
open FSharp.Data.GraphQL.Parser
open FSharp.Data.GraphQL.Types
open FSharp.Data.GraphQL.Types.Introspection
open FSharp.Data.GraphQL.Validation

[<Fact>]
let ``Keys of documents with colliding structural hash codes are different`` () =
    let schema = introspected intArgumentSchema
    let zero = parse "{ f(x: 0) }"
    let colliding = parse "{ f(x: 4294967297) }"
    // The test requires documents with equal structural hash codes
    Assert.Equal (zero.GetHashCode (), colliding.GetHashCode ())

    Assert.NotEqual (ValidationResultKey (schema, zero), ValidationResultKey (schema, colliding))

[<Fact>]
let ``Keys of different documents with equal hash codes are different`` () =
    // A hash code only buckets the keys, and any two keys can share one, so equality must compare the documents
    let schema = introspected intArgumentSchema
    let first = ValidationResultKey (schema, parse "{ f(x: 1) }", 42)
    let second = ValidationResultKey (schema, parse "{ f(x: 2) }", 42)
    // The test requires keys with equal hash codes
    Assert.Equal (first.GetHashCode (), second.GetHashCode ())

    Assert.NotEqual (first, second)

[<Fact>]
let ``Cache keeps the results of different documents with equal hash codes apart`` () =
    // A cache that identified a result by the hash code of its key would give the invalid document the result of the valid one
    let schema = introspected intArgumentSchema
    let valid = ValidationResultKey (schema, parse "{ f(x: 1) }", 42)
    let invalid = ValidationResultKey (schema, parse "{ f(x: true) }", 42)
    let cache = MemoryValidationResultCache () :> IValidationResultCache
    let validate (key : ValidationResultKey) =
        cache.GetOrAdd (fun () -> Validation.Ast.validateDocument schema key.Document) key

    let validResult = validate valid
    let invalidResult = validate invalid

    Assert.True (validResult.IsSuccess, $"Expected the valid document to pass validation, but got %A{validResult}")
    Assert.True (invalidResult.IsValidationError, $"Expected the invalid document to fail validation, but got %A{invalidResult}")

[<Fact>]
let ``Keys of equal documents parsed separately are equal`` () =
    let query =
        "query Q($v: Int) { a: f(x: $v) @include(if: true) ...F } fragment F on Query { f(x: [1.5, \"s\", { y: null }]) }"

    let first = keyOf query
    let second = keyOf query

    Assert.Equal (first, second)
    Assert.Equal (first.GetHashCode (), second.GetHashCode ())

[<Fact>]
let ``Keys of one document and two schema instances are different`` () =
    let document = parse "{ f(x: 1) }"
    let first = introspected (createSchema (Define.Input ("x", Nullable IntType)))
    let second = introspected (createSchema (Define.Input ("x", Nullable IntType)))
    // The test requires structurally equal schemas
    Assert.Equal (first, second)

    Assert.NotEqual (ValidationResultKey (first, document), ValidationResultKey (second, document))

[<Fact>]
let ``Keys of one document and two schema instances with equal hash codes are different`` () =
    // A hash code only buckets the keys, and any two keys can share one, so equality must compare the schemas
    let document = parse "{ f(x: 1) }"
    let first = ValidationResultKey (introspected (createSchema (Define.Input ("x", Nullable IntType))), document, 42)
    let second = ValidationResultKey (introspected (createSchema (Define.Input ("x", Nullable IntType))), document, 42)
    // The test requires keys with equal hash codes
    Assert.Equal (first.GetHashCode (), second.GetHashCode ())

    Assert.NotEqual (first, second)

[<Fact>]
let ``Keys of one document and one introspection with two instances of the types are different`` () =
    let schema = createSchema (Define.Input ("x", Nullable IntType)) :> ISchema
    let otherSchema = createSchema (Define.Input ("x", Nullable IntType)) :> ISchema
    let document = parse "{ f(x: 1) }"
    let keyFor (typeMap : TypeMap) =
        ValidationResultKey (schema.Introspected, typeMap, document, DocumentLimitsDefaults.MaxValidationErrors)

    Assert.NotEqual (keyFor schema.TypeMap, keyFor otherSchema.TypeMap)
    Assert.NotEqual (keyFor schema.TypeMap, ValidationResultKey (schema.Introspected, document))
    Assert.Equal (keyFor schema.TypeMap, keyFor schema.TypeMap)

[<Fact>]
let ``Keys of one document and two numbers of reported errors are different`` () =
    let schema = createSchema (Define.Input ("x", Nullable IntType)) :> ISchema
    let document = parse "{ f(x: 1) }"
    let keyFor maxValidationErrors = ValidationResultKey (schema.Introspected, schema.TypeMap, document, maxValidationErrors)
    let first = keyFor 5
    let second = keyFor 10
    // Only the equality of the keys tells the numbers apart
    Assert.Equal (first.GetHashCode (), second.GetHashCode ())

    Assert.NotEqual (first, second)
    Assert.Equal (first, keyFor 5)

/// Creates the key of a schema that nothing else refers to, with weak references to the introspection and to the types of the
/// schema
[<MethodImpl(MethodImplOptions.NoInlining)>]
let private keyOfDroppedSchema () =
    let schema = createSchema (Define.Input ("x", Nullable IntType)) :> ISchema
    let introspection = schema.Introspected
    let typeMap = schema.TypeMap
    let key = ValidationResultKey (introspection, typeMap, parse "{ f(x: 1) }", DocumentLimitsDefaults.MaxValidationErrors)
    struct (WeakReference<IntrospectionSchema> introspection, WeakReference<TypeMap> typeMap, key)

[<Fact>]
let ``Key does not keep its schema alive`` () =
    // A cache holds the keys of its entries after the application has dropped a schema, and the schema takes far more memory
    // than the documents and errors that the cache counts
    let struct (introspection, typeMap, key) = keyOfDroppedSchema ()

    GC.Collect ()
    GC.WaitForPendingFinalizers ()
    GC.Collect ()

    let isIntrospectionAlive, _ = introspection.TryGetTarget ()
    let areTypesAlive, _ = typeMap.TryGetTarget ()
    Assert.False (isIntrospectionAlive, "Expected the introspection of the schema to be collected while its key is alive")
    Assert.False (areTypesAlive, "Expected the types of the schema to be collected while its key is alive")
    GC.KeepAlive key

/// <summary>Creates the key of the document <c>{ f(x: value) }</c>, whatever of the value the parser can read</summary>
let private keyOfValue (value : InputValue) =
    let field = {
        Alias = ValueNone
        Name = "f"
        Arguments = [ { Name = "x"; Value = value } ]
        Directives = []
        SelectionSet = []
    }
    let operation = {
        OperationType = Query
        Name = ValueNone
        VariableDefinitions = []
        Directives = []
        SelectionSet = [ Field field ]
    }
    ValidationResultKey (introspected intArgumentSchema, { Definitions = [ OperationDefinition operation ] })

[<Fact>]
let ``Nested lists and objects with different items have different hash codes`` () =
    let nulls = List.replicate 4 NullValue
    // A float is mixed into the hash code by its bits, which are the number ten here
    let ten = FloatValue (BitConverter.Int64BitsToDouble 10L)

    // The items of each list are the same values as the items and the lengths of the other one. While the length of a list
    // was mixed in after its items, both gave the same sequence of values, so the hash codes were equal with any seed
    let first = keyOfValue (ListValue [ ListValue nulls; ListValue [ ten; ListValue [ yield! nulls; IntValue 4L ] ] ])
    let second = keyOfValue (ListValue [ ListValue [ yield! nulls; IntValue 10L ]; ListValue [ ListValue nulls; IntValue 5L ] ])
    Assert.NotEqual (first.GetHashCode (), second.GetHashCode ())

    let inner = keyOfValue (ObjectValue (Map [ "a", ObjectValue (Map [ "b", NullValue ]) ]))
    let outer = keyOfValue (ObjectValue (Map [ "a", ObjectValue Map.empty; "b", NullValue ]))
    Assert.NotEqual (inner.GetHashCode (), outer.GetHashCode ())

[<Fact>]
let ``Document size estimates the memory of the nodes and strings of the document`` () =
    let withInt = keyOf "{ f(x: 1) }"

    // The documents have the same nodes, with an Int and a String value for x, so they differ by the characters of the
    // string, two bytes each: a document with a single large literal must count as large
    let characters = String ('s', 100_000)
    let withString = keyOf $"{{ f(x: \"%s{characters}\") }}"
    Assert.Equal (200_000L, withString.DocumentSize - withInt.DocumentSize)

    let complex =
        keyOf "query Q($v: [Int!]) { a: f(x: $v) @include(if: true) ...F } fragment F on Query { f }"
    Assert.True (
        complex.DocumentSize > withInt.DocumentSize,
        $"Expected a document with more nodes to be larger, but got %d{complex.DocumentSize} and %d{withInt.DocumentSize}"
    )
