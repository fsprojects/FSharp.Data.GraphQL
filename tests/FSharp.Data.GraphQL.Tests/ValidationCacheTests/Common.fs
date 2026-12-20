/// What the tests of the validation cache share: the schema that their documents are for, and the keys of the documents
[<AutoOpen>]
module internal FSharp.Data.GraphQL.Tests.ValidationCacheTests.Common

open System

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Parser
open FSharp.Data.GraphQL.Types
open FSharp.Data.GraphQL.Validation

/// <summary>A schema with the single field <c>f(x): Int</c>, whose argument <c>x</c> is the given one</summary>
let createSchema (argument : InputFieldDef) =
    Schema (Define.Object<unit>("Query", [ Define.Field ("f", IntType, "Returns 1", [ argument ], fun _ () -> 1) ]))

/// <summary>A schema with the single field <c>f(x: Int): Int</c>, so that a Boolean literal for <c>x</c> fails validation</summary>
let intArgumentSchema = createSchema (Define.Input ("x", Nullable IntType))

let introspected (schema : ISchema) = schema.Introspected

let keyOf (query : string) = ValidationResultKey (introspected intArgumentSchema, parse query)

/// How long a test waits for another thread before it fails
let timeout = TimeSpan.FromSeconds 10.0
