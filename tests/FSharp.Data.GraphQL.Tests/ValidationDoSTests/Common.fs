/// The schema, the documents and the limits that several files of these tests use
[<AutoOpen>]
module internal FSharp.Data.GraphQL.Tests.ValidationDoSTests.Common

open System

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Ast
open FSharp.Data.GraphQL.Types
open FSharp.Data.GraphQL.Validation
open FSharp.Data.GraphQL.Validation.Ast

type Item = { Name : string }

let ItemType = Define.InputObject<Item> ("Item", [ Define.Input ("name", StringType) ])

#nowarn "40"

let rec UserType : ObjectDef<obj> =
    DefineRec.Object<obj>(
        "User",
        fieldsFn =
            fun () -> [
                Define.Field ("id", StringType, (fun _ _ -> ""))
                Define.Field ("name", StringType, (fun _ _ -> ""))
                Define.Field ("email", StringType, (fun _ _ -> ""))
                Define.Field ("age", IntType, (fun _ _ -> 0))
                Define.Field ("address", StringType, (fun _ _ -> ""))
                Define.Field ("phone", StringType, (fun _ _ -> ""))
                Define.Field ("friend", UserType, (fun _ user -> user))
            ]
    )

and QueryType : ObjectDef<obj> =
    DefineRec.Object<obj>(
        "Query",
        fieldsFn =
            fun () -> [
                Define.Field ("hello", StringType, (fun _ _ -> ""))
                Define.Field ("field", QueryType, (fun _ root -> root))
                Define.Field ("me", UserType, (fun _ root -> root))
                Define.Field ("user", UserType, (fun _ root -> root))
                for name in [| "a"; "b"; "c"; "d"; "e" |] do
                    Define.Field (name, StringType, (fun _ _ -> ""))
                Define.Field ("list", StringType, [ Define.Input ("x", ListOf IntType) ], (fun _ _ -> ""))
                Define.Field ("items", StringType, [ Define.Input ("x", ListOf ItemType) ], (fun _ _ -> ""))
            ]
    )

#warnon "40"

let schema = Schema (QueryType)

let introspectionSchema = (schema :> ISchema).Introspected

let schemaInfo = SchemaInfo.FromIntrospectionSchema introspectionSchema

let getContext = Parser.parse >> getValidationContext schemaInfo

let validate = Parser.parse >> validateDocument introspectionSchema

/// A list that holds the list below it twice, so it has as many paths to its innermost list as two to the number of levels
let sharedLists (levels : int) (innermost : InputValue) =
    Seq.fold (fun (value : InputValue) _ -> ListValue [ value; value ]) innermost (seq { 1..levels })

/// Generous enough for slow CI machines, yet far below the minutes or hours that an exponential validation takes
let timeout = TimeSpan.FromSeconds 10.0

/// <summary>
/// Runs the function on a thread with a 1 MiB stack, the smallest default thread stack among the supported platforms,
/// and fails when the function does not complete within the timeout.
/// </summary>
let runIsolated (f : unit -> 'T) : 'T = runOnThread (1024 * 1024) timeout f

let errorMessages (result : ValidationResult<GQLProblemDetails>) =
    match result with
    | ValidationError errors -> [| for error in errors -> error.Message |]
    | Success ->
        fail "Expected validation errors, but the document is valid."
        [||]

/// The bytes the current thread allocates while the function runs
let allocatedBy (f : unit -> 'T) : struct ('T * int64) =
    let before = GC.GetAllocatedBytesForCurrentThread ()
    let result = f ()
    struct (result, GC.GetAllocatedBytesForCurrentThread () - before)

/// What validation may allocate for the documents of these tests, far less than the gigabytes that a quadratic one allocates
let allocationBudget = 64L * 1024L * 1024L
