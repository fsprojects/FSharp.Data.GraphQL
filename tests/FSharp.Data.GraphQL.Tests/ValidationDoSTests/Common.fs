/// The schema, the documents and the limits that several files of these tests use
[<AutoOpen>]
module internal FSharp.Data.GraphQL.Tests.ValidationDoSTests.Common

open System
open System.Text.Json.Serialization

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
                Define.Field (
                    "values",
                    StringType,
                    [
                        Define.Input ("list", Nullable (ListOf (Nullable IntType)))
                        Define.Input ("v", Nullable IntType)
                    ],
                    (fun _ _ -> "")
                )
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

/// For a rule whose quadratic code allocates too little in Release for the allocation budget to tell it from the linear
/// one: with the largest document the limits allow, the quadratic code needs two seconds, the linear code a fifth of one
let quickTimeout = TimeSpan.FromSeconds 1.0

let runIsolated (f : unit -> 'T) : 'T = runOnSmallStack timeout f

let errorsOf (result : ValidationResult<GQLProblemDetails>) =
    match result with
    | ValidationError errors -> Array.ofList errors
    | Success ->
        fail "Expected validation errors, but the document is valid."
        [||]

let errorMessages (result : ValidationResult<GQLProblemDetails>) = errorsOf result |> Array.map _.Message

/// The path of an error as the names of its segments
let errorPath (error : GQLProblemDetails) =
    match error.Path with
    | Include path -> [| for step in path -> string step |]
    | Skip -> [||]

/// The bytes the current thread allocates while the function runs
let allocatedBy (f : unit -> 'T) : struct ('T * int64) =
    let before = GC.GetAllocatedBytesForCurrentThread ()
    let result = f ()
    struct (result, GC.GetAllocatedBytesForCurrentThread () - before)

/// What validation may allocate for the documents of these tests, far less than the gigabytes that a quadratic one allocates
let allocationBudget = 64L * 1024L * 1024L

/// The validation context of the document in the schema
let getContextIn (schema : ISchema) (document : string) =
    getValidationContext (SchemaInfo.FromIntrospectionSchema schema.Introspected) (Parser.parse document)

/// <summary>
/// The context of the document in a schema whose field items returns the interface Item, implemented by an object type for
/// each of the fields: T0, which has the first field besides its ID, T1, which has the second one, and so on.
/// </summary>
let getItemsContext (fields : FieldDef<obj> seq) (document : string) =
    let itemType = Define.Interface<obj> ("Item", [ Define.Field ("id", StringType) ])
    let types =
        fields
        |> Seq.mapi (fun i field ->
            Define.Object<obj>(
                $"T%i{i}",
                [ Define.Field ("id", StringType, (fun _ _ -> "")); field ],
                interfaces = [ itemType ],
                isTypeOf = (fun _ -> false)
            )
            :> NamedDef
        )
        |> List.ofSeq
    let queryType =
        Define.Object<obj>("Query", [ Define.Field ("items", Nullable itemType, (fun _ _ -> Option<obj>.None)) ])
    getContextIn (Schema (queryType, config = { SchemaConfig.Default with Types = types })) document
