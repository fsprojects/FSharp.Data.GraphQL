/// The middlewares walk each of the plans that selections share once
module FSharp.Data.GraphQL.Tests.PlanningDoSTests.PlanMiddlewareTests

open System
open System.Threading.Tasks
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Server.Middleware
open FSharp.Data.GraphQL.Tests
open FSharp.Data.GraphQL.Types

[<Fact>]
let ``Query weight middleware measures fields nested under an interface quickly`` () =
    // The middleware walked the plan as a tree, visiting the plans shared by the implementations once per path to them
    let executor = Executor (nodeSchema (), [ Define.QueryWeightMiddleware (1000.0, true) ])
    let plan = planIsolated executor (nestedUnderNode 25 "child")
    let result = executeIsolated executor plan noVariables
    ensureDirect result <| fun _ errors -> empty errors
    result.Metadata.TryFind<float> "queryWeight"
    |> equals (ValueSome 0.0)

[<Fact>]
let ``Query weight middleware adds only the weights of the fields of a deferred fragment`` () : Task = task {
    // A deferred fragment is no field: the field whose selection set holds it is resolved, and weighed, once
    let xType =
        Define.Object<obj>(
            "X",
            [
                Define.Field ("id", StringType, (fun _ _ -> "x"))
                Define.Field("heavy", StringType, (fun _ _ -> "x")).WithQueryWeight 2.0
            ]
        )
    let holderType =
        Define.Interface<obj>("Holder", [ Define.Field ("id", StringType); Define.Field ("child", xType) ])

    let holder (name : string) (weight : float) =
        Define.Object<obj>(
            name,
            [
                Define.Field ("id", StringType, (fun _ _ -> name))
                Define.Field("child", xType, (fun _ value -> value)).WithQueryWeight weight
            ],
            interfaces = [ holderType ],
            isTypeOf = (fun _ -> String.Equals (name, "B", StringComparison.Ordinal))
        )
    let queryType =
        Define.Object<obj>("Query", [ Define.Field ("node", holderType, (fun _ value -> value)) ])
    let schema =
        Schema (queryType, config = { SchemaConfig.Default with Types = [ holder "A" 1.0; holder "B" 5.0 ] })
    let executor = Executor (schema, [ Define.QueryWeightMiddleware (10.0, true) ])
    let! result = executor.AsyncExecute ("{ node { child { id ... @defer { heavy } } } }", getMockInputContext, data = obj ())
    ensureDeferred result <| fun _ errors _ -> empty errors
    // The weights of A's child, 1, and of B's child, 5, and those of the fields that the deferred fragments deliver, 2 each
    result.Metadata.TryFind<float> "queryWeight"
    |> equals (ValueSome 10.0)
}
