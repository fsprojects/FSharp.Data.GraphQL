/// <summary>
/// How the selections of an object are collected into the fields that it is executed with, which is what
/// <see href="https://spec.graphql.org/September2025/#CollectFields()">CollectFields</see> of the specification defines. The
/// schema and the helpers that the files of these tests share are here.
/// </summary>
[<AutoOpen>]
module internal FSharp.Data.GraphQL.Tests.CollectFieldsTests.Common

#nowarn "40"

open System
open System.Collections.Generic
open System.Collections.Immutable
open System.Text.Json
open System.Text.Json.Serialization
open System.Threading
open System.Threading.Tasks
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Tests
open FSharp.Data.GraphQL.Types

/// How many times the resolvers that count their calls were called
let mutable calls = 0

let countCall () = Interlocked.Increment &calls

let petType =
    Define.Interface<string>("Pet", [ Define.Field ("name", StringType); Define.Field ("home", StringType) ])

let loudType =
    Define.Interface<string>("Loud", [ Define.Field ("name", StringType); Define.Field ("volume", IntType) ])

let dogType =
    Define.Object<string>(
        name = "Dog",
        fields = [
            Define.Field ("name", StringType, (fun _ _ -> "Rex"))
            Define.Field ("home", StringType, (fun _ _ -> "Kennel"))
            Define.Field ("volume", IntType, (fun _ _ -> 11))
        ],
        interfaces = [ petType; loudType ],
        isTypeOf = (fun value -> value = box "Dog")
    )

let catType =
    Define.Object<string>(
        name = "Cat",
        fields = [
            Define.Field ("name", StringType, (fun _ _ -> "Tom"))
            Define.Field ("home", StringType, (fun _ _ -> "Sofa"))
        ],
        interfaces = [ petType ],
        isTypeOf = (fun value -> value = box "Cat")
    )

/// Every number is an object whose fields show which object they come from
let rec nodeType : ObjectDef<int> =
    DefineRec.Object<int>(
        name = "Node",
        fieldsFn =
            fun () -> [
                Define.Field ("x", IntType, (fun _ number -> number * 10 + 1))
                Define.Field ("y", IntType, (fun _ number -> number * 10 + 2))
                Define.Field ("counted", IntType, (fun _ _ -> countCall ()))
                Define.Field ("node", nodeType, (fun _ number -> number + 1))
                Define.Field ("nullableNode", Nullable nodeType, (fun _ number -> Some (number + 1)))
                Define.Field ("nodes", ListOf nodeType, (fun _ number -> [ number + 1; number + 2 ]))
                Define.Field ("pets", ListOf petType, (fun _ _ -> [ "Dog"; "Cat" ]))
            ]
    )

let mutationType =
    Define.Object<int>(
        name = "Mutation",
        fields = [
            Define.Field (
                "change",
                nodeType,
                fun _ number ->
                    countCall () |> ignore
                    number
            )
        ]
    )

let subscriptionType =
    Define.SubscriptionObject<int>(
        name = "Subscription",
        fields = [
            Define.SubscriptionField ("changed", nodeType, nodeType, "The node that is changed", [], (fun _ _ (number : int) -> Some number))
        ]
    )

let config = { SchemaConfig.Default with Types = [ dogType; catType ] }

let executor =
    Executor<int>(Schema (nodeType, mutationType, subscriptionType, config))

let execute (query : string) (variables : struct (string * string)[]) : Task<GQLExecutionResult> = task {
    let variables =
        variables
        |> Seq.map (fun struct (name, json) -> KeyValuePair (name, JsonDocument.Parse(json).RootElement))
        |> ImmutableDictionary.CreateRange
    return! executor.AsyncExecute (query, getMockInputContext, data = 0, variables = variables)
}

let toJson (data : obj) = JsonSerializer.Serialize (data, serializerOptions)

/// The data of the response, which shows at a glance the fields that each object was executed with
let dataOf (response : GQLExecutionResult) =
    match response with
    | Direct (data, errors) ->
        Assert.Empty errors
        toJson data
    | response ->
        fail $"Expected a response with data only, but got\n%A{response}"
        ""

/// The data of the response, and each payload that followed it with the path it was delivered for
let deliveriesOf (response : GQLExecutionResult) =
    match response with
    | Deferred (data, errors, deferred) ->
        Assert.Empty errors
        use observer = Observer.create deferred
        observer.WaitCompleted ()
        let payloads =
            observer.Received
            |> withoutCompleted
            |> Seq.map (
                function
                | DeferredResult (data, path) -> $"""%s{String.Join ("/", path)} %s{toJson data}"""
                | DeferredFragmentResult (ValueSome data, [], path, _) -> $"""%s{String.Join ("/", path)} %s{toJson data}"""
                | payload -> $"%A{payload}"
            )
            |> Seq.sort
        struct (toJson data, Array.ofSeq payloads)
    | response ->
        fail $"Expected a response with deferred payloads, but got\n%A{response}"
        struct ("", [||])
