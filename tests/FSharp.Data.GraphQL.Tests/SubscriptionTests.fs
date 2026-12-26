module FSharp.Data.GraphQL.Tests.SubscriptionTests

open System.Threading.Tasks
open Xunit
open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Parser
open FSharp.Data.GraphQL.Execution
open FSharp.Data.GraphQL.Shared
open FSharp.Data.GraphQL.Types

type Value =
    { Id : int
      mutable Data : string }

type Root =
    { ClientId : string }

let ValueType =
    Define.Object<Value>(
        name = "Value",
        fields = [
            Define.Field("id", IntType, (fun _ d -> d.Id))
            Define.Field("data", StringType, (fun _ d -> d.Data))
        ])

let RootType =
    Define.Object<Root>(
        name = "Query",
        description = "Root object",
        isTypeOf = (fun o -> o :? Root),
        fields = [ Define.Field("clientId", StringType, (fun _ r -> r.ClientId)) ]
    )

let values = [ { Id = 1; Data = "Value 1" }; { Id = 2; Data = "Value 2" } ]

let getValue id =
    values |> Seq.tryFind (fun x -> x.Id = id)

let Query =
    DefineRec.Object<Root>(
        name = "Query",
        fieldsFn = fun () -> [ Define.Field("values", ListOf ValueType, (fun _ _ -> values)) ] )

let SubscriptionField =
    Define.SubscriptionField(
        "watchData",
        RootType,
        ValueType,
        "Get's updated data",
        [ Define.Input("id", IntType) ],
        fun ctx _ v -> if ctx.Arg("id") = v.Id then Some v else None)

let TaggedSubscriptionField =
    Define.SubscriptionField(
        "watchDataByKey",
        RootType,
        ValueType,
        "Get's updated data if key is correct",
        [ Define.Input("id", IntType); Define.Input("key", StringType) ],
        (fun ctx _ v -> if ctx.Arg("id") = v.Id then Some v else None),
        tagsResolver = (fun ctx -> Tags.from (ctx.Arg<string>("key"))))

let AsyncSubscriptionField =
    Define.AsyncSubscriptionField(
        "watchDataAsync",
        RootType,
        ValueType,
        "Get's updated data asynchronously on the server",
        [ Define.Input("id", IntType) ],
        fun ctx _ v -> async { return (if ctx.Arg("id") = v.Id then Some v else None) })

let AsyncTaggedSubscriptionField =
    Define.AsyncSubscriptionField(
        "watchDataByKeyAsync",
        RootType,
        ValueType,
        "Get's updated data asynchronously on the server if key is correct",
        [ Define.Input("id", IntType); Define.Input("key", StringType) ],
        (fun ctx _ v -> async { return (if ctx.Arg("id") = v.Id then Some v else None) }),
        tagsResolver = (fun ctx -> Tags.from (ctx.Arg<string>("key"))))

let schemaConfig = SchemaConfig.Default

let updateValue id data =
    let tag = "tag1"
    getValue id
    |> Option.map (fun value ->
        value.Data <- data
        schemaConfig.SubscriptionProvider.Publish "watchData" value
        schemaConfig.SubscriptionProvider.Publish "watchDataAsync" value
        schemaConfig.SubscriptionProvider.PublishTag "watchDataByKey" tag value
        schemaConfig.SubscriptionProvider.PublishTag "watchDataByKeyAsync" tag value)
    |> ignore

let Subscription =
    Define.SubscriptionObject<Root>(
        name = "Subscription",
        fields = [ SubscriptionField; AsyncSubscriptionField; TaggedSubscriptionField; AsyncTaggedSubscriptionField ])

let schema = Schema(Query, subscription = Subscription, config = schemaConfig)

let executor = Executor(schema)

[<Fact>]
let ``Can subscribe to sync field and get results``() =
    let expected = SubscriptionResult (NameValueLookup.ofList [
            "watchData", upcast NameValueLookup.ofList [
                "id", upcast 1
                "data", upcast "Updated value 1"
            ]
        ]
    )
    let query = parse """subscription Test {
        watchData(id: 1) {
            id
            data
        }
    }"""
    let result = executor.AsyncExecute(query, getMockInputContext) |> sync
    match result with
    | Stream data ->
        use sub = Observer.create data
        updateValue 1 "Updated value 1"
        sub.WaitForItem()
        sub.Received
        |> Seq.cast<GQLSubscriptionResponseContent>
        |> contains expected
        |> ignore
    | _ -> failwith "Expected Stream GQLResponse"

[<Fact>]
let ``Can subscribe to a field selected twice and get the selections of both``() =
    // Validation takes the two selections for one root field, as CollectFields does, so planning has to keep both of them
    let expected = SubscriptionResult (NameValueLookup.ofList [
            "watchData", upcast NameValueLookup.ofList [
                "id", upcast 1
                "data", upcast "Updated value 1"
            ]
        ]
    )
    let query = parse """subscription Test {
        watchData(id: 1) { id }
        watchData(id: 1) { data }
    }"""
    let result = executor.AsyncExecute(query, getMockInputContext) |> sync
    match result with
    | Stream data ->
        use sub = Observer.create data
        updateValue 1 "Updated value 1"
        sub.WaitForItem()
        sub.Received
        |> Seq.cast<GQLSubscriptionResponseContent>
        |> contains expected
        |> ignore
    | _ -> failwith "Expected Stream GQLResponse"

[<Fact>]
let ``Can subscribe to a field selected twice when one of the selections is skipped``() =
    // The field is subscribed to unless every selection of it is skipped, so the skipped one must not drop the root field
    let expected = SubscriptionResult (NameValueLookup.ofList [
            "watchData", upcast NameValueLookup.ofList [
                "data", upcast "Updated value 1"
            ]
        ]
    )
    let query = parse """subscription Test {
        watchData(id: 1) @skip(if: true) { data }
        watchData(id: 1) { data }
    }"""
    let result = executor.AsyncExecute(query, getMockInputContext) |> sync
    match result with
    | Stream data ->
        use sub = Observer.create data
        updateValue 1 "Updated value 1"
        sub.WaitForItem()
        sub.Received
        |> Seq.cast<GQLSubscriptionResponseContent>
        |> contains expected
        |> ignore
    | _ -> failwith "Expected Stream GQLResponse"

[<Fact>]
let ``Can subscribe to a field selected twice when a field under one of the selections is skipped``() : Task = task {
    // The variables are applied to the whole plan of the request, so a field that a condition excludes below the root field is
    // left out of what every update delivers
    let expected = SubscriptionResult (NameValueLookup.ofList [
            "watchData", upcast NameValueLookup.ofList [
                "data", upcast "Updated value 1"
            ]
        ]
    )
    let query = parse """subscription Test {
        watchData(id: 1) { id @skip(if: true) }
        watchData(id: 1) { data }
    }"""
    let! result = executor.AsyncExecute(query, getMockInputContext)
    match result with
    | Stream data ->
        use sub = Observer.create data
        updateValue 1 "Updated value 1"
        sub.WaitForItem()
        sub.Received
        |> Seq.cast<GQLSubscriptionResponseContent>
        |> contains expected
        |> ignore
    | _ -> failwith "Expected Stream GQLResponse"
}

[<Fact>]
let ``Can subscribe to tagged sync field and get results with expected tag``() =
    let expected = SubscriptionResult (NameValueLookup.ofList [
            "watchDataByKey", upcast NameValueLookup.ofList [
                "id", upcast 1
                "data", upcast "Updated value 1"
            ]
        ]
    )
    let query = parse """subscription Test {
        watchDataByKey(id: 1, key: "tag1") {
            id
            data
        }
    }"""
    let result = executor.AsyncExecute(query, getMockInputContext) |> sync
    match result with
    | Stream data ->
        use sub = Observer.create data
        updateValue 1 "Updated value 1"
        sub.WaitForItem()
        sub.Received
        |> Seq.cast<GQLSubscriptionResponseContent>
        |> contains expected
        |> ignore
    | _ -> failwith "Expected Stream GQLResponse"

[<Fact>]
let ``Can subscribe to tagged sync field and do not get results with unexpected tag``() =
    let query = parse """subscription Test {
        watchDataByKey(id: 1, key: "tag2") {
            id
            data
        }
    }"""
    let result = executor.AsyncExecute(query, getMockInputContext) |> sync
    match result with
    | Stream data ->
        use sub = Observer.create data
        updateValue 1 "Updated value 1"
        ensureThat (fun () -> Seq.isEmpty sub.Received) 50 "Should not get results with given tag"
    | _ -> failwith "Expected Stream GQLResponse"

[<Fact>]
let ``Can subscribe to async field and get results``() =
    let expected = SubscriptionResult (NameValueLookup.ofList [
        "watchDataAsync", upcast NameValueLookup.ofList [
            "id", upcast 1
            "data", upcast "Updated value 1"
        ]
    ])
    let query = parse """subscription Test {
  watchDataAsync(id: 1) {
    id
    data
  }
}"""
    let result = executor.AsyncExecute(query, getMockInputContext) |> sync
    match result with
    | Stream data ->
        use sub = Observer.create data
        updateValue 1 "Updated value 1"
        sub.WaitForItem()
        sub.Received
        |> Seq.cast<GQLSubscriptionResponseContent>
        |> contains expected
        |> ignore
    | _ -> failwith "Expected Stream GQLResponse"

[<Fact>]
let ``Can subscribe to tagged async field and get results with expected tag``() =
    let expected = SubscriptionResult (NameValueLookup.ofList [
            "watchDataByKeyAsync", upcast NameValueLookup.ofList [
                "id", upcast 1
                "data", upcast "Updated value 1"
            ]
        ]
    )
    let query = parse """subscription Test {
  watchDataByKeyAsync(id: 1, key: "tag1") {
    id
    data
  }
}"""
    let result = executor.AsyncExecute(query, getMockInputContext) |> sync
    match result with
    | Stream data ->
        use sub = Observer.create data
        updateValue 1 "Updated value 1"
        sub.WaitForItem()
        sub.Received
        |> Seq.cast<GQLSubscriptionResponseContent>
        |> contains expected
        |> ignore
    | _ -> failwith "Expected Stream GQLResponse"

[<Fact>]
let ``Can subscribe to tagged async field and do not get results with unexpected tag``() =
    let query = parse """subscription Test {
        watchDataByKeyAsync(id: 1, key: "tag2") {
            id
            data
        }
    }"""
    let result = executor.AsyncExecute(query, getMockInputContext) |> sync
    match result with
    | Stream data ->
        use sub = Observer.create data
        updateValue 1 "Updated value 1"
        ensureThat (fun () -> Seq.isEmpty sub.Received) 50 "Should not get results with given tag"
    | _ -> failwith "Expected Stream GQLResponse"

[<Fact>]
let ``Defer directive disabled with if false inside a subscription payload executes inline`` () =
    let expected = SubscriptionResult (NameValueLookup.ofList [
            "watchData", upcast NameValueLookup.ofList [
                "id", upcast 1
                "data", upcast "Updated value 1"
            ]
        ]
    )
    let query = parse """subscription Test {
        watchData(id: 1) {
            id
            data @defer(if: false)
        }
    }"""
    let result = executor.AsyncExecute(query, getMockInputContext) |> sync
    match result with
    | Stream data ->
        use sub = Observer.create data
        updateValue 1 "Updated value 1"
        sub.WaitForItem()
        sub.Received
        |> Seq.cast<GQLSubscriptionResponseContent>
        |> contains expected
        |> ignore
    | _ -> failwith "Expected Stream GQLResponse"

[<Fact>]
let ``A subscription whose root field is excluded in every selection fails with a request error`` () =
    let query = parse """subscription Test {
        watchData(id: 1) @skip(if: true) { id }
        watchData(id: 1) @skip(if: true) { id }
    }"""
    match executor.AsyncExecute(query, getMockInputContext) |> sync with
    | RequestError errors ->
        let error = Assert.Single errors
        Assert.Equal ("A subscription operation must select exactly one root field, but `@skip` or `@include` excludes it.", error.Message)
    | response -> failwith $"Expected a request error, but got %A{response}"
