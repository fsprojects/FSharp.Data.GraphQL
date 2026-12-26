/// The root field of a subscription
module FSharp.Data.GraphQL.Tests.CollectFieldsTests.SubscriptionTests

open System.Threading.Tasks
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Tests
open FSharp.Data.GraphQL.Types

[<Fact>]
let ``The root field of a subscription selected more than once delivers everything selected under it`` () : Task = task {
    let! result = execute "subscription { changed { x } changed { y } }" [||]

    match result with
    | Stream events ->
        use observer = Observer.create events

        config.SubscriptionProvider.Publish<int> "changed" 1

        observer.WaitForItem ()
        match Assert.Single observer.Received with
        | SubscriptionResult data -> Assert.Equal ("""{"changed":{"x":11,"y":12}}""", toJson data)
        | event -> fail $"Expected the data of the event, but got\n%A{event}"
    | response -> fail $"Expected the events of the subscription, but got\n%A{response}"
}

[<Fact>]
let ``A subscription whose root field a directive excludes fails`` () : Task = task {
    let! result = execute "subscription ($skip: Boolean!) { changed @skip(if: $skip) { x } }" [| struct ("skip", "true") |]

    ensureRequestError result
    <| fun errors ->
        let error = Assert.Single errors
        Assert.Equal (
            "A subscription operation must select exactly one root field, but `@skip` or `@include` excludes it.",
            error.Message
        )
}
