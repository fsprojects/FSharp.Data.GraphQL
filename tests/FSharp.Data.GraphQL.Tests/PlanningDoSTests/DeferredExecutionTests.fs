/// Executing an operation merges the fragments that are not deferred into the selections once, and collects many fields quickly
module FSharp.Data.GraphQL.Tests.PlanningDoSTests.DeferredExecutionTests

open System
open System.Collections.Concurrent
open System.Diagnostics
open System.Text.Json
open System.Threading
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Tests
open FSharp.Data.GraphQL.Types

[<Fact>]
let ``Executing fragments deferred conditionally on a variable completes quickly when the variable disables them`` () =
    // A disabled fragment is merged into the selection of its object when the object is executed, so merging two
    // fragments that select the same nested fields must not be exponential either
    let chain = nestedChain 20 "child"
    let plan =
        planIsolated executor $"query Q($f: Boolean!) {{ node {{ ... @defer(if: $f) {{%s{chain} }} ... @defer(if: $f) {{%s{chain} }} }} }}"
    let variables = noVariables.Add ("f", JsonDocument.Parse("false").RootElement)
    let result = executeIsolated executor plan variables
    let expected =
        NameValueLookup.ofList [
            "node",
            upcast
                NameValueLookup.ofList [
                    "child", upcast NameValueLookup.ofList [ "child", upcast NameValueLookup.ofList [ "child", null ] ]
                ]
        ]
    ensureDirect result
    <| fun data errors ->
        empty errors
        data |> equals (upcast expected)

[<Fact>]
let ``Executing many fields completes quickly`` () =
    // Collecting the fields of an object one after another is quadratic in the number of fields
    let fields = String.Join (" ", Seq.init 100_000 (fun i -> $"a%i{i}: hello"))
    let plan = planWithoutValidation (nodeSchema ()) $"{{ %s{fields} }}"
    let result = executeIsolated executor plan noVariables
    ensureDirect result
    <| fun data errors ->
        empty errors
        data.Count |> equals 100_000

[<Fact>]
let ``Executing fragments deferred conditionally on a variable in the objects of a list completes quickly when the variable disables them`` () =
    // A disabled fragment is merged into the selection of every object executed, so merging the fields of the
    // fragments again for each object of a list multiplies the time by the number of objects
    let items = [ for i in 1..1_000 -> { Type = "B"; Id = string i; Child = ValueNone; Items = [] } ]
    let executor = Executor (nodeSchemaWith { root with Items = items })
    let aliases = String.Join (" ", Seq.init 2_000 (fun i -> $"a%i{i}: id"))
    let fragments = "... @defer(if: $f) { child { ...Big } } ... @defer(if: $f) { child { ...Big } }"
    let plan =
        planIsolated
            executor
            $"query Q($f: Boolean!) {{ node {{ ... on A {{ items {{ %s{fragments} }} }} }} }} fragment Big on Node {{ %s{aliases} }}"
    let variables = noVariables.Add ("f", JsonDocument.Parse("false").RootElement)
    let result = executeIsolated executor plan variables
    ensureDirect result
    <| fun data errors ->
        empty errors
        let node = data["node"] :?> Output
        node["items"] :?> obj seq
        |> Seq.map (fun item -> (item :?> Output)["child"])
        |> List.ofSeq
        |> equals (List.replicate 1_000 null)

[<Fact>]
let ``Inlining a selection set on several threads at once merges it once`` () =
    // The objects of a list may be executed on several threads, and every thread that asks for the selection set before
    // the first merge is stored would run its own merge, the expensive part, unless only the stored entry runs it
    let fields = (planIsolated executor "{ hello }").Fields
    let cache = Execution.InlinedSelectionSets DocumentLimitsDefaults.MaxPlannedFields
    let merges = ref 0
    let mergeSlowly (fields : ExecutionInfo list) =
        Interlocked.Increment &merges.contents |> ignore
        // Long enough for the other threads to ask for the same fields while this merge is still running
        Thread.Sleep 500
        fields |> List.map id
    let threadCount = 8
    let results = Array.zeroCreate<ExecutionInfo list> threadCount
    // An exception that leaves a thread ends the process, so the threads hand theirs to the test
    let failures = ConcurrentQueue<exn> ()
    use start = new ManualResetEventSlim ()
    let threads = [|
        for index in 0 .. threadCount - 1 ->
            let thread =
                Thread(
                    (fun () ->
                        start.Wait ()
                        try
                            results[index] <- cache.GetOrInline (fields, mergeSlowly)
                        with ex ->
                            failures.Enqueue ex
                    ),
                    IsBackground = true
                )
            thread.Start ()
            thread
    |]
    start.Set ()
    // One deadline for all of the workers, so that a deadlock fails the test, and says which workers it holds, instead of
    // hanging the test run
    let deadline = Stopwatch.StartNew ()
    let unfinished = [|
        for index in 0 .. threadCount - 1 do
            if not (threads[index].Join (max TimeSpan.Zero (timeout - deadline.Elapsed))) then
                index
    |]
    if unfinished.Length > 0 then
        fail $"Workers %A{unfinished} of %i{threadCount} did not finish within %O{timeout}, so GetOrInline is deadlocked or too slow."
    Assert.Empty failures
    Assert.Equal (1, merges.Value)
    for result in results do
        Assert.Same (results[0], result)
