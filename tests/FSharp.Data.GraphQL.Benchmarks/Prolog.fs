// The MIT License (MIT)
// Copyright (c) 2016 Bazinga Technologies Inc

[<AutoOpen>]
module FSharp.Data.GraphQL.BenchmarkProlog

open System.Runtime.CompilerServices
open BenchmarkDotNet.Columns
open BenchmarkDotNet.Configs
open BenchmarkDotNet.Diagnosers
open FSharp.Data.GraphQL.Ast
open FSharp.Data.GraphQL.Types

// The configuration of every benchmark of the project. Program.fs gives it to the runner, so a benchmark class
// needs no attribute to get it. It has no job on purpose: a job that a class or a configuration defines runs
// in addition to the job of the `--job` option, so `--job Dry` would still make the full measurement.
let benchmarkConfig =
    DefaultConfig.Instance
        .AddDiagnoser(MemoryDiagnoser.Default)
        .AddColumn (StatisticColumn.Min, StatisticColumn.Max, StatisticColumn.OperationsPerSecond)

[<Extension>]
type ExecutorExtensions =

    [<Extension>]
    static member CreateExecutionPlanOrFail (executor: Executor<'Root>, ast: Document, [<Struct>] ?operationName: string, [<Struct>] ?meta : Metadata) =
        match executor.CreateExecutionPlan(ast, ?operationName = operationName, ?meta = meta) with
        | Ok executionPlan -> executionPlan
        | Error _ -> failwith "invalid query"; Unchecked.defaultof<_>

// A request that fails is executed too, only faster, so its benchmark would report a time that means nothing.
// The setup of a benchmark calls this for every request that it measures.
let ensureSucceeded (result : GQLExecutionResult) =
    match result.Content with
    | Direct (ValueSome _, []) -> ()
    | content -> failwith $"A request of the benchmark has failed: %A{content}"
