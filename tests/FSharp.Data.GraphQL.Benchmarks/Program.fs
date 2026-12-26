module Program

open System.Reflection
open BenchmarkDotNet.Reports
open BenchmarkDotNet.Running

open FSharp.Data.GraphQL

[<EntryPoint>]
let main args =
    // The switcher finds the benchmark classes of the assembly by itself, so a new class is not registered anywhere.
    let summaries =
        BenchmarkSwitcher.FromAssembly(Assembly.GetExecutingAssembly ()).Run(args, benchmarkConfig)

    // BenchmarkDotNet only logs a benchmark that failed to build or to run, and the process would still exit with 0.
    // The exit code lets CI tell such a run from a good one.
    let hasFailed (summary : Summary) =
        let hasFailedReport =
            summary.Reports
            |> Seq.exists (fun report -> not report.Success)
        summary.HasCriticalValidationErrors || hasFailedReport

    if summaries |> Seq.exists hasFailed then 1 else 0
