# Benchmarks

[BenchmarkDotNet](https://benchmarkdotnet.org) benchmarks of the parser, of the execution with and without middlewares, and of `AsyncVal`.

## Running them locally

Run from the root of the repository, always in the `Release` configuration:

```powershell
# every benchmark
dotnet run -c Release --project tests/FSharp.Data.GraphQL.Benchmarks -- --filter '*'

# the benchmarks of one class, measured quickly and roughly
dotnet run -c Release --project tests/FSharp.Data.GraphQL.Benchmarks -- --filter '*ParsingBenchmark*' --job Short

# the names that a filter is matched against
dotnet run -c Release --project tests/FSharp.Data.GraphQL.Benchmarks -- --list flat
```

`--job` takes `Dry`, `Short`, `Medium`, `Default` and `Long`. `Dry` runs every benchmark once, which is enough to see that it works, and its numbers mean nothing. The reports go to `BenchmarkDotNet.Artifacts/results`, unless `--artifacts` names another directory. The process exits with a code other than 0 when a benchmark fails.

## Running them on GitHub

The `Benchmarks` workflow does not start for a push or an ordinary pull request. The only automatic run is one `Dry` pass for a pull request that changes `.github/workflows/benchmarks.yml`. To measure, open **Actions → Benchmarks → Run workflow**, choose the branch, the filter and the job. The tables appear in the summary of the run, and the full reports are in its `benchmark-results` artifact.

The runners of GitHub are shared virtual machines of different models, so times from two runs differ by tens of percent for the same code. Compare times within one run only. The allocated bytes do not depend on the machine.

The `[Host]` line of a report ends with `DEBUG` in the `Release` configuration too: BenchmarkDotNet reads there the JIT tracking flag, which the F# compiler sets in every configuration. The code is optimized, and BenchmarkDotNet refuses to run an assembly that is not.

## Adding a benchmark

* Put the class into a new file before `Program.fs`. Nothing else registers it: the runner finds every class of the assembly.
* Do not add `[<Config>]`, `[<MemoryDiagnoser>]` or a job attribute such as `[<SimpleJob>]`. The configuration in `Prolog.fs` applies to every class, and a job of a class runs in addition to the job of `--job`.
* A benchmark that executes a request passes the response to `ensureSucceeded` in its `[<GlobalSetup>]`. A request that fails is executed too, so without the check the benchmark would measure the failure.
