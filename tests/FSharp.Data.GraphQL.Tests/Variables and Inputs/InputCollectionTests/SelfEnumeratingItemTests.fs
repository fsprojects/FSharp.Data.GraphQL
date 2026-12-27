module FSharp.Data.GraphQL.Tests.InputCollectionTests.SelfEnumeratingItemTests

open System
open System.Diagnostics
open System.IO
open System.Threading
open System.Threading.Tasks
open Microsoft.AspNetCore.Http
open Xunit

/// Starting `dotnet fsi` takes seconds, and a script that hangs must not hold up the run
let private scriptTimeout = TimeSpan.FromMinutes 3.0

/// <summary>
/// Runs a script of the input collection tests in a process of its own, with the assemblies of the tests to reference.
/// </summary>
/// <remarks>
/// A stack overflow cannot be caught and ends the process that overflows, so a test that may overflow
/// the stack must not run in the process of the tests: it would end the whole run instead of failing.
/// </remarks>
let private runScriptAsync (scriptName : string) : Task<struct {| ExitCode : int; Output : string; Errors : string |}> = task {
    let scriptPath =
        Path.Combine (AppContext.BaseDirectory, "Variables and Inputs", "InputCollectionTests", scriptName)
    // The build does not copy to the output of the tests an assembly whose version in the shared framework of ASP.NET Core
    // is not older, such as those of the validation cache, and the script does not run with that framework
    let aspNetCoreDirectory = nonNull (Path.GetDirectoryName (typeof<HttpContext>.Assembly.Location))
    let startInfo =
        ProcessStartInfo (
            "dotnet",
            [| "fsi"; "--noninteractive"; $"--lib:%s{AppContext.BaseDirectory}"; $"--lib:%s{aspNetCoreDirectory}"; scriptPath |],
            UseShellExecute = false,
            RedirectStandardOutput = true,
            RedirectStandardError = true,
            WorkingDirectory = AppContext.BaseDirectory
        )
    use script = nonNull (Process.Start startInfo)

    // Both streams are read while the script runs, since it blocks once a pipe is full
    let output = script.StandardOutput.ReadToEndAsync ()
    let errors = script.StandardError.ReadToEndAsync ()
    use timeout = new CancellationTokenSource (scriptTimeout)
    try
        do! script.WaitForExitAsync timeout.Token
    with :? OperationCanceledException ->
        script.Kill true
        fail $"The script '%s{scriptName}' did not end within %O{scriptTimeout}."

    let! output = output
    let! errors = errors
    return struct {| ExitCode = script.ExitCode; Output = output; Errors = errors |}
}

[<Fact>]
let ``Lists of collections of their own items must not overflow the stack when the schema is created`` () : Task = task {
    // The script defines a collection of its own items and two that hold each other, and lists of them
    let! run = runScriptAsync "SelfEnumeratingItems.fsx"

    if run.ExitCode <> 0 then
        // A stack overflow prints the frames that repeat to the error output
        fail $"The script ended with exit code %i{run.ExitCode} instead of 0 and this error output:\n%s{run.Errors}"
    let lines = run.Output.Split ([| '\r'; '\n' |], StringSplitOptions.RemoveEmptyEntries)
    Assert.Equal<string>([| "nodes: 2"; "nodes: 3"; "arrays: 2 | 1"; "arrays: 2 | 1"; "pings: 2"; "pings: 3" |], lines)
}
