namespace FSharp.Data.GraphQL.Testing.Tests

open System
open Microsoft.VisualStudio.TestTools.UnitTesting
open FSharp.Data.GraphQL.Testing
open FSharp.Data.GraphQL.Testing.Tests.DiscoverySamples

[<TestClass>]
type TestDiscoveryGuardTests () =

    static let samplesAssembly = typeof<ValidTests>.Assembly

    static let samplesNamespace = "FSharp.Data.GraphQL.Testing.Tests.DiscoverySamples."

    static let problemOf (problems : DiscoveryProblem list) (memberName : string) =
        Assert.ContainsSingle (
            (fun (problem : DiscoveryProblem) -> String.Equals (problem.MemberName, samplesNamespace + memberName, StringComparison.Ordinal)),
            problems,
            $"The guard must report exactly one problem of %s{memberName}"
        )

    [<TestMethod>]
    member _.``Every test in this assembly is discoverable`` () =
        TestDiscoveryGuard.AssertNoProblems (typeof<TestDiscoveryGuardTests>.Assembly, "MSTest must run every test of the self-test project")

    [<TestMethod>]
    member _.``The guard reports exactly the broken samples`` () =
        let expected = [
            struct ("AbstractTestContextTests.TestContext", DiscoveryProblemKind.InvalidTestContextProperty)
            struct ("AbstractTests.test in an abstract class nothing derives from", DiscoveryProblemKind.AbstractTestClass)
            struct ("GenericReturnTestsBase`1.returns the type argument", DiscoveryProblemKind.UnsupportedReturnType)
            struct ("GenericTests`1", DiscoveryProblemKind.GenericTestClass)
            struct ("MissingTestClassTests.test without TestClass", DiscoveryProblemKind.MissingTestClass)
            struct ("ModuleLevelTests.module-level test", DiscoveryProblemKind.ModuleLevelTestMethod)
            struct ("ModuleLevelTests.module-level test with a derived attribute", DiscoveryProblemKind.ModuleLevelTestMethod)
            struct ("ModuleMarkedTestClass.module-level test in a module marked TestClass", DiscoveryProblemKind.ModuleLevelTestMethod)
            struct ("ModuleTestContext.TestContext", DiscoveryProblemKind.InvalidTestContextProperty)
            struct ("NonPublicTestMethodTests.internal test", DiscoveryProblemKind.NonPublicTestMethod)
            struct ("NonPublicTests", DiscoveryProblemKind.NonPublicTestClass)
            struct ("SetOnlyTestContextTests.TestContext", DiscoveryProblemKind.InvalidTestContextProperty)
            struct ("StaticTestContextTests.TestContext", DiscoveryProblemKind.InvalidTestContextProperty)
            struct ("StaticTestMethodTests.static test", DiscoveryProblemKind.StaticTestMethod)
            struct ("StructTests", DiscoveryProblemKind.ValueTypeTestClass)
            struct ("UnsupportedReturnTypeTests.returns Async", DiscoveryProblemKind.UnsupportedReturnType)
            struct ("UnsupportedReturnTypeTests.returns Task of unit", DiscoveryProblemKind.UnsupportedReturnType)
            struct ("UnsupportedReturnTypeTests.returns int", DiscoveryProblemKind.UnsupportedReturnType)
        ]
        let actual =
            TestDiscoveryGuard.FindProblems samplesAssembly
            |> List.map (fun problem -> struct (problem.MemberName.Substring samplesNamespace.Length, problem.Kind))
        // Sorted the same way on both sides: the guard orders by member name, the expectation is written alphabetically
        Assert.StructurallyEquals (
            expected
            |> List.sortWith (fun struct (left, _) struct (right, _) -> String.CompareOrdinal (left, right)),
            actual,
            "The guard must report each broken sample, and nothing else"
        )

    [<TestMethod>]
    member _.``A module-level test is reported with the module and the fix`` () =
        let problem =
            problemOf (TestDiscoveryGuard.FindProblems samplesAssembly) "ModuleLevelTests.module-level test"
        Assert.AreEqual (DiscoveryProblemKind.ModuleLevelTestMethod, problem.Kind, "A module-level test must be reported as such")
        Assert.AreEqual ("module-level test", problem.Member.Name, "The problem must point at the test method")
        Assert.StartsWith (problem.MemberName, problem.Message, StringComparison.Ordinal, "The message must start with the member name")
        Assert.Contains ("is a function of the F# module", problem.Message, StringComparison.Ordinal, "The message must name the cause")
        Assert.Contains ("Move it into a [<TestClass>] type", problem.Message, StringComparison.Ordinal, "The message must name the fix")

    [<TestMethod>]
    member _.``An Async test method is reported with its return type and the fix`` () =
        let problem =
            problemOf (TestDiscoveryGuard.FindProblems samplesAssembly) "UnsupportedReturnTypeTests.returns Async"
        Assert.Contains ("returns FSharpAsync<Unit>", problem.Message, StringComparison.Ordinal, "The message must name the return type")
        Assert.Contains (": Task = task {", problem.Message, StringComparison.Ordinal, "The message must show the Task annotation")

    [<TestMethod>]
    member _.``A test method returning a value is told to return unit`` () =
        let problem =
            problemOf (TestDiscoveryGuard.FindProblems samplesAssembly) "UnsupportedReturnTypeTests.returns int"
        Assert.Contains ("returns Int32", problem.Message, StringComparison.Ordinal, "The message must name the return type")
        Assert.Contains ("Make it return unit", problem.Message, StringComparison.Ordinal, "The message must suggest returning unit")
        Assert.DoesNotContain (": Task = task {", problem.Message, StringComparison.Ordinal, "A synchronous test needs no Task annotation")

    [<TestMethod>]
    member _.``A TestContext property MSTest rejects is reported with the property and the fix`` () =
        let problem =
            problemOf (TestDiscoveryGuard.FindProblems samplesAssembly) "StaticTestContextTests.TestContext"
        Assert.AreEqual ("TestContext", problem.Member.Name, "The problem must point at the property")
        Assert.Contains ("UTA031", problem.Message, StringComparison.Ordinal, "The message must name the MSTest error")
        Assert.Contains (
            "member val TestContext : TestContext | null = null with get, set",
            problem.Message,
            StringComparison.Ordinal,
            "The message must name the fix"
        )

    [<TestMethod>]
    member _.``A test method in a class without TestClass is reported with the class`` () =
        let problem =
            problemOf (TestDiscoveryGuard.FindProblems samplesAssembly) "MissingTestClassTests.test without TestClass"
        Assert.Contains (
            $"Mark %s{samplesNamespace}MissingTestClassTests with [<TestClass>]",
            problem.Message,
            StringComparison.Ordinal,
            "The message must name the class to mark"
        )

    [<TestMethod>]
    member _.``An abstract base runs its tests through the test classes the given types include`` () =
        Assert.IsEmpty (
            TestDiscoveryGuard.FindProblems [ typeof<InheritedTestsBase>; typeof<InheritedTests> ],
            "The tests of an abstract base must count as run when a given test class derives from it"
        )
        let problem =
            Assert.ContainsSingle (
                TestDiscoveryGuard.FindProblems [ typeof<InheritedTestsBase> ],
                "Without the derived test class among the given types, the base's test must be reported"
            )
        Assert.AreEqual (DiscoveryProblemKind.MissingTestClass, problem.Kind, "The base itself has no TestClass attribute")

    [<TestMethod>]
    member _.``A closed generic base runs its tests through the test class deriving from that closure`` () =
        Assert.IsEmpty (
            TestDiscoveryGuard.FindProblems [ typeof<GenericTestsBase<int>>; typeof<ClosedGenericTests> ],
            "The tests of a closed generic base must count as run when a given test class derives from that very closure"
        )
        Assert.IsEmpty (
            TestDiscoveryGuard.FindProblems [ typedefof<GenericTestsBase<_>>; typeof<ClosedGenericTests> ],
            "The tests of a generic base definition must count as run when a given test class derives from a closure of it"
        )
        let problem =
            Assert.ContainsSingle (
                TestDiscoveryGuard.FindProblems [ typeof<GenericTestsBase<string>>; typeof<ClosedGenericTests> ],
                "A closure that no given test class derives from must be reported, although another closure of the base is run"
            )
        Assert.AreEqual (DiscoveryProblemKind.MissingTestClass, problem.Kind, "The base itself has no TestClass attribute")

    [<TestMethod>]
    member _.``A test returning a type parameter is judged by the closure a test class derives from`` () =
        Assert.IsEmpty (
            TestDiscoveryGuard.FindProblems [ typedefof<GenericReturnTestsBase<_>>; typeof<TaskReturnTests> ],
            "A test returning a type parameter that the test class closes with Task is a test MSTest runs"
        )
        let problem =
            Assert.ContainsSingle (
                TestDiscoveryGuard.FindProblems [
                    typedefof<GenericReturnTestsBase<_>>
                    typeof<TaskReturnTests>
                    typeof<IntReturnTests>
                ],
                "The closure with int must be reported once, although another closure of the base is run"
            )
        Assert.AreEqual (
            DiscoveryProblemKind.UnsupportedReturnType,
            problem.Kind,
            "What the closure makes of the return type is what MSTest rejects"
        )
        Assert.Contains (
            "returns Int32 in GenericReturnTestsBase<Int32>",
            problem.Message,
            StringComparison.Ordinal,
            "The message must name the return type of the closure and the closure"
        )
        Assert.Contains (
            "Close the type parameter it returns with Task or ValueTask",
            problem.Message,
            StringComparison.Ordinal,
            "The message must name the fix of a return type that is a type parameter"
        )
        let orphan =
            Assert.ContainsSingle (
                TestDiscoveryGuard.FindProblems [ typedefof<GenericReturnTestsBase<_>> ],
                "A generic base no test class derives from has no return type to check, so only its missing test class is reported"
            )
        Assert.AreEqual (DiscoveryProblemKind.MissingTestClass, orphan.Kind, "The base itself has no TestClass attribute")

    [<TestMethod>]
    member _.``Valid tests produce no problems`` () =
        Assert.IsEmpty (
            TestDiscoveryGuard.FindProblems [
                typeof<ValidTests>
                typeof<InheritedTestsBase>
                typeof<InheritedTests>
                typedefof<GenericTestsBase<_>>
                typeof<ClosedGenericTests>
                typedefof<GenericReturnTestsBase<_>>
                typeof<TaskReturnTests>
                typeof<NestedTests.Nested>
                typeof<TestContextTests>
                typeof<PrivateTestContextTests>
                typeof<StaticTestContextBase>
                typeof<InheritedTestContextTests>
            ],
            "The guard must accept every test MSTest runs"
        )

    [<TestMethod>]
    member _.``AssertNoProblems fails with every problem listed`` () =
        let message =
            failureOf (fun () -> TestDiscoveryGuard.AssertNoProblems (samplesAssembly, "The samples are broken on purpose"))
        Assert.Contains (
            "TestDiscoveryGuard found 18 problem(s) in FSharp.Data.GraphQL.Testing.Tests.DiscoverySamples that make MSTest skip or reject tests.",
            message,
            StringComparison.Ordinal,
            "The failure must count the problems and name the assembly"
        )
        Assert.Contains ("The samples are broken on purpose", message, StringComparison.Ordinal, "The failure must include the caller's message")
        Assert.Contains ($"- %s{samplesNamespace}StructTests is marked", message, StringComparison.Ordinal, "The failure must list each problem")
