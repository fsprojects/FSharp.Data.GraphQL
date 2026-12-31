namespace FSharp.Data.GraphQL.Testing.Tests

open System
open System.Reflection
open System.Reflection.Emit
open System.Threading.Tasks
open Microsoft.VisualStudio.TestTools.UnitTesting
open FSharp.Data.GraphQL.Testing
open FSharp.Data.GraphQL.Testing.Tests.DiscoverySamples

[<TestClass>]
type TestDiscoveryGuardTests () =

    static let samplesAssembly = typeof<ValidTests>.Assembly

    static let samplesNamespace = "FSharp.Data.GraphQL.Testing.Tests.DiscoverySamples."

    // What the message says about the closure MSTest rejects: the type the closure makes the inherited test return, and the closure
    static let intClosure = "returns Int32 in GenericReturnTestsBase<Int32>"

    // The fix of a test in a type MSTest cannot create
    static let deriveTestClass = "Derive a concrete [<TestClass>] from it."

    static let problemOf (problems : DiscoveryProblem list) (memberName : string) =
        Assert.ContainsSingle (
            (fun (problem : DiscoveryProblem) -> String.Equals (problem.MemberName, samplesNamespace + memberName, StringComparison.Ordinal)),
            problems,
            $"The guard must report exactly one problem of %s{memberName}"
        )

    // What the expectations of the tests are written in: the member name without the namespace of the samples, and the kind
    static let namesAndKinds (problems : DiscoveryProblem list) =
        problems
        |> List.map (fun problem -> struct (problem.MemberName.Substring samplesNamespace.Length, problem.Kind))

    // What the guard reports of the samples: each broken one and nothing else, written alphabetically by the member name
    static let brokenSamples = [
        struct ("AbstractTestContextTests.TestContext", DiscoveryProblemKind.InvalidTestContextProperty)
        struct ("AbstractTests.test in an abstract class nothing derives from", DiscoveryProblemKind.AbstractTestClass)
        struct ("BrokenInheritedTestsBase.inherited internal test", DiscoveryProblemKind.NonPublicTestMethod)
        struct ("BrokenInheritedTestsBase.inherited static test", DiscoveryProblemKind.StaticTestMethod)
        struct ("ByrefParameterTests.takes a byref", DiscoveryProblemKind.ByrefParameter)
        struct ("GenericInternalTestsBase`1.generic internal test", DiscoveryProblemKind.NonPublicTestMethod)
        struct ("GenericReturnTestsBase`1.returns the type argument", DiscoveryProblemKind.UnsupportedReturnType)
        struct ("GenericStaticTestsBase`1.generic static test", DiscoveryProblemKind.StaticTestMethod)
        struct ("GenericTests`1", DiscoveryProblemKind.GenericTestClass)
        struct ("MissingTestClassTests.test without TestClass", DiscoveryProblemKind.MissingTestClass)
        struct ("ModuleLevelTests.module-level test", DiscoveryProblemKind.ModuleLevelTestMethod)
        struct ("ModuleLevelTests.module-level test with a derived attribute", DiscoveryProblemKind.ModuleLevelTestMethod)
        struct ("ModuleMarkedTestClass.module-level test in a module marked TestClass", DiscoveryProblemKind.ModuleLevelTestMethod)
        struct ("ModuleTestContext.TestContext", DiscoveryProblemKind.InvalidTestContextProperty)
        struct ("NonPublicModuleMarkedTestClass", DiscoveryProblemKind.NonPublicTestClass)
        struct ("NonPublicTestMethodTests.internal test", DiscoveryProblemKind.NonPublicTestMethod)
        struct ("NonPublicTests", DiscoveryProblemKind.NonPublicTestClass)
        struct ("PartlySupersededTestsBase.partly superseded async void test", DiscoveryProblemKind.UnsupportedReturnType)
        struct ("SetOnlyTestContextTests.TestContext", DiscoveryProblemKind.InvalidTestContextProperty)
        struct ("StaticTestContextTests.TestContext", DiscoveryProblemKind.InvalidTestContextProperty)
        struct ("StaticTestMethodTests.static test", DiscoveryProblemKind.StaticTestMethod)
        struct ("StructTests", DiscoveryProblemKind.ValueTypeTestClass)
        struct ("UnmarkedDerivedTestsBase.test of a base whose derived class has no mark", DiscoveryProblemKind.AbstractTestClass)
        struct ("UnmarkedOverrideTests.overridden test", DiscoveryProblemKind.MissingTestMethod)
        struct ("UnsupportedReturnTypeTests.is async void", DiscoveryProblemKind.UnsupportedReturnType)
        struct ("UnsupportedReturnTypeTests.returns Async", DiscoveryProblemKind.UnsupportedReturnType)
        struct ("UnsupportedReturnTypeTests.returns Task of unit", DiscoveryProblemKind.UnsupportedReturnType)
        struct ("UnsupportedReturnTypeTests.returns int", DiscoveryProblemKind.UnsupportedReturnType)
    ]

    static let attributeWithoutArguments (attribute : Type) =
        CustomAttributeBuilder (nonNull (attribute.GetConstructor Type.EmptyTypes), [||])

    // An assembly of its own with one public test class deriving from `baseType`, which lives in another assembly, as a base class
    // of a referenced library does
    static let assemblyDerivingFrom (baseType : Type) : Assembly =
        let assembly = AssemblyBuilder.DefineDynamicAssembly (AssemblyName "DiscoveryGuardRunners", AssemblyBuilderAccess.Run)
        let moduleBuilder = assembly.DefineDynamicModule "DiscoveryGuardRunners"
        let runner = moduleBuilder.DefineType ("DiscoveryGuardRunners.DerivedTests", TypeAttributes.Public ||| TypeAttributes.Class, baseType)
        runner.DefineDefaultConstructor MethodAttributes.Public |> ignore
        runner.SetCustomAttribute (attributeWithoutArguments typeof<TestClassAttribute>)
        runner.CreateType () |> ignore
        assembly

    // Defines a valid test in `type'` but for its visibility
    static let defineTest (name : string) (visibility : MethodAttributes) (type' : TypeBuilder) =
        let method = type'.DefineMethod (name, visibility, typeof<Void>, Type.EmptyTypes)
        // The constructor takes the place of the test in the source, which the compiler fills in
        method.SetCustomAttribute (
            CustomAttributeBuilder (
                nonNull (typeof<TestMethodAttribute>.GetConstructor [| typeof<string>; typeof<int> |]),
                [| box "Samples.fs"; box 1 |]
            )
        )
        method.GetILGenerator().Emit OpCodes.Ret

    // An assembly of its own with tests of every visibility IL knows; F# has no tests that are private or protected internal in IL.
    // Its types are in the namespace of the samples, for the expectations to read the same
    static let assemblyWithTestsOfEveryVisibility (discoverInternals : bool) : Assembly =
        let assembly = AssemblyBuilder.DefineDynamicAssembly (AssemblyName "DiscoveryGuardVisibility", AssemblyBuilderAccess.Run)
        if discoverInternals then
            assembly.SetCustomAttribute (attributeWithoutArguments typeof<DiscoverInternalsAttribute>)
        let moduleBuilder = assembly.DefineDynamicModule "DiscoveryGuardVisibility"
        let defineTests (type' : TypeBuilder) =
            type'.SetCustomAttribute (attributeWithoutArguments typeof<TestClassAttribute>)
            type' |> defineTest "public test" MethodAttributes.Public
            type' |> defineTest "internal test" MethodAttributes.Assembly
            type'
            |> defineTest "protected internal test" MethodAttributes.FamORAssem
            type' |> defineTest "private test" MethodAttributes.Private
        let publicTests = moduleBuilder.DefineType ($"%s{samplesNamespace}PublicTests", TypeAttributes.Public)
        let internalTests = moduleBuilder.DefineType ($"%s{samplesNamespace}InternalTests", TypeAttributes.NotPublic)
        let nestedInternalTests = internalTests.DefineNestedType ("NestedInternalTests", TypeAttributes.NestedAssembly)
        let nestedPrivateTests = internalTests.DefineNestedType ("NestedPrivateTests", TypeAttributes.NestedPrivate)
        // The type that nests the others is created before them
        for type' in [| publicTests; internalTests; nestedInternalTests; nestedPrivateTests |] do
            defineTests type'
            type'.CreateType () |> ignore
        assembly

    [<TestMethod>]
    member _.``Every test in this assembly is discoverable`` () =
        TestDiscoveryGuard.AssertNoProblems (typeof<TestDiscoveryGuardTests>.Assembly, "MSTest must run every test of the self-test project")

    [<TestMethod>]
    member _.``The guard reports exactly the broken samples`` () =
        // Sorted the same way on both sides: the guard orders by member name, the expectation is written alphabetically
        Assert.StructurallyEquals (
            brokenSamples
            |> List.sortWith (fun struct (left, _) struct (right, _) -> String.CompareOrdinal (left, right)),
            namesAndKinds (TestDiscoveryGuard.FindProblems samplesAssembly),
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
    member _.``An async void test method is told to return Task`` () =
        let problem =
            problemOf (TestDiscoveryGuard.FindProblems samplesAssembly) "UnsupportedReturnTypeTests.is async void"
        Assert.Contains ("is async void", problem.Message, StringComparison.Ordinal, "The return type alone would not name the cause")
        Assert.EndsWith ("Make it return Task.", problem.Message, StringComparison.Ordinal, "The message must name the fix")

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
        Assert.EndsWith (
            deriveTestClass,
            problem.Message,
            StringComparison.Ordinal,
            "Marking an abstract base with TestClass would not make MSTest run its test, so the message must ask for a derived class"
        )

    [<TestMethod>]
    member _.``A test of an abstract test class nothing derives from is told to derive one`` () =
        let problem =
            problemOf (TestDiscoveryGuard.FindProblems samplesAssembly) "AbstractTests.test in an abstract class nothing derives from"
        Assert.EndsWith (deriveTestClass, problem.Message, StringComparison.Ordinal, "The message must name the fix")

    [<TestMethod>]
    member _.``A TestClass attribute declared inherited marks the classes deriving from its class`` () =
        // MSTest takes the mark of the base for the one of the derived class: it runs the test of the base there
        Assert.IsEmpty (
            TestDiscoveryGuard.FindProblems [ typeof<InheritedMarkTestsBase>; typeof<InheritedMarkTests> ],
            "The test of a base marked with an inherited TestClass attribute runs in the derived class that has no mark of its own"
        )

    [<TestMethod>]
    member _.``The built-in TestClass attribute does not mark the classes deriving from its class`` () =
        let problems = TestDiscoveryGuard.FindProblems [ typeof<UnmarkedDerivedTestsBase>; typeof<UnmarkedDerivedTests> ]
        let problem = Assert.ContainsSingle (problems, "The guard must report only the test of the abstract base")
        Assert.AreEqual (
            DiscoveryProblemKind.AbstractTestClass,
            problem.Kind,
            "The test of an abstract base must be reported: the derived class has no mark of its own, and the built-in attribute is not inherited"
        )
        Assert.EndsWith (deriveTestClass, problem.Message, StringComparison.Ordinal, "The message must name the fix")

    [<TestMethod>]
    member _.``A test that every test class overrides is judged through the overrides`` () =
        // MSTest judges the override in the test class, so the async void declaration it replaces is no problem
        Assert.IsEmpty (
            TestDiscoveryGuard.FindProblems [ typeof<SupersededTestsBase>; typeof<SupersedingTests> ],
            "The declaration of a test that its only test class overrides must not be judged"
        )

    [<TestMethod>]
    member _.``A test that a test class does not override is judged as declared`` () =
        let problem =
            problemOf (TestDiscoveryGuard.FindProblems samplesAssembly) "PartlySupersededTestsBase.partly superseded async void test"
        Assert.AreEqual (
            DiscoveryProblemKind.UnsupportedReturnType,
            problem.Kind,
            "KeepingTests runs the async void declaration as it is, so the guard must report it"
        )
        Assert.Contains ("is async void", problem.Message, StringComparison.Ordinal, "The message must name the cause")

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
            intClosure,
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
    member _.``A test class is judged for the tests it inherits from a generic base that is not given`` () =
        let problem =
            Assert.ContainsSingle (
                TestDiscoveryGuard.FindProblems [ typeof<IntReturnTests> ],
                "The inherited test returning int must be reported, although its generic base is not among the given types"
            )
        Assert.AreEqual (
            DiscoveryProblemKind.UnsupportedReturnType,
            problem.Kind,
            "What the closure makes of the return type is what MSTest rejects"
        )
        Assert.AreEqual (
            $"%s{samplesNamespace}GenericReturnTestsBase`1.returns the type argument",
            problem.MemberName,
            "The problem must be named after the generic definition, not after the closure with the assembly of its type argument"
        )
        Assert.Contains (
            intClosure,
            problem.Message,
            StringComparison.Ordinal,
            "The message must name the return type of the closure and the closure"
        )
        let withBase =
            Assert.ContainsSingle (
                TestDiscoveryGuard.FindProblems [ typedefof<GenericReturnTestsBase<_>>; typeof<IntReturnTests> ],
                "The inherited test returning int must be reported once when its generic base is given as well"
            )
        Assert.AreEqual (withBase.MemberName, problem.MemberName, "The problem must have the same name whether the base is given or not")
        Assert.AreEqual (withBase.Message, problem.Message, "The problem must read the same whether the base is given or not")

    [<TestMethod>]
    member _.``A test class inheriting valid tests from a base that is not given has no problems`` () =
        Assert.IsEmpty (
            TestDiscoveryGuard.FindProblems [ typeof<TaskReturnTests> ],
            "A closure that makes the inherited test return Task is a test MSTest runs"
        )
        Assert.IsEmpty (
            TestDiscoveryGuard.FindProblems [ typeof<ClosedGenericTests> ],
            "A closure of a generic base whose test returns unit is a test MSTest runs"
        )
        Assert.IsEmpty (
            TestDiscoveryGuard.FindProblems [ typeof<InheritedTests> ],
            "The test of an abstract base runs through its test class, so the base is not missing a test class when it is not given"
        )

    [<TestMethod>]
    member _.``A generic base that is not given is judged once for all the closures the given test classes derive from`` () =
        let problem =
            Assert.ContainsSingle (
                TestDiscoveryGuard.FindProblems [ typeof<TaskReturnTests>; typeof<IntReturnTests> ],
                "The closure with int must be reported once, and the closure with Task not at all"
            )
        Assert.Contains (
            intClosure,
            problem.Message,
            StringComparison.Ordinal,
            "The message must name the closure that MSTest rejects"
        )

    [<TestMethod>]
    member _.``Every closure MSTest rejects is named once`` () =
        let problem =
            Assert.ContainsSingle (
                TestDiscoveryGuard.FindProblems [
                    typedefof<GenericReturnTestsBase<_>>
                    typeof<TaskReturnTests>
                    typeof<IntReturnTests>
                    typeof<OtherIntReturnTests>
                    typeof<StringReturnTests>
                ],
                "The test of the generic base is one problem however many closures MSTest rejects"
            )
        Assert.Contains (
            $"%s{intClosure}, String in GenericReturnTestsBase<String>, but MSTest",
            problem.Message,
            StringComparison.Ordinal,
            "The message must name both rejected closures, the one with int once for its two test classes, and not the one with Task"
        )

    [<TestMethod>]
    member _.``A closure of a generic base that is given is judged as given, and the closures that are not are judged as inherited`` () =
        let problem =
            Assert.ContainsSingle (
                TestDiscoveryGuard.FindProblems [ typeof<GenericReturnTestsBase<int>>; typeof<IntReturnTests> ],
                "The closure the test class derives from is given, so it must be reported once, not again as inherited"
            )
        Assert.AreEqual (DiscoveryProblemKind.UnsupportedReturnType, problem.Kind, "The test returns int in the given closure")
        // Another test class derives from a closure that is not given, which makes the generic base judged as inherited as well
        Assert.ContainsSingle (
            TestDiscoveryGuard.FindProblems [ typeof<GenericReturnTestsBase<int>>; typeof<IntReturnTests>; typeof<TaskReturnTests> ],
            "The given closure with int must still be reported once, not again in the generic base judged for the closure with Task"
        )
        |> ignore
        let problems =
            TestDiscoveryGuard.FindProblems [ typeof<GenericReturnTestsBase<Task>>; typeof<IntReturnTests> ]
        Assert.HasCount (2, problems, "The given closure has no test class, and the closure the test class derives from is not given")
        let rejected =
            Assert.ContainsSingle (
                (fun (problem : DiscoveryProblem) -> problem.Kind.IsUnsupportedReturnType),
                problems,
                "The closure with int, which the test class derives from, must be judged although another closure is given"
            )
        Assert.Contains (
            intClosure,
            rejected.Message,
            StringComparison.Ordinal,
            "The message must name the closure that MSTest rejects"
        )
        Assert.ContainsSingle (
            (fun (problem : DiscoveryProblem) -> problem.Kind.IsMissingTestClass),
            problems,
            "The given closure with Task, which no given test class derives from, must be reported as missing its test class"
        )
        |> ignore

    [<TestMethod>]
    member _.``A defect of an inherited generic base that no closure changes is reported once under the generic definition`` () =
        let problem =
            Assert.ContainsSingle (
                TestDiscoveryGuard.FindProblems [ typeof<ClosedGenericStaticTests> ],
                "The static test the test class inherits from its generic base must be reported, although the base is not given"
            )
        Assert.AreEqual (DiscoveryProblemKind.StaticTestMethod, problem.Kind, "The test is static in every closure")
        Assert.AreEqual (
            $"%s{samplesNamespace}GenericStaticTestsBase`1.generic static test",
            problem.MemberName,
            "The problem must be named after the generic definition, not after the closure with the assembly of its type argument"
        )
        let withDefinition =
            Assert.ContainsSingle (
                TestDiscoveryGuard.FindProblems [ typedefof<GenericStaticTestsBase<_>>; typeof<ClosedGenericStaticTests> ],
                "The static test must be reported once when the generic definition is given as well"
            )
        Assert.AreEqual (problem.MemberName, withDefinition.MemberName, "The problem must have the same name whether the base is given or not")
        let withClosure =
            Assert.ContainsSingle (
                TestDiscoveryGuard.FindProblems [ typeof<GenericStaticTestsBase<int>>; typeof<ClosedGenericStaticTests> ],
                "The static test must be reported once when the closure the test class derives from is given as well"
            )
        Assert.AreEqual (problem.MemberName, withClosure.MemberName, "The problem must have the same name when a closure is given")

    [<TestMethod>]
    member _.``A defect of a generic base is reported once when both the definition and a closure are given`` () =
        let staticTest =
            Assert.ContainsSingle (
                TestDiscoveryGuard.FindProblems [
                    typedefof<GenericStaticTestsBase<_>>
                    typeof<GenericStaticTestsBase<int>>
                    typeof<ClosedGenericStaticTests>
                ],
                "The test is static in both forms of the base, which is one defect"
            )
        Assert.AreEqual (DiscoveryProblemKind.StaticTestMethod, staticTest.Kind, "The test is static")
        let internalTest =
            Assert.ContainsSingle (
                TestDiscoveryGuard.FindProblems [
                    typedefof<GenericInternalTestsBase<_>>
                    typeof<GenericInternalTestsBase<int>>
                    typeof<ClosedGenericInternalTests>
                ],
                "The test is internal in both forms of the base, which is one defect"
            )
        Assert.AreEqual (DiscoveryProblemKind.NonPublicTestMethod, internalTest.Kind, "The test is not public")
        Assert.AreEqual (
            $"%s{samplesNamespace}GenericInternalTestsBase`1.generic internal test",
            internalTest.MemberName,
            "The problem must be named after the generic definition, which is where the fix belongs"
        )

    [<TestMethod>]
    member _.``A defect of a generic base is reported once when a closure is given and a test class derives from another one`` () =
        let problems =
            TestDiscoveryGuard.FindProblems [ typeof<GenericStaticTestsBase<string>>; typeof<ClosedGenericStaticTests> ]
        Assert.HasCount (2, problems, "The test is static, and the given closure has no test class")
        Assert.ContainsSingle (
            (fun (problem : DiscoveryProblem) -> problem.Kind.IsStaticTestMethod),
            problems,
            "The test is static in the given closure and in the inherited one, which is one defect"
        )
        |> ignore

    [<TestMethod>]
    member _.``An override of a test that is not marked itself is reported once for all the test classes that have it`` () =
        let problem =
            Assert.ContainsSingle (
                TestDiscoveryGuard.FindProblems [ typeof<OverriddenTestsBase>; typeof<UnmarkedOverrideTests> ],
                "Only the override of the test whose attribute is not inherited must be reported"
            )
        Assert.AreEqual (DiscoveryProblemKind.MissingTestMethod, problem.Kind, "The override has no TestMethod attribute")
        Assert.AreEqual (
            $"%s{samplesNamespace}UnmarkedOverrideTests.overridden test",
            problem.MemberName,
            "The problem must point at the override, which is where the fix belongs"
        )
        Assert.EndsWith ("Mark the override with [<TestMethod>].", problem.Message, StringComparison.Ordinal, "The message must name the fix")

        let inherited =
            Assert.ContainsSingle (
                TestDiscoveryGuard.FindProblems [ typeof<InheritedUnmarkedOverrideTests> ],
                "A test class that inherits the override skips the test as well"
            )
        Assert.AreEqual (problem.MemberName, inherited.MemberName, "The problem must point at the override, not at the test class inheriting it")
        Assert.ContainsSingle (
            TestDiscoveryGuard.FindProblems [ typeof<UnmarkedOverrideTests>; typeof<InheritedUnmarkedOverrideTests> ],
            "The override is one problem however many test classes have it"
        )
        |> ignore

        Assert.IsEmpty (
            TestDiscoveryGuard.FindProblems [ typeof<RepairedOverrideTests> ],
            "A test class that overrides the override with a test runs the test"
        )

    [<TestMethod>]
    member _.``A test class is judged for the tests it inherits from a base class that is not given`` () =
        let expected = [
            struct ("BrokenInheritedTestsBase.inherited internal test", DiscoveryProblemKind.NonPublicTestMethod)
            struct ("BrokenInheritedTestsBase.inherited static test", DiscoveryProblemKind.StaticTestMethod)
        ]
        Assert.StructurallyEquals (
            expected,
            namesAndKinds (TestDiscoveryGuard.FindProblems [ typeof<BrokenInheritedTests> ]),
            "The broken tests of the base class two levels up must be reported, and the valid test of the class in between not"
        )
        Assert.StructurallyEquals (
            expected,
            namesAndKinds (TestDiscoveryGuard.FindProblems [ typeof<BrokenInheritedTestsBase>; typeof<BrokenInheritedTests> ]),
            "The broken tests must be reported once when their base class is given as well"
        )
        Assert.StructurallyEquals (
            expected,
            namesAndKinds (TestDiscoveryGuard.FindProblems [ typeof<BrokenInheritedTestsMiddle>; typeof<BrokenInheritedTests> ]),
            "The broken tests must be reported once when only the class between them and the test class is given"
        )
        Assert.StructurallyEquals (
            expected,
            namesAndKinds (TestDiscoveryGuard.FindProblems [ typeof<BrokenInheritedTests>; typeof<OtherBrokenInheritedTests> ]),
            "The broken tests must be reported once however many given test classes inherit them"
        )

    [<TestMethod>]
    member _.``A test class is judged for the tests it inherits from a base class of another assembly`` () =
        let assembly = assemblyDerivingFrom typeof<BrokenInheritedTestsBase>
        let typesOfAssembly : Type seq = assembly.GetTypes ()
        Assert.DoesNotContain<Type> (
            typeof<BrokenInheritedTestsBase>,
            typesOfAssembly,
            "The base class lives in another assembly, so the types of the test assembly never include it"
        )
        Assert.StructurallyEquals (
            [
                struct ("BrokenInheritedTestsBase.inherited internal test", DiscoveryProblemKind.NonPublicTestMethod)
                struct ("BrokenInheritedTestsBase.inherited static test", DiscoveryProblemKind.StaticTestMethod)
            ],
            namesAndKinds (TestDiscoveryGuard.FindProblems assembly),
            "The guard must report the broken tests the test class of the assembly inherits from the other assembly"
        )
        Assert.IsEmpty (
            TestDiscoveryGuard.FindProblems (assemblyDerivingFrom typeof<InheritedTestsBase>),
            "The guard must accept the valid test the test class of the assembly inherits from the other assembly"
        )

    [<TestMethod>]
    member _.``Internal tests are reported unless the assembly is marked with DiscoverInternals`` () =
        Assert.StructurallyEquals (
            [
                struct ("InternalTests", DiscoveryProblemKind.NonPublicTestClass)
                struct ("InternalTests.NestedInternalTests", DiscoveryProblemKind.NonPublicTestClass)
                struct ("InternalTests.NestedPrivateTests", DiscoveryProblemKind.NonPublicTestClass)
                struct ("PublicTests.internal test", DiscoveryProblemKind.NonPublicTestMethod)
                struct ("PublicTests.private test", DiscoveryProblemKind.NonPublicTestMethod)
                struct ("PublicTests.protected internal test", DiscoveryProblemKind.NonPublicTestMethod)
            ],
            namesAndKinds (TestDiscoveryGuard.FindProblems (assemblyWithTestsOfEveryVisibility false)),
            "MSTest runs only public tests of public classes without the attribute"
        )
        Assert.StructurallyEquals (
            [
                struct ("InternalTests.NestedInternalTests.private test", DiscoveryProblemKind.NonPublicTestMethod)
                struct ("InternalTests.NestedInternalTests.protected internal test", DiscoveryProblemKind.NonPublicTestMethod)
                struct ("InternalTests.NestedPrivateTests", DiscoveryProblemKind.NonPublicTestClass)
                struct ("InternalTests.private test", DiscoveryProblemKind.NonPublicTestMethod)
                struct ("InternalTests.protected internal test", DiscoveryProblemKind.NonPublicTestMethod)
                struct ("PublicTests.private test", DiscoveryProblemKind.NonPublicTestMethod)
                struct ("PublicTests.protected internal test", DiscoveryProblemKind.NonPublicTestMethod)
            ],
            namesAndKinds (TestDiscoveryGuard.FindProblems (assemblyWithTestsOfEveryVisibility true)),
            "The attribute makes MSTest run the internal tests as well, and still no private or protected internal ones"
        )

    [<TestMethod>]
    member _.``The tests of classes with the same name in different assemblies are reported separately`` () =
        // Built the same way, so their classes and tests share not only the names, but the metadata tokens as well
        let assemblies = [| assemblyWithTestsOfEveryVisibility false; assemblyWithTestsOfEveryVisibility false |]
        Assert.StructurallyEquals (
            namesAndKinds (TestDiscoveryGuard.FindProblems assemblies[0])
            |> Seq.collect (Seq.replicate assemblies.Length)
            |> Seq.toList,
            namesAndKinds (TestDiscoveryGuard.FindProblems (assemblies |> Seq.collect _.GetTypes())),
            "Each problem must be reported once for each of the two assemblies"
        )

    [<TestMethod>]
    member _.``Valid tests produce no problems`` () =
        Assert.IsEmpty (
            TestDiscoveryGuard.FindProblems [
                typeof<ValidTests>
                typeof<InheritedTestsBase>
                typeof<InheritedTests>
                typeof<InheritedMarkTestsBase>
                typeof<InheritedMarkTests>
                typedefof<GenericTestsBase<_>>
                typeof<ClosedGenericTests>
                typedefof<GenericReturnTestsBase<_>>
                typeof<TaskReturnTests>
                typeof<OverriddenTestsBase>
                typeof<MarkedOverrideTests>
                typeof<SupersededTestsBase>
                typeof<SupersedingTests>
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
            $"TestDiscoveryGuard found %d{brokenSamples.Length} problem(s) in FSharp.Data.GraphQL.Testing.Tests.DiscoverySamples that make MSTest skip or reject tests.",
            message,
            StringComparison.Ordinal,
            "The failure must count the problems and name the assembly"
        )
        Assert.Contains ("The samples are broken on purpose", message, StringComparison.Ordinal, "The failure must include the caller's message")
        Assert.Contains ($"- %s{samplesNamespace}StructTests is marked", message, StringComparison.Ordinal, "The failure must list each problem")
