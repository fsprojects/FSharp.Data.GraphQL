// Samples of tests MSTest runs, skips or rejects, which the TestDiscoveryGuard tests check the guard against. Nothing runs
// them: this assembly is not a test application.
namespace FSharp.Data.GraphQL.Testing.Tests.DiscoverySamples

open System
open System.Runtime.CompilerServices
open System.Threading.Tasks
open Microsoft.VisualStudio.TestTools.UnitTesting

// Tests MSTest runs: the guard must report none of them

/// Test methods of every shape MSTest runs.
[<TestClass>]
type ValidTests () =

    /// Returns unit.
    [<TestMethod>]
    member _.``returns unit`` () = ()

    /// Returns Task.
    [<TestMethod>]
    member _.``returns Task`` () : Task = Task.CompletedTask

    /// Returns ValueTask.
    [<TestMethod>]
    member _.``returns ValueTask`` () : ValueTask = ValueTask.CompletedTask

    /// Takes data rows.
    [<TestMethod; DataRow 1; DataRow 2>]
    member _.``takes data rows`` (value : int) = ignore value

    /// A plain member: no test, whatever it returns.
    member _.``not a test`` () = 42

/// An abstract base without the TestClass attribute whose test runs through the derived test class.
[<AbstractClass>]
type InheritedTestsBase () =

    /// Runs as a test of InheritedTests.
    [<TestMethod>]
    member _.``inherited test`` () = ()

/// The test class the inherited test runs in.
[<TestClass>]
type InheritedTests () =
    inherit InheritedTestsBase ()

/// A TestClass attribute that the classes deriving from a marked one inherit, which the built-in attribute does not.
[<AttributeUsage (AttributeTargets.Class, AllowMultiple = false, Inherited = true)>]
type InheritedTestClassAttribute () =
    inherit TestClassAttribute ()

/// An abstract base marked with the inherited attribute, whose test runs through the derived class that has no mark of its own.
[<InheritedTestClass; AbstractClass>]
type InheritedMarkTestsBase () =

    /// Runs as a test of InheritedMarkTests.
    [<TestMethod>]
    member _.``test of an inherited mark`` () = ()

/// The test class that is marked through its base class only.
type InheritedMarkTests () =
    inherit InheritedMarkTestsBase ()

/// A generic abstract base whose test runs through the test class closing it.
[<AbstractClass>]
type GenericTestsBase<'T> () =

    /// Runs as a test of ClosedGenericTests.
    [<TestMethod>]
    member _.``generic inherited test`` () = ignore typeof<'T>

/// The test class closing the generic base.
[<TestClass>]
type ClosedGenericTests () =
    inherit GenericTestsBase<int> ()

/// A generic abstract base whose test returns its type parameter, which each test class closing the base fixes.
[<AbstractClass>]
type GenericReturnTestsBase<'T> () =

    /// What the test returns.
    abstract Create : unit -> 'T

    /// Returns the type argument, so it is a test of the classes closing the base with Task or ValueTask only.
    [<TestMethod>]
    member this.``returns the type argument`` () : 'T = this.Create ()

/// The test class closing the generic base with Task: its inherited test returns Task, which MSTest runs.
[<TestClass>]
type TaskReturnTests () =
    inherit GenericReturnTestsBase<Task> ()

    /// A Task that is complete.
    override _.Create () = Task.CompletedTask

/// An abstract base without the TestClass attribute whose tests the classes deriving from it override.
[<AbstractClass>]
type OverriddenTestsBase () =

    /// Runs where the override is marked as well.
    [<TestMethod>]
    abstract ``overridden test`` : unit -> unit

    /// Runs wherever it is overridden: unlike TestMethod, the attribute is inherited.
    [<STATestMethod>]
    abstract ``overridden test with an inherited attribute`` : unit -> unit

/// The test class whose overrides are tests.
[<TestClass>]
type MarkedOverrideTests () =
    inherit OverriddenTestsBase ()

    /// Runs.
    [<TestMethod>]
    override _.``overridden test`` () = ()

    /// Runs, although the attribute is not repeated.
    override _.``overridden test with an inherited attribute`` () = ()

/// An abstract base without the TestClass attribute whose test is async void, as a base class of a referenced library may declare
/// one: only the attribute tells it from a test returning unit. F# has no such methods.
[<AbstractClass>]
type SupersededTestsBase () =

    /// What the test class overrides.
    abstract ``superseded async void test`` : unit -> unit

    /// Replaced by the test class, so MSTest never judges this declaration. The attributes of a virtual member are emitted from its
    /// default implementation, not from the abstract slot.
    [<TestMethod; AsyncStateMachine(typeof<obj>)>]
    default _.``superseded async void test`` () = ()

/// The test class that replaces the async void test with one returning unit.
[<TestClass>]
type SupersedingTests () =
    inherit SupersededTestsBase ()

    /// Runs, and is what MSTest judges in the place of the declaration it overrides.
    [<TestMethod>]
    override _.``superseded async void test`` () = ()

/// The TestContext property MSTest sets before each test.
[<TestClass>]
type TestContextTests () =

    /// Public, with a getter.
    member val TestContext : TestContext | null = null with get, set

    /// Runs.
    [<TestMethod>]
    member _.``test with a TestContext`` () = ()

/// A private TestContext property: internal in IL, so MSTest accepts it, although it never sets it.
[<TestClass>]
type PrivateTestContextTests () =

    /// Private.
    member val private TestContext : TestContext | null = null with get, set

    /// Runs.
    [<TestMethod>]
    member _.``test with a private TestContext`` () = ()

/// A base class without the TestClass attribute holding a static TestContext property.
type StaticTestContextBase () =

    /// MSTest checks only the properties a test class declares itself.
    static member val TestContext : TestContext | null = null with get, set

/// The test class inheriting the static property.
[<TestClass>]
type InheritedTestContextTests () =
    inherit StaticTestContextBase ()

    /// Runs.
    [<TestMethod>]
    member _.``test with an inherited static TestContext`` () = ()

/// A public module holding a test class: MSTest discovers nested public classes.
module NestedTests =

    /// A test class nested in a module.
    [<TestClass>]
    type Nested () =

        /// Runs.
        [<TestMethod>]
        member _.``nested test`` () = ()

// Tests MSTest skips without a word

/// Module-level tests: static methods of a static class.
module ModuleLevelTests =

    /// Skipped.
    [<TestMethod>]
    let ``module-level test`` () = ()

    /// Skipped, although marked by an attribute derived from TestMethodAttribute.
    [<STATestMethod>]
    let ``module-level test with a derived attribute`` () = ()

/// A module marked with the TestClass attribute: still a static class.
[<TestClass>]
module ModuleMarkedTestClass =

    /// Skipped.
    [<TestMethod>]
    let ``module-level test in a module marked TestClass`` () = ()

/// A class without the TestClass attribute.
type MissingTestClassTests () =

    /// Skipped.
    [<TestMethod>]
    member _.``test without TestClass`` () = ()

/// An abstract test class nothing derives from.
[<TestClass; AbstractClass>]
type AbstractTests () =

    /// Skipped.
    [<TestMethod>]
    member _.``test in an abstract class nothing derives from`` () = ()

/// An abstract test class marked with the built-in attribute, which the class deriving from it does not inherit.
[<TestClass; AbstractClass>]
type UnmarkedDerivedTestsBase () =

    /// Skipped: the derived class is no test class.
    [<TestMethod>]
    member _.``test of a base whose derived class has no mark`` () = ()

/// A class that has no TestClass attribute of its own, and gets none from its base class.
type UnmarkedDerivedTests () =
    inherit UnmarkedDerivedTestsBase ()

/// An abstract base without the TestClass attribute whose async void test only one of its test classes replaces.
[<AbstractClass>]
type PartlySupersededTestsBase () =

    /// What one test class overrides.
    abstract ``partly superseded async void test`` : unit -> unit

    /// Runs as it is in KeepingTests, where MSTest rejects it (UTA007).
    [<TestMethod; AsyncStateMachine(typeof<obj>)>]
    default _.``partly superseded async void test`` () = ()

/// A test class that replaces the async void test.
[<TestClass>]
type PartlySupersedingTests () =
    inherit PartlySupersededTestsBase ()

    /// Runs.
    [<TestMethod>]
    override _.``partly superseded async void test`` () = ()

/// A test class that keeps the async void test of the base.
[<TestClass>]
type KeepingTests () =
    inherit PartlySupersededTestsBase ()

/// A test class overriding a test without the attribute.
[<TestClass>]
type UnmarkedOverrideTests () =
    inherit OverriddenTestsBase ()

    /// Skipped, although it overrides a test.
    override _.``overridden test`` () = ()

    /// Runs.
    override _.``overridden test with an inherited attribute`` () = ()

/// Another test class with the same override, which is skipped here as well.
[<TestClass>]
type InheritedUnmarkedOverrideTests () =
    inherit UnmarkedOverrideTests ()

/// A test class overriding the skipped override with a test, which runs.
[<TestClass>]
type RepairedOverrideTests () =
    inherit UnmarkedOverrideTests ()

    /// Runs.
    [<TestMethod>]
    override _.``overridden test`` () = ()

// F# rejects [<TestClass>] on a struct with FS0842, an error in Release builds; MSTest would skip the struct
#nowarn "842"

/// A struct marked with the TestClass attribute.
[<TestClass; Struct>]
type StructTests =

    /// Skipped.
    [<TestMethod>]
    member _.``test in a struct`` () = ()

#warnon "842"

// Tests that make MSTest fail discovery of the whole assembly

/// Test methods returning what MSTest does not await or ignore (UTA007).
[<TestClass>]
type UnsupportedReturnTypeTests () =

    /// Returns an Async of unit.
    [<TestMethod>]
    member _.``returns Async`` () = async { () }

    /// Returns a Task of unit: a task CE without the Task annotation.
    [<TestMethod>]
    member _.``returns Task of unit`` () = task { () }

    /// Returns int.
    [<TestMethod>]
    member _.``returns int`` () = 42

    /// What C# compiles an async void method to, as a base class of a referenced library may declare one: only the attribute tells
    /// it from a test returning unit. F# has no such methods.
    [<TestMethod; AsyncStateMachine(typeof<obj>)>]
    member _.``is async void`` () = ()

/// The test class closing the generic base with int: its inherited test returns int (UTA007).
[<TestClass>]
type IntReturnTests () =
    inherit GenericReturnTestsBase<int> ()

    /// An int.
    override _.Create () = 42

/// Another test class closing the generic base with int: the closure MSTest rejects is the same.
[<TestClass>]
type OtherIntReturnTests () =
    inherit GenericReturnTestsBase<int> ()

    /// Another int.
    override _.Create () = 43

/// The test class closing the generic base with string: its inherited test returns string (UTA007).
[<TestClass>]
type StringReturnTests () =
    inherit GenericReturnTestsBase<string> ()

    /// A string.
    override _.Create () = "text"

/// An abstract base without the TestClass attribute holding two tests the test classes deriving from it cannot run: one that is
/// not public (UTA007), and a static one, which MSTest does not even see through a derived class.
[<AbstractClass>]
type BrokenInheritedTestsBase () =

    /// Static.
    [<TestMethod>]
    static member ``inherited static test`` () = ()

    /// Internal.
    [<TestMethod>]
    member internal _.``inherited internal test`` () = ()

/// An abstract class between the broken base and the test classes, whose own test is valid: the guard follows the whole chain
/// of base classes of a test class.
[<AbstractClass>]
type BrokenInheritedTestsMiddle () =
    inherit BrokenInheritedTestsBase ()

    /// Runs as a test of the classes deriving from it.
    [<TestMethod>]
    member _.``test of the middle class`` () = ()

/// A test class inheriting the broken tests through the middle class.
[<TestClass>]
type BrokenInheritedTests () =
    inherit BrokenInheritedTestsMiddle ()

/// Another test class inheriting the same broken tests: they are one problem each, not one per test class.
[<TestClass>]
type OtherBrokenInheritedTests () =
    inherit BrokenInheritedTestsMiddle ()

/// A generic abstract base without the TestClass attribute whose test is static, whatever closure a test class gives it.
[<AbstractClass>]
type GenericStaticTestsBase<'T> () =

    /// Static.
    [<TestMethod>]
    static member ``generic static test`` () = ignore typeof<'T>

/// The test class closing the generic base with int: its inherited test is static.
[<TestClass>]
type ClosedGenericStaticTests () =
    inherit GenericStaticTestsBase<int> ()

/// A generic abstract base without the TestClass attribute whose test is not public, whatever closure a test class gives it.
[<AbstractClass>]
type GenericInternalTestsBase<'T> () =

    /// Internal.
    [<TestMethod>]
    member internal _.``generic internal test`` () = ignore typeof<'T>

/// The test class closing the generic base with int: its inherited test is not public (UTA007).
[<TestClass>]
type ClosedGenericInternalTests () =
    inherit GenericInternalTestsBase<int> ()

/// A static test method (UTA007).
[<TestClass>]
type StaticTestMethodTests () =

    /// Static.
    [<TestMethod>]
    static member ``static test`` () = ()

/// A test method that is not public (UTA007).
[<TestClass>]
type NonPublicTestMethodTests () =

    /// Internal.
    [<TestMethod>]
    member internal _.``internal test`` () = ()

/// A test method taking a byref.
[<TestClass>]
type ByrefParameterTests () =

    /// Takes a byref.
    [<TestMethod>]
    member _.``takes a byref`` (value : byref<int>) = value <- 42

/// A static TestContext property (UTA031).
[<TestClass>]
type StaticTestContextTests () =

    /// Static.
    static member val TestContext : TestContext | null = null with get, set

    /// Never runs: discovery fails.
    [<TestMethod>]
    member _.``test with a static TestContext`` () = ()

/// A TestContext property without a getter (UTA031).
[<TestClass>]
type SetOnlyTestContextTests () =

    /// Set only.
    member _.TestContext
        with set (_ : TestContext) = ()

/// An abstract TestContext property (UTA031): MSTest checks abstract test classes too.
[<TestClass; AbstractClass>]
type AbstractTestContextTests () =

    /// Abstract.
    abstract TestContext : TestContext | null with get, set

/// A module marked with the TestClass attribute holding a TestContext value, which compiles to a static property (UTA031).
[<TestClass>]
module ModuleTestContext =

    /// Static.
    let mutable TestContext : TestContext | null = null

/// A test class that is not public (UTA001).
[<TestClass>]
type internal NonPublicTests () =

    /// In an internal class.
    [<TestMethod>]
    member _.``test in an internal class`` () = ()

/// A module marked with the TestClass attribute that is not public and holds no test (UTA001): MSTest checks the
/// visibility before it passes over a static class.
[<TestClass>]
module internal NonPublicModuleMarkedTestClass =

    /// No test.
    let helper () = ()

/// A generic test class MSTest cannot instantiate.
[<TestClass>]
type GenericTests<'T> () =

    /// In a generic class.
    [<TestMethod>]
    member _.``test in a generic class`` () = ignore typeof<'T>
