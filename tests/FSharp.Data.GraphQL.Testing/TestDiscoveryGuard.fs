namespace FSharp.Data.GraphQL.Testing

open System
open System.Collections.Generic
open System.Reflection
open System.Runtime.CompilerServices
open System.Runtime.InteropServices
open System.Threading.Tasks
open Microsoft.VisualStudio.TestTools.UnitTesting

/// <summary>What keeps MSTest from running a test, as found by <see cref="TestDiscoveryGuard"/>.</summary>
[<RequireQualifiedAccess>]
type DiscoveryProblemKind =
    /// <summary>
    /// A <c>[&lt;TestMethod&gt;]</c> function of an F# module. A module compiles to a static class, so the test is a static
    /// method no <c>[&lt;TestClass&gt;]</c> instance has, and MSTest skips it without a word.
    /// </summary>
    | ModuleLevelTestMethod
    /// <summary>
    /// A static test method of a type. MSTest fails discovery with UTA007 when the type is a test class and skips the
    /// method otherwise.
    /// </summary>
    | StaticTestMethod
    /// <summary>
    /// A test method that is not public in a public type. MSTest fails discovery with UTA007 when the type is a test class
    /// and skips the method otherwise. The members of a type that is not public are not reported separately: F# compiles
    /// them as non-public, and making the type public fixes them along with it. A test class of an assembly marked with
    /// <see cref="T:Microsoft.VisualStudio.TestTools.UnitTesting.DiscoverInternalsAttribute"/> runs internal test methods too.
    /// </summary>
    | NonPublicTestMethod
    /// <summary>
    /// A test method returning anything but <see cref="unit"/>, <see cref="T:System.Threading.Tasks.Task"/> or
    /// <see cref="T:System.Threading.Tasks.ValueTask"/>, such as <c>Async&lt;unit&gt;</c> or <c>Task&lt;unit&gt;</c>,
    /// which <c>task { }</c> builds unless the method is annotated <c>: Task</c>. MSTest fails discovery with UTA007 when
    /// its type is a test class and skips it otherwise. A method of a generic base class that returns a type parameter is
    /// judged by what each test class deriving from the base closes the parameter with. An <see langword="async"/>
    /// <see langword="void"/> method of a C# base class, which nothing can await, is rejected too, although it returns what a
    /// method returning <see cref="unit"/> does.
    /// </summary>
    | UnsupportedReturnType
    /// <summary>
    /// A test method taking a <see cref="byref"/>. MSTest fails discovery when its type is a test class and skips it otherwise.
    /// </summary>
    | ByrefParameter
    /// <summary>
    /// A method overriding a test that is not marked <c>[&lt;TestMethod&gt;]</c> itself. An override does not inherit that
    /// attribute, so MSTest skips the test without a word in every test class that has the override.
    /// </summary>
    | MissingTestMethod
    /// <summary>
    /// A test method of a type without <c>[&lt;TestClass&gt;]</c> that no test class derives from. MSTest skips it without
    /// a word.
    /// </summary>
    | MissingTestClass
    /// <summary>
    /// A test method of an abstract test class that no concrete test class derives from. MSTest skips it without a word.
    /// </summary>
    | AbstractTestClass
    /// <summary>
    /// A test class that is not public, or is nested in a type or module that is not. MSTest fails discovery with UTA001.
    /// In an assembly marked with <see cref="T:Microsoft.VisualStudio.TestTools.UnitTesting.DiscoverInternalsAttribute"/> an
    /// internal test class is as good as a public one.
    /// </summary>
    | NonPublicTestClass
    /// <summary>A test class that is a generic type definition and not abstract. MSTest fails discovery.</summary>
    | GenericTestClass
    /// <summary>
    /// A test class that is a struct. F# warns about <c>[&lt;TestClass&gt;]</c> on a struct (FS0842), and MSTest skips it
    /// without a word.
    /// </summary>
    | ValueTypeTestClass
    /// <summary>
    /// A property of type <see cref="T:Microsoft.VisualStudio.TestTools.UnitTesting.TestContext"/> a test class declares
    /// that is static, abstract or has no getter. MSTest fails discovery with UTA031. It accepts an F#
    /// <see langword="private"/> property, which is internal in IL.
    /// </summary>
    | InvalidTestContextProperty

/// What keeps MSTest from running tests, as found by TestDiscoveryGuard.
[<NoComparison>]
type DiscoveryProblem = {
    /// What keeps MSTest from running the test.
    Kind : DiscoveryProblemKind
    /// The test method, the test class when the problem is the class itself, or the TestContext property.
    Member : MemberInfo
    /// The full name of the member: its namespace, enclosing modules and types, and its own name, joined by dots.
    MemberName : string
    /// What is wrong and how to fix it, starting with the member name.
    Message : string
}

/// <summary>
/// Finds the tests of an assembly that MSTest skips without a word or that make it fail discovery. F# gets no MSTest
/// analyzers (MSTEST0002, MSTEST0003 and the others are Roslyn analyzers for C#), so a test project calls
/// <see cref="M:FSharp.Data.GraphQL.Testing.TestDiscoveryGuard.AssertNoProblems(System.Reflection.Assembly,System.String)"/>
/// from one of its own tests:
/// <code>
/// [&lt;TestMethod&gt;]
/// member _.``Every test in this assembly is discoverable`` () =
///     TestDiscoveryGuard.AssertNoProblems (typeof&lt;MyTests&gt;.Assembly)
/// </code>
/// <para>
/// The silent cases are the reason for the guard: a <c>[&lt;TestMethod&gt;]</c> on a function of an F# module, a test
/// method in a type without <c>[&lt;TestClass&gt;]</c>, a test method in an abstract test class nothing derives from, and an
/// override of a test that is not marked <c>[&lt;TestMethod&gt;]</c> itself all pass a run as if they did not exist. The cases
/// MSTest rejects itself (UTA001, UTA007, UTA031, a generic test class, a <see cref="byref"/> parameter) make it fail discovery
/// and run no test at all; the guard reports each of them with the F# fix.
/// </para>
/// <para>
/// A test method belongs to the type that declares it; it runs when that type, or a type deriving from it, is a public,
/// concrete, non-generic class marked <c>[&lt;TestClass&gt;]</c> itself. An abstract base class holding test methods for its
/// derived test classes is therefore fine, and so is a generic one: MSTest sees its methods in the closure the test class
/// derives from, so a method returning a type parameter is valid when that closure makes it
/// <see cref="T:System.Threading.Tasks.Task"/> or <see cref="T:System.Threading.Tasks.ValueTask"/>.
/// </para>
/// <para>
/// The mark is not inherited by the classes deriving from a marked one, because
/// <see cref="T:Microsoft.VisualStudio.TestTools.UnitTesting.TestClassAttribute"/> is declared so. An attribute derived from it
/// that is declared inherited, with <see cref="T:System.AttributeUsageAttribute"/> and <c>Inherited = true</c>, marks the classes
/// deriving from the marked one as well, and the guard counts them as test classes like MSTest does.
/// </para>
/// <para>
/// MSTest runs internal test classes and internal test methods as well when the assembly of the test class is marked with
/// <see cref="T:Microsoft.VisualStudio.TestTools.UnitTesting.DiscoverInternalsAttribute"/>, and the guard accepts them there.
/// Tests of any other visibility, such as <see langword="private"/> or
/// <see langword="protected"/> <see langword="internal"/> ones of a C# base class, stay rejected.
/// </para>
/// <para>
/// MSTest runs the test methods a test class inherits like its own, and rejects them under the same rules, wherever the base
/// class lives. The guard therefore judges the test methods the checked types declare and the ones their test classes inherit
/// from base classes outside them, such as the base classes of a referenced library, which
/// <see cref="M:System.Reflection.Assembly.GetTypes"/> never includes. A base class that is not among the checked types needs no
/// test class of its own: the test classes deriving from it run its tests.
/// </para>
/// </summary>
[<AbstractClass; Sealed>]
type TestDiscoveryGuard private () =

    static let supportedReturnTypes = [| typeof<Void>; typeof<Task>; typeof<ValueTask> |]

    // What an asynchronous F# test returns when it lacks the `: Task` annotation
    static let asynchronousReturnTypes = [| typedefof<Task<_>>; typedefof<ValueTask<_>>; typedefof<Async<_>> |]

    static let isAsynchronous (returnType : Type) =
        returnType.IsGenericType
        && asynchronousReturnTypes
           |> Array.contains (returnType.GetGenericTypeDefinition ())

    // What C# compiles an async void method to; F# has no such methods, so a test class can only inherit one
    static let isAsyncVoid (method : MethodInfo) =
        Type.(=) (method.ReturnType, typeof<Void>)
        && method.IsDefined (typeof<AsyncStateMachineAttribute>, false)

    static let hasSupportedReturnType (method : MethodInfo) =
        supportedReturnTypes |> Array.contains method.ReturnType
        && not (isAsyncVoid method)

    static let allDeclaredMembers =
        BindingFlags.Public
        ||| BindingFlags.NonPublic
        ||| BindingFlags.Instance
        ||| BindingFlags.Static
        ||| BindingFlags.DeclaredOnly

    // The instance methods of a type with the ones it inherits, in the form MSTest enumerates them
    static let allInstanceMethods =
        BindingFlags.Public
        ||| BindingFlags.NonPublic
        ||| BindingFlags.Instance

    // F# puts several CompilationMapping attributes on some types, so all of them are looked at
    static let isModule (type' : Type) =
        type'.GetCustomAttributes<CompilationMappingAttribute>()
        |> Seq.exists (fun mapping ->
            mapping.SourceConstructFlags
            &&& SourceConstructFlags.KindMask
                =
                SourceConstructFlags.Module
        )

    // MSTest takes the attribute of a base class for the one of the derived class when the attribute type is declared inherited.
    // TestClassAttribute itself is not, so it is wanted on the class MSTest instantiates, but an attribute derived from it may be
    // declared with `AttributeUsage (Inherited = true)`. `inherit = true` leaves that to each attribute type, as MSTest does
    static let hasTestClass (type' : Type) = type'.IsDefined (typeof<TestClassAttribute>, true)

    // Derived attributes such as DataTestMethod and STATestMethod mark test methods too
    static let isTestMethod (method : MethodInfo) = method.IsDefined (typeof<TestMethodAttribute>, true)

    // Whether MSTest runs the internal tests of the assembly that `type'` belongs to as well as the public ones
    static let discoversInternals (type' : Type) = type'.Assembly.IsDefined (typeof<DiscoverInternalsAttribute>, false)

    // Public or internal, and nested in such types only. MSTest takes no test class of another visibility, such as a protected
    // internal one, whatever the assembly is marked with
    static let rec isPublicOrInternal (type' : Type) =
        match type'.DeclaringType with
        | null -> true
        | enclosing ->
            (type'.IsNestedPublic || type'.IsNestedAssembly)
            && isPublicOrInternal enclosing

    // Whether the visibility of a type lets MSTest take it for a test class
    static let isAccessible (type' : Type) =
        type'.IsVisible
        || (discoversInternals type' && isPublicOrInternal type')

    // Whether the visibility of a test method lets MSTest run it in the test class `runner`, whose assembly decides that for the
    // methods inherited from another assembly too
    static let isAccessibleIn (runner : Type) (method : MethodInfo) =
        method.IsPublic
        || (method.IsAssembly && discoversInternals runner)

    static let isRunnableTestClass (type' : Type) =
        type'.IsClass
        && not type'.IsAbstract
        && isAccessible type'
        && not type'.ContainsGenericParameters
        && hasTestClass type'

    // The classes whose TestContext properties MSTest checks. Abstract ones and modules are among them; a class that is not
    // accessible or is generic and concrete is rejected before that
    static let hasCheckedTestContext (type' : Type) =
        type'.IsClass
        && isAccessible type'
        && not (type'.IsGenericTypeDefinition && not type'.IsAbstract)
        && hasTestClass type'

    // MSTest's signature check: a property of exactly the TestContext type, whatever its name, needs a getter that is
    // neither private, static nor abstract. The setter does not matter. F# private is internal in IL, so it passes
    static let isInvalidTestContext (property : PropertyInfo) =
        Type.(=) (property.PropertyType, typeof<TestContext>)
        && match property.GetMethod with
           | null -> true
           | getter -> getter.IsPrivate || getter.IsStatic || getter.IsAbstract

    static let definitionOf (type' : Type) =
        if type'.IsGenericType then
            type'.GetGenericTypeDefinition ()
        else
            type'

    // The counterpart of a method in another form of the generic type that declares it: in a closure, where the type arguments are
    // filled in, or in the definition
    static let inForm (form : Type) (method : MethodInfo) : MethodInfo =
        match MethodBase.GetMethodFromHandle (method.MethodHandle, form.TypeHandle) with
        | :? MethodInfo as counterpart -> counterpart
        | _ -> method

    // Whether the test methods `declaring` declares run as part of `runner`: runner is `declaring` or derives from it,
    // possibly through a closed generic base. The types are compared exactly first, since a closed `declaring` is run by that
    // very closure and by no other; only a `declaring` that is a generic type definition is run by any closure of it
    static let rec runsTestsOf (declaring : Type) (runner : Type) =
        Type.(=) (runner, declaring)
        || (declaring.IsGenericTypeDefinition
            && Type.(=) (definitionOf runner, declaring))
        || (match runner.BaseType with
            | null -> false
            | baseType -> runsTestsOf declaring baseType)

    // The closures of the generic type definition `definition` that `runner` is or derives from: MSTest runs the test methods
    // the definition declares through them, with the type arguments filled in
    static let rec closuresOf (definition : Type) (runner : Type) : Type list =
        let inherited =
            match runner.BaseType with
            | null -> []
            | baseType -> closuresOf definition baseType
        if
            runner.IsGenericType
            && not runner.IsGenericTypeDefinition
            && Type.(=) (definitionOf runner, definition)
        then
            runner :: inherited
        else
            inherited

    // The base classes of `runner`, the nearest first, up to but not including `Object`, which declares no test methods. A generic
    // base is the closure `runner` derives from, with its type arguments filled in
    static let rec baseTypesOf (runner : Type) : Type list =
        match runner.BaseType with
        | null -> []
        | baseType when Type.(=) (baseType, typeof<obj>) -> []
        | baseType -> baseType :: baseTypesOf baseType

    // The methods of `runner` that override a test without being tests themselves. Of the overrides of a method reflection returns the
    // last one only, which is the one MSTest judges too
    static let unmarkedOverridesIn (runner : Type) : MethodInfo seq =
        let overridableTests =
            baseTypesOf runner
            |> Seq.collect _.GetMethods(allDeclaredMembers)
            |> Seq.filter (fun method -> method.IsVirtual && isTestMethod method)
            |> Seq.map _.GetBaseDefinition()
            |> Seq.toArray
        runner.GetMethods allInstanceMethods
        |> Seq.filter (fun method ->
            let overridden = method.GetBaseDefinition ()
            not (isTestMethod method)
            && overridableTests
               |> Array.exists _.HasSameMetadataDefinitionAs(overridden)
        )

    // Whether the test class `runner` overrides the virtual method `method`. Of the overrides of a method reflection returns the last
    // one only, and MSTest judges that one, so what `method` declares is not what runs in `runner`
    static let isOverriddenIn (runner : Type) (method : MethodInfo) =
        if method.IsVirtual then
            let slot = method.GetBaseDefinition ()
            runner.GetMethods allInstanceMethods
            |> Array.exists (fun candidate ->
                not (candidate.HasSameMetadataDefinitionAs method)
                && candidate.GetBaseDefinition().HasSameMetadataDefinitionAs(slot)
            )
        else
            false

    static let nameOf (type' : Type) =
        // Reflection joins nested types and F# modules with '+'; dots read the way the source does
        match type'.FullName with
        | null -> type'.Name
        | fullName -> fullName.Replace ('+', '.')

    static let typeProblem (type' : Type) (kind : DiscoveryProblemKind) =
        let name = nameOf type'
        let description =
            match kind with
            | DiscoveryProblemKind.NonPublicTestClass ->
                "is marked [<TestClass>] but is not public, or is nested in a type or module that is not, "
                + "so MSTest fails discovery of the whole assembly with UTA001. "
                + "It takes internal test classes only from an assembly marked [<assembly: DiscoverInternals>]."
            | DiscoveryProblemKind.GenericTestClass ->
                "is marked [<TestClass>] but is a generic type definition MSTest cannot instantiate, so MSTest fails "
                + "discovery of the whole assembly. Make it an abstract base of a [<TestClass>] that closes it."
            | _ -> "is marked [<TestClass>] but is a struct, so MSTest skips it without a word. Make it a class."
        {
            Kind = kind
            Member = type'
            MemberName = name
            Message = $"%s{name} %s{description}"
        }

    // `rejected` holds what MSTest rejects for the return type: the method itself, or its counterparts in the closures of a generic
    // type definition that test classes derive from. The other kinds do not need it
    static let methodProblem (declaring : Type) (method : MethodInfo) (rejected : MethodInfo list) (kind : DiscoveryProblemKind) =
        let declaringName = nameOf declaring
        let name = $"%s{declaringName}.%s{method.Name}"
        let description =
            match kind with
            | DiscoveryProblemKind.ModuleLevelTestMethod ->
                $"is a function of the F# module %s{declaringName}, which compiles to a static method of a static class, "
                + "so MSTest skips it without a word. Move it into a [<TestClass>] type as an instance member."
            | DiscoveryProblemKind.StaticTestMethod ->
                "is static, but MSTest runs instance test methods only: UTA007 in a [<TestClass>], skipped elsewhere. "
                + $"Declare it as member _.``%s{method.Name}`` () = ..."
            | DiscoveryProblemKind.NonPublicTestMethod ->
                "is not public, but MSTest runs public test methods only, and internal ones in an assembly marked "
                + "[<assembly: DiscoverInternals>]: UTA007 in a [<TestClass>], skipped elsewhere."
            | DiscoveryProblemKind.UnsupportedReturnType when isAsyncVoid method ->
                "is async void, but MSTest runs asynchronous test methods returning Task or ValueTask only, which it can await: "
                + "UTA007 in a [<TestClass>], skipped elsewhere. Make it return Task."
            | DiscoveryProblemKind.UnsupportedReturnType ->
                let fix =
                    if method.ReturnType.IsGenericParameter then
                        "Close the type parameter it returns with Task or ValueTask, or make it return unit."
                    elif isAsynchronous method.ReturnType then
                        $"Annotate it: member _.``%s{method.Name}`` () : Task = task {{ ... }}"
                    else
                        "Make it return unit: end it with an assertion, or pipe the last value into ignore."
                // A test method of a generic base returns what each closure of the base makes of its return type
                let returned =
                    rejected
                    |> Seq.map (fun asRun ->
                        let returnType = Formatting.typeName asRun.ReturnType
                        match asRun.DeclaringType with
                        | null -> returnType
                        | closure when Type.(=) (closure, declaring) -> returnType
                        | closure -> $"%s{returnType} in %s{Formatting.typeName closure}"
                    )
                    |> String.concat ", "
                $"returns %s{returned}, but MSTest runs test methods returning unit, Task or ValueTask only: UTA007 in a "
                + $"[<TestClass>], skipped elsewhere. %s{fix}"
            | DiscoveryProblemKind.ByrefParameter ->
                "takes a byref, which MSTest does not support: it fails discovery of the whole assembly in a [<TestClass>] and "
                + "skips the method elsewhere. Take the value itself."
            | DiscoveryProblemKind.MissingTestMethod ->
                "overrides a test but is not marked [<TestMethod>], which an override does not inherit, "
                + "so MSTest skips it without a word. Mark the override with [<TestMethod>]."
            | DiscoveryProblemKind.AbstractTestClass ->
                $"is declared in the abstract %s{declaringName}, and no concrete [<TestClass>] derives from it, "
                + "so MSTest skips it without a word. Derive a concrete [<TestClass>] from it."
            | _ ->
                // Marking the type itself helps only when MSTest can then create it
                let fix =
                    if declaring.IsAbstract || declaring.IsGenericTypeDefinition then
                        "Derive a concrete [<TestClass>] from it."
                    elif declaring.IsValueType then
                        $"Make %s{declaringName} a class marked [<TestClass>]."
                    elif not (isAccessible declaring) then
                        $"Make %s{declaringName} public and mark it with [<TestClass>]."
                    else
                        $"Mark %s{declaringName} with [<TestClass>]."
                $"is declared in %s{declaringName}, which is not marked [<TestClass>], and no [<TestClass>] derives from it, "
                + $"so MSTest skips it without a word. %s{fix}"
        {
            Kind = kind
            Member = method
            MemberName = name
            Message = $"%s{name} %s{description}"
        }

    static let testContextProblem (declaring : Type) (property : PropertyInfo) =
        let name = $"%s{nameOf declaring}.%s{property.Name}"
        {
            Kind = DiscoveryProblemKind.InvalidTestContextProperty
            Member = property
            MemberName = name
            Message =
                $"%s{name} is a TestContext property that is static, abstract or without a getter, so MSTest fails discovery "
                + "of the whole assembly with UTA031. Declare it as member val TestContext : TestContext | null = null with "
                + "get, set, and keep it public, or MSTest never sets it."
        }

    static let sortProblems (problems : DiscoveryProblem seq) =
        problems
        |> Seq.sortWith (fun left right ->
            match String.CompareOrdinal (left.MemberName, right.MemberName) with
            | 0 -> compare left.Kind right.Kind
            | order -> order
        )
        |> Seq.toList

    static let assertNoProblems (problems : DiscoveryProblem list) (scope : string) (message : string | null) =
        match problems with
        | [] -> ()
        | problems ->
            Assert.RaiseFailure (
                $"TestDiscoveryGuard found %i{problems.Length} problem(s) in %s{scope} that make MSTest skip or reject tests.",
                message,
                problems
                |> Seq.map (fun problem -> $"- %s{problem.Message}")
                |> String.concat Environment.NewLine
            )

    /// <summary>
    /// Finds the tests among the given types, and the tests their test classes inherit from other types, that MSTest skips or
    /// rejects.
    /// </summary>
    /// <param name="types">
    /// The types to check. The test methods they declare are judged, and so are the ones the test classes among them inherit
    /// from base classes that are not among them. Only the given types are searched for the test classes that derive from a type
    /// declaring test methods.
    /// </param>
    /// <returns>The problems found, ordered by member name; empty when MSTest runs every test.</returns>
    static member FindProblems (types : Type seq) : DiscoveryProblem list =
        let types = types |> Seq.distinct |> Seq.toArray
        let given = HashSet<Type> types
        let runners = types |> Array.filter isRunnableTestClass

        let classProblems =
            types
            // Modules marked [<TestClass>] are among them: MSTest passes over a public one, which is a static class, but
            // checks the visibility first, so it rejects one that is not public
            |> Seq.filter hasTestClass
            |> Seq.choose (fun type' ->
                if type'.IsValueType then
                    Some (typeProblem type' DiscoveryProblemKind.ValueTypeTestClass)
                elif not (isAccessible type') then
                    Some (typeProblem type' DiscoveryProblemKind.NonPublicTestClass)
                elif type'.IsGenericTypeDefinition && not type'.IsAbstract then
                    Some (typeProblem type' DiscoveryProblemKind.GenericTestClass)
                else
                    None
            )

        // MSTest checks a test method in the type it runs, where the type arguments of a generic base are filled in, so a method of
        // a generic type definition is checked in each closure of it that a test class derives from: a return type that is a type
        // parameter is the type the closure gives it. A definition no test class derives from has no return type to check, and is
        // reported for that. A closure that is given is judged as the type it is, so it is left out here, not to be reported twice.
        // A test class that overrides the method runs the override instead, which is judged as a test of its own, or reported as
        // unmarked; so the declaration is judged as long as some test class runs it as it is, or no test class runs it at all
        let methodsAsRun (declaring : Type) (runnersOfDeclaring : Type[]) (method : MethodInfo) : MethodInfo seq =
            if declaring.IsGenericTypeDefinition then
                runnersOfDeclaring
                |> Seq.collect (fun runner ->
                    closuresOf declaring runner
                    |> Seq.filter (fun closure -> not (given.Contains closure))
                    |> Seq.map (fun closure -> method |> inForm closure)
                    |> Seq.filter (fun asRun -> not (isOverriddenIn runner asRun))
                )
                // Several test classes may run the same closure, which has one counterpart of the method. The handle does not tell the
                // closures apart: the ones over reference types, such as Task and String, share the code and the handle
                |> Seq.distinct
            elif
                Array.isEmpty runnersOfDeclaring
                || runnersOfDeclaring
                   |> Array.exists (fun runner -> not (isOverriddenIn runner method))
            then
                Seq.singleton method
            else
                Seq.empty

        let methodProblemsOf (declaring : Type) =
            let inModule = isModule declaring
            let definition = definitionOf declaring
            let runnersOfDeclaring = runners |> Array.filter (runsTestsOf declaring)
            // The test classes decide whether their assemblies run internal tests; without one, the assembly of the method does
            let judges =
                match runnersOfDeclaring with
                | [||] -> [| declaring |]
                | runners -> runners

            declaring.GetMethods allDeclaredMembers
            |> Seq.filter isTestMethod
            |> Seq.collect (fun method -> seq {
                // A test is static or of some visibility in every form of a generic type, so this is said of the definition
                let ofDeclaration (kind : DiscoveryProblemKind) = methodProblem definition (method |> inForm definition) [] kind
                if inModule then
                    ofDeclaration DiscoveryProblemKind.ModuleLevelTestMethod
                elif method.IsStatic then
                    ofDeclaration DiscoveryProblemKind.StaticTestMethod
                // F# compiles the members of a non-public type as non-public; making the type public fixes both, and the
                // type has a problem of its own
                if
                    isAccessible declaring
                    && not (
                        judges
                        |> Array.forall (fun judge -> method |> isAccessibleIn judge)
                    )
                then
                    ofDeclaration DiscoveryProblemKind.NonPublicTestMethod
                if
                    method.GetParameters ()
                    |> Array.exists _.ParameterType.IsByRef
                then
                    ofDeclaration DiscoveryProblemKind.ByrefParameter

                // What a test returns and whether a test class runs it depend on the closure
                match
                    methodsAsRun declaring runnersOfDeclaring method
                    |> Seq.filter (hasSupportedReturnType >> not)
                    |> Seq.toList
                with
                | [] -> ()
                | rejected -> methodProblem declaring method rejected DiscoveryProblemKind.UnsupportedReturnType
                // A test class that is not public, generic or a struct has a problem of its own, reported above
                if not inModule && Array.isEmpty runnersOfDeclaring then
                    if not (hasTestClass declaring) then
                        methodProblem declaring method [] DiscoveryProblemKind.MissingTestClass
                    elif declaring.IsAbstract then
                        methodProblem declaring method [] DiscoveryProblemKind.AbstractTestClass
            })

        // MSTest runs the test methods a test class inherits like its own, wherever the base class lives, and the types of an
        // assembly never include a base class of another assembly. So the base classes of the test classes are judged like the given
        // types, except those a given type stands for already: the base class itself or, for a closure of a generic base, the
        // definition. A closure is judged through its definition, whose closures `methodsAsRun` tells apart, so a base class is
        // judged once however many test classes and closures derive from it. A test class derives from it, so it is never
        // reported as missing one
        let inheritedTypes =
            runners
            |> Seq.collect baseTypesOf
            |> Seq.filter (fun baseType -> not (given.Contains baseType || given.Contains (definitionOf baseType)))
            |> Seq.map definitionOf
            |> Seq.distinct

        let overrideProblems =
            runners
            |> Seq.collect unmarkedOverridesIn
            |> Seq.map (fun method ->
                let definition = definitionOf (nonNull method.DeclaringType)
                methodProblem definition (method |> inForm definition) [] DiscoveryProblemKind.MissingTestMethod
            )

        let methodProblems =
            seq {
                yield! types |> Seq.collect methodProblemsOf
                yield! inheritedTypes |> Seq.collect methodProblemsOf
                yield! overrideProblems
            }
            // Several forms of a generic type may be given or inherited, and each of them finds the problems of the definition;
            // several test classes may have the same override. The token tells overloads apart, but only within their module:
            // another assembly may have a class of the same name whose tests have the same tokens
            |> Seq.distinctBy (fun problem ->
                struct (problem.Kind, problem.MemberName, problem.Member.Module, problem.Member.MetadataToken)
            )

        // MSTest checks the properties a test class declares itself, not those it inherits
        let testContextProblems =
            types
            |> Seq.filter hasCheckedTestContext
            |> Seq.collect (fun declaring ->
                declaring.GetProperties allDeclaredMembers
                |> Seq.filter isInvalidTestContext
                |> Seq.map (testContextProblem declaring)
            )

        seq {
            yield! classProblems
            yield! methodProblems
            yield! testContextProblems
        }
        |> sortProblems

    /// <summary>
    /// Finds the tests of an assembly, and the tests its test classes inherit from base classes of other assemblies, that MSTest
    /// skips or rejects.
    /// </summary>
    /// <param name="assembly">The test assembly to check, usually <c>typeof&lt;SomeTests&gt;.Assembly</c>.</param>
    /// <returns>The problems found, ordered by member name; empty when MSTest runs every test.</returns>
    static member FindProblems (assembly : Assembly) : DiscoveryProblem list = TestDiscoveryGuard.FindProblems (assembly.GetTypes ())

    /// <summary>
    /// Fails the test, listing every problem, when MSTest skips or rejects a test among the given types or one their test
    /// classes inherit from other types.
    /// </summary>
    /// <param name="types">
    /// The types to check, as for
    /// <see cref="M:FSharp.Data.GraphQL.Testing.TestDiscoveryGuard.FindProblems(System.Collections.Generic.IEnumerable{System.Type})"/>.
    /// </param>
    /// <param name="message">Context shown below the description of the failure.</param>
    static member AssertNoProblems (types : Type seq, [<Optional>] message : string | null) : unit =
        assertNoProblems (TestDiscoveryGuard.FindProblems types) "the given types" message

    /// <summary>
    /// Fails the test, listing every problem, when MSTest skips or rejects a test of an assembly or one its test classes inherit
    /// from a base class of another assembly.
    /// </summary>
    /// <param name="assembly">The test assembly to check, usually <c>typeof&lt;SomeTests&gt;.Assembly</c>.</param>
    /// <param name="message">Context shown below the description of the failure.</param>
    static member AssertNoProblems (assembly : Assembly, [<Optional>] message : string | null) : unit =
        assertNoProblems (TestDiscoveryGuard.FindProblems assembly) (nonNull (assembly.GetName ()).Name) message
