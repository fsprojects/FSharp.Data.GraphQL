/// The values that structures stand for nothing with. The constructor of a structure may build a state and may fail, but F# cannot
/// declare a constructor without parameters for a structure, so the tests emit such structures at run time
module FSharp.Data.GraphQL.Tests.InputCollectionTests.StructureDefaultTests

open System
open System.Reflection
open System.Reflection.Emit
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Types

let private structures =
    let assembly = AssemblyBuilder.DefineDynamicAssembly (AssemblyName "StructureDefaultTests.Structures", AssemblyBuilderAccess.Run)
    assembly.DefineDynamicModule "Structures"

let private defineStructure (name : string) =
    structures.DefineType (name, TypeAttributes.Public ||| TypeAttributes.Sealed ||| TypeAttributes.SequentialLayout, typeof<ValueType>)

/// Defines a public constructor of a structure and emits its body, which must end with a return or a throw
let private defineConstructor (structure : TypeBuilder) (parameters : Type[]) (emitBody : ILGenerator -> unit) =
    let constructor = structure.DefineConstructor (MethodAttributes.Public, CallingConventions.Standard, parameters)
    emitBody (constructor.GetILGenerator ())

/// The structure that has a list, which its constructor without parameters creates
let private listedType =
    lazy
        (let structure = defineStructure "Listed"
         let items = structure.DefineField ("Items", typeof<ResizeArray<int>>, FieldAttributes.Public)
         defineConstructor structure Type.EmptyTypes (fun il ->
             il.Emit OpCodes.Ldarg_0
             il.Emit (OpCodes.Newobj, typeof<ResizeArray<int>>.GetConstructor Type.EmptyTypes)
             il.Emit (OpCodes.Stfld, items)
             il.Emit OpCodes.Ret
         )
         structure.CreateType ())

/// The structure whose constructor without parameters always fails, and whose other constructor takes its number
let private failingType =
    lazy
        (let structure = defineStructure "Failing"
         let number = structure.DefineField ("Number", typeof<int>, FieldAttributes.Public)
         defineConstructor structure Type.EmptyTypes (fun il ->
             il.Emit (OpCodes.Ldstr, "The structure has no default")
             il.Emit (OpCodes.Newobj, typeof<InvalidOperationException>.GetConstructor [| typeof<string> |])
             il.Emit OpCodes.Throw
         )
         defineConstructor structure [| typeof<int> |] (fun il ->
             il.Emit OpCodes.Ldarg_0
             il.Emit OpCodes.Ldarg_1
             il.Emit (OpCodes.Stfld, number)
             il.Emit OpCodes.Ret
         )
         structure.CreateType ())

[<Fact>]
let ``The nothing of a structure whose constructor builds a state must not share the state`` () =
    let structure = listedType.Value
    let itemsOf (nothing : obj) = structure.GetField("Items").GetValue nothing

    let first = Values.normalizeOptional structure null
    let second = Values.normalizeOptional structure null

    // The constructor has created the list of each of them
    Assert.NotNull (itemsOf first)
    Assert.NotNull (itemsOf second)
    Assert.NotSame (first, second)
    Assert.NotSame (itemsOf first, itemsOf second)

[<Fact>]
let ``The nothing of a structure that has no constructor of its own must be boxed once`` () =
    // A list may have a null for every item, and the default of a value option is the same for all of them
    Assert.Same (Values.normalizeOptional typeof<voption<int>> null, Values.normalizeOptional typeof<voption<int>> null)

/// The input object of the schema, whose only parameter has the type of the structure
type WrapperInput<'Wrapper> = { Value : 'Wrapper }

type IExecutorFactory =
    abstract Create : unit -> Executor<unit>

/// Creates the executor of a schema with a scalar of the structure, which a field of the input object has. It is a class
/// of a generic type, as the structure is known at run time only
type ExecutorFactory<'Wrapper> () =
    interface IExecutorFactory with
        member _.Create () =
            let wrapperType : ScalarDefinition<'Wrapper> =
                let coerceInput (value : InputParameterValue) : Result<'Wrapper, IGQLError list> =
                    match value with
                    // The literal of a custom scalar is a text
                    | InlineConstant (Ast.StringValue text) ->
                        Ok (unbox<'Wrapper> (Activator.CreateInstance (typeof<'Wrapper>, [| box (int text) |])))
                    | _ -> Error []
                Define.Scalar ("Wrapper", coerceInput, tryUnbox<'Wrapper>)
            let inputType = Define.InputObject<WrapperInput<'Wrapper>>("WrapperInput", [ Define.Input ("value", wrapperType) ])
            Executor (
                createSchema [
                    Define.Field (
                        "number",
                        IntType,
                        "",
                        [ Define.Input ("input", inputType) ],
                        fun ctx _ ->
                            let wrapper = (ctx.Arg<WrapperInput<'Wrapper>> "input").Value
                            typeof<'Wrapper>.GetField("Number").GetValue (box wrapper) :?> int
                    )
                ]
            )

[<Fact>]
let ``The constructor of a structure must not run while the schema that has a scalar of the structure is compiled`` () =
    // The field is mandatory, so the structure has no nothing to stand for, and its constructor without parameters must not be called
    let factory = Activator.CreateInstance (typedefof<ExecutorFactory<_>>.MakeGenericType failingType.Value) :?> IExecutorFactory
    let executor = factory.Create ()

    executeWith executor """{ number(input: { value: "3" }) }""" "{}"
    |> ensureData (NameValueLookup.ofList [ "number", upcast 3 ])
