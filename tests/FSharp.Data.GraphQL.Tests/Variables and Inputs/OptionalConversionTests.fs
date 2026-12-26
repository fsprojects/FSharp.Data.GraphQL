/// The conversion of a value into the type that is expected, which may be the type of the value, its option or its value option
module FSharp.Data.GraphQL.Tests.OptionalConversionTests

open System
open Xunit

open FSharp.Data.GraphQL

/// Converts each value into the type that stands next to it, and ensures that the results are the last items of the tuples
let private ensureConversions (conversions : struct (obj * Type * obj)[]) =
    let actual =
        conversions
        |> Array.map (fun struct (value, outputType, _) -> struct (value, outputType, Values.normalizeOptional outputType value))
    Assert.Equal<struct (obj * Type * obj)[]> (conversions, actual)

let private noNumber : voption<int> = ValueNone

[<Fact>]
let ``A plain value is put into the option of the output type`` () =
    ensureConversions [|
        struct (3, typeof<int>, 3)
        struct (3, typeof<option<int>>, Some 3)
        struct (3, typeof<voption<int>>, ValueSome 3)
        // The option may be of a type that the type of the value derives from or implements
        struct ("a", typeof<option<obj>>, Some (box "a"))
        struct (3, typeof<voption<IComparable>>, ValueSome (3 :> IComparable))
    |]

[<Fact>]
let ``The value of an option is taken out or put into a value option`` () =
    ensureConversions [|
        struct (Some 3, typeof<int>, 3)
        struct (Some 3, typeof<option<int>>, Some 3)
        struct (Some 3, typeof<voption<int>>, ValueSome 3)
        struct (Some "a", typeof<obj>, "a")
        // A value option has nothing in it when the value of the option is null
        struct (Some (null : string), typeof<voption<string>>, (ValueNone : voption<string>))
    |]

[<Fact>]
let ``The value of a value option is taken out or put into an option`` () =
    ensureConversions [|
        struct (ValueSome 3, typeof<int>, 3)
        struct (ValueSome 3, typeof<voption<int>>, ValueSome 3)
        struct (ValueSome 3, typeof<option<int>>, Some 3)
        struct (noNumber, typeof<int>, null)
        struct (noNumber, typeof<voption<int>>, noNumber)
        // None is null at run time
        struct (noNumber, typeof<option<int>>, null)
    |]

[<Fact>]
let ``An option is changed into the option of the other kind and not wrapped into it when the output type holds objects`` () =
    // An option is a value of the type obj as well
    ensureConversions [|
        struct (Some (box 3), typeof<voption<obj>>, ValueSome (box 3))
        struct (ValueSome (box 3), typeof<option<obj>>, Some (box 3))
        struct (3, typeof<voption<obj>>, ValueSome (box 3))
        struct (3, typeof<option<obj>>, Some (box 3))
    |]

[<Fact>]
let ``An option that a scalar gives is put into the option that holds it and taken out of it`` () =
    ensureConversions [|
        // The type of a scalar may be an option, so the option of its nullable definition is the option of an option
        struct (Some 3, typeof<option<option<int>>>, Some (Some 3))
        struct (ValueSome 3, typeof<voption<voption<int>>>, ValueSome (ValueSome 3))
        // The option is taken out of the one that holds it when the definition is not nullable
        struct (Some (Some 3), typeof<option<int>>, Some 3)
        struct (ValueSome (ValueSome 3), typeof<voption<int>>, ValueSome 3)
        // The option that holds it may be of the other kind
        struct (Some 3, typeof<voption<option<int>>>, ValueSome (Some 3))
        struct (ValueSome 3, typeof<option<voption<int>>>, Some (ValueSome 3))
    |]

[<Fact>]
let ``Null becomes the value that the output type has for nothing`` () =
    ensureConversions [|
        struct (null, typeof<string>, null)
        struct (null, typeof<option<int>>, null)
        struct (null, typeof<option<option<int>>>, null)
        struct (null, typeof<voption<int>>, noNumber)
        struct (null, typeof<voption<voption<int>>>, (ValueNone : voption<voption<int>>))
        struct (null, typeof<int>, 0)
    |]

[<Fact>]
let ``A value that differs from the output type in more than the option stays as it is`` () =
    ensureConversions [|
        struct (3, typeof<string>, 3)
        struct (3, typeof<option<string>>, 3)
        struct (Some 3, typeof<string>, Some 3)
        struct (Some 3, typeof<option<string>>, Some 3)
        struct (Some 3, typeof<voption<string>>, Some 3)
        struct (ValueSome 3, typeof<option<string>>, ValueSome 3)
        // The options hold nothing of each other, as an option of a text does not hold an option of a number
        struct (Some 3, typeof<option<option<string>>>, Some 3)
        struct (ValueSome 3, typeof<voption<voption<string>>>, ValueSome 3)
    |]

[<Fact>]
let ``The conversion of one pair of types is used for its values only`` () =
    // The pairs of types come again with other values, and each of them shares a type with another one
    ensureConversions [|
        struct (1, typeof<option<int>>, Some 1)
        struct (2, typeof<voption<int>>, ValueSome 2)
        struct ("a", typeof<option<string>>, Some "a")
        struct (Some 3, typeof<voption<int>>, ValueSome 3)
        struct (4, typeof<option<int>>, Some 4)
        struct (5, typeof<voption<int>>, ValueSome 5)
        struct ("b", typeof<option<string>>, Some "b")
        struct (Some 6, typeof<voption<int>>, ValueSome 6)
    |]
