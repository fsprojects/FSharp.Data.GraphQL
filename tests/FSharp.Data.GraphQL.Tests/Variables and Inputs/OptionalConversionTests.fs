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
        struct (box 3, typeof<int>, box 3)
        struct (box 3, typeof<option<int>>, box (Some 3))
        struct (box 3, typeof<voption<int>>, box (ValueSome 3))
        // The option may be of a type that the type of the value derives from or implements
        struct (box "a", typeof<option<obj>>, box (Some (box "a")))
        struct (box 3, typeof<voption<IComparable>>, box (ValueSome (3 :> IComparable)))
    |]

[<Fact>]
let ``The value of an option is taken out or put into a value option`` () =
    ensureConversions [|
        struct (box (Some 3), typeof<int>, box 3)
        struct (box (Some 3), typeof<option<int>>, box (Some 3))
        struct (box (Some 3), typeof<voption<int>>, box (ValueSome 3))
        struct (box (Some "a"), typeof<obj>, box "a")
        // A value option has nothing in it when the value of the option is null
        struct (box (Some (null : string)), typeof<voption<string>>, box (ValueNone : voption<string>))
    |]

[<Fact>]
let ``The value of a value option is taken out or put into an option`` () =
    ensureConversions [|
        struct (box (ValueSome 3), typeof<int>, box 3)
        struct (box (ValueSome 3), typeof<voption<int>>, box (ValueSome 3))
        struct (box (ValueSome 3), typeof<option<int>>, box (Some 3))
        struct (box noNumber, typeof<int>, null)
        struct (box noNumber, typeof<voption<int>>, box noNumber)
        // None is null at run time
        struct (box noNumber, typeof<option<int>>, null)
    |]

[<Fact>]
let ``An option is changed into the option of the other kind and not wrapped into it when the output type holds objects`` () =
    // An option is a value of the type obj as well
    ensureConversions [|
        struct (box (Some (box 3)), typeof<voption<obj>>, box (ValueSome (box 3)))
        struct (box (ValueSome (box 3)), typeof<option<obj>>, box (Some (box 3)))
        struct (box (box 3), typeof<voption<obj>>, box (ValueSome (box 3)))
        struct (box (box 3), typeof<option<obj>>, box (Some (box 3)))
    |]

[<Fact>]
let ``An option that a scalar gives is put into the option that holds it and taken out of it`` () =
    ensureConversions [|
        // The type of a scalar may be an option, so the option of its nullable definition is the option of an option
        struct (box (Some 3), typeof<option<option<int>>>, box (Some (Some 3)))
        struct (box (ValueSome 3), typeof<voption<voption<int>>>, box (ValueSome (ValueSome 3)))
        // The option is taken out of the one that holds it when the definition is not nullable
        struct (box (Some (Some 3)), typeof<option<int>>, box (Some 3))
        struct (box (ValueSome (ValueSome 3)), typeof<voption<int>>, box (ValueSome 3))
        // The option that holds it may be of the other kind
        struct (box (Some 3), typeof<voption<option<int>>>, box (ValueSome (Some 3)))
        struct (box (ValueSome 3), typeof<option<voption<int>>>, box (Some (ValueSome 3)))
    |]

[<Fact>]
let ``Null becomes the value that the output type has for nothing`` () =
    ensureConversions [|
        struct (null, typeof<string>, null)
        struct (null, typeof<option<int>>, null)
        struct (null, typeof<option<option<int>>>, null)
        struct (null, typeof<voption<int>>, box noNumber)
        struct (null, typeof<voption<voption<int>>>, box (ValueNone : voption<voption<int>>))
        struct (null, typeof<int>, box 0)
    |]

[<Fact>]
let ``A value that differs from the output type in more than the option stays as it is`` () =
    ensureConversions [|
        struct (box 3, typeof<string>, box 3)
        struct (box 3, typeof<option<string>>, box 3)
        struct (box (Some 3), typeof<string>, box (Some 3))
        struct (box (Some 3), typeof<option<string>>, box (Some 3))
        struct (box (Some 3), typeof<voption<string>>, box (Some 3))
        struct (box (ValueSome 3), typeof<option<string>>, box (ValueSome 3))
        // The options hold nothing of each other, as an option of a text does not hold an option of a number
        struct (box (Some 3), typeof<option<option<string>>>, box (Some 3))
        struct (box (ValueSome 3), typeof<voption<voption<string>>>, box (ValueSome 3))
    |]

[<Fact>]
let ``The conversion of one pair of types is used for its values only`` () =
    // The pairs of types come again with other values, and each of them shares a type with another one
    ensureConversions [|
        struct (box 1, typeof<option<int>>, box (Some 1))
        struct (box 2, typeof<voption<int>>, box (ValueSome 2))
        struct (box "a", typeof<option<string>>, box (Some "a"))
        struct (box (Some 3), typeof<voption<int>>, box (ValueSome 3))
        struct (box 4, typeof<option<int>>, box (Some 4))
        struct (box 5, typeof<voption<int>>, box (ValueSome 5))
        struct (box "b", typeof<option<string>>, box (Some "b"))
        struct (box (Some 6), typeof<voption<int>>, box (ValueSome 6))
    |]
