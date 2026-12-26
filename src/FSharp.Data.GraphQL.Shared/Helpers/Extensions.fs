// The MIT License (MIT)
// Copyright (c) 2016 Bazinga Technologies Inc

module internal FSharp.Data.GraphQL.Extensions

open System
open System.Reflection
open System.Text.Json.Serialization

// Literals are compiled into the comparisons, while the result of a conversion would be read from a static field
[<Literal>]
let private MinInt32Value = -2147483648L

[<Literal>]
let private MaxInt32Value = 2147483647L

type Int64 with
    /// The smallest value of Int32, to check that a number fits into it before it is converted
    static member MinInt32Value = MinInt32Value

    /// The largest value of Int32, to check that a number fits into it before it is converted
    static member MaxInt32Value = MaxInt32Value

type TypeInfo with
    /// If no property is found with the specified name, it will try changing the case of the first letter
    member x.GetDeclaredProperty (propertyName : string, ignoreCase : bool) =
        match x.GetDeclaredProperty (propertyName), ignoreCase with
        | null, true ->
            let first =
                let first = propertyName.Substring (0, 1)
                match first.ToUpper () with
                | upper when upper <> first -> upper
                | _ -> first.ToLower ()
            x.GetDeclaredProperty (first + propertyName.Substring (1))
        | prop, _ -> prop

    /// If no method is found with the specified name, it will try changing the case of the first letter
    member x.GetDeclaredMethod (propertyName : string, ignoreCase : bool) =
        match x.GetDeclaredMethod (propertyName), ignoreCase with
        | null, true ->
            let first =
                let first = propertyName.Substring (0, 1)
                match first.ToUpper () with
                | upper when upper <> first -> upper
                | _ -> first.ToLower ()
            x.GetDeclaredMethod (first + propertyName.Substring (1))
        | prop, _ -> prop
