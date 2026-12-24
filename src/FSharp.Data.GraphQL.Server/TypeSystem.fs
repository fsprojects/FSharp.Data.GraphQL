// The MIT License (MIT)
// Copyright (c) 2016 Bazinga Technologies Inc
[<AutoOpen>]
module FSharp.Data.GraphQL.Types.ResolveFieldContextExtensions

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Extensions

type ResolveFieldContext with

    /// <summary>
    /// Returns an argument by provided name. If argument was not found a GraphQL exception will be thrown.
    /// </summary>
    /// <remarks>
    /// An argument that the query gives <see langword="null"/> is found: it is <see langword="null"/>, which is <see cref="None"/>
    /// for an option and <see cref="ValueNone"/> for a value option.
    /// </remarks>
    /// <exception cref="GraphQLException">When argument with the name not found in the Args.</exception>
    member x.Arg(name : string) : 't =
        match Map.tryFind name x.Args with
        // The entry of an argument that the query gives a null holds the null, which a value option cannot be cast from, though
        // its none is what the argument is
        | Some null when ReflectionHelper.isValueOptionType typeof<'t> -> Unchecked.defaultof<'t>
        | Some found -> downcast found
        | None -> raise (GQLMessageException $"Argument '%s{name}' was not provided within context of a field '%s{x.ExecutionInfo.Identifier}'. Check if it was supplied within GraphQL query.")
