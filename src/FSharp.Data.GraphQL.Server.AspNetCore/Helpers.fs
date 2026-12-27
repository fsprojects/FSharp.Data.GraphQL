namespace FSharp.Data.GraphQL.Server.AspNetCore

open System
open System.Text

[<AutoOpen>]
module Helpers =

    let tee f x =
        f x
        x


[<AutoOpen>]
module StringHelpers =

    let utf8String (bytes : byte seq) =
        bytes
        |> Seq.filter (fun i -> i > 0uy)
        |> Array.ofSeq
        |> Encoding.UTF8.GetString

    let utf8Bytes (str : string) = str |> Encoding.UTF8.GetBytes

    let isNullOrWhiteSpace (str : string) = String.IsNullOrWhiteSpace (str)


/// How the serializer reads and writes a type
module internal JsonTypeInfo =

    open System.Text.Json
    open System.Text.Json.Serialization
    open System.Text.Json.Serialization.Metadata

    /// What the serializer does itself before it uses options, which give no type information before that
    let private prepare (options : JsonSerializerOptions) = options.MakeReadOnly (populateMissingResolver = true)

    /// The information that the options have about the type
    let ofOptions<'T> (options : JsonSerializerOptions) : JsonTypeInfo<'T> =
        prepare options
        options.GetTypeInfo typeof<'T> :?> JsonTypeInfo<'T>

    /// The information about a type that is read by the given converter instead of one that the options have
    let ofConverter (converter : JsonConverter<'T>) (options : JsonSerializerOptions) : JsonTypeInfo<'T> =
        prepare options
        JsonMetadataServices.CreateValueInfo<'T> (options, converter)


[<AutoOpen>]
module LoggingHelpers =

    open Microsoft.Extensions.DependencyInjection
    open Microsoft.Extensions.Logging

    type IServiceProvider with
        member serviceProvider.CreateLogger (``type`` : Type) =
            let loggerFactory = serviceProvider.GetRequiredService<ILoggerFactory>()
            loggerFactory.CreateLogger(``type``)


[<AutoOpen>]
module ReflectionHelpers =

    open Microsoft.FSharp.Quotations.Patterns

    let getModuleType quotation =
        match quotation with
        | PropertyGet (_, propertyInfo, _) -> propertyInfo.DeclaringType
        | FieldGet (_, fieldInfo) -> fieldInfo.DeclaringType
        | _ -> failwith "Expression is no property."
