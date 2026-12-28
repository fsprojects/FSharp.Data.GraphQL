namespace FSharp.Data.GraphQL.Shared

open System
open System.Text.Json

/// The names of the members of the JSON of a request that are read before the request is deserialized
module internal RequestMembers =

    [<Literal>]
    let Variables = "variables"

    [<Literal>]
    let Extensions = "extensions"

/// <summary>Functions for reading JSON without deserializing it.</summary>
module internal JsonReader =

    /// <summary>Moves the reader to the end of the JSON value it is at.</summary>
    /// <remarks>
    /// <see cref="Utf8JsonReader.Skip"/> throws unless the reader knows that nothing follows what it has. The serializer gives a
    /// converter the complete value, but a body that fills its buffer exactly, such as one of 16 KiB, hides from it that the
    /// body ends there.
    /// </remarks>
    let skipValue (reader : byref<Utf8JsonReader>) =
        if not (reader.TrySkip ()) then
            raise (JsonException "The JSON value is incomplete.")

/// A member of a request whose JSON is larger than the server accepts
[<Struct>]
type internal OversizedMember = {
    /// The name of the member
    Name : string
    /// The largest accepted size in bytes
    MaxSize : int
} with

    /// What the client gets: the member and the limit, but nothing of the request
    member this.Message = $"The '%s{this.Name}' of the request exceed the maximum size of %d{this.MaxSize} bytes."

/// <summary>
/// The largest sizes, in bytes of their JSON, of the members of a request that the server keeps as JSON.
/// </summary>
/// <remarks>
/// <see cref="GQLRequestContent"/> holds every value of these members as a <see cref="JsonElement"/> of its own, which copies its
/// JSON and adds 12 bytes for every token of it. 1 MiB of variables therefore takes 7 MiB as one list of zeros, and 27 MiB as many
/// variables of one digit. The sizes are measured before the request is deserialized, on the bytes that the reader has anyway.
/// </remarks>
[<Struct>]
type internal RequestLimits = {
    /// <summary>The largest size of <c>variables</c></summary>
    MaxVariablesSize : int
    /// <summary>The largest size of <c>extensions</c></summary>
    MaxExtensionsSize : int
} with

    /// Whether the reader is at the name of the member, compared as the deserializer does
    static member private IsAt (reader : byref<Utf8JsonReader>, name : string, options : JsonSerializerOptions) =
        reader.ValueTextEquals name
        || options.PropertyNameCaseInsensitive
           && String.Equals (reader.GetString (), name, StringComparison.OrdinalIgnoreCase)

    /// <summary>Finds a member of the request that is larger than its limit.</summary>
    /// <param name="reader">A reader at the start of the JSON of the request. The one of the caller stays there.</param>
    /// <param name="requestSize">The size in bytes of the JSON of the request.</param>
    /// <param name="options">The options that the request is deserialized with.</param>
    member this.TryFindOversized (reader : Utf8JsonReader, requestSize : int64, options : JsonSerializerOptions) : OversizedMember voption =
        // Most requests are smaller than each limit as a whole, and then no member has to be measured
        if
            reader.TokenType <> JsonTokenType.StartObject
            || requestSize <= int64 (min this.MaxVariablesSize this.MaxExtensionsSize)
        then
            ValueNone
        else
            let mutable reader = reader
            // The deserializer reads every occurrence of a repeated member before it keeps the last one, so their sizes add up
            let mutable variablesSize = 0L
            let mutable extensionsSize = 0L
            // Each property name is followed by its value
            while reader.Read () && reader.TokenType <> JsonTokenType.EndObject do
                let isVariables = RequestLimits.IsAt (&reader, RequestMembers.Variables, options)
                let isExtensions = RequestLimits.IsAt (&reader, RequestMembers.Extensions, options)
                reader.Read () |> ignore
                let start = reader.TokenStartIndex
                JsonReader.skipValue &reader
                let size = reader.BytesConsumed - start
                if isVariables then
                    variablesSize <- variablesSize + size
                elif isExtensions then
                    extensionsSize <- extensionsSize + size

            if variablesSize > int64 this.MaxVariablesSize then
                ValueSome { Name = RequestMembers.Variables; MaxSize = this.MaxVariablesSize }
            elif extensionsSize > int64 this.MaxExtensionsSize then
                ValueSome { Name = RequestMembers.Extensions; MaxSize = this.MaxExtensionsSize }
            else
                ValueNone
