module FSharp.Data.GraphQL.Tests.AspNetCore.RequestLimitTests

open System
open System.Collections.Immutable
open System.Text
open System.Text.Json
open System.Text.Json.Serialization
open System.Threading.Tasks
open Microsoft.AspNetCore.Http
open Microsoft.Extensions.DependencyInjection
open Microsoft.Extensions.Logging
open Microsoft.Extensions.Options
open Microsoft.Extensions.Primitives
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Server.AspNetCore
open FSharp.Data.GraphQL.Shared
open FSharp.Data.GraphQL.Tests.AspNetCore.RequestBodyTests.Common
open FSharp.Data.GraphQL.Tests.AspNetCore.RequestHandlerHelpers

// The members of a request that the server keeps as JSON, `variables` and `extensions`, over HTTP

/// A handler that records the requests that it executes
type private RecordingHandler
    (httpContextAccessor : IHttpContextAccessor, options : IOptionsMonitor<GraphQLOptions<Root>>, logger : ILogger<RecordingHandler>) =
    inherit GraphQLRequestHandler<Root> (httpContextAccessor, options, logger)

    let operations = ResizeArray<ParsedGQLQueryRequestContent> ()

    member _.Operations : ParsedGQLQueryRequestContent seq = operations

    override _.ExecuteOperation (content : ParsedGQLQueryRequestContent) : Task<IResult> =
        operations.Add content
        base.ExecuteOperation content

/// The query of the requests, which reads one of their variables
[<Literal>]
let private Query = "query ($id: String!) { hero(id: $id) { id } }"

let private variables = """{"id":"1000"}"""

/// <summary>The JSON of an object of exactly the given size with the variable that <see cref="Query"/> reads</summary>
let private objectOfSize (size : int) =
    let build (padding : string) = $"""{{"id":"1000","padding":"%s{Marker}%s{padding}"}}"""
    build (String ('x', size - (build "").Length))

/// The JSON of a request with the members after its query, each a name, as it is written in JSON, and the JSON of its value
let private requestWith (members : struct (string * string) array) =
    let members = members |> Seq.map (fun struct (name, value) -> $",\"%s{name}\":%s{value}")
    $"""{{"query":"%s{Query}"%s{String.Concat members}}}"""

/// Sends the JSON of a request and returns what the client gets and the requests that were executed
let private send (configureOptions : GraphQLOptions<Root> -> GraphQLOptions<Root>) (isMultipart : bool) (json : string) = task {
    let struct (handler, recorder, ctx, scope) =
        createConfiguredHandlerFor<RecordingHandler> configureOptions (fun ctx ->
            ctx.Request.Method <- HttpMethods.Post
            // A multipart request gets through the CSRF prevention only with a preflight header
            ctx.Request.Headers[CsrfPreventionHeaders.GraphQLPreflight] <- StringValues "1"
            ctx.Request
            |> if isMultipart then setMultipartOperations json else setJsonBody json
        )
    use _ = scope

    let! outcome = handler.HandleAsync ()

    let! response = executeOutcome ctx outcome
    return struct (response, recorder.Operations)
}

/// Asserts that a request was rejected because of the member, and was not executed
let private assertRejected (memberName : string) (limit : int) struct (response : WrittenResponse, operations : ParsedGQLQueryRequestContent seq) =
    response
    |> assertProblem StatusCodes.Status413PayloadTooLarge RequestBody.BodyTooLargeTitle
    Assert.Equal ($"The '%s{memberName}' of the request exceed the maximum size of %d{limit} bytes.", problemDetail response)
    response |> assertDoesNotEcho Marker
    Assert.Empty operations

let private limit = 200

let private withLimits (options : GraphQLOptions<Root>) = { options with MaxVariablesSize = limit; MaxExtensionsSize = limit }

[<Theory>]
[<InlineData(false)>]
[<InlineData(true)>]
let ``Variables of the largest size are executed and larger ones are answered with 413`` (isMultipart : bool) : Task = task {
    let send size = requestWith [| struct (RequestMembers.Variables, objectOfSize size) |] |> send withLimits isMultipart

    let! struct (response, _) = send limit
    assertExecuted response

    let! rejected = send (limit + 1)
    rejected |> assertRejected RequestMembers.Variables limit
}

[<Theory>]
[<InlineData(false)>]
[<InlineData(true)>]
let ``Extensions of the largest size are executed and larger ones are answered with 413`` (isMultipart : bool) : Task = task {
    let send size =
        requestWith [|
            struct (RequestMembers.Variables, variables)
            struct (RequestMembers.Extensions, objectOfSize size)
        |]
        |> send withLimits isMultipart

    let! struct (response, _) = send limit
    assertExecuted response

    let! rejected = send (limit + 1)
    rejected |> assertRejected RequestMembers.Extensions limit
}

[<Fact>]
let ``Size is counted in bytes, not in characters`` () : Task = task {
    // Every character of the padding takes two bytes in UTF-8
    let padding = String ('я', limit / 2)

    let! rejected =
        requestWith [| struct (RequestMembers.Variables, $"""{{"id":"1000","padding":"%s{padding}"}}""") |]
        |> send withLimits false

    rejected |> assertRejected RequestMembers.Variables limit
}

/// The deserializer reads every occurrence of a repeated member and keeps the last one
[<Theory>]
[<InlineData(RequestMembers.Variables)>]
[<InlineData(RequestMembers.Extensions)>]
let ``Repeated members count together`` (memberName : string) : Task = task {
    let! rejected =
        requestWith [|
            struct (memberName, objectOfSize (limit + 1))
            struct (memberName, variables)
        |]
        |> send withLimits false
    rejected |> assertRejected memberName limit

    let! rejected =
        requestWith [|
            struct (memberName, objectOfSize limit)
            struct (memberName, variables)
        |]
        |> send withLimits false
    rejected |> assertRejected memberName limit
}

[<Fact>]
let ``Member with an escaped name is measured`` () : Task = task {
    let! rejected =
        requestWith [| struct (@"\u0076ariables", objectOfSize (limit + 1)) |]
        |> send withLimits false

    rejected |> assertRejected RequestMembers.Variables limit
}

[<Fact>]
let ``Member whose name differs in case is measured when the deserializer ignores the case`` () : Task = task {
    let ignoreCase (options : GraphQLOptions<Root>) =
        let serializerOptions = JsonSerializerOptions (options.SerializerOptions, PropertyNameCaseInsensitive = true)
        withLimits { options with SerializerOptions = serializerOptions }
    let send size = requestWith [| struct ("Variables", objectOfSize size) |] |> send ignoreCase false

    let! struct (response, _) = send limit
    assertExecuted response

    let! rejected = send (limit + 1)
    rejected |> assertRejected RequestMembers.Variables limit
}

[<Fact>]
let ``Persisted query is answered as unsupported whatever the size of its extensions is`` () : Task = task {
    let extensions = $"""{{"persistedQuery":{{"version":1}},"padding":"%s{String ('x', limit)}"}}"""

    let! struct (response, operations) =
        requestWith [| struct (RequestMembers.Extensions, extensions) |]
        |> send withLimits false

    assertStatus StatusCodes.Status200OK response
    Assert.Contains (PersistedQueries.NotSupportedCode, response.Body, StringComparison.Ordinal)
    Assert.Empty operations
}

[<Fact>]
let ``Default limits are 1 MiB of variables and 64 KiB of extensions`` () : Task = task {
    let send variablesSize extensionsSize =
        requestWith [|
            struct (RequestMembers.Variables, objectOfSize variablesSize)
            struct (RequestMembers.Extensions, objectOfSize extensionsSize)
        |]
        |> send id false

    let! struct (response, _) = send 0x100000 0x10000
    assertExecuted response

    let! rejected = send 0x100001 0x10000
    rejected |> assertRejected RequestMembers.Variables 0x100000

    let! rejected = send 0x100000 0x10001
    rejected |> assertRejected RequestMembers.Extensions 0x10000
}

[<Theory>]
[<InlineData(0)>]
[<InlineData(-1)>]
let ``Limit that is not positive fails when the options are created`` (limit : int) =
    let assertInvalid (settingName : string) (configureOptions : GraphQLOptions<Root> -> GraphQLOptions<Root>) =
        let struct (_, _, ctx, scope) = createConfiguredHandlerFor<RecordingHandler> configureOptions ignore
        use _ = scope
        let options = ctx.RequestServices.GetRequiredService<IOptionsMonitor<GraphQLOptions<Root>>>()

        let error = Assert.Throws<OptionsValidationException> (fun () -> options.CurrentValue |> ignore)

        let failure = Assert.Single error.Failures
        Assert.Equal ($"GraphQLOptions.{settingName} must be positive, but it is {limit}.", failure)

    assertInvalid (nameof Unchecked.defaultof<GraphQLOptions<Root>>.MaxVariablesSize) (fun options -> { options with MaxVariablesSize = limit })
    assertInvalid (nameof Unchecked.defaultof<GraphQLOptions<Root>>.MaxExtensionsSize) (fun options -> { options with MaxExtensionsSize = limit })

[<Fact>]
let ``Members over their limits are not copied`` () =
    let limits : RequestLimits = { MaxVariablesSize = limit; MaxExtensionsSize = limit }
    let typeInfo =
        Json.getWSSerializerOptions Seq.empty
        |> JsonTypeInfo.ofConverter (GQLRequestEnvelopeConverter limits)
    let size = 20_000_000
    let json = Encoding.UTF8.GetBytes (requestWith [| struct (RequestMembers.Extensions, objectOfSize size) |])
    let read () = JsonSerializer.Deserialize (ReadOnlySpan json, typeInfo)
    // The first call prepares the serializer
    read () |> ignore

    let before = GC.GetAllocatedBytesForCurrentThread ()
    let envelope = read ()
    let allocated = GC.GetAllocatedBytesForCurrentThread () - before

    Assert.Equal (Oversized { Name = RequestMembers.Extensions; MaxSize = limit }, envelope)
    Assert.True (allocated < 10_000L, $"Expected the %d{size} bytes to be skipped, but reading them allocated %d{allocated} bytes")

// What an overridden ExecuteOperation gets

[<Fact>]
let ``Extensions of a request are given to ExecuteOperation`` () : Task = task {
    let! struct (response, operations) =
        requestWith [|
            struct (RequestMembers.Variables, variables)
            struct (RequestMembers.Extensions, """{"tracing":true,"client":{"name":"web"}}""")
        |]
        |> send id false

    assertExecuted response
    let operation = Assert.Single operations
    let extensions = operation.Extensions |> Skippable.toValueOption |> wantValueSome
    Assert.Equal<string> ([| "client"; "tracing" |], extensions.Keys |> Seq.sort)
    Assert.True (extensions["tracing"].GetBoolean ())
    Assert.Equal ("web", extensions["client"].GetProperty("name").GetString ())
}

[<Fact>]
let ``Request without extensions or with null ones has none`` () : Task = task {
    let noExtensions : ImmutableDictionary<string, JsonElement> Skippable = Skip

    let! struct (_, operations) = requestWith [| struct (RequestMembers.Variables, variables) |] |> send id false
    operations |> Assert.Single |> _.Extensions |> equals noExtensions

    let! struct (_, operations) =
        requestWith [|
            struct (RequestMembers.Variables, variables)
            struct (RequestMembers.Extensions, "null")
        |]
        |> send id false
    operations |> Assert.Single |> _.Extensions |> equals noExtensions
}

/// GraphQL over HTTP takes a request whose extensions are not a map for a malformed one, like one with such variables
[<Theory>]
[<InlineData("[]")>]
[<InlineData("true")>]
[<InlineData("1")>]
[<InlineData("\"tracing\"")>]
let ``Extensions that are not an object are answered with 400`` (extensions : string) : Task = task {
    let! struct (response, operations) =
        requestWith [|
            struct (RequestMembers.Variables, variables)
            struct (RequestMembers.Extensions, extensions)
        |]
        |> send id false

    response
    |> assertProblem StatusCodes.Status400BadRequest RequestBody.InvalidJsonTitle
    Assert.Empty operations
}
