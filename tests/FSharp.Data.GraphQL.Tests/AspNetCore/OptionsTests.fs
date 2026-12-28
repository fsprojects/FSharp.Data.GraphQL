module FSharp.Data.GraphQL.Tests.AspNetCore.OptionsTests

open System
open System.Collections.Immutable
open System.Text.Json
open System.Threading.Tasks
open Microsoft.Extensions.DependencyInjection
open Microsoft.Extensions.Hosting
open Microsoft.Extensions.Options
open Microsoft.Net.Http.Headers
open Xunit

open FSharp.Data.GraphQL.Server.AspNetCore

let private addGraphQL (configureOptions : GraphQLOptions<Root> -> GraphQLOptions<Root>) (services : IServiceCollection) =
    services.AddGraphQL<Root> (TestSchema.executor, (fun _ -> { RequestId = "test" }), Func<_, _> configureOptions)

let private monitorOf (services : IServiceProvider) = services.GetRequiredService<IOptionsMonitor<GraphQLOptions<Root>>> ()

[<Fact>]
let ``Configure of an application applies to the options`` () =
    use provider =
        ServiceCollection ()
        |> addGraphQL id
        |> _.Configure<GraphQLOptions<Root>>(fun (options : GraphQLOptions<Root>) -> options.SerializerOptions.MaxDepth <- 7)
        |> _.BuildServiceProvider()

    let options = provider |> monitorOf |> _.CurrentValue

    Assert.Equal (7, options.SerializerOptions.MaxDepth)

[<Fact>]
let ``Validate of an application applies to the options`` () =
    let services = ServiceCollection () |> addGraphQL id
    services
    |> _.AddOptions<GraphQLOptions<Root>>()
    |> _.Validate((fun options -> options.ReadBufferSize > GraphQLOptionsDefaults.ReadBufferSize), "The buffer is too small")
    |> ignore
    use provider = services.BuildServiceProvider ()

    let error = Assert.Throws<OptionsValidationException> (fun () -> provider |> monitorOf |> _.CurrentValue |> ignore)

    Assert.Equal ("The buffer is too small", Assert.Single error.Failures)

[<Fact>]
let ``Everything that is wrong with the options is reported at once`` () =
    let configureOptions (options : GraphQLOptions<Root>) = {
        options with
            MaxVariablesSize = 0
            MaxExtensionsSize = -1
            CsrfPrevention = ValueSome { RequestHeaders = ImmutableHashSet.Create ("X App", HeaderNames.Origin) }
    }
    use provider =
        ServiceCollection ()
        |> addGraphQL configureOptions
        |> _.BuildServiceProvider()

    let error = Assert.Throws<OptionsValidationException> (fun () -> provider |> monitorOf |> _.CurrentValue |> ignore)

    Assert.Collection (
        error.Failures,
        (fun failure -> Assert.Equal ("GraphQLOptions.MaxVariablesSize must be positive, but it is 0.", failure)),
        (fun failure -> Assert.Equal ("GraphQLOptions.MaxExtensionsSize must be positive, but it is -1.", failure)),
        (fun failure -> Assert.EndsWith ("these are not: 'X App'.", failure, StringComparison.Ordinal)),
        (fun failure -> Assert.EndsWith ($"sends these without a preflight: {HeaderNames.Origin}.", failure, StringComparison.Ordinal))
    )

[<Fact>]
let ``A configured request header without a name is reported with the other ones`` () =
    let configureOptions (options : GraphQLOptions<Root>) = {
        options with
            CsrfPrevention = ValueSome { RequestHeaders = ImmutableHashSet.Create (Unchecked.defaultof<string>, HeaderNames.Origin) }
    }
    use provider =
        ServiceCollection ()
        |> addGraphQL configureOptions
        |> _.BuildServiceProvider()

    let error = Assert.Throws<OptionsValidationException> (fun () -> provider |> monitorOf |> _.CurrentValue |> ignore)

    Assert.Collection (
        error.Failures,
        (fun failure -> Assert.EndsWith ("these are not: ''.", failure, StringComparison.Ordinal)),
        (fun failure -> Assert.EndsWith ($"sends these without a preflight: {HeaderNames.Origin}.", failure, StringComparison.Ordinal))
    )

[<Fact>]
let ``A server with a size limit that is not positive does not start`` () : Task = task {
    let builder = Host.CreateEmptyApplicationBuilder null
    builder.Services |> addGraphQL (fun options -> { options with MaxVariablesSize = 0 }) |> ignore
    use host = builder.Build ()

    let! error = Assert.ThrowsAsync<OptionsValidationException> (fun () -> host.StartAsync TestContext.Current.CancellationToken)

    Assert.Equal ("GraphQLOptions.MaxVariablesSize must be positive, but it is 0.", Assert.Single error.Failures)
}

[<Fact>]
let ``The indented options leave the serializer options of the application as they are`` () =
    let serializerOptions = JsonSerializerOptions JsonSerializerOptions.Web
    // Options that have been used cannot be changed
    serializerOptions.MakeReadOnly true
    use provider =
        ServiceCollection ()
        |> addGraphQL (fun options -> { options with SerializerOptions = serializerOptions })
        |> _.BuildServiceProvider()
    let monitor = monitorOf provider

    let indented = monitor.Get(GraphQLOptions.IndentedOptionsName).SerializerOptions

    Assert.True (indented.WriteIndented, "The indented options do not indent")
    Assert.Same (serializerOptions, monitor.CurrentValue.SerializerOptions)
    Assert.False (serializerOptions.WriteIndented, "The serializer options of the application were changed")

[<Fact>]
let ``Configure of an application applies to the indented options`` () =
    use provider =
        ServiceCollection ()
        |> addGraphQL id
        |> _.Configure<GraphQLOptions<Root>>(fun (options : GraphQLOptions<Root>) -> options.SerializerOptions.MaxDepth <- 7)
        |> _.BuildServiceProvider()

    let indented = provider |> monitorOf |> _.Get(GraphQLOptions.IndentedOptionsName).SerializerOptions

    Assert.Equal (7, indented.MaxDepth)

/// They are built for the trace log, after a request has been executed, when a failure would lose its response
[<Fact>]
let ``The indented options have no checks of their own`` () =
    let rejectIndented = ValidateOptions<GraphQLOptions<Root>> (GraphQLOptions.IndentedOptionsName, (fun _ -> false), "Rejected")
    use provider =
        ServiceCollection ()
        |> addGraphQL id
        |> _.AddSingleton<IValidateOptions<GraphQLOptions<Root>>>(rejectIndented)
        |> _.BuildServiceProvider()

    let indented = provider |> monitorOf |> _.Get(GraphQLOptions.IndentedOptionsName).SerializerOptions

    Assert.True (indented.WriteIndented, "The indented options do not indent")
