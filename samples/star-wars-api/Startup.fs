namespace FSharp.Data.GraphQL.Samples.StarWarsApi

open System
open System.Threading.Tasks
open Microsoft.AspNetCore.Authorization
open Microsoft.AspNetCore.Builder
open Microsoft.AspNetCore.Http
open Microsoft.Extensions.Configuration
open Microsoft.Extensions.DependencyInjection
open Microsoft.Extensions.Logging
open Microsoft.Extensions.Hosting
open Microsoft.Net.Http.Headers
open Oxpecker
open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Server.AspNetCore
open FSharp.Data.GraphQL.Server.AspNetCore.Oxpecker
open FSharp.Data.GraphQL.Samples.StarWarsApi.Authorization

type Startup private () =

    let rootFactory (ctx) : Root = Root (ctx)

    /// Added for testing purposes because in .NET 8 JsonSerializerOptions become frozen after the first use
    /// and using this function caused an exception.
    let configure (options : GraphQLOptions<_>) =
        options.SerializerOptions.Converters.Add (new System.Text.Json.Serialization.JsonStringEnumConverter ())
        options

    new (configuration : IConfiguration) as this =
        Startup ()
        then this.Configuration <- configuration

    member this.ConfigureServices (services : IServiceCollection) : unit =
        services
            .AddAuthorization(fun options ->
                options.AddPolicy (Policies.Dummy, fun policy -> policy.Requirements.Add (DummyRequirement ()))
                options.AddPolicy (
                    Policies.CanSetMoon,
                    (fun policy -> policy.Requirements.Add (IsCharacterRequirement (Set.singleton "droid"))))
                )
            .AddScoped<IAuthorizationHandler, DummyHandler>()
            .AddScoped<IAuthorizationHandler, IsCharacterHandler>()
            // Which sites may connect over WebSocket, and how long a client may leave a ping without an answer
            .Configure<WebSocketOptions>(this.Configuration.GetSection "WebSockets")
            .AddOxpecker()
            .AddGraphQL<Root> (Schema.executor, rootFactory, configure = configure)
        |> ignore

    member _.Configure (app : IApplicationBuilder, env : IHostEnvironment) : unit =

        if env.IsDevelopment () then
            app.UseGraphQLAltair "/altair" |> ignore
            app.UseGraphQLGraphiQL "/graphiql" |> ignore
            app.UseGraphQLVoyager "/voyager" |> ignore
            app.UseRouting () |> ignore
            app.UseEndpoints (fun endpoints -> endpoints.MapNitroApp (PathString "/nitro") |> ignore)
            |> ignore

        app
            //.UseGiraffeErrorHandler(errorHandler)
            .UseRouting()
            .UseEndpoints (fun endpoints ->
                // An API that is not open to everyone calls RequireAuthorization on this endpoint as well as on the HTTP one
                endpoints.MapGraphQLWebSockets<Root> () |> ignore
                // Simple declaration
                //endpoints.MapOxpeckerEndpoint (HttpEndpoints.graphQL<Root>("/", id))
                let handler =
                    setHttpHeader HeaderNames.AccessControlAllowOrigin "*"
                    // A browser client sending a file upload or a GET needs the GraphQL-Preflight header to pass CSRF prevention
                    >=> setHttpHeader HeaderNames.AccessControlAllowHeaders $"{HeaderNames.ContentType}, {CsrfPreventionHeaders.GraphQLPreflight}"
                    >=> (setHttpHeader "Request-Type" "Classic") // For integration testing purposes
                    >=> HttpEndpointHandlers.graphQL<Root>
                endpoints.MapOxpeckerEndpoint (route "/" handler))
        |> ignore

    member val Configuration : IConfiguration = null with get, set
