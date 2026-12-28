namespace FSharp.Data.GraphQL.Server.AspNetCore

open System
open System.Diagnostics.CodeAnalysis
open System.Runtime.InteropServices
open System.Runtime.CompilerServices
open System.Text.Json
open System.Text.Json.Serialization
open Microsoft.AspNetCore.Builder
open Microsoft.AspNetCore.Http
open Microsoft.AspNetCore.Routing
open Microsoft.Extensions.DependencyInjection
open Microsoft.Extensions.Options
open FSharp.Data.GraphQL

/// Checks the options when they are built, which happens when the host starts
type internal GraphQLOptionsValidator<'Root> () =

    /// The size limits that no request could meet
    let validateRequestLimits (options : GraphQLOptions<'Root>) : string seq = seq {
        for struct (name, limit) in
            [|
                struct (nameof options.MaxVariablesSize, options.MaxVariablesSize)
                struct (nameof options.MaxExtensionsSize, options.MaxExtensionsSize)
            |] do
            if limit <= 0 then
                $"GraphQLOptions.%s{name} must be positive, but it is %d{limit}."
    }

    interface IValidateOptions<GraphQLOptions<'Root>> with

        /// <inheritdoc />
        member _.Validate (_, options) =
            let failures = [|
                yield! validateRequestLimits options
                yield! CsrfPrevention.validateRequestHeaders options.CsrfPrevention
            |]
            match failures with
            | [||] -> ValidateOptionsResult.Success
            | failures -> ValidateOptionsResult.Fail failures

[<AutoOpen; Extension>]
module ServiceCollectionExtensions =

    let createStandardOptions executor rootFactory additionalConverters endpointUrl = {
        SchemaExecutor = executor
        RootFactory = rootFactory
        ReadBufferSize = GraphQLOptionsDefaults.ReadBufferSize
        SerializerOptions = Shared.Json.getWSSerializerOptions additionalConverters
        WebsocketOptions = {
            EndpointUrl = endpointUrl
            ConnectionInitTimeout = TimeSpan.FromMilliseconds (GraphQLOptionsDefaults.WebSocketConnectionInitTimeoutInMs)
            CustomPingHandler = ValueNone
            MaxReceiveMessageSize = GraphQLOptionsDefaults.WebSocketMaxReceiveMessageSize
        }
        MaxVariablesSize = GraphQLOptionsDefaults.MaxVariablesSize
        MaxExtensionsSize = GraphQLOptionsDefaults.MaxExtensionsSize
        CsrfPrevention = ValueSome CsrfPreventionOptions.Default
        MaskUnexpectedErrors = GraphQLOptionsDefaults.MaskUnexpectedErrors
    }

    // See https://learn.microsoft.com/en-us/dotnet/api/microsoft.aspnetcore.mvc.jsonoptions
    type MvcJsonOptions = Microsoft.AspNetCore.Mvc.JsonOptions
    // See https://learn.microsoft.com/en-us/dotnet/api/microsoft.aspnetcore.http.json.jsonoptions
    type HttpClientJsonOptions = Microsoft.AspNetCore.Http.Json.JsonOptions

    type IServiceCollection with

        /// <summary>
        /// Adds GraphQL options and services to the service collection.
        /// <para>
        /// It also adds converters to <see href="Microsoft.AspNetCore.Http.Json.JsonOptions" />
        /// to support serialization of GraphQL responses.
        /// </para>
        /// </summary>
        [<Extension; CompiledName "AddGraphQL">]
        member internal services.AddGraphQL<'Root, 'Handler when 'Handler :> GraphQLRequestHandler<'Root> and 'Handler : not struct>
            (
                executorFactory : Func<IServiceProvider, Executor<'Root>>,
                rootFactory : HttpContext -> 'Root,
                [<Optional>] additionalConverters : JsonConverter seq,
                [<Optional; DefaultParameterValue (GraphQLOptionsDefaults.WebSocketEndpoint)>] webSocketEndpointPath : string,
                [<Optional>] configure : Func<GraphQLOptions<'Root>, GraphQLOptions<'Root>>
            ) =

            let additionalConverters =
                additionalConverters
                |> ValueOption.ofObj
                |> ValueOption.defaultValue Seq.empty

            let getOptions sp =
                let executor = executorFactory.Invoke sp
                let options = createStandardOptions executor rootFactory additionalConverters webSocketEndpointPath
                match configure with
                | null -> options
                | _ -> configure.Invoke options

            // Builds the options when the host starts, so that invalid ones stop the server instead of failing each request
            services.AddOptionsWithValidateOnStart<GraphQLOptions<'Root>, GraphQLOptionsValidator<'Root>> ()
            |> ignore

            services
                // We need this for output serialization purposes as we use <see href="IResult" />
                // Surprisingly minimal APIs use Microsoft.AspNetCore.Http.Json.JsonOptions
                // Use if you want to return HTTP responses using minmal APIs IResult interface
                .Configure<HttpClientJsonOptions>(
                    Action<HttpClientJsonOptions>(fun o ->
                        Shared.Json.configureDefaultSerializerOptions additionalConverters o.SerializerOptions
                    )
                )
                .AddSingleton<IOptionsFactory<GraphQLOptions<'Root>>>(fun sp ->
                    // The factory of the options library with another way to create the options, so that it configures and
                    // validates them as any other ones
                    let factory =
                        { new OptionsFactory<GraphQLOptions<'Root>>(
                              sp.GetServices<IConfigureOptions<GraphQLOptions<'Root>>>(),
                              sp.GetServices<IPostConfigureOptions<GraphQLOptions<'Root>>>(),
                              sp.GetServices<IValidateOptions<GraphQLOptions<'Root>>>()
                          ) with
                            override _.CreateInstance _ = getOptions sp
                        }
                    { new IOptionsFactory<GraphQLOptions<'Root>> with
                        member _.Create name =
                            if String.Equals (name, GraphQLOptions.IndentedOptionsName, StringComparison.Ordinal) then
                                // Made from the default options, which have been checked when the host started: the trace log
                                // needs them after a request has been executed, when a failed check would lose its response
                                let options = sp.GetRequiredService<IOptionsMonitor<GraphQLOptions<'Root>>>().CurrentValue
                                { options with SerializerOptions = JsonSerializerOptions (options.SerializerOptions, WriteIndented = true) }
                            else
                                factory.Create name
                    }
                )
                .AddSingleton<IOptionsFactory<IGraphQLOptions>>(fun sp ->
                    { new IOptionsFactory<IGraphQLOptions> with
                        member this.Create name =
                            sp.GetRequiredService<IOptionsMonitor<GraphQLOptions<'Root>>>().Get(name)
                    }
                )
                .AddHttpContextAccessor()
                .AddScoped<IInputExecutionContext, HttpContextRequestExecutionContext>()
                .AddScoped<GraphQLRequestHandler<'Root>, 'Handler>()

        /// <summary>
        /// Adds GraphQL options and services to the service collection.
        /// <para>
        /// It also adds converters to <see href="Microsoft.AspNetCore.Http.Json.JsonOptions" />
        /// to support serialization of GraphQL responses.
        /// </para>
        /// </summary>
        [<Extension; CompiledName "AddGraphQL">]
        member internal services.AddGraphQL<'Root>
            (
                executorFactory : Func<IServiceProvider, Executor<'Root>>,
                rootFactory : HttpContext -> 'Root,
                [<Optional>] additionalConverters : JsonConverter seq,
                [<Optional; DefaultParameterValue (GraphQLOptionsDefaults.WebSocketEndpoint)>] webSocketEndpointPath : string,
                [<Optional>] configure : Func<GraphQLOptions<'Root>, GraphQLOptions<'Root>>
            ) =
            services.AddGraphQL<'Root, DefaultGraphQLRequestHandler<'Root>> (executorFactory, rootFactory, additionalConverters, webSocketEndpointPath, configure)

        /// <summary>
        /// Adds GraphQL options and services to the service collection. Requires an executor instance to be provided.
        /// <para>
        /// It also adds converters to <see href="Microsoft.AspNetCore.Http.Json.JsonOptions" />
        /// to support serialization of GraphQL responses.
        /// </para>
        /// </summary>
        [<Extension; CompiledName "AddGraphQL">]
        member services.AddGraphQL<'Root, 'Handler when 'Handler :> GraphQLRequestHandler<'Root> and 'Handler : not struct>
            (
                executor : Executor<'Root>,
                rootFactory : HttpContext -> 'Root,
                [<Optional>] additionalConverters : JsonConverter seq
            ) =
            services.AddGraphQL<'Root, 'Handler> ((fun _ -> executor), rootFactory, additionalConverters, configure = null)

        /// <summary>
        /// Adds GraphQL options and services to the service collection. Requires an executor instance to be provided.
        /// <para>
        /// It also adds converters to <see href="Microsoft.AspNetCore.Http.Json.JsonOptions" />
        /// to support serialization of GraphQL responses.
        /// </para>
        /// </summary>
        [<Extension; CompiledName "AddGraphQL">]
        member services.AddGraphQL<'Root>
            (
                executor : Executor<'Root>,
                rootFactory : HttpContext -> 'Root,
                [<Optional>] additionalConverters : JsonConverter seq
            ) =
            services.AddGraphQL<'Root> ((fun _ -> executor), rootFactory, additionalConverters, configure = null)

        /// <summary>
        /// Adds GraphQL options and services to the service collection. Requires an executor instance to be provided.
        /// <para>
        /// It also adds converters to <see href="Microsoft.AspNetCore.Http.Json.JsonOptions" />
        /// to support serialization of GraphQL responses.
        /// </para>
        /// </summary>
        [<Extension; CompiledName "AddGraphQL">]
        member services.AddGraphQL<'Root, 'Handler when 'Handler :> GraphQLRequestHandler<'Root> and 'Handler : not struct>
            (
                executor : Executor<'Root>,
                rootFactory : HttpContext -> 'Root,
                webSocketEndpointPath : string,
                [<Optional>] additionalConverters : JsonConverter seq
            ) =
            services.AddGraphQL<'Root, 'Handler> ((fun _ -> executor), rootFactory, additionalConverters, webSocketEndpointPath, null)

        /// <summary>
        /// Adds GraphQL options and services to the service collection. Requires an executor instance to be provided.
        /// <para>
        /// It also adds converters to <see href="Microsoft.AspNetCore.Http.Json.JsonOptions" />
        /// to support serialization of GraphQL responses.
        /// </para>
        /// </summary>
        [<Extension; CompiledName "AddGraphQL">]
        member services.AddGraphQL<'Root>
            (
                executor : Executor<'Root>,
                rootFactory : HttpContext -> 'Root,
                webSocketEndpointPath : string,
                [<Optional>] additionalConverters : JsonConverter seq
            ) =
            services.AddGraphQL<'Root> ((fun _ -> executor), rootFactory, additionalConverters, webSocketEndpointPath, null)

        /// <summary>
        /// Adds GraphQL options and services to the service collection. Requires an executor instance to be provided.
        /// <para>
        /// It also adds converters to <see href="Microsoft.AspNetCore.Http.Json.JsonOptions" />
        /// to support serialization of GraphQL responses.
        /// </para>
        /// </summary>
        [<Extension; CompiledName "AddGraphQL">]
        member services.AddGraphQL<'Root, 'Handler when 'Handler :> GraphQLRequestHandler<'Root> and 'Handler : not struct>
            (
                executor : Executor<'Root>,
                rootFactory : HttpContext -> 'Root,
                configure : Func<GraphQLOptions<'Root>, GraphQLOptions<'Root>>,
                [<Optional>] additionalConverters : JsonConverter seq
            ) =
            services.AddGraphQL<'Root, 'Handler> ((fun _ -> executor), rootFactory, additionalConverters, configure = configure)

        /// <summary>
        /// Adds GraphQL options and services to the service collection. Requires an executor instance to be provided.
        /// <para>
        /// It also adds converters to <see href="Microsoft.AspNetCore.Http.Json.JsonOptions" />
        /// to support serialization of GraphQL responses.
        /// </para>
        /// </summary>
        [<Extension; CompiledName "AddGraphQL">]
        member services.AddGraphQL<'Root>
            (
                executor : Executor<'Root>,
                rootFactory : HttpContext -> 'Root,
                configure : Func<GraphQLOptions<'Root>, GraphQLOptions<'Root>>,
                [<Optional>] additionalConverters : JsonConverter seq
            ) =
            services.AddGraphQL<'Root> ((fun _ -> executor), rootFactory, additionalConverters, configure = configure)

        /// <summary>
        /// Adds GraphQL options and services to the service collection. It gets the executor from the service provider.
        /// <para>
        /// It also adds converters to <see href="Microsoft.AspNetCore.Http.Json.JsonOptions" />
        /// to support serialization of GraphQL responses.
        /// </para>
        /// </summary>
        /// <remarks>
        /// The executor must be registered as a singleton service.
        /// </remarks>
        [<Extension; CompiledName "AddGraphQL">]
        member services.AddGraphQL<'Root, 'Handler when 'Handler :> GraphQLRequestHandler<'Root> and 'Handler : not struct>
            (
                rootFactory : HttpContext -> 'Root,
                [<Optional>] additionalConverters : JsonConverter seq
            ) =
            let getExecutorService (sp : IServiceProvider) = sp.GetRequiredService<Executor<'Root>>()
            services.AddGraphQL<'Root, 'Handler> (getExecutorService, rootFactory, additionalConverters, configure = null)

        /// <summary>
        /// Adds GraphQL options and services to the service collection. It gets the executor from the service provider.
        /// <para>
        /// It also adds converters to <see href="Microsoft.AspNetCore.Http.Json.JsonOptions" />
        /// to support serialization of GraphQL responses.
        /// </para>
        /// </summary>
        /// <remarks>
        /// The executor must be registered as a singleton service.
        /// </remarks>
        [<Extension; CompiledName "AddGraphQL">]
        member services.AddGraphQL<'Root>
            (
                rootFactory : HttpContext -> 'Root,
                [<Optional>] additionalConverters : JsonConverter seq
            ) =
            let getExecutorService (sp : IServiceProvider) = sp.GetRequiredService<Executor<'Root>>()
            services.AddGraphQL<'Root> (getExecutorService, rootFactory, additionalConverters, configure = null)

        /// <summary>
        /// Adds GraphQL options and services to the service collection. It gets the executor from the service provider.
        /// <para>
        /// It also adds converters to <see href="Microsoft.AspNetCore.Http.Json.JsonOptions" />
        /// to support serialization of GraphQL responses.
        /// </para>
        /// </summary>
        /// <remarks>
        /// The executor must be registered as a singleton service.
        /// </remarks>
        [<Extension; CompiledName "AddGraphQL">]
        member services.AddGraphQL<'Root, 'Handler when 'Handler :> GraphQLRequestHandler<'Root> and 'Handler : not struct>
            (
                rootFactory : HttpContext -> 'Root,
                webSocketEndpointPath : string,
                [<Optional>] additionalConverters : JsonConverter seq
            ) =
            let getExecutorService (sp : IServiceProvider) = sp.GetRequiredService<Executor<'Root>>()
            services.AddGraphQL<'Root, 'Handler> (getExecutorService, rootFactory, additionalConverters, webSocketEndpointPath, null)

        /// <summary>
        /// Adds GraphQL options and services to the service collection. It gets the executor from the service provider.
        /// <para>
        /// It also adds converters to <see href="Microsoft.AspNetCore.Http.Json.JsonOptions" />
        /// to support serialization of GraphQL responses.
        /// </para>
        /// </summary>
        /// <remarks>
        /// The executor must be registered as a singleton service.
        /// </remarks>
        [<Extension; CompiledName "AddGraphQL">]
        member services.AddGraphQL<'Root>
            (
                rootFactory : HttpContext -> 'Root,
                webSocketEndpointPath : string,
                [<Optional>] additionalConverters : JsonConverter seq
            ) =
            let getExecutorService (sp : IServiceProvider) = sp.GetRequiredService<Executor<'Root>>()
            services.AddGraphQL<'Root> (getExecutorService, rootFactory, additionalConverters, webSocketEndpointPath, null)

        /// <summary>
        /// Adds GraphQL options and services to the service collection. It gets the executor from the service provider.
        /// <para>
        /// It also adds converters to <see href="Microsoft.AspNetCore.Http.Json.JsonOptions" />
        /// to support serialization of GraphQL responses.
        /// </para>
        /// </summary>
        /// <remarks>
        /// The executor must be registered as a singleton service.
        /// </remarks>
        [<Extension; CompiledName "AddGraphQL">]
        member services.AddGraphQL<'Root, 'Handler when 'Handler :> GraphQLRequestHandler<'Root> and 'Handler : not struct>
            (
                rootFactory : HttpContext -> 'Root,
                configure : Func<GraphQLOptions<'Root>, GraphQLOptions<'Root>>,
                [<Optional>] additionalConverters : JsonConverter seq
            ) =
            let getExecutorService (sp : IServiceProvider) = sp.GetRequiredService<Executor<'Root>>()
            services.AddGraphQL<'Root, 'Handler> (getExecutorService, rootFactory, additionalConverters, configure = configure)

        /// <summary>
        /// Adds GraphQL options and services to the service collection. It gets the executor from the service provider.
        /// <para>
        /// It also adds converters to <see href="Microsoft.AspNetCore.Http.Json.JsonOptions" />
        /// to support serialization of GraphQL responses.
        /// </para>
        /// </summary>
        /// <remarks>
        /// The executor must be registered as a singleton service.
        /// </remarks>
        [<Extension; CompiledName "AddGraphQL">]
        member services.AddGraphQL<'Root>
            (
                rootFactory : HttpContext -> 'Root,
                configure : Func<GraphQLOptions<'Root>, GraphQLOptions<'Root>>,
                [<Optional>] additionalConverters : JsonConverter seq
            ) =
            let getExecutorService (sp : IServiceProvider) = sp.GetRequiredService<Executor<'Root>>()
            services.AddGraphQL<'Root> (getExecutorService, rootFactory, additionalConverters, configure = configure)


[<AutoOpen; Extension>]
module ApplicationBuilderExtensions =

    type IApplicationBuilder with

        /// <summary>
        /// Registers the GraphQL WebSocket middleware to handle WebSocket connections at the configured endpoint.
        /// The middleware will only be applied to requests matching the endpoint path configured in <see cref="GraphQLOptions" />.
        /// </summary>
        /// <remarks>
        /// The middleware runs queries and mutations as well as subscriptions, and it is not an endpoint, so it cannot require authorization: what
        /// protects the HTTP endpoint of an application does not protect this one. An application that does not serve its whole schema to anyone
        /// calls <c>MapGraphQLWebSockets</c> instead, not in addition, and requires the authorization there.
        /// </remarks>
        [<Extension; CompiledName "UseWebSocketsForGraphQL">]
        member builder.UseWebSocketsForGraphQL<'Root> () =

            let options = builder.ApplicationServices.GetRequiredService<IOptions<GraphQLOptions<'Root>>>()
            let endpointPath = PathString options.Value.WebsocketOptions.EndpointUrl

            builder.UseWhen(
                (fun ctx -> ctx.Request.Path = endpointPath),
                fun appBuilder ->
                    appBuilder.UseMiddleware<GraphQLWebSocketMiddleware<'Root>>() |> ignore
            )

[<AutoOpen; Extension>]
module EndpointRouteBuilderExtensions =

    type IEndpointRouteBuilder with

        /// <summary>
        /// Maps the endpoint that serves GraphQL over WebSocket with the <c>graphql-transport-ws</c> protocol.
        /// </summary>
        /// <remarks>
        /// <para>
        /// The endpoint runs queries and mutations as well as subscriptions, so it needs the protection of the HTTP endpoint. Requirements such as
        /// <see cref="AuthorizationEndpointConventionBuilderExtensions.RequireAuthorization"/> are added to the returned builder. They apply to the
        /// handshake, before any operation can be sent.
        /// </para>
        /// <para>
        /// Browsers do not apply CORS to WebSockets, so a CORS policy does not keep the pages of other sites from connecting:
        /// <see cref="WebSocketOptions.AllowedOrigins"/> does. The endpoint takes the <see cref="WebSocketOptions"/> of the services of the
        /// application, unless the application calls <c>UseWebSockets</c> with others.
        /// </para>
        /// </remarks>
        /// <param name="pattern">
        /// The route pattern of the endpoint, <see cref="GraphQLTransportWSOptions.EndpointUrl"/> when it is left out.
        /// </param>
        /// <returns>The builder that takes the authorization, rate limiting and other metadata of the endpoint.</returns>
        [<Extension; CompiledName "MapGraphQLWebSockets">]
        member endpoints.MapGraphQLWebSockets<'Root>
            ([<Optional; StringSyntax "Route">] pattern : string | null)
            : IEndpointConventionBuilder =

            let pattern =
                match pattern with
                | null ->
                    endpoints.ServiceProvider.GetRequiredService<IOptions<GraphQLOptions<'Root>>>().Value.WebsocketOptions.EndpointUrl
                | pattern -> pattern

            let pipeline =
                endpoints
                    .CreateApplicationBuilder()
                    // Does nothing when the application has called it before the endpoint, with options of its own or not
                    .UseWebSockets()
                    .UseMiddleware<GraphQLWebSocketMiddleware<'Root>>()

            // For any method, as a WebSocket over HTTP/2 comes as CONNECT and not as GET
            endpoints
                .Map(pattern, pipeline.Build ())
                // Cookie authentication would redirect an anonymous handshake to the login page, where no client can follow
                .DisableCookieRedirect ()
