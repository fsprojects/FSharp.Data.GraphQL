namespace FSharp.Data.GraphQL.Server.AspNetCore

open System
open System.Threading
open System.Threading.Tasks
open Microsoft.AspNetCore.Http
open Microsoft.Extensions.DependencyInjection
open Microsoft.Extensions.Hosting
open Microsoft.Extensions.Logging
open Microsoft.Extensions.Options

open FSharp.Data.GraphQL.Shared.WebSockets

/// <summary>
/// Accepts <c>graphql-transport-ws</c> WebSocket connections and runs each one as a
/// <see cref="GraphQLWebSocketConnection{Root}"/> for as long as the request and the application live.
/// </summary>
type GraphQLWebSocketMiddleware<'Root>
    (
        next : RequestDelegate, // must be kept for middleware signature compatibility
        applicationLifetime : IHostApplicationLifetime,
        serviceProvider : IServiceProvider,
        logger : ILogger<GraphQLWebSocketMiddleware<'Root>>,
        options : IOptions<GraphQLOptions<'Root>>
    ) =

    let options = options.Value

    let timeProvider =
        match serviceProvider.GetService<TimeProvider> () with
        | null -> TimeProvider.System
        | timeProvider -> timeProvider

    /// Fails for a value of the WebSocket options that is not greater than zero
    static let requirePositive (name : string) (zero : 'Value) (value : 'Value) =
        if value <= zero then
            raise (ArgumentOutOfRangeException (name, value, $"{nameof GraphQLTransportWSOptions}.{name} must be positive."))

    // Checked when the pipeline is built: checked once a socket is accepted, it would abort every connection without a close code
    do
        let options = options.WebsocketOptions
        options.MaxReceiveMessageSize |> requirePositive (nameof options.MaxReceiveMessageSize) 0
        options.MaxActiveOperations |> requirePositive (nameof options.MaxActiveOperations) 0
        options.IdleTimeout |> ValueOption.iter (requirePositive (nameof options.IdleTimeout) TimeSpan.Zero)

    /// Runs the WebSocket connection of the request, or rejects a request that is not a WebSocket one.
    member _.InvokeAsync (ctx : HttpContext) : Task =
        if ctx.WebSockets.IsWebSocketRequest then
            task {
                use! socket = ctx.WebSockets.AcceptWebSocketAsync GraphQLTransportWS.SubProtocol
                use connectionLifetime =
                    CancellationTokenSource.CreateLinkedTokenSource (ctx.RequestAborted, applicationLifetime.ApplicationStopping)
                let connection =
                    GraphQLWebSocketConnection<'Root> (
                        ctx,
                        socket,
                        options,
                        serviceProvider,
                        logger,
                        timeProvider,
                        WebSocketConnectionLimits.GracefulCloseTimeout,
                        WebSocketConnectionLimits.StalledClientTimeout,
                        connectionLifetime.Token
                    )
                try
                    do! connection.RunAsync ()
                with ex ->
                    logger.LogError (ex, "Cannot handle WebSocket message.")
            }
        else
            TypedResults.Problem (
                title = "WebSocket connection expected.",
                // The path of the request, as the endpoint can be mapped to any pattern
                detail = $"'{ctx.Request.Path}' endpoint only accepts WebSocket connections.",
                statusCode = StatusCodes.Status400BadRequest
            )
            :> IResult
            |> _.ExecuteAsync(ctx)
