namespace FSharp.Data.GraphQL.IntegrationTests

open System
open System.Collections.Generic
open System.Net
open System.Net.Http
open System.Net.Http.Headers
open System.Net.Mime
open System.Text
open System.Threading

/// The names of the parts of a request that uploads files, as the GraphQL multipart request specification gives them
[<RequireQualifiedAccess>]
module MultipartRequestParts =

    [<Literal>]
    let Operations = "operations"

    [<Literal>]
    let Map = "map"

/// A request that an HTTP client has sent
type RecordedRequest = {
    Method : HttpMethod
    RequestUri : Uri
    Headers : HttpRequestHeaders
    /// The parts of a multipart body by their names. A body of any other type is the operation, so it has the name of that part
    Parts : IReadOnlyDictionary<string, string>
}

/// <summary>
/// Stands in for the server of an HTTP client: it records the requests and answers every one of them with the same JSON.
/// </summary>
type RecordingMessageHandler
    /// <param name="responseJson">The body of the responses.</param>
    (responseJson : string) =
    inherit HttpMessageHandler ()

    let requests = ResizeArray<RecordedRequest> ()

    // A client that follows a redirect sends the same request again after changing it, so the headers are copied
    let copyHeaders (headers : HttpRequestHeaders) =
        let copy = (new HttpRequestMessage ()).Headers
        for header in headers do
            copy.TryAddWithoutValidation (header.Key, header.Value) |> ignore
        copy

    /// The requests in the order in which they were sent
    member _.Requests : IReadOnlyList<RecordedRequest> = requests

    /// <summary>
    /// The status code of the responses to <c>GET</c> requests: one other than <see cref="HttpStatusCode.OK"/> stands in for a
    /// server that answers no <c>GET</c> request.
    /// </summary>
    member val GetStatusCode = HttpStatusCode.OK with get, set

    /// <summary>
    /// Gives the status code and the <c>Location</c> of the redirect that a request gets instead of the usual response, or
    /// <see cref="ValueNone"/> for a request that gets the usual response. By default, no request is redirected.
    /// </summary>
    member val Redirect : HttpRequestMessage -> struct (HttpStatusCode * Uri) voption = (fun _ -> ValueNone) with get, set

    override this.SendAsync (request : HttpRequestMessage, cancellationToken : CancellationToken) = task {
        // The body is read here, because the client disposes of it after the response
        let parts = Dictionary<string, string> StringComparer.Ordinal
        match request.Content with
        | null -> ()
        | :? MultipartContent as multipart ->
            for part in multipart do
                let! value = part.ReadAsStringAsync cancellationToken
                parts.Add (part.Headers.ContentDisposition.Name.Trim '"', value)
        | content ->
            let! value = content.ReadAsStringAsync cancellationToken
            parts.Add (MultipartRequestParts.Operations, value)
        requests.Add {
            Method = request.Method
            RequestUri = request.RequestUri
            Headers = copyHeaders request.Headers
            Parts = parts
        }

        match this.Redirect request with
        | ValueSome struct (statusCode, location) ->
            let response = new HttpResponseMessage (statusCode)
            response.Headers.Location <- location
            return response
        | ValueNone ->
            let statusCode = if request.Method = HttpMethod.Get then this.GetStatusCode else HttpStatusCode.OK
            return
                new HttpResponseMessage (
                    statusCode,
                    Content = new StringContent (responseJson, Encoding.UTF8, MediaTypeNames.Application.Json)
                )
    }
