// The MIT License (MIT)
// Copyright (c) 2016 Bazinga Technologies Inc

namespace FSharp.Data.GraphQL

open System
open System.Collections.Generic
open System.Collections.Immutable
open System.Net.Http
open System.Text
open System.Threading
open System.Threading.Tasks

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Client
open ReflectionPatterns

/// A requrest object for making GraphQL calls using the GraphQL client module.
type GraphQLRequest = {
    /// Gets the URL of the GraphQL server which will be called.
    ServerUrl : string
    /// Gets custom HTTP Headers to pass with each call using this request.
    HttpHeaders : seq<string * string>
    /// Gets the name of the operation that should run on the server.
    OperationName : string option
    /// Gets the query string which should be executed on the GraphQL server.
    Query : string
    /// Gets variables to be sent with the query.
    Variables : (string * obj)[]
}

/// Executes calls to GraphQL servers and return their responses.
module GraphQLClient =

    let private ensureSuccessCode (response : Task<HttpResponseMessage>) = task {
        let! response = response
        return response.EnsureSuccessStatusCode ()
    }

    let private addHeaders (httpHeaders : seq<string * string>) (requestMessage : HttpRequestMessage) =
        if not (isNull httpHeaders) then
            httpHeaders
            |> Seq.iter (fun (name, value) -> requestMessage.Headers.Add (name, value))

    /// Tells whether the headers of a request accept a header of this name, which they do not for a header of a content,
    /// such as Content-Type
    let private isRequestHeader (name : string, _ : string) =
        use requestMessage = new HttpRequestMessage ()
        requestMessage.Headers.TryAddWithoutValidation (name, String.Empty)

    /// <summary>
    /// Adds <see cref="CsrfPreventionHeaders.GraphQLPreflight"/>, which tells the CSRF prevention of a GraphQL server a
    /// browser would have preflighted the request, unless the caller already set one, through its own headers or as a
    /// default header of the <see cref="HttpClient"/> that sends the request, or turned the header off with
    /// <see cref="GraphQLClientConnection.SendPreflightHeader"/>.
    /// </summary>
    /// <remarks>
    /// Only the requests a browser would send to another site without a CORS preflight need it: a <c>GET</c> request and a
    /// multipart upload, which such a server, FSharp.Data.GraphQL.Server.AspNetCore by default, rejects without it. A JSON
    /// request, which a browser preflights anyway, is sent without it, so that a client hosted in a browser does not need
    /// the CORS policy of every server it calls to allow the header.
    /// </remarks>
    let private addPreflightHeader (connection : GraphQLClientConnection) (requestMessage : HttpRequestMessage) =
        let isDefaultHeader =
            match connection.Invoker with
            // An HttpClient adds a default header only to a request without a header of its name, so a header added here
            // would replace the value of the caller
            | :? HttpClient as client -> client.DefaultRequestHeaders.Contains CsrfPreventionHeaders.GraphQLPreflight
            | _ -> false
        if
            connection.SendPreflightHeader
            && not isDefaultHeader
            && not (requestMessage.Headers.Contains CsrfPreventionHeaders.GraphQLPreflight)
        then
            requestMessage.Headers.Add (CsrfPreventionHeaders.GraphQLPreflight, "1")

    let private postAsync ct (connection : GraphQLClientConnection) (serverUrl : string) (httpHeaders : seq<string * string>) (content : HttpContent) = task {
        use requestMessage = new HttpRequestMessage (HttpMethod.Post, serverUrl)
        requestMessage.Content <- content
        addHeaders httpHeaders requestMessage
        // A multipart upload, built as MultipartContent of the form-data subtype, rather than MultipartFormDataContent
        match content with
        | :? MultipartContent -> addPreflightHeader connection requestMessage
        | _ -> ()
        return! connection.Invoker.SendAsync (requestMessage, ct) |> ensureSuccessCode
    }

    let private getAsync ct (connection : GraphQLClientConnection) (serverUrl : string) (httpHeaders : seq<string * string>) = task {
        use requestMessage = new HttpRequestMessage (HttpMethod.Get, serverUrl)
        // The caller's headers go first, so that a preflight header among them is kept
        addHeaders httpHeaders requestMessage
        addPreflightHeader connection requestMessage
        return! connection.Invoker.SendAsync (requestMessage, ct) |> ensureSuccessCode
    }

    /// Sends a request to a GraphQL server asynchronously.
    let sendRequestAsync ct (connection : GraphQLClientConnection) (request : GraphQLRequest) = task {
        let variables =
            match request.Variables with
            | null | [||] -> JsonValue.Null
            | _ -> Map.ofArray request.Variables |> Serialization.toJsonValue
        let operationName =
            match request.OperationName with
            | Some x -> JsonValue.String x
            | None -> JsonValue.Null
        let requestJson =
            [|
                "operationName", operationName
                "query", JsonValue.String request.Query
                "variables", variables
            |]
            |> JsonValue.Record
        let content = new StringContent (requestJson.ToString (), Encoding.UTF8, "application/json")
        return! postAsync ct connection request.ServerUrl request.HttpHeaders content
    }

    /// Sends a request to a GraphQL server.
    let sendRequest client request =
        (sendRequestAsync CancellationToken.None client request).GetAwaiter().GetResult ()

    /// Executes an introspection schema request to a GraphQL server asynchronously.
    let sendIntrospectionRequestAsync ct (connection : GraphQLClientConnection) (serverUrl : string) (httpHeaders : seq<string * string>) =
        // The GET request and the POST request that repeats it when the GET fails send the same headers, so the sequence of
        // the caller is read once: it may be a one-shot or a stateful one that gives other headers, or none, the second time.
        // A header that a request cannot carry is left out of both, rather than failing them before they are sent
        let httpHeaders =
            match httpHeaders with
            | null -> httpHeaders
            | headers -> headers |> Seq.where isRequestHeader |> Seq.cache
        let sendGet () = getAsync ct connection serverUrl httpHeaders
        let rethrow (exns : exn list) =
            let rec mapper (acc : string) (exns : exn list) =
                let aggregateMapper (ex : AggregateException) = mapper "" (List.ofSeq ex.InnerExceptions)
                match exns with
                | [] -> acc.TrimEnd ()
                | ex :: tail ->
                    match ex with
                    | :? AggregateException as ex -> mapper (acc + aggregateMapper ex + " ") tail
                    | ex -> mapper (acc + ex.Message + " ") tail
            failwith $"""Failure trying to recover introspection schema from server at "%s{serverUrl}". Errors: %s{mapper "" exns}"""
        task {
            try
                return! sendGet ()
            with getex ->
                let request = {
                    ServerUrl = serverUrl
                    HttpHeaders = httpHeaders
                    OperationName = None
                    Query = IntrospectionQuery.Definition
                    Variables = [||]
                }
                try
                    return! sendRequestAsync ct connection request
                with postex ->
                    return rethrow [ getex; postex ]
        }

    /// Executes an introspection schema request to a GraphQL server.
    let sendIntrospectionRequest client serverUrl httpHeaders =
        (sendIntrospectionRequestAsync CancellationToken.None client serverUrl httpHeaders).GetAwaiter().GetResult ()

    /// Executes a multipart request to a GraphQL server asynchronously.
    let sendMultipartRequestAsync ct (connection : GraphQLClientConnection) (request : GraphQLRequest) = task {
        let boundary =
            "----GraphQLProviderBoundary"
            + (Guid.NewGuid().ToString ("N"))
        let content = new MultipartContent ("form-data", boundary)
        let files =
            let rec tryMapFileVariable (name : string, value : obj) =
                match value with
                | null
                | :? string -> [||]
                | :? Upload as x -> [| struct (name, x) |]
                | OptionValue x -> x |> ValueOption.map (fun x -> tryMapFileVariable (name, x)) |> ValueOption.defaultValue [||]
                | :? IDictionary<string, obj> as x ->
                    x
                    |> Seq.collect (fun kvp -> tryMapFileVariable (name + "." + (kvp.Key.FirstCharLower ()), kvp.Value))
                    |> Seq.toArray
                | EnumerableValue x ->
                    x
                    |> Seq.mapi (fun ix x -> tryMapFileVariable ($"%s{name}.%i{ix}", x))
                    |> Seq.collect id
                    |> Seq.toArray
                | _ -> [||]
            request.Variables
            |> Array.collect tryMapFileVariable

        let operationContent =
            let variables =
                match request.Variables with
                | null
                | [||] -> JsonValue.Null
                | _ ->
                    request.Variables
                    |> Map.ofArray
                    |> Serialization.toJsonValue
            let operationName =
                match request.OperationName with
                | Some x -> JsonValue.String x
                | None -> JsonValue.Null
            let json =
                [|
                    "operationName", operationName
                    "query", JsonValue.String request.Query
                    "variables", variables
                |]
                |> JsonValue.Record
            let content = new StringContent (json.ToString (JsonSaveOptions.DisableFormatting))
            content.Headers.Add ("Content-Disposition", "form-data; name=\"operations\"")
            content
        content.Add (operationContent)
        let mapContent =
            let files =
                files
                |> Array.mapi (fun ix struct (name, _) -> ix.ToString (), JsonValue.Array [| JsonValue.String ("variables." + name) |])
                |> JsonValue.Record
            let content = new StringContent (files.ToString (JsonSaveOptions.DisableFormatting))
            content.Headers.Add ("Content-Disposition", "form-data; name=\"map\"")
            content
        content.Add (mapContent)
        let fileContents =
            files
            |> Seq.mapi (fun _ struct (_, value) ->
                let content = new StreamContent (value.Stream)
                content.Headers.Add ("Content-Disposition", $"form-data; name=\"%s{value.Name}\"; filename=\"%s{value.FileName}\"")
                content.Headers.Add ("Content-Type", value.ContentType)
                content)
        fileContents |> Seq.iter content.Add
        let! result = postAsync ct connection request.ServerUrl request.HttpHeaders content
        return result
    }

    /// Executes a multipart request to a GraphQL server.
    let sendMultipartRequest connection request =
        (sendMultipartRequestAsync CancellationToken.None connection request).GetAwaiter().GetResult ()
