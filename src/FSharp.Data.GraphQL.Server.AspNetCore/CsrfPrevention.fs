namespace FSharp.Data.GraphQL.Server.AspNetCore

open System
open Microsoft.AspNetCore.Http
open Microsoft.Net.Http.Headers

/// Recognizes the CORS preflight that a browser sends before a request that it does not send to another site without one
module internal CsrfPrevention =

    /// Whether the request carries the header with a non-empty value
    let private hasHeader (headers : IHeaderDictionary) (headerName : string) =
        let mutable hasValue = false
        // A header sent several times has a value for each time, all of which can be empty. A loop, since a Seq function boxes
        // the values and their enumerator for every request
        for value in headers[headerName] do
            hasValue <- hasValue || not (String.IsNullOrEmpty value)
        hasValue

    /// <summary>
    /// Whether the request is the CORS preflight a browser sends before a request it does not send without one: an
    /// <c>OPTIONS</c> request with the <c>Origin</c> and <c>Access-Control-Request-Method</c> headers, the latter of which
    /// a form cannot set. It carries no operation, so there is nothing in it to execute.
    /// </summary>
    let isCorsPreflight (request : HttpRequest) =
        HttpMethods.IsOptions request.Method
        && hasHeader request.Headers HeaderNames.Origin
        && hasHeader request.Headers HeaderNames.AccessControlRequestMethod
