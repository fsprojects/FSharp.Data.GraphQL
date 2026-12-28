namespace FSharp.Data.GraphQL.Server.AspNetCore

open System
open System.Collections.Immutable
open System.Net.Mime
open Microsoft.AspNetCore.Http
open Microsoft.Extensions.Primitives
open Microsoft.Net.Http.Headers

open FSharp.Data.GraphQL

/// <summary>
/// Recognizes the requests a browser sends to another site without a CORS preflight, following the
/// <see href="https://fetch.spec.whatwg.org/#cors-safelisted-request-header">CORS-safelisted request headers</see>
/// of the Fetch standard.
/// </summary>
/// <remarks>
/// The method of a request is not checked, as Apollo Server does not check it either: a middleware overriding the method
/// from a form field, such as the one
/// <see cref="Microsoft.AspNetCore.Builder.HttpMethodOverrideExtensions.UseHttpMethodOverride"/> adds, turns a form a
/// browser posts to another site without a preflight into a request with any method.
/// </remarks>
module internal CsrfPrevention =

    /// The media types of a request body that a browser sends to another site without a CORS preflight. They are segments, so
    /// that the media type of a header is looked up without copying it out of the header.
    let private preflightFreeMediaTypes =
        ImmutableHashSet.Create (
            StringSegmentComparer.OrdinalIgnoreCase,
            // Values:
            StringSegment MediaTypeNames.Application.FormUrlEncoded,
            StringSegment MediaTypeNames.Multipart.FormData,
            StringSegment MediaTypeNames.Text.Plain
        )

    /// The extension code of the error of a blocked request, the one Apollo Server reports it with
    [<Literal>]
    let BlockedRequestCode = "BAD_REQUEST"

    /// The extensions of the error of a blocked request. Shared by every such request, which is safe because the dictionary
    /// is immutable.
    let blockedRequestExtensions = ImmutableDictionary.CreateRange (StringComparer.Ordinal, [ kvpObj "code" BlockedRequestCode ])

    /// Whether the request carries the header with a non-empty value
    let private hasHeader (headerName : string) (headers : IHeaderDictionary) =
        let mutable hasValue = false
        // A header sent several times has a value for each time, all of which can be empty. A loop, since a Seq function boxes
        // the values and their enumerator for every request
        for value in headers[headerName] do
            hasValue <- hasValue || not (String.IsNullOrEmpty value)
        hasValue

    /// <summary>
    /// Matches the CORS preflight a browser sends before a request it does not send without one: an <c>OPTIONS</c> request
    /// with the <c>Origin</c> and <c>Access-Control-Request-Method</c> headers, the latter of which a form cannot set. It
    /// carries neither an operation nor the headers that let a request through, so it is never blocked.
    /// </summary>
    let (|CorsPreflight|_|) (request : HttpRequest) =
        HttpMethods.IsOptions request.Method
        && request.Headers |> hasHeader HeaderNames.Origin
        && request.Headers |> hasHeader HeaderNames.AccessControlRequestMethod

    /// Matches the values of the Content-Type header when there is one value and it is a valid media type, and gives that
    /// media type without its parameters
    [<return: Struct>]
    let private (|SingleMediaType|_|) (contentTypes : StringValues) =
        // Joined into one value, as the property of the request gives them, the values would lose the empty ones among them
        if contentTypes.Count <> 1 then
            ValueNone
        else
            let contentType = contentTypes[0]
            match MediaTypeHeaderValue.TryParse (StringSegment contentType) with
            // The parser skips the white space around the slash, with which the value is not a media type
            | true, mediaType when contentType.AsSpan().TrimStart().StartsWith (mediaType.MediaType.AsSpan (), StringComparison.Ordinal) ->
                ValueSome mediaType.MediaType
            | _ -> ValueNone

    /// <summary>
    /// Whether a browser may have sent a request with these values of the <c>Content-Type</c> header to another site without
    /// a CORS preflight: always, unless there is one value, and it is a valid media type that, without its parameters, is
    /// none of the simple ones.
    /// </summary>
    /// <remarks>
    /// The Fetch standard has a browser preflight a value that it cannot read as a media type, such as an empty one or two
    /// joined by a comma. The protection does not rely on every browser, and every proxy that rewrites the header, getting
    /// such a value right: no GraphQL client sends one.
    /// </remarks>
    let private isPreflightFreeContentType (contentTypes : StringValues) =
        match contentTypes with
        | SingleMediaType mediaType -> preflightFreeMediaTypes.Contains mediaType
        | _ -> true

    /// Whether the request carries any of the headers with a non-empty value
    let private hasAnyHeader (headerNames : ImmutableHashSet<string>) (headers : IHeaderDictionary) =
        let mutable hasAny = false
        for headerName in headerNames do
            hasAny <- hasAny || headers |> hasHeader headerName
        hasAny

    /// <summary>
    /// Matches a request to block: one that a browser may have sent to another site without a CORS preflight and that
    /// carries none of the <see cref="CsrfPreventionOptions.RequestHeaders"/>, and gives the names of these headers. Matches
    /// nothing when the options are <see cref="ValueNone"/>.
    /// </summary>
    /// <remarks>
    /// A CORS preflight matches too, as it has no <c>Content-Type</c>, so <see cref="|CorsPreflight|_|"/> goes first.
    /// </remarks>
    [<return: Struct>]
    let (|PotentialForgery|_|) (options : CsrfPreventionOptions voption) (request : HttpRequest) =
        match options with
        | ValueSome { RequestHeaders = headerNames } when
            isPreflightFreeContentType request.Headers.ContentType
            && not (request.Headers |> hasAnyHeader headerNames)
            ->
            ValueSome headerNames
        | _ -> ValueNone

    /// The names joined for a message in ordinal order: a hash set enumerates in no particular order, one that differs
    /// between processes for a case-insensitive comparer, and the message must not change with it
    let private joinSorted (names : string seq) =
        String.Join (", ", names |> Seq.sortWith (fun first second -> String.CompareOrdinal (first, second)))

    /// The part of the error message of a blocked request that does not depend on the options
    let private contentTypeAdvice =
        $"specify one '{HeaderNames.ContentType}' header with a valid media type that is not one of {preflightFreeMediaTypes |> Seq.map string |> joinSorted}"

    /// The error message of a blocked request, modeled on Apollo Server's, telling the client how to get through
    let blockedRequestMessage (headerNames : ImmutableHashSet<string>) =
        let advice =
            if headerNames.IsEmpty then
                $"Please {contentTypeAdvice}."
            else
                $"Please either {contentTypeAdvice}, or provide a non-empty value for one of the following headers: {joinSorted headerNames}."
        $"This operation has been blocked as a potential Cross-Site Request Forgery (CSRF). {advice}"
