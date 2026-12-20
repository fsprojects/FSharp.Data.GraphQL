// The MIT License (MIT)
// Copyright (c) 2016 Bazinga Technologies Inc

namespace FSharp.Data.GraphQL

#if IS_DESIGNTIME

open System
open Microsoft.Extensions.Caching.Memory
open FSharp.Data.GraphQL.Client
open ProviderImplementation.ProvidedTypes
open FSharp.Data.GraphQL.Validation

type internal ProviderKey =
    { IntrospectionLocation : IntrospectionLocation
      CustomHttpHeadersLocation : StringLocation
      UploadInputTypeName : string option
      ResolutionFolder : string
      ClientQueryValidation: bool
      ExplicitOptionalParameters: bool }

module internal ProviderDesignTimeCache =
    // An editor asks for a type again whenever the file that uses it is checked, so a type should outlive a pause in typing:
    // creating it again reads the introspection, perhaps from a server, and makes a type that is not the same as the one that
    // the files checked before have
    let private slidingExpiration = TimeSpan.FromMinutes 5.0
    // The keys are the static arguments of the providers of a project, which the developer writes, so the cache needs no size limit
    let private cache = new MemoryCache (MemoryCacheOptions ())
    let getOrAdd (key : ProviderKey) (defMaker : unit -> ProvidedTypeDefinition) =
        // A memory cache may run the factory for each of concurrent requests and hand each its own type, while every
        // use of the same static arguments has to get one provided type
        lock cache (fun () ->
            cache.GetOrCreate (
                key,
                fun entry ->
                    entry.SlidingExpiration <- Nullable slidingExpiration
                    defMaker ()
            )
        )
    /// Removes the given type, so that the next use of its static arguments creates another one. A type that replaced it, once
    /// its time in the cache was over, stays: the files checked since then have got that one
    let remove (key : ProviderKey) (tdef : ProvidedTypeDefinition) =
        lock cache (fun () ->
            match cache.TryGetValue key with
            | true, cached when obj.ReferenceEquals (cached, tdef) -> cache.Remove key
            | _ -> ()
        )

module internal QueryValidationDesignTimeCache =
    let cache : IValidationResultCache = upcast MemoryValidationResultCache()
    let getOrAdd (key : ValidationResultKey) (resMaker : unit -> ValidationResult<GQLProblemDetails>) =
        cache.GetOrAdd resMaker key

#endif
