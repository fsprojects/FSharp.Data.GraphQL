namespace FSharp.Data.GraphQL.Server.Middleware

open FSharp.Data.GraphQL.Types
open FSharp.Data.GraphQL

/// Contains extensions for the Define module.
[<AutoOpen>]
module DefineExtensions =

    type Define with
        /// <summary>
        /// Creates a query weight middleware, with the specified query weight threshold.
        /// </summary>
        /// <param name="threshold">
        /// A float value representing the maximum threshold for any query analyzed by the middleware.
        /// </param>
        /// <param name="reportToMetadata">
        /// A boolean flag indicating if the values of the threshold and the weight of the current query should
        /// be reported to the metadata object in the GQLResponse.
        /// </param>
        /// <remarks>
        /// <para>
        /// The weight of a query is the sum of the weights of the fields it selects, the fields of every possible type of an
        /// abstract field included, and the query is rejected when the sum exceeds the threshold.
        /// </para>
        /// <para>
        /// The weights are added up by the plan of the query: the weights of the fields of a selection set are added to
        /// each other first, and the result to the weight of the field holding the selection set, so that a selection set
        /// the plan shares is measured once. Fractional weights can therefore add up to a slightly different number than
        /// when they are added one after another in selection order: a field weighted 0.1 that selects fields weighted 0.2
        /// and 0.3 weighs 0.6, which a threshold of 0.6 accepts, whereas adding the same weights in selection order gives
        /// 0.6000000000000001. Use integral weights, or a margin below the threshold, when a query has to be rejected
        /// exactly at it.
        /// </para>
        /// <para>
        /// A rejected request reports the weight that the query reaches at the first field that takes it over the
        /// threshold, added up in the same way as when the query is checked, so the reported weight always exceeds the
        /// threshold, and is not the weight of the whole query.
        /// </para>
        /// </remarks>
        static member QueryWeightMiddleware(threshold : float, [<Struct>] ?reportToMetadata : bool) : IExecutorMiddleware =
            let reportToMetadata = defaultValueArg reportToMetadata false
            upcast QueryWeightMiddleware(threshold, reportToMetadata)

        /// <summary>
        /// Creates a object list filter middleware for an object of 'ObjectType, and a list field of 'ListType type.
        /// </summary>
        /// <param name="reportToMetadata">
        /// A boolean flag indicating if the values of the filters used by the query
        /// be reported to the metadata object in the GQLResponse.
        /// </param>
        /// <remarks>
        /// When defined, this middleware analyzes the current schema on the schema compiling phase,
        /// and creates an argument called "filter" for each list field that has the item type defined by the generic type 'ListType.
        /// This argument can be used on the query to specify a filter with operations like "less than", "equals", etc. on the
        /// field of the specified object of 'ObjectType type.
        /// </remarks>
        static member ObjectListFilterMiddleware<'ObjectType, 'ListType>([<Struct>] ?reportToMetadata : bool) : IExecutorMiddleware =
            let reportToMetadata = defaultValueArg reportToMetadata false
            upcast ObjectListFilterMiddleware<'ObjectType, 'ListType>(reportToMetadata)

        /// <summary>
        /// Creates a middleware that turns all the fields of the schema as live fields, being able to
        /// subscribe to updates by queries using live directive on them.
        /// </summary>
        /// <param name="identityName">
        /// An optional function to resolve the name of the identity field based on the object definition.
        /// If no function is provided, it takes the default "Id" value as the identity field.
        /// </param>
        static member LiveQueryMiddleware([<Struct>] ?identityName : IdentityNameResolver) : IExecutorMiddleware =
            let identityName = defaultValueArg identityName (fun _ -> "Id")
            upcast LiveQueryMiddleware(identityName)
