/// Schemas that the tests put in place of the one of the library
module internal FSharp.Data.GraphQL.Tests.SchemaHelpers

open System.Collections
open System.Collections.Generic

open FSharp.Data.GraphQL.Types
open FSharp.Data.GraphQL.Types.Introspection

/// A custom schema that gets its introspection and everything else, which another schema holds, each time that it is asked for
/// them
let customSchema (getSchema : unit -> ISchema<'Root>) (getIntrospection : unit -> IntrospectionSchema) = {
    new ISchema<'Root> with
        member _.Query = getSchema().Query
        member _.Mutation = getSchema().Mutation
        member _.Subscription = getSchema().Subscription
    interface ISchema with
        member _.TypeMap = getSchema().TypeMap
        member _.Query = (getSchema () :> ISchema).Query
        member _.Mutation = (getSchema () :> ISchema).Mutation
        member _.Subscription = (getSchema () :> ISchema).Subscription
        member _.Directives = getSchema().Directives
        member _.TryFindType typeName = getSchema().TryFindType typeName
        member _.GetPossibleTypes typeDef = getSchema().GetPossibleTypes typeDef
        member _.IsPossibleType abstractDef objectDef = getSchema().IsPossibleType abstractDef objectDef
        member _.Introspected = getIntrospection ()
        member _.ParseError path error = getSchema().ParseError path error
        member _.SubscriptionProvider = getSchema().SubscriptionProvider
        member _.LiveFieldSubscriptionProvider = getSchema().LiveFieldSubscriptionProvider
    interface IEnumerable<NamedDef> with
        member _.GetEnumerator () = (getSchema () :> IEnumerable<NamedDef>).GetEnumerator()
    interface IEnumerable with
        member _.GetEnumerator () = (getSchema () :> IEnumerable).GetEnumerator()
}
