#### 0.0.1-beta - 2016-04-19

* Initial release

#### 0.0.2-beta - 2016-09-01

* Introduced intermediate representation of GraphQL operation execution.
* Introduced ability to convert GraphQL query to LINQ.
* Replaced current asynchronous API resolver internals.
* Ability to use records as complex input variables.
* Minor bugfixes and performance optimizations.

### 0.0.3-beta - 2018-03-22

* Introduced a sample for GraphQL over WebSocket Protocol
* Introduced support for Stream and Defer directives
* Minor bugfixes.

### 0.0.4-beta - 2018-05-31

* Introduced support for middlewares in the execution pipeline.
* Introduced new package, named FSharp.Data.GraphQL.Server.Middleware, with generic, built-in middlewares.
* Introduced QueryWeightMiddleware, a generic execution middleware to measure query complexity and optionally block query execution with a threshold.
* Introduced ObjectListFilterMiddleware, a generic schema compile middleware to add filter options to list fields of specific objects.
* Changed GQLResponse object to be a Record, which supports a Metadata bag object, that can be used to hold custom information per query request.
* Changed FieldDef interface to be able to support a Metadata bag object, that can be used to hold custom information per field.
* ISchema TypeMap is now a mutable object, to ease schema customization through schema compile middlewares.
* Fixing many minor errors when deferring or streaming results with Union and Enum types (especially when queried using fragments).
* Deferred and streamed error results now are handled.
* Added support for nested deferred and streamed results (currently does have a maximum degree of two nested operations).

### 0.0.4-beta01 - 2018-05-31

* Fix package dependency versions

### 0.0.5-beta - 2018-08-10

* Upgraded dependencies on Newtonsoft.Json to the latest version.
* Changing subscription field definitions to have a generic output type - the output is not required to be a GraphQL type anymore.
* Implemented experimental support for @live directive, through a subscription system.
* Fixed a bug that caused an exception when ToString function is called on an empty NameValueLookup.
* Added support for asynchronous subscription field definitions.

### 0.0.6-beta - 2018-08-10

* Fixes for introspection query
* Use string identifier to publish to subscription

### 0.0.7-beta - 2018-09-17

* **Breaking Change:** Async Pub/Sub methods for subscription and live directive handler interfaces
* Add Long Scalar definition

### 0.0.8-beta - 2018-10-27

* Add subscription field to introspection schema

### 0.0.8-beta01 - 2018-10-28

* Add subscription field to introspection schema

### 0.0.9 - 2018-11-02

* Fixed a bug where output def of a subscription field was not reachable for introspection.

### 0.0.10-beta - 2018-11-13

* Deferred and Streamed results now return their fields in the direct result as well. The value of those fields will be an empty list or null.
* Live results now send the immediate result in the direct result, instead of the deferred result.

### 0.0.11-beta - 2018-11-21

* Deferred and Streamed results fixes for GQL interfaces.

### 0.0.12-beta - 2018-11-21

* Deferred and Streamed results fixes for GQL interfaces when at the top-level of query.

### 0.0.16-beta - 2019-01-03

* **Breaking Change** The `ISubscriptionProvider` interface now has additional methods to publish to subscriptions by tag.
* **Breaking Change** Renamed interface methods in `ISubscriptionProvider` from XxAsync to AsyncXx to reserve the former for TPL extensions.
* Fixes for stream and defer execution.

### 0.0.17-beta - 2019-01-11

* Execute deferred results in parallel.

### 0.0.18-beta - 2019-01-16

* Fix dispose of deferred/stream responses.

### 1.0.0-beta - 2019-04-27

* **Breaking Change** New type provider API! see samples/client-provider for details.
* Fixes for #216 enum as a variable.
* Upgraded paket and dependencies.

### 1.0.0-beta2 - 2019-04-27

* **Breaking Change** GraphQLProvider now makes Nullable GraphQL inputs optional method arguments instead of options
* **Breaking Change** GraphQLProvider uses the operation name as the generated operation type's names. if no operation name is specified it uses "Operation" + the query string's hash
* Make the type provider cross-targeting
* **Breaking Change** Add postcompile phase to middleware interface

### 1.0.0-beta3 - 2019-05-10

* **Breaking Change** GraphQLProvider record types constructors now receive option arguments as optional arguments
* Revision on scalar types parsing - fixed some wrong behaviors such as parsing ints as floats

### 1.0.0-beta4 - 2019-05-13

* Fixing a bug when converting variable types to variables json in a query

### 1.0.0-beta5 - 2019-05-13

* Fixing a bug when parsing json objects with no fields in serialization

### 1.0.0-beta6 - 2019-05-17

* Changing constructors of provided types to have overloads instead of optional parameters (needed because of a limitation of the Type Provider SDK)
* Adding support for field aliases
* Operation result errors and custom data now are provided as their respective types instead of options (`Operation Error []` and `Map<string, obj>`)

### 1.0.0-beta7 - 2019-05-17

* Minor bug fixes
* Fixing an error on overload constructor definition

### 1.0.0-beta8 - 2019-05-22

* Performance improvements

### 1.0.0-beta9 - 2019-05-22

* Fixing dependency issue on Server component

### 1.0.0-beta90 - 2019-05-29

* Fixing a wrong cast for System.Uri type
* Adding support for file uploads through [GraphQL Multipart Request Spec](https://github.com/jaydenseric/graphql-multipart-request-spec)
* Changing variable parameters of Run/AsyncRun methods to work as overloaded methods instead of one having optional parameters
* Minor bug fixes

### 1.0.0 - 2019-07-04

* Changing the internal client of the Type provider (`System.Net.Http.HttpClient`)
* Fixing several minor bugs of the file upload system in the client provider
* Limiting the upload type of the client provider to be a scalar type (provider fails if it is not)
* If an upload type is specified and it is not used in a query, client provider defaults to standard HTTP protocol instead of the multipart request
* Implementing a validation system for queries based on the [GraphQL Spec](https://graphql.github.io/graphql-spec/June2018/#sec-Validation)
* Making validation mandatory on the server component
* Implemented a cache system for query validation on both server and client components
* Client component can optionally disable query validation
* Updating parser to support unnamed operations alongside shorthand queries
* Adding null value support for the AST Input Values (it was previously parsed as an Enum Value)
* **Breaking Change** Renaming `FSharp.Data.GraphQL.Server.Middlewares` package to `FSharp.Data.GraphQL.Server.Middleware`

### 1.0.1 - 2019-07-05

* Adjusting package dependencies (`FParsec`, `System.Net.Http`, and `FSharp.Data.GraphQL.Server` are not locked anymore)

### 1.0.2 - 2019-08-19

* fixed false positive validation errors related to variable usage.

### 1.0.3 - 2020-03-03

* Correct printing of queries without names
* Correct printing of ListValue and ObjectValue
* Traverse list values in argument lists
* Added test cases for object inputs for GraphQL functions

### 1.0.4 - 2020-03-22

* TypeProvider now treats custom scalars as strings
* The Guid scalar was mapped to a DateTime

### 1.0.5 - 2020-03-23

* Support opening static classes
* Add additional case in client to support failed requests that don't return a path.

### 1.0.6 - 2020-12-15

* TypeProvider accepts IHttpClientFactory as input

### 1.0.7 - 2020-12-30

* Add static TypeProvider parameter `explicitOptionalParameters`.

### 1.0.8 - 2021-04-18

* Remove Desktop build
* Update documentation and build tools
* Upgrade build scripts
* Migrate from netcoreapp2.0 to net5.0 for tests and samples
* Target netstandard2.0 exclusively for Type Providers
* Make FSharp.Data.GraphQL.Shared a NuGet package
* Fix parser bug. Thanks to @njlr

### 2.0.0 - 2024-03-24

* **Breaking Change** Migrated to .NET 6/7 and F# 7
* **Breaking Change** Implemented GraphQL error handling using `IGQLError` interface instead of exceptions
* **Breaking Change** Implemented parsing variables as `JsonElement`
* **Breaking Change** Added `Type` suffix to all built-in GraphQL type definitions
* **New Package** `FSharp.Data.GraphQL.Server.AspNetCore` for ASP.NET Core integration
* Migrated from Paket and FAKE CLI to FAKE build project
* Added `Path` to `ResolveFieldContext`
* Added ability to deprecate fields defined with any combination of parameters (more overloads to the `Define` static class)
* Added support of `Option` variable values for nullable input types
* Added mapping of input query/AST lists to .NET array type in addition to F# list
* Added input object validation with detailed error messages
* Added `Define.WrappedScalar` for value object scalar definitions
* Added coercion of nested input objects
* Added support for `ValueOption` in `AutoField`
* Improved WebSocket handling to eliminate large array allocations
* Fixed nullable enum input handling
* Fixed coercing enum type variables as F# discriminated unions
* Fixed various introspection and default value encoding issues

### 2.1.0 - 2024-04-13

* Improved server exception logging by including exception in log message
* Documentation and README improvements

### 2.2.0 - 2024-05-08

* Improved `AddGraphQLOptions`
* Added Altair and GraphiQL to sample projects

### 2.2.1 - 2024-06-16

* Fixed `JsonSerializerOptions` read-only instance error

### 3.0.0 - 2025-11-30

* **Breaking Change** Migrated to .NET 8 and F# 9.0 with `FSharp.Core` 9.0.x
* **Breaking Change** Updated scalar `CoerceOutput` signature to `objnull -> 'Primitive option`
* **Breaking Change** Moved GraphQL error extensions to standard `extensions` field according to specification
* **Breaking Change** Renamed `ObjectListFilter` type definition to `ObjectListFilterType`
* **Breaking Change** Removed `ObjectListFilter.NoFilter` case
* **Breaking Change** Reworked Relay types to enable async fetching and switched to `ValueOption`
* **Breaking Change** `Giraffe` web framework integration moved to separate package
* **New Package** `FSharp.Data.GraphQL.Server.Giraffe` for Giraffe web framework integration
* **New Package** `FSharp.Data.GraphQL.Server.Oxpecker` for Oxpecker web framework integration
* Removed unused Suave NuGet package
* Added `Oxpecker` web framework support
* Added per-field authorization sample using ASP.NET authorization policies
* Added file upload support via GraphQL Multipart Request Spec with `FileData` type
* Added `OfTypes` filter case for `ObjectListFilter` to filter union cases by type
* Added `ObjectListFilter` value parsing from variables in addition to supported inline value
* Added `ObjectListFilter` value parsing from inline object with variables
* Added `ObjectListFilter` additional operators (`In`, `Contains`, `StartsWith`, `EndsWith`)
* Added `StructNullable` to support `ValueOption` fields in input objects
* Added case-insensitive input object fields and constructor parameters matching
* Added ability to recognize if an input field is null or not present at all
* Added ability to add errors to resolved fields
* Added `FieldDef<'Val, 'Res>` type to support resolver-changing middlewares
* Added GraphQL extensions support via `GQLMessageException`
* Added more overloads to `AddGraphQLOptions` including additional converters
* Added support for optional properties usage in non-Enumerable LINQ queries
* Fixed `ID` type deserialization
* Fixed `ObjectListFilter` `Contains` and `In` operators implementation for collections
* Fixed generation of discriminator comparing expressions to be translatable to database queries
* Fixed `IInputExecutionContext` resolution
* Fixed `graphql-transport-ws` WebSocket implementation
* Fixed ability to override `GraphQLRequestHandler<'Root>`
* Fixed input object CLR property type validation against GraphQL scalar definitions
* Migrated all solutions to SLNX format
* Various performance optimizations and bug fixes

### 3.1.0 - 2026-02-04

* Added `TimeOnly` GraphQL type
* Added `map` function for Relay `Connection` and `Edge` types
* Excluded `GraphQLWebSocketMiddleware` from exception stack trace if request not a Web Socket
* Changed `GraphQLOptionsDefaults.WebSocketConnectionInitTimeoutInMs` const type to `double`
* Improved Relay XML documentation comments

### 3.1.1 - 2026-04-19

* Fixed planning phase crash when inline fragments reference types not included in union or interface definitions
* Fixed GraphQL client provider handling for schema types that reuse reserved scalar names such as `Date`, so introspection kind now takes precedence over built-in scalar mappings.

### 4.0.0 - Unreleased

* **Breaking Change** Migrated to .NET 10
* **Breaking Change** Made Relay `Edge` a read-only struct
* **Breaking Change** `SubscriptionExecutionResult.Data` is now `Skippable<obj voption>` (absent, `null`, or an object), `SubscriptionExecutionResult.Errors` is now `GQLProblemDetails list Skippable`, `SubscriptionExecutionResult.Path` was removed, and the record has new `Pending`, `Incremental`, `Completed` and `HasNext` fields for incremental delivery; `IncrementalResult.Data` follows the same `Skippable<obj voption>` contract and `IncrementalResult` gained `SubPath`
* **Breaking Change** Removed `SubscriptionsDict`, `SubscriptionUnsubscriber` and `OnUnsubscribeAction` from `FSharp.Data.GraphQL.Shared.WebSockets`: the `graphql-transport-ws` middleware keeps its subscriptions in a per-connection registry owned by a single loop
* **Breaking Change** `@defer` and `@stream` now declare the arguments the incremental delivery specification requires: `if: Boolean = true` and `label: String` on both, `initialCount: Int = 0` on `@stream`. `@stream` is allowed on `FIELD` only and `@defer` on `FIELD`, `FRAGMENT_SPREAD` and `INLINE_FRAGMENT`, no longer on `FRAGMENT_DEFINITION`. `if: false`, literal or through a variable, executes the field inline; `initialCount` delivers the first items with the initial payload and streams the rest; `label` is carried by the `pending` entry announcing the field
* **Breaking Change** `GQLDeferredResponseContent.DeferredPending` gained `InitialCount`, the number of items of a streamed field delivered with the initial payload, so that the `graphql-transport-ws` translator expects the streamed items from that index
* **Breaking Change** Added `@defer` on fragment spreads and inline fragments, as the incremental delivery specification defines it: the fragment's fields are resolved together and delivered as one payload of the object containing them, announced at that object's path with the fragment's `label`; a field also selected directly on the object is executed with it, together with whatever the fragment selects under it, and left out of the fragment; a fragment spread directly anywhere in the selection is resolved with the object, whichever spread of it comes first; a fragment spread twice deferred at the same place is delivered once; a fragment whose `if` is `false` through a variable is resolved with the object; a fragment on an abstract type delivers the fields of the concrete type; an error propagating up to the fragment completes it with the errors and no data. The engine reports fragments through the new `DeferredFragmentPending`, `DeferredFragmentResult` and `DeferredFragmentCompleted` events, and plans them as the new `ResolveDeferredFragment` kind
* **Breaking Change** `BufferedStreamOptions.Interval` and `BufferedStreamOptions.PreferredBatchSize` are now `int voption`
* **Breaking Change** `ServerMessage.Error` and `ServerRawPayload.ErrorMessages` now carry `GQLProblemDetails list` instead of `NameValueLookup list`, so an `error` message's `payload` is a standard GraphQL error array as the `graphql-transport-ws` protocol requires
* **Breaking Change** A query or mutation whose non-null root field fails during execution now produces a `Direct` (execution) result with `null` data instead of a `RequestError`, which is now only ever produced for a request rejected before execution (validation, planning, variable or inline argument coercion, a middleware, or the executor itself failing); HTTP and `graphql-transport-ws` responses for such a failure now carry `data: null` as the spec requires, instead of omitting `data` entirely. This also changes the public `GQLResponse.Data`, `GQLResponseContent.Direct.Data`, `DeferredErrors.Data`, and `SubscriptionErrors.Data` signatures to use `voption`
* **Breaking Change** Validation now rejects `@defer` on an inline fragment or fragment spread at the root of a mutation, as the incremental delivery specification requires: only `@defer` and `@stream` on the mutation root fields themselves were rejected, so a mutation deferring a fragment at its root was accepted and the root fields that fragment selects were executed after the rest of the mutation and concurrently with each other. As on a root field, a directive disabled with a literal `if: false` is still accepted, which the specification does not allow
* **Breaking Change** Updated `FsToolkit.ErrorHandling` to 5.x, which merged `FsToolkit.ErrorHandling.TaskResult` into the main package: a project referencing `FsToolkit.ErrorHandling.TaskResult` must remove that reference. See the [FsToolkit.ErrorHandling 5.0.0 release notes](https://github.com/demystifyfp/FsToolkit.ErrorHandling/blob/master/RELEASE_NOTES.md#500---june-02-2025) for its other breaking changes, such as `retn` renamed to `singleton`, `returnError` renamed to `error` and `and!` removed from `result { }`
* **Breaking Change** An input object constructor parameter that is an array of options, such as `option<int>[]`, is no longer taken for an optional parameter: a nullable GraphQL field without a default value bound to it now fails the schema validation, as it always did for a list of options. Declare such a parameter as an option of the array, such as `option<option<int>[]>`
* **Breaking Change** A list definition or an input object constructor parameter of a collection type that cannot be built, such as `ReadOnlyCollection<int>` or the multidimensional array `int[,]`, is now rejected when the schema is created, with an `InvalidInputTypeException` when the `Executor` is created, instead of failing every request that has the list
* **Breaking Change** A nullable variable that the request omits and that has no default value no longer has an entry in `ExecutionContext.Variables` and `ResolveFieldContext.Variables`, as the specification says. It used to have an entry with `null`, which could not be told from a `null` that the request sends. A variable that the operation does not declare is not one that the request omits: validation rejects it inside a list or an input object literal, as it does in an argument, instead of leaving it to the coercion of the value, and in the fragments that the operation spreads as well
* **Breaking Change** An argument that the query gives `null`, written in the query or sent by a variable, now has an entry among `ResolveFieldContext.Args` that holds the `null`: `Arg` returns it, which is `None` for an option and `ValueNone` for a value option, where it failed as for an argument that was not provided, and a resolver can tell it from an argument that is not there. `TryArg` and the filter of the object list middleware find no value for it, as before. An argument that is not written, or whose variable the request omits, has an entry only when it has a default value
* **Breaking Change** A variable with a field that its input object does not define is now rejected with a coercion error, at any depth, as such a field of a literal already is. It used to be ignored, so a misspelled optional field looked as if it had been accepted. A client that sends extra fields, such as `__typename`, has to leave them out
* **Breaking Change** A variable of `Int`, `Long`, `Float`, `String` or `Boolean` no longer takes a value of another JSON type, such as `true` for a number, `1` or `true` for a `String`, or `1` for a `Boolean`: it is rejected with a coercion error, as the specification requires and as validation rejects such a literal. `ID` still takes a number
* **Breaking Change** Validation now checks `__schema`, `__type` and everything selected below them as it checks other fields, and rejects the two outside the query type. An unknown field there, such as in `{ __schema { nope } }`, used to pass validation and fail in query planning, which terminates the process in a debug build of the library, and an unknown argument there was ignored
* **Breaking Change** Validation now checks argument values and the possibility of fragment spreads at every level of a document. Only the top-level fields of an operation or a fragment were checked, so `{ parent { count(filter: {}) } }` without a required field of the filter was executed with the default value of its .NET type, and a misspelled field of the filter was ignored. Documents with such mistakes below the root, or with a literal that the type of the argument does not accept, such as `1` for a `String`, are now rejected
* **Breaking Change** Added `AcceptedLiterals` to `ScalarDef` and `ScalarDefinition`, and the optional `acceptedLiterals` parameter to `Define.Scalar` and `Define.WrappedScalar`: a scalar now declares the kinds of literals that it accepts as `InputLiteralKinds`, and validation rejects the others. A scalar that declares nothing accepts any literal, so number, boolean, list and object literals of a custom scalar, which validation rejected in top-level fields, are now left to its `coerceInput`
* **Breaking Change** Validation now rejects a variable that the operation does not define when it is inside a list or an input object literal, such as `filter: { name: $undefined }`. It was checked only as the whole value of an argument
* **Breaking Change** Validation now rejects an enum literal that is not one of the values of the enum type, which are case-sensitive. The execution used to match such a literal against the names of the .NET enum members or union cases ignoring case, so that `red` passed for `RED` and a member that the enum type does not have reached the resolver, and it passed `null` for an unknown name of a union
* **Breaking Change** Validation now checks the arguments of directives: the literal values, such as `@include(if: "x")`, which used to fail at execution, or `@skip(if: 1)`, which used to skip the field without an error, and the types of the variables against the arguments of the directive rather than those of the field. The directives of operations, fragments, inline fragments and spreads must also have their required arguments and no unknown or repeated ones
* **Breaking Change** Validation now checks the type of a variable inside a list or an input object literal against the type of its place, such as `list: [$name]`, and no longer lets a variable with a default value of `null` be used where `null` is not accepted, unless that place has a default value of its own. The latter used to fail at execution
* **Breaking Change** The introspection now publishes a non-null argument or input field with a default value as non-null, `Int!` with the `defaultValue` `5`, as the specification requires. It used to be published as `Int`, so clients took it for nullable. It is still optional, but a `null` literal for it is now rejected by validation. The arguments `includeDeprecated` of `__Type` and `if` of `@defer` and `@stream` change too
* **Breaking Change** The client provider now makes a non-null input field with a default value optional and does not send it unless it is given, whatever server published the schema. It used to be required
* **Breaking Change** Validation no longer inlines the spreads of fragments that form a cycle, so it reports the cycle but not the other errors inside those fragments' spreads. The fragment cycle rule now reports each fragment of a cycle once, including fragments whose type condition is not in the schema, and no longer reports fragments that only spread a cycle
* **Breaking Change** `SelectionInfoContext.FragmentDefinitions` was replaced by `Fragments`, the fragment definitions that validation inlines, by name. `ValidationContext` has them as `InlinableFragments`, so they are found once for a document and not by every rule that needs them
* **Breaking Change** Validation now rejects a document, before building anything else for it, when validating it would inline more than `DocumentLimitsDefaults.MaxRecursiveSelections` (25 000) selections or nest deeper than `DocumentLimitsDefaults.MaxNestingDepth` (128) levels. Selections are fields, inline fragments, fragment spreads, the directives of each of them and of each spread fragment, and the arguments of those directives, counted over all the operations and fragment definitions of the document with their fragment spreads inlined; an operation that reaches a cycle of fragments also counts all the fragments of the document. Each inline fragment, each fragment spread, and each list and object of an argument adds a nesting level, and the default value and the type of a variable are nested no deeper either
* **Breaking Change** Validation now stops once it has found more than `DocumentLimitsDefaults.MaxValidationErrors` (128) errors, and then reports the first 128 of them and a final "Too many validation errors, error limit reached. Validation aborted." error, as graphql-js does. A rule stops as well once it has found that many: a field with a thousand unknown arguments selected by two thousand fragment spreads allocated 1.9 GB for its errors
* **Breaking Change** `Parser.parse` and `Parser.tryParse` now reject a document whose braces, brackets and parentheses, outside of strings and comments, are nested deeper than `DocumentLimitsDefaults.MaxNestingDepth` (128), with a syntax error giving the line and column of the first one too deep. Deeper documents used to overflow the stack, which terminated the process
* **Breaking Change** Validation now reports a variable that a directive of an operation uses but the operation does not define, in lists and input objects as well, such as `$undefined` in `query Q @tag(value: [$undefined]) { field }`, which it accepted before
* **Breaking Change** `Parser.parse` and `Parser.tryParse` now reject a document with text after its last definition that starts no other one, such as `{ a } ???`, with a syntax error. That text and everything after it used to be dropped silently, and a document that starts with such text was read as an empty one, which an HTTP server answers with the introspection of the schema
* **Breaking Change** `FSharp.Data.GraphQL.Server.Ast.tryFindOperationByName` now returns `ValueOption` instead of `Option`, and finds an operation by a name only when it has that name, also when it is the only operation of the document
* **Breaking Change** `Parser.parse` and `Parser.tryParse` now reject an input object with two fields of the same name, such as `{ name: $name, name: "x" }`, with a syntax error. Only the last one of the fields used to be left of the object, so validation never saw the others, nor the variables in them
* **Breaking Change** A document that cannot be parsed is answered over HTTP with a GraphQL request error, `{"errors":[…]}`, like any other rejected request, instead of problem details. The status is still 400. `Parser.parseOrIResult` of `FSharp.Data.GraphQL.Server.AspNetCore` no longer takes the path of the request, which only the problem details had
* **Breaking Change** `Executor.AsyncExecute` and `Executor.CreateExecutionPlan` now give a request error for a query string that cannot be parsed instead of throwing `FormatException`. `Parser.parse` still throws it. The error has the line and the column of the mistake in `locations` and the kind `Syntax`, a new case of `ErrorKind`
* **Breaking Change** An operation whose plan needs more than `DocumentLimitsDefaults.MaxPlannedFields` (250 000) fields is now rejected with a validation error. A field of an interface or a union is planned for every object type it can be of, and a field selected under type conditions at several levels for every combination of them, so the plan of a document of a few kilobytes could take gigabytes. Every fragment that planning reads counts as one field more. Applying the variables of a request to the plan, which merges the fragments that a variable does not defer, has a limit of the same size, and an operation that exceeds it is rejected before anything is executed
* **Breaking Change** The variables of a request are now applied to the whole plan before the execution middlewares run. `ExecutionContext.ExecutionPlan` therefore holds only what the variables leave to execute: without the selections that `@skip` or `@include` excludes, with the fields of the fragments that a variable does not defer among those of their object, and with the selections of a field merged. For a field of an interface or a union it still holds the fields of every possible type. A middleware that replaces `ExecutionContext.Variables` no longer changes which selections are executed, but it can put another plan into the context. What cannot be applied, such as a condition that is null, now fails the request before anything is executed, instead of the objects that it is selected on
* **Breaking Change** Fixed the validation result cache serving the result of one document for another: it identified results by the 32-bit structural hash codes of the document and of the introspected schema, which different documents share, such as `{ f(x: 0) }` and `{ f(x: 4294967297) }`, so an invalid document could pass validation with the cached result of a valid one. `ValidationResultKey` now holds the `Document`, compared structurally, the number of errors that its validation reports, and numbers given to the instances of the `IntrospectionSchema` and of the `TypeMap` of the schema, or to the former alone where only that is known, as on a client, which makes keys equal only for the same instances and, unlike references to them, do not keep a schema alive that the application has dropped while a cache still holds the key, instead of the `DocumentId` and `SchemaId` hash codes; its hash code only buckets keys and is mixed with a secret seed chosen per process, so that clients cannot craft many documents sharing one. `ExecutionPlan.DocumentId` is unchanged
* **Breaking Change** Changed `GraphQLRequestHandler` to reject a request that carries both a `query` and an `extensions.persistedQuery` with the same `PersistedQueryNotSupported` error, as Apollo Server does with persisted queries disabled, instead of executing the query and ignoring the extension
* **Breaking Change** Added `isRepeatable` to `__Directive` in the introspection, as the specification requires: a query that asks for it used to be rejected. The public records `DirectiveDef` and `IntrospectionDirective` have a new field `IsRepeatable`, which code that builds one of them with a record expression has to set. It is `false` for every built-in directive, and a custom directive that sets it to `true` may be repeated in a location, such as `@tag(name: "a") @tag(name: "b")`, which validation rejected for any directive. `IntrospectionQuery.Definition` asks for the field as well, so the client provider no longer gets the schema by its URL from a server that neither has the field nor answers a `GET` request with its schema: use a file with the introspection of such a server
* **Breaking Change** Fixed the field selection merging rule comparing only neighbouring fields of those that share a response name, so it accepted conflicting fields with a compatible one between them, such as `... on Dog { x: nickname } ... on Cat { x: nickname } ... on Dog { x: name }`. Such documents are now rejected
* **Breaking Change** Removed the request body from the 400 problem details response that `FSharp.Data.GraphQL.Server.AspNetCore` gives to a body that is not a JSON GraphQL request: the `received` member that repeated the whole body is gone, and `detail` quotes at most 256 characters of the deserializer's reason
* **Breaking Change** Fixed `FSharp.Data.GraphQL.Server.AspNetCore` letting an exception escape when a request body cannot be read: a body that ends before its declared length, a compressed body that the request decompression middleware cannot decompress and a malformed form, such as a multipart one without a boundary, are now answered with 400, and a body over Kestrel's `MaxRequestBodySize` with 413, as problem details that quote at most 256 characters of the reason
* **Breaking Change** Fixed `FSharp.Data.GraphQL.Server.AspNetCore` letting errors of the form reader escape as unhandled exceptions: a multipart body that is cut off or does not use the boundary its `Content-Type` declares, a boundary too long for the reader and a form that declares the character set UTF-7 are now answered with 400, and a form over a size limit of `FormOptions` (body, header, key, value or value count) with 413, as problem details. A header line exceeding a remaining header budget of 100 can instead receive 400 because the form reader reports it identically to an oversized malformed delimiter line. The form buffer limit yields 413 only when the form reader installs its configured buffer; the default handler buffers the body first without that limit
* **Breaking Change** Changed `FSharp.Data.GraphQL.Server.AspNetCore` to check the fields of a form request: one without an `operations` field is now answered with a 400 that names the missing field instead of one that calls the form invalid JSON, and one whose `map` field is not a JSON object of non-empty arrays of `variables.` paths, or whose `operations` or `map` field is repeated, is now answered with 400 instead of being executed
* **Breaking Change** Stopped executing a JSON body that `FSharp.Data.GraphQL.Server.AspNetCore` receives with the `application/x-www-form-urlencoded` content type, which `curl -d` and `Invoke-RestMethod` send unless told otherwise: a form request is read from its `operations` field alone, so such a body is now answered with a 400 that tells to send a JSON body with the `application/json` content type
* **Breaking Change** Added `Extensions`, the `extensions` that a client sends with a request, to `GQLRequestContent` and `ParsedGQLQueryRequestContent`, so an overridden `GraphQLRequestHandler.ExecuteOperation` can read them. They are filled from a JSON body and from the `operations` field of a multipart request, and `GQLRequestContent` also from the payload of a `subscribe` message. Code that builds one of these records must now set the field, to `Skip` when there are none. `extensions` that are not a JSON object or `null`, which used to be ignored, are now answered with 400 over HTTP and close a WebSocket connection with `4400`, as such `variables` are
* **Breaking Change** Limited the size of the JSON of the `variables` and the `extensions` of a request: `GraphQLOptions.MaxVariablesSize` is 1 MiB (`GraphQLOptionsDefaults.MaxVariablesSize`) and `GraphQLOptions.MaxExtensionsSize` is 64 KiB (`GraphQLOptionsDefaults.MaxExtensionsSize`) by default. They are kept in memory while the operation runs, and 1 MiB of them can take almost 30 MiB there. A request over a limit is neither parsed nor executed: it is answered with 413 and problem details over HTTP, and with an `error` message for its operation over WebSocket, where the other operations of the connection go on. A server that needs larger ones raises the settings in the `configure` function of `AddGraphQL`. A `GraphQLOptions` record built directly must now set both fields, and a value that is not positive fails when the options are created
* **Breaking Change** Added the case `ClientMessage.RejectedSubscribe` for a `subscribe` message whose request is over a limit of the server, so an exhaustive match on `ClientMessage` must handle it. `ClientMessageConverter` returns it only in the WebSocket middleware: created by the code of an application, it reads requests of any size, as before
* **Breaking Change** Added `GraphQLTransportWSOptions.MaxReceiveMessageSize`, the maximum size in bytes of a message a `graphql-transport-ws` client may send, 4 MiB (`GraphQLOptionsDefaults.WebSocketMaxReceiveMessageSize`) by default. A message is buffered only up to that size: as soon as one exceeds it, the server buffers no more of it and closes the connection with `1009` (`MessageTooBig`), where it used to buffer a message of any size. A `GraphQLTransportWSOptions` record built directly instead of through `AddGraphQL` must now set the field, and a value that is not positive now fails when the application starts
* **Breaking Change** Added cross-site request forgery (CSRF) prevention to the `FSharp.Data.GraphQL.Server.AspNetCore` HTTP handler, modeled on Apollo Server's `csrfPrevention` and enabled by default: a request of the kind a browser sends to another site without a CORS preflight, one without a `Content-Type`, with several, with one that is not a valid media type, or with `application/x-www-form-urlencoded`, `multipart/form-data` or `text/plain` (parameters ignored, case-insensitive), whatever its method, since a method override middleware could change it, is rejected with `400 Bad Request` and a GraphQL error whose `extensions.code` is `BAD_REQUEST`, unless it carries a non-empty `GraphQL-Preflight`, `Apollo-Require-Preflight` or `X-Apollo-Operation-Name` header. Requests with any other `Content-Type`, such as `application/json`, and WebSocket connections are not affected. `GraphQLOptions` gained the `CsrfPrevention` field to accept other headers or, set to `ValueNone`, to turn the check off, and `GraphQLRequestHandler.CheckCsrfPrevention` runs it for handlers that override `HandleAsync`
* **Breaking Change** The introspection publishes the custom input types `File` and `ObjectListFilter` as `SCALAR` instead of `INPUT_OBJECT` with no fields, which the specification does not allow. graphql-js, on which GraphiQL, Altair and code generators are built, rejected the whole schema for it, so GraphiQL and Altair did not check queries at all. In the client type provider, a variable of the type `ObjectListFilter` is a `string` now instead of a class without properties, which could not carry a filter either
* **Breaking Change** Fixed `includeDeprecated` of `__Type.enumValues` in the introspection, which worked the other way around: `true` left the deprecated values out, while `false` and the default returned them. Deprecated enum values are now returned only with `includeDeprecated: true`, as the specification requires and as `__Type.fields` already did. The client provider asks for them, so the enum types that it generates from a server of this library now have the deprecated values too
* **Breaking Change** All optional parameters of public methods are now struct ones, `ValueOption` instead of `Option`, as those of `Define` already were: the ones of `FieldExecuteMap`, `TypeMap`, `AstError`, `StringLocation.Create`, `IntrospectionLocation.Create` and the LINQ `Apply` for an `ExecutionInfo`. Calls that omit them or give a value stay the same, but have to be compiled again. A value passed on as it is, such as `?variables = variables`, has to be a `ValueOption`, and so does every one that C# passes
* **Breaking Change** `GQLProblemDetails.Create` now has two overloads instead of eight, one with an exception and one without. Both take the optional `path`, `locations` and `extensions`, in this order and in any combination, as `ValueOption` instead of `Skippable`. An argument that follows an omitted one has to be given by name, so `Create (message, extensions)` becomes `Create (message, extensions = extensions)`, `Create (message, path, extensions)` becomes `Create (message, path, extensions = extensions)`, and `Create (message, locations)` becomes `Create (message, locations = locations)`. The same applies to the overload with an exception. A `ValueOption` is given as `?extensions = extensions`
* **Breaking Change** Removed `documentId` from the responses: the GraphQL specification allows only `data`, `errors` and `extensions` at the top level of a response, and Apollo Client 4 does not take a response with any other member for a GraphQL one. `GQLResponse` has no `DocumentId`, `GQLResponse.Direct` and `GQLResponse.RequestError` no longer take it, and `GQLResponse.Stream` is a property. On the server `GQLExecutionResult` still has it, as `Skippable<int>` instead of `int`, and so does the error of `Executor.CreateExecutionPlan`: it is skipped when the query string cannot be parsed, as there is no document then. A middleware that creates a `GQLExecutionResult` passes `Include ctx.ExecutionPlan.DocumentId`. `ExecutionPlan.DocumentId` is unchanged
* **Breaking Change** Changed Relay `Cursor.toOffset` to accept only a non-negative offset written in ASCII decimal digits, parsed with the invariant culture, instead of also accepting a sign and surrounding whitespace parsed with the current culture, so a cursor that `Cursor.ofOffset` wrote for a negative offset is no longer read back; `Cursor.ofOffset` now formats the offset with the invariant culture
* **Breaking Change** Fixed the middlewares of one `Executor` changing the other executors of the same schema: every executor now has types of its own. Before, all of them shared the types and the introspection of the schema, so an executor without `ObjectListFilterMiddleware` accepted the argument `filter` and ignored it once another executor had that middleware, and an executor that got the middleware after the schema had served a request rejected `filter`. The types that a middleware adds or overwrites are no longer found in `TypeMap` and `Introspected` of the schema that the executor was given, but in those of `ctx.Schema` in a resolver. An executor takes everything from a custom implementation of `ISchema` once, when it is created, and fails to be created if the introspection fails. What the middlewares change in its types is carried over to the introspection that it returns, while the types, fields and root types that it hides stay hidden and its own descriptions stay. It finds a type by its name, and the types that an interface or a union can be of, in the type map, without calling `TryFindType` and `GetPossibleTypes` of that schema, and `ctx.Schema` is no longer the object that it was given
* **Breaking Change** An error caused by an unexpected exception, such as an `InvalidOperationException` thrown by a field resolver, now reaches HTTP clients, and `graphql-transport-ws` clients in every `next` and `error` message, the incremental payloads of `@defer` and `@stream` included, with the generic message `Unexpected error` instead of the exception's message; it keeps its `path`, its `locations` and its `kind` extension and loses any other extension. Its exception is logged instead: the exceptions of the errors in one response or message, or in one event of a deferred result or a subscription, are logged once at the error level, with their number, their first paths and the first exception, so that a client cannot multiply the entries of the log, and each one at the debug level. An error is unexpected when its exception is neither a `GraphQLException` nor an `IGQLError` (such as `GQLMessageException`), nor an `AggregateException` of only such exceptions; an error without an exception is never masked, an error of an `IGQLError` exception now gets the message the exception declares for clients instead of the message of the exception, and an error of such an `AggregateException` gets the messages of the exceptions in it without the text of the aggregate itself. The new `GraphQLOptions.MaskUnexpectedErrors` (`true` by default) turns the masking off for development, including the generic message of a failed subscription source, while the exceptions are still logged in that way and the messages that exceptions declare for clients still apply, so a `GraphQLOptions` value built with record syntax must now set it
* **Breaking Change** Replaced `UseWebSocketsForGraphQL` with `MapGraphQLWebSockets`, which maps GraphQL over WebSocket as an endpoint. The removed middleware runs queries and mutations as well as subscriptions but cannot require authorization, so an application that protected only its HTTP endpoint left all of them open to anonymous clients. The endpoint takes `RequireAuthorization`, `RequireRateLimiting` and other endpoint metadata, and a fallback of the application no longer takes its requests. Call `endpoints.MapGraphQLWebSockets<Root>()` where the application maps its endpoints, with `.RequireAuthorization ()` unless anyone may use the whole schema. The endpoint does not need `UseWebSockets` and takes the `WebSocketOptions` of the services of the application, such as `AllowedOrigins`, without which any site can connect in the name of a user that cookies sign in
* **Breaking Change** Added `GraphQLTransportWSOptions.ConnectionInitHandler`, which decides by the payload of `connection_init` whether a `graphql-transport-ws` client may run operations. Browsers cannot send an `Authorization` header with the handshake, so their clients send a token in that payload, which the server used to ignore: it accepted every client that got through the handshake. The handler can set `HttpContext.User`, which `RootFactory` then sees, and answer with a payload of `connection_ack`, or reject the client, which closes the connection with `4403` (`CustomWebSocketStatus.Forbidden`). There is no handler by default, and then clients are accepted as before. A `GraphQLTransportWSOptions` record built directly must now set the field, and the case `ServerMessage.ConnectionAck` has the payload as its field
* **Breaking Change** Added `GraphQLTransportWSOptions.CloseOnAuthenticationExpiration`, which closes a `graphql-transport-ws` connection with `4403` once the authentication of its handshake has expired, such as the cookie or the JWT of the user. A connection used to last as long as its client kept it, so the subscriptions of a user went on after that. The option is `false` by default, as in SignalR, and then connections last as before. A `ConnectionInitHandler` gives the time for the credentials that it has checked itself with `ConnectionInitResult.AcceptedUntil`. A `GraphQLTransportWSOptions` record built directly must now set the field
* **Breaking Change** Limited how many operations of a `graphql-transport-ws` connection run at once: `GraphQLTransportWSOptions.MaxActiveOperations` is 100 (`GraphQLOptionsDefaults.WebSocketMaxActiveOperations`) by default. One client could start any number of subscriptions, each of which takes memory and work for every event. An operation over the limit is not executed and gets an `error` message, while the others and the connection go on. An application whose clients run more subscriptions over one connection raises the setting in the `configure` function of `AddGraphQL`. A `GraphQLTransportWSOptions` record built directly must now set the field, and a value that is not positive fails when the application starts
* **Breaking Change** Added `GraphQLTransportWSOptions.IdleTimeout`, after which a `graphql-transport-ws` connection is closed with `1000` when its client has sent no message and none of its operations has run. There is no timeout by default, so such connections stay open as before. A `GraphQLTransportWSOptions` record built directly must now set the field
* **Breaking Change** Added `GraphQLTransportWSOptions.OperationRateLimiter`, a `PartitionedRateLimiter<HttpContext>` of the application that every operation of a `graphql-transport-ws` connection takes a permit from. The rate limiting of ASP.NET Core counts a connection as one request, so a client could start operations over it as fast as it liked. An operation without a permit is not executed and gets an `error` message, while the connection goes on. There is no limiter by default. A `GraphQLTransportWSOptions` record built directly must now set the field
* Fixed the root fields of a mutation, or of any operation planned with `ExecutionStrategy.Sequential`, not being executed serially: the resolvers of all root fields were called up front and only their results were awaited in order, so a synchronous resolver of a later field, or a task started by its resolver, ran before an earlier field and its nested fields had completed. A root field is now started only once the previous one has completed, apart from the parts of it deferred with `@defer` or streamed with `@stream`, which are delivered later. Added `AsyncVal.collectSequentialWith`, which maps each item to an `AsyncVal` only once the previous one has completed
* Fixed a resolver that throws before it returns its value, such as an `AsyncField` resolver throwing instead of returning its `Async`, failing the whole operation with a request error when its field is a root field, discarding the results of the mutation fields already executed, and failing its parent field instead of itself when nested. The exception is now an error of its own field
* Added case-insensitive string comparison support to `ObjectListFilter`, including comparer-aware filter cases and GraphQL filter suffix handling
* Improved Relay XML documentation comments
* Changed query planning to throw `MalformedGQLQueryException` for invalid queries, `NotSupportedException` for unsupported type definition implementations and `InvalidOperationException` for internal planning errors instead of `System.Exception`, with messages naming the affected field, type and execution kind
* Added `Define.TaskSeqField` for list fields resolved from `IAsyncEnumerable<'T>`, such as `taskSeq { }` or Azure SDK `AsyncPageable<T>`. Without directives the sequence is enumerated into a list, `@defer` delivers the whole list, and `@stream` delivers every item as soon as it is produced and its fields are resolved
* Added cancellation of a streamed `Define.TaskSeqField` enumeration when the client unsubscribes, and delivery of a failure raised acquiring the sequence's enumerator, while enumerating, or disposing it, as a deferred error for the field, after every item already pulled has been resolved and delivered, so a slower item can never be overtaken by the error that follows it; an item resolution that throws stops the enumeration and is delivered the same way, while an item whose own fields fail is delivered as that item's deferred errors and streaming continues, exactly as for `@stream` on an ordinary list; a concurrency slot is never leaked even if delivering an item's result fails
* Added `maxConcurrency` to `Define.TaskSeqField`, bounding how many items of a streamed sequence are pulled and resolved at the same time; defaults to `Environment.ProcessorCount`
* Added `StreamBatching` to group streamed items of a `Define.TaskSeqField` into batches of a fixed size or of a size computed from the sequence, such as a page size kept with a paged SDK sequence. The `preferredBatchSize` argument of `@stream` takes precedence, and the batching function itself is evaluated lazily, only for a `@stream` query that does not supply its own `preferredBatchSize`
* Added `Microsoft.Bcl.AsyncInterfaces` dependency of `FSharp.Data.GraphQL.Shared` for `netstandard2.0`
* Added `Human.friendsStream` field to the Star Wars sample to demonstrate `@stream`
* Added the validation rules of incremental delivery: `@stream` only on list fields, no `@defer` or `@stream` in a subscription operation or on a mutation root field unless disabled with `if: false`, and labels must be string literals unique within each operation, counting the fragments it spreads
* Added `GraphQLTransportWS.SubProtocol`, the `graphql-transport-ws` sub-protocol name
* Fixed `graphql-transport-ws` delivery of `@defer` and `@stream` results, which are now sent as soon as they are produced instead of after a fixed 5 second delay, followed by a final payload with `hasNext: false`
* Changed `graphql-transport-ws` incremental delivery of `@defer` and `@stream` results to the `pending`/`incremental`/`completed`/`hasNext` wire format used by graphql-js 17 and Apollo Client's `GraphQL17Alpha9Handler`, superseding the previous `data`/`path`/`hasNext` shape. Every deferred or streamed field is announced once, in a `pending` entry, and identified afterwards by a short id instead of its path. A deferred field is announced in the same payload as its own value, while a streamed field is announced as soon as the payload exposing its containing data is sent. A `@stream` field's items are always delivered to the client in list order, buffering an item that arrives out of turn until the item before it fills the gap, and a batch of items (grouped by `preferredBatchSize` or `StreamBatching`) is delivered as the `items` of a single `incremental` entry addressed by that id, rather than one payload per item
* Added a completion signal to the engine's deferred/streamed event stream (`DeferredCompleted`), fired once after a `@defer` field's own payload and once after all of a `@stream` field's items, whether they succeeded or the source failed; used to build the `completed` entries of the new wire format
* Changed `graphql-transport-ws` delivery of a deferred field to the addressing the specification and graphql-js/Apollo clients expect: the `pending` entry names the object containing the field and the `incremental` entry carries an object map of that one field; a field whose announcement the client never received, because the payload that should have exposed it resolved to `null` there, is no longer completed
* Changed the `graphql-transport-ws` middleware to single-owner loops communicating through `System.Threading.Channels`: one reader of the socket, one control loop owning the subscription registry, one sender owning every write and the close of the socket, and one worker per subscription. No lock, no thread blocked on a send, a graceful close on application shutdown; the events of a subscription now wait in memory while its client reads slowly, instead of blocking the subscription's source
* Changed the execution engine to work without locks: the announcements of nested deferred and streamed fields are carried as data instead of being captured under a lock at subscription time, and a streamed `Define.TaskSeqField` delivers its results through a single-reader channel, with `SemaphoreSlim` only bounding `maxConcurrency`
* Changed `graphql-transport-ws` result payloads to omit `errors` when there are none, as the GraphQL response format requires, instead of sending an empty array
* Fixed `graphql-transport-ws` failure on deferred and streamed results that are not objects, such as streamed list items and scalars
* Fixed `graphql-transport-ws` dropping errors of the initial payload of a deferred result together with all its deferred results
* Fixed `graphql-transport-ws` discarding the partial `data` of a subscription result that also had field errors, sending `null` instead
* Fixed `graphql-transport-ws` discarding the field errors of a `Direct` (non-subscription) result, sending an empty error list instead
* Fixed `graphql-transport-ws` stranding a subscription id forever when its deferred result completed synchronously, before it was registered
* Fixed `graphql-transport-ws` leaving a subscription id occupied when subscribing to its result failed synchronously
* Fixed `graphql-transport-ws` never sending `complete` after the `next` of a query or mutation result, as the protocol requires
* Fixed `graphql-transport-ws` sending a request error (rejected before execution: validation, planning, variable coercion, a middleware, or the executor itself failing) as a `next` result followed by `complete`, instead of the terminal `error` message the protocol requires for it; a query or mutation whose non-null root field fails during execution still gets `next` + `complete`, since it is a result, not a request error
* Fixed `graphql-transport-ws` throwing while serializing an `error` message or a `pong` carrying a payload, since neither was written under the `payload` property name `Utf8JsonWriter` requires
* Fixed validation of an inline fragment without a type condition (`... { … }`), which used to fail with an exception instead of applying to the parent type
* Fixed the GraphQL client provider building `Operation<...>` again for every file that uses the same operation, which added another operation type of the same name to `Operations` each time
* Changed the checks for options, value options, skippable values and F# lists in input coercion, execution and the `ObjectListFilter` middleware to compare types instead of the culture-sensitive prefixes of their full names: a check takes about a nanosecond instead of hundreds
* Fixed `Helpers.unwrap` and `Helpers.objectOptionCast` throwing `NullReferenceException` for an array of options, which they took for an option
* Added support of more collection types for GraphQL input lists: an argument or an input object field gets the collection type of its list definition, and an input object constructor parameter of another collection type gets the items copied into it. Supported are arrays, F# lists and sets, `ResizeArray`, `HashSet`, the immutable collections and their interfaces, interfaces such as `IReadOnlyList<T>`, `IList<T>`, `ISet<T>` and `IDictionary<TKey, TValue>`, and any other type that has one of these: a `CollectionBuilderAttribute` whose builder type has a public static `CreateRange` method that takes an `IEnumerable<T>` and returns the collection, a public constructor that takes an `IEnumerable<T>`, or a public parameterless constructor and a public instance `Add` method that is not generic, takes an item (or the key and the value of a dictionary entry) and returns `void` or `bool`. A dictionary is built from a list of `KeyValuePair<TKey, TValue>` items, and a list with a repeated key is rejected with a coercion error that has the path to the list, except that the immutable dictionaries accept an entry repeated with the same value
* Fixed an input object field omitted from a literal input object getting no value instead of the default value of the field, which it got only when the input object was given through a variable
* Fixed a list argument given through a variable getting the F# list the variable was coerced to instead of the collection type of its definition, such as an array, including the lists nested in it, and failing with a cast error when the items of the definition are value options, such as `ListOf (StructNullable IntType)`: the options that a variable wraps the items of a nullable list into are converted into the value options of the definition. Likewise, the items of a list field of an input object given through a variable, such as `list<voption<int>>`, `voption<int>[]`, `ResizeArray<voption<int>>`, `ImmutableArray<voption<int>>`, a nested list or a skippable list, are wrapped into the option or the value option of the definition of the field instead of always into an option
* Fixed a variable nested in a literal, such as `{ items: $items }`, failing with a cast error of .NET types when the .NET type that it is coerced to is not the one of the place that it is used in, such as an array or a list of options. A null variable for a non-null field of a literal input object is rejected instead of reaching the constructor of the input object
* Fixed the validation rule of the variables that are used but not defined not following fragment spreads: a variable that a named fragment uses in an argument or in a directive, including the directives of the fragment spread and of the fragment definition, was not looked for, and is now rejected unless every operation that spreads the fragment, directly or through other fragments, defines it. The path of such an error leads through the place that spreads the fragment, and an error about a directive of a spread or of a fragment definition names that spread or that fragment. An error about an argument of a field, which had no path, now has the path of that field, as an error about a directive does. A fragment is looked into once for each operation, so fragments that spread one another in a cycle end the rule instead of looping
* Fixed JSON `null` for a non-null input object, whether it is the value of a variable, an item of a list or a field of another input object, which a JSON object may also leave out, reaching the resolver or the constructor as a .NET `null`: it is rejected with a coercion error, as it is for any other non-null type
* Fixed the errors of the values of input objects having the path of another place: an input object type that is used in several places of a schema reported the one that it was compiled for last, and a default value of a variable made the later requests report that variable as the source of their errors. An error now has the path from the argument or the variable to the value, including the indexes of list items, and names the input object and the field that it is about
* Fixed the object list middleware failing with a `NullReferenceException` for a `filter` variable that is `null` or that the request omits: it gives no filter, as a `null` written in the query does
* Fixed `Apply` called without `variables` for an argument that refers to a variable not telling what is missing: it throws an `ArgumentException` that says that the variables of the request are required
* Fixed `Apply` throwing a `NullReferenceException` for a list field whose resolver returns the query itself, so that the .NET type of the field is `IQueryable<T>`: a resolver no longer has to turn the result of `Apply` into a list
* Fixed the default value of an argument or of an input object field taking the place of an explicit `null`, the one in the query as well as the one of a variable: the default value is used only when there is no value, that is, the argument or the field is not written or its variable is omitted, so a client can turn a default off with `null`
* Fixed a `null` that a variable sends for a non-null argument or for a non-null field of a literal input object that has a default value being replaced with the default value or reaching the resolver or the constructor of the input object: it is rejected with a coercion error, as for any other non-null type, also for a custom scalar whose values are options themselves. An omitted variable still gives the default value, also to a nullable field of a literal input object, which got `null` instead
* Fixed the built-in LINQ applicators, such as the one of `take`, failing for a `null` argument, written in the query or sent by a variable, or for a variable that the request omits: they leave the query as it is, while an applicator passed to `Apply` gets the `null`
* Changed the conversion of input values into the options of their definitions and out of options to choose a conversion once for two types, instead of calling the members of the option types through reflection for every value. A conversion is at least ten times faster, and a literal list of a thousand nullable numbers takes 98 KB instead of 415 KB to execute
* Fixed a value of a custom scalar that is an option itself, such as one of a `Define.Scalar<obj>`, not reaching the resolver as the scalar gives it in a nullable position. As an item of a list literal or as a single value taken for a list it was rejected, failed with an `InvalidCastException`, lost its option or had a value option turned into an option. As a field of an input object it lost its option, and a scalar of `option<int>` failed the request there
* Fixed the same for the positions that have no option of the definition. An item of a list literal that cannot be null, or a single value taken for such a list, lost the option of the scalar, unlike an item of a variable list, as did a field of an input object that cannot be null, a skippable field and a nullable field with a default whose parameter is not an option. A field that cannot be null with a parameter that is an option of objects failed the request with an `ArgumentException`, or lost the option there for a scalar of `option<int>`
* Fixed a single value that is taken for a list of non-null items getting into the list as a `null` when its scalar coerces it to `null`: it is rejected with a coercion error, as the same item of a list literal is
* Removed the internal `Observable.withCompletionMarker`
* Fixed validation comparing a variable in an argument of a directive of a field with the argument of the field instead of that of the directive, which rejected valid documents and accepted a variable of a wrong type
* Added `Validation.Ast.validateDocumentAgainstSchema` and `SchemaInfo.FromSchema`, which check the literals against the ones that the scalars declare. `Validation.Ast.validateDocument` knows only the introspection of a schema, so it accepts any literal of a custom scalar
* Fixed a single value for a list, such as `tags: "a"` for `[String]`, which the input coercion of lists takes for a list of one item: validation rejected it, execution failed to put it into a list of nullable items, and the whole list became `null` if the item type coerced the value to `null`
* Fixed validation never ending for a variable whose default value refers to the variable itself, such as `query q($flag: Boolean = $flag)`. A default value that refers to a variable is now rejected
* Fixed validation rejecting an input object literal without a non-null field that has a default value when the schema is known by its introspection, as in the client provider
* Fixed validation throwing `InvalidOperationException` instead of reporting an undefined variable in a directive of an inline fragment at the root of an anonymous operation
* Fixed a type that only an argument of a directive uses: the schema failed to be created with a `KeyNotFoundException` unless the type was listed in `SchemaConfig.Types`, and even then neither the type nor the argument was compiled
* Fixed input objects that are used only in nested lists, such as `[[Filter]]`: a debug build failed to create the schema, and a release build failed a query with a variable of such a list with a `NullReferenceException` unless a literal of that input object had been coerced before
* Fixed the errors of an input object validator for variables: an item of a list had no path and named the type of the list as the object type, and a variable could carry the path of an unrelated field or the name of a variable of an earlier request
* Fixed an explicit `0`, `0.0`, `false` or empty `Guid` in a field defined with `Define.SkippableInput` reaching the resolver as `Skip`, as if the request had not sent the field. A field that the request has now gets `Include` of its value whatever the value is, and an explicit `null` of an option or a value option gets `Include None` or `Include ValueNone`; only a missing field and an explicit `null` of any other type still give `Skip`
* Fixed an argument of a field below the root that cannot be coerced, such as a `null` that a variable sends for a mandatory argument or an input object that its validator rejects, failing the whole object of the field instead of the field: a nullable field was not `null` by itself, `data` was `null` when nothing above could be, and the error had no `path`. It is now an error of the field, as an error of its resolver is
* Fixed an `Int` literal outside of the 32-bit range overflowing into another number, such as `2147483648` reaching the resolver as `-2147483648`: validation rejects it, as the specification requires, before any resolver runs
* Fixed a stack overflow that crashed the whole server when a document contained a subscription operation spreading a fragment that spreads itself, even when that operation was not the one executed and the schema had no subscription type
* Fixed a stack overflow that crashed the whole server when the subscription single root field rule followed a ring of fragments that each nest the spread of the next one deeply, such as 99 fragments that wrap it in 120 inline fragments: it now walks the selections with a stack instead of by recursion
* Fixed validation time growing factorially with fragments that spread each other in a cycle
* Fixed the subscription single root field rule ignoring the fields selected before a fragment spread, counting a fragment spread twice when it is spread twice and counting a root field selected more than once under one response name, as in `subscription { ping ping }`, as several root fields
* Fixed the planning of an object dropping the selections of a field that is selected again under the same response name, as in `{ people { firstName } people { age } }`, which returned only `firstName`. The selections of all of them are merged, which matters for a subscription whose root field validation counts once however many times it is selected
* Fixed `subscription { __typename }`, which passed validation and threw `InvalidCastException`, and `subscription { __typename __typename }`: validation rejects an introspection field at the root of a subscription
* Fixed validation accepting fields that conflict under a field selected three times or more, such as the two `x` of `{ a { x: name } a { id } a { x: age } }`, which planning then failed to merge
* Fixed the field selection merging rule taking exponential time on nested fields that share a response name. It now checks the fields that share a response name as one group instead of pair by pair, so it reports each conflict once, and it stops after the number of errors validation reports
* Fixed the field selection merging rule rejecting two fields whose arguments are the same but written in another order, such as `add(x: 1, y: 2)` and `add(y: 2, x: 1)`
* Fixed the field selection merging rule rejecting one response name for fields of different object types that return different object, interface or union types: only what is selected from them has to have the same shape
* Fixed a request failing with an exception when planning cannot merge the fields of one response name, as in `{ people { x: name x: friends { name } } }`, which validation lets through under a field selected once: the request is rejected with an error
* Fixed a subscription whose root field `@skip` or `@include` excludes failing with an error about an empty array: it now says that the operation must select exactly one root field
* Fixed validation time growing exponentially with fragments that spread other fragments several times: a document of 20 such fragments and 821 characters took 31 seconds to validate
* Fixed the document limits not counting the directives of a fragment that has the name of an earlier one, which let an oversized document reach validation, and measuring lists that share the rest of their items, which only code can build, taking time proportional to the items of every list
* The limit on the number of errors that validation reports before it stops is the optional `maxValidationErrors` argument of the `Executor` constructor, of type `voption<int>`: it is `DocumentLimitsDefaults.MaxValidationErrors` (128) when omitted, and must be positive, or the constructor throws `ArgumentOutOfRangeException`. A server that wants a client to see more of the errors of a document, or fewer, passes another number. The results that a validation cache holds are kept per limit, so executors with different limits can share one cache
* Fixed validation error accumulation, which was quadratic in the number of errors
* Added `AstError.Create`, which creates a validation error
* Fixed validation checking a field of a fragment again for every spread that selects it, and comparing the same two fields again on every path of spreads that leads to them, which grew exponentially with the nesting of the spreads
* Fixed validation running forever, keeping a processor core busy, for a variable whose default value refers to a variable, such as `query($a: Int = $a) { field(arg: [$a]) }`. A default value is a constant, so a variable in one is now reported along with the definition of the variable, whether a field argument uses the variable or not, as in `query($a: Boolean = $a) { hello @include(if: $a) }`, which failed in execution
* Fixed the input value rule checking the argument values of a fragment again for every operation that spreads it, searching the variable definitions for every use of a variable, and reporting every invalid value of every such operation: a 380 KB document took more than a minute to validate. A value is now checked once, each operation looks in it only for the variables to which it gives a wrong default value, and the rule stops after the number of errors validation reports. A value that can not be coerced is walked once for all the operations that report it, and each of them reads what is wrong with it again with its own path
* Fixed a stack overflow that crashed the whole server when the unused variable rule followed a ring of fragments that each nest the spread of the next one deeply, such as 99 fragments that wrap it in 120 inline fragments: it now walks the selections with a stack instead of by recursion
* Fixed the unused variable rule searching the document once for every variable, and walking the values of a fragment again for every operation that spreads it
* Fixed the unused variable rule following the same fragments again for every operation that spreads them: a document of 16 MB with 100 operations that spread the same 101 fragments, which use the 10 000 variables of each operation, took 2.5 seconds to check, and now takes 0.65 seconds. The variables that the fragments of a list of spreads use are collected once and remembered for the operations that spread the same list
* Fixed the unused variable rule reporting a variable that is used only in a directive of its operation, such as `$role` in `query($role: String) @auth(role: $role) { field }`
* Fixed validation time growing quadratically with the number of operations
* Fixed the fragment type condition rule listing the possible types of an interface or a union again for every fragment on one of them: 12 000 fragments on an interface with a thousand object types allocated 6.4 GB. They are listed once for each type and compared once for each pair of types
* Fixed the operation name uniqueness rule counting a fragment with the same name as an operation
* Fixed the variable uniqueness rule accepting several variables of one name with different types or default values, such as `query($a: Int, $a: String)`
* Fixed parsing time growing exponentially with the nesting of list types in variable definitions: a 100-deep `[[…Int…]]` never finished parsing
* Fixed `Parser.tryParse` throwing `OverflowException`, and so an HTTP server answering with an unhandled exception, for an integer out of the range of 64-bit integers, which is now rejected by the parser, as is a float out of the range of 64-bit floating-point numbers, such as `1e400`, which was read as infinity. These are limits of the parser, whose syntax tree holds 64-bit numbers, rather than of the GraphQL grammar
* Fixed parsing a float between -1 and 0 as a positive one, such as `-0.5` as `0.5`, and rejecting a float with both a fraction and an exponent, such as `1.5e7`
* Fixed the parser taking the Unicode line (U+2028) and paragraph (U+2029) separators for ends of a line, which only a line feed and a carriage return are in GraphQL: a comment ended at such a character, so a field commented out after it was executed, and a string with one was rejected. Outside of comments and strings, where they were skipped as spaces, they are a syntax error now
* Added block strings, such as `"""Hello, "World"!"""`, to the parser: the indentation that their lines have in common and the blank lines around the text are removed, and `\"""` is the only escape in them
* Added the escapes of code points in braces, such as `\u{1F600}`, to the parser. An escape of only one half of a surrogate pair, such as `"\uD83D"`, is now a syntax error, as the specification requires, while the escapes of both halves, `"\uD83D\uDE00"`, still give one character
* Fixed a request with an `operationName` that no operation of the document has running the only operation of the document, or getting the introspection of the schema over HTTP when the document has several operations, as a request that names none of them did. Such a request is rejected with an error, as the specification requires. An empty name is taken for no name
* Fixed `graphql-transport-ws` ignoring the `operationName` of a `subscribe` message, so that a client could not run one of several operations of a document
* Fixed a request over HTTP for one of several operations failing when the operation selects only introspection fields, such as `A` of `query A { __typename } query B { hero { name } }`
* Fixed an introspection query over HTTP losing its variables, so that `query ($name: String!) { __type(name: $name) { kind } }` was rejected for a missing variable
* Fixed query planning time growing exponentially with the nesting of fields under an interface or a union, with the number of its possible types as the base. The selection set of a field is now planned once for each type it can return, instead of once for each possible type of every abstract field above it, and the plans of a field selected more than once are merged once, however many possible types share them. The same goes for the merge of what the variables of a request leave of the plan, such as fragments that select the same nested fields and whose `@defer` a variable disables
* Fixed query planning time growing quadratically with the number of fields, fragment spreads and deferred fragments of a selection set, and with the number of selections of a field selected many times with different selections
* Fixed execution time growing quadratically with the number of fields of an object
* Fixed execution time growing with the number of objects of a list times the size of the deferred fragments a variable disables on them: the fields of the fragments were merged into the selection again for every object, and are now merged once per request
* Fixed a field without selections missing from the response when a selection of it that `@skip` or `@include` excludes comes before another one, such as `{ hello @skip(if: true) hello }`
* Fixed the fields of a deferred fragment that `@skip` or `@include` excludes being executed when a variable disables its `@defer`
* Fixed `@skip` and `@include` having no effect below the root of an operation: in `{ user { name email @skip(if: true) } }` the e-mail was resolved and returned all the same. They now exclude fields and fragments at every level
* Fixed the `null` that a request passes for a variable with a default value in `@skip` or `@include` failing with `Object reference not set to an instance of an object`: the error now names the directive and the variable. `@skip` is looked at first, whichever of the two is written first, so a selection that `@skip` excludes does not fail on the variable of its `@include`
* Fixed `graphql-transport-ws` answering a document that cannot be parsed with `Unexpected error during subscription` instead of the message of the parser
* Fixed a field selected more than once losing what its later selections select, so that `{ user { name } user { email } }` returned no e-mail, and `{ user @skip(if: true) { name } user { name } }` returned nothing. The selections are now merged on objects as well, where only those made through fragments were. The field is included when any of its selections is, and takes the place of the first of them that is, which decides when a root field of a mutation is executed. It is deferred or streamed only when all of them are, with the same arguments, where two deferred selections used to fail with an exception
* Fixed a fragment inside a fragment on an object type of an interface or a union selecting its fields for every possible type: `{ pets { ... on Dog { ... { name } } } }` returned the names of cats as well
* Fixed a fragment spread several times under different `@skip` or `@include` conditions being selected under the first condition only, and a fragment spread under several types of an interface or a union, as in `{ pets { ... on Dog { ...Names } ... on Cat { ...Names } } }`, being selected for the first of them only
* Fixed a deferred fragment that an object holds several times, as when two selections of a field spread it, being executed and delivered once for each of them. A field that a deferred fragment delivers is not delivered again by the deferred fragments nested in it either
* Changed `Executor` to identify the schema of a cached validation result by the instances that `ISchema.Introspected` and `ISchema.TypeMap` return instead of by the structural hash code of the whole introspected schema, which it computed on every request. `Executor` now reads both once, when it is created, as it compiles the schema only once: a custom implementation of `ISchema` that changes needs a new `Executor`. Before, a document was validated against the changed schema and executed with the fields and arguments of the old one
* Fixed `MemoryValidationResultCache` validating a document once per concurrent request for it while it was not cached yet; concurrent requests now share a single validation, whether its result ends up cached or not
* Fixed the sliding expiration of `MemoryValidationResultCache` and of the client provider's design-time caches, which expired an entry 30 seconds after it was added however often it was used, because a cache hit did not refresh its last use. The provided types are now kept for 5 minutes after their last use, so a provider in use keeps its schema and picks up a changed introspection file or server only once it has gone unused for 5 minutes. A type whose introspection could not be loaded is not kept, so another project that uses it, or the same one loaded again, tries to load it anew
* Fixed every `MemoryValidationResultCache`, including the one an `Executor` creates when given none, starting a timer that was never stopped and kept the cache and all its entries alive until the process exited; expired entries are now removed while the cache is used
* Changed `MemoryValidationResultCache` and the client provider's design-time cache of provided types to hold their entries in a `MemoryCache` of `Microsoft.Extensions.Caching.Memory`, which `FSharp.Data.GraphQL.Shared` now depends on, instead of in a cache of the library's own. The new constructors `MemoryValidationResultCache (cache)` and `MemoryValidationResultCache (cache, slidingExpiration)` take the `IMemoryCache` to use, so that an application can pass one it configures itself, such as a keyed service; it should hold validation results only and have a `SizeLimit` in bytes, which the constructor `MemoryValidationResultCache (cache, slidingExpiration, sizeLimit)` takes so that too large documents are not offered to the cache
* Added a size limit to `MemoryValidationResultCache`, which now holds the documents of its keys: every entry declares the estimated memory of its document, as `ValidationResultKey.DocumentSize` counts it (a fixed amount per node, and two bytes per character of names and strings), and of the errors found in it, in bytes, as its size. A cache created without an `IMemoryCache` limits the total to `MemoryValidationResultCache.DefaultSizeLimit` (16 MiB) or to the `sizeLimit` of the new constructor `MemoryValidationResultCache (slidingExpiration, sizeLimit)`. An entry that does not fit is not cached, but makes the cache evict the least recently used entries in the background. An entry larger than `MemoryValidationResultCache.MaximumEntryShare` of the limit, a quarter, is never cached, so that a few large documents cannot push out all the others, and its document is validated on every request. A result with an error that holds more than validation reports in it, an exception, locations, extensions other than its kind or values other than names and indexes in its path, which only another producer can return, is returned but not cached, as the memory of those is not estimated
* Fixed `GraphQLRequestHandler` answering an Apollo automatic persisted query request that carries only the hash in `extensions.persistedQuery` with the introspection result (`GET`) or a 400 "Invalid JSON body" problem (`POST`): such a request, in a JSON body, a multipart `operations` field or the `extensions` query string parameter of a `GET` request, is now answered as Apollo Server answers it with persisted queries disabled, with HTTP 200, `Cache-Control: private, no-cache, must-revalidate` and a body holding only a single `PersistedQueryNotSupported` error whose `extensions.code` is `PERSISTED_QUERY_NOT_SUPPORTED`, so that Apollo Client's persisted query link falls back to sending the full query; Apollo Client 4 would not fall back from a body with any other top-level member, such as `documentId`. `graphql-transport-ws` `subscribe` payloads, which must carry the query, are not checked
* Fixed `FSharp.Data.GraphQL.Server.AspNetCore` answering a POST request with the introspected schema instead of executing it when other middleware had enabled the buffering of its body without reading it, or had read its form, as antiforgery middleware does, since the handler took the body for empty, and answering it with 400 when other middleware had read the buffered body without rewinding it
* Fixed the `graphql-transport-ws` middleware queueing received client messages without limit while it was busy handling an earlier one, such as executing a query: at most 16 received messages now wait to be handled, as their bytes, deserialized only when handled, and while that many wait, the server stops reading from the socket, so TCP flow control slows the client down. The server also stops reading after a message over the size limit, since it closes the connection on it
* Fixed a `graphql-transport-ws` client that does not read what the server sends making the server hold every message for it, such as the pong of every ping it keeps sending. While about 1 MiB of messages waits for a client, the server starts no operation and sends no event for it, so a client that reads slowly still gets everything, however large a result is. A subscription ends with an `error` message once more than 65 536 of its events wait to be sent. A client that never reads on keeps its connection until it leaves or the application stops, unless the application sets `WebSocketOptions.KeepAliveTimeout`. While the server does not read from the socket, so that it cannot see the client leave, since 16 messages of the client wait or one of them was over the size limit, a client that takes nothing of what waits for it for 2 minutes is disconnected. A message over 64 KiB is sent as the fragments of one WebSocket message, each of which the client takes within that time, so that a client that reads one large result slowly is not taken for one that does not read
* Fixed `graphql-transport-ws` connections that did not end: once a connection ends, such as when the application stops, a client that does not read has 5 seconds to read what is left for it before the connection is aborted, and a connection whose client has not sent `connection_init` yet is closed with `1000` when the application stops
* Fixed `graphql-transport-ws` dropping a connection without a close code when the close reason does not fit into a close frame, such as one naming a long subscription id: the reason is now cut
* Fixed `graphql-transport-ws` sometimes closing a connection with `4409` when the client uses a subscription id again right after the `complete` of that subscription
* Changed the GraphQL client provider to send `GraphQL-Preflight: 1` with the HTTP requests a server's CSRF prevention would otherwise reject, introspection `GET` requests and multipart file uploads, unless the caller sets that header itself, for the request or as a default header of its `HttpClient`, or turns it off with the new `GraphQLClientConnection.SendPreflightHeader`, as a client hosted in a browser needs when the CORS policy of the server allows another header only; JSON requests, which a browser preflights anyway, are sent without it. The names of such headers are the literals of the new `CsrfPreventionHeaders` module of `FSharp.Data.GraphQL.Shared`
* Fixed the GraphQL client provider sending its introspection `GET` request without the custom HTTP headers of the caller, which only the `POST` it falls back to carried. In a browser the CORS policy of the server now has to allow each of them for that request too
* Fixed the HTTP handler of `FSharp.Data.GraphQL.Server.AspNetCore` answering a CORS preflight that reaches it, an `OPTIONS` request with the `Origin` and `Access-Control-Request-Method` headers, with the introspection of the schema: it is now answered with `204 No Content` without executing anything. `GraphQLRequestHandler` gained `CheckCsrfPrevention`, which handlers that override `HandleAsync` call to answer it the same way
* Added a check of `GraphQLOptions` when the host starts, which builds the schema executor then too, so that invalid options stop the server instead of failing each request. It includes the header names of `CsrfPrevention`: a header that a browser sends to another site without a CORS preflight, such as `Accept` or `Origin`, which would let forged requests through, and a name that is not an HTTP header name, which no client could send, are rejected with an `OptionsValidationException`
* Fixed the GraphQL client provider sending the custom HTTP headers of the caller, such as an API key, to another server when a server redirects there: an `HttpClient` that follows a redirect itself forwards every header of a request but `Authorization` to the new host. The `HttpClient` that a `GraphQLClientConnection` creates for itself, which the type provider uses, now keeps the headers of a request, `Authorization` included, on a redirect to the same origin (scheme, host and port) and removes them on a redirect to another one; a CSRF prevention header such as `GraphQL-Preflight` stays, with the value `1`. It follows `307` and `308` redirects, up to 50 and never from HTTPS to HTTP, but `300` to `303` ones of a `GET` request only: a `POST` request that gets one of them fails now, instead of being turned into a `GET` request. In a browser the redirects are left to the browser. A `GraphQLClientConnection` built on an `HttpClient`, an `HttpMessageInvoker` or an `IHttpClientFactory` of the caller keeps its redirect policy, so create that `HttpClient` with `AllowAutoRedirect = false` when the headers must not reach another server
* Changed `AddGraphQL` to create `GraphQLOptions` with the `OptionsFactory` of the options library and to check them with an `IValidateOptions`: `Configure`, `PostConfigure` and `Validate` of an application for `GraphQLOptions`, which used to be ignored, now apply, and everything that is wrong with the options is reported in one `OptionsValidationException`, a size limit that is not positive included
* Fixed the response data in the trace log of `FSharp.Data.GraphQL.Server.AspNetCore` not being indented
* Fixed `@live` failing with `No live provider for ...` for a nullable field, such as `isMoon` of the Star Wars sample, for a field with an alias and for a field of an interface or a union, and failing for a nullable list: the provider of a field is looked up by the names of the object type and of the field, and a new value of a nullable field is unwrapped from its option
* Fixed `LiveQueryMiddleware` failing to publish a new value with a `NullReferenceException`: it looked for the .NET property by the name of the field, case-sensitively, so `name` did not find `Name`. It also registers the fields of all the object types of the schema now, not only of the types that the root query fields return. A subscription registered after the executor replaces the one that the middleware registers, instead of failing with an `ArgumentException`
* Fixed `@live` never sending an update of a nullable field that is `null` when the query starts
* Fixed a variable value with text that is not valid Unicode, such as the lone surrogate `"\uD800"`, which JSON allows, being answered as a failure of the server, over HTTP with the message of the internal exception: it is an input coercion error of the variable now, as a value of a wrong type is
* Fixed introspection reporting the `defaultValue` of an argument or an input object field serialized to JSON instead of as a GraphQL literal, which broke clients that build a schema from introspection, such as graphql-js `buildClientSchema`: an enum value is now reported as its GraphQL name, an input object with unquoted field names, a list with every item printed by its type, and a scalar value as its output coercion serializes it. A default value that has no GraphQL literal, such as a value outside of its enum, a `NaN` float, a string with half of a surrogate pair, an `ObjectListFilter`, a missing value of an input that is not nullable, or a value that nests more than 64 lists and input objects, like one that references itself, is no longer reported. Its input is then published as nullable, even if its type is non-null, because clients would take it for a required one otherwise
* Fixed `Document.ToQueryString` printing a string value unescaped, which produced an invalid document for a string with a quote, a backslash or a control character
* Fixed Relay `fromGlobalId`, the `GlobalId` active pattern and `Cursor.toOffset` throwing `FormatException` on an ID or cursor that is not valid base64, which surfaced to the client as a GraphQL error carrying the exception's message; they now return `ValueNone` or the default value, so a `node` field resolver matching with `GlobalId` resolves a malformed ID to a `null` node. `fromGlobalId` also returns `ValueNone` for an ID that does not decode to valid UTF-8, instead of reading it with U+FFFD replacement characters
* Added Relay `Cursor.tryToOffset`, which returns `ValueNone` for a malformed cursor, so that a resolver can tell it apart from a valid offset and report it as a GraphQL error
* Fixed a field that a middleware adds to a type passing the validation, but failing with a `MalformedGQLQueryException` when the operation was planned: planning looked for the fields in the definition that the middleware had overwritten. The same goes for an object type that a middleware adds to a union, whose values failed to be resolved, and for the `resolveType` function of an interface or a union that a middleware overwrites
* Fixed HTTP responses carrying the message of the unexpected exception behind a request error, such as one thrown by an executor middleware, which `graphql-transport-ws` already replaced with a generic message: such an error is masked as any other now
* Fixed the message of an unexpected exception thrown by the constructor or the `Add` method of a custom input collection reaching clients in the error of the list, without a trace of the exception in the log: the error keeps the exception now, so it is masked and logged as any other. A collection that refuses its items with an `ArgumentException`, as a dictionary does a repeated key, or with a `GraphQLException`, an `IGQLError` or an `AggregateException` of only these two is still reported with the reason: for an `IGQLError` that is the message it declares for clients, and for an aggregate the messages of its exceptions without its own text
* Fixed `graphql-transport-ws` reporting a GraphQL error thrown while an operation starts as `Unexpected error during subscription`: it keeps its message now. A request error that an unexpected exception caused is reported as `Unexpected error`, as over HTTP, instead of `Unexpected error during subscription`. The errors of an operation are no longer logged as warnings that repeated every exception with its stack trace; they are logged at the debug level
* Fixed `graphql-transport-ws` losing the `error` message of an operation when the serializer cannot write a value that the application has put into the extensions of the error: the client waited for the end of a failed subscription forever, and the failure of an operation to start ended the whole connection. The message is sent without extensions now, and the failure is logged
