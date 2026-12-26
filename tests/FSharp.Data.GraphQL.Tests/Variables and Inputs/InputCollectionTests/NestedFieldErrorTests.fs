/// An argument of a field below the root that cannot be coerced is an execution error of that field: it has the path of the
/// field in the response, and it nulls the field, or the nearest field above it that can be null
module FSharp.Data.GraphQL.Tests.InputCollectionTests.NestedFieldErrorTests

open System.Text.Json.Serialization
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Types
open FSharp.Data.GraphQL.Validation
open FSharp.Data.GraphQL.Validation.ValidationResult
open FSharp.Data.GraphQL.Tests.InputObjectValidatorTests

type Node = { Id : int }

/// Its mandatory field has a default, so that a nullable variable may be written for it
type Page = { Size : int }

type Range = { Limit : int }

let private pageType = Define.InputObject<Page> ("Page", [ Define.Input ("size", IntType, defaultValue = 20) ])

let private rangeType =
    Define.InputObject<Range> (
        "Range",
        [ Define.Input ("limit", IntType) ],
        fun range ->
            if range.Limit < 0 then
                ValidationError <| createSingleError "Limit must not be negative"
            else
                Success
    )

let private nodeType =
    Define.Object<Node> (
        "Node",
        [
            Define.Field ("id", IntType, fun _ node -> node.Id)
            Define.Field ("nullable", Nullable IntType, "", [ Define.Input ("v", IntType, defaultValue = 1) ], fun ctx _ -> Some (ctx.Arg<int> "v"))
            Define.Field ("mandatory", IntType, "", [ Define.Input ("v", IntType, defaultValue = 1) ], fun ctx _ -> ctx.Arg<int> "v")
            Define.Field ("paged", Nullable IntType, "", [ Define.Input ("page", pageType) ], fun ctx _ -> Some (ctx.Arg<Page> "page").Size)
            Define.Field ("ranged", Nullable IntType, "", [ Define.Input ("range", rangeType) ], fun ctx _ -> Some (ctx.Arg<Range> "range").Limit)
        ]
    )

// Lazy so that a type that cannot be converted fails the tests instead of the initialization of the module
let private schema =
    lazy
        createSchema [
            Define.Field ("one", IntType, fun _ _ -> 1)
            Define.Field ("node", nodeType, fun _ _ -> { Id = 1 })
            Define.Field ("optionalNode", Nullable nodeType, fun _ _ -> Some { Id = 1 })
            Define.Field ("nodes", ListOf nodeType, fun _ _ -> [ { Id = 1 }; { Id = 2 } ])
        ]

/// The variable has a default, so validation accepts it where null is not accepted, and a request may send a null for it
let private executeWithNull (query : string) = executeOn schema.Value query """{ "v": null }"""

let private ensureNullArgument (path : FieldPath) (error : GQLProblemDetails) =
    error
    |> ensureInputCoercionError (ErrorSource.Argument "v") "Non-nullable argument 'v' expected value of type 'Int!', but got 'null'." "Int!"
    equals (Include path) error.Path

let private ensureDataAndErrors (expected : NameValueLookup) (ensureErrors : GQLProblemDetails list -> unit) result =
    ensureDirect result <| fun data errors ->
        data |> equals (upcast expected)
        ensureErrors errors

[<Fact>]
let ``Null for a mandatory argument must null only the nullable field below the root that has it`` () =
    let expected =
        NameValueLookup.ofList [
            "one", box 1
            "node", upcast NameValueLookup.ofList [ "id", box 1; "nullable", null; "other", box 1 ]
        ]

    executeWithNull "query ($v: Int = 5) { one node { id nullable(v: $v) other: nullable } }"
    |> ensureDataAndErrors expected (fun errors -> Assert.Single errors |> ensureNullArgument [ "node"; "nullable" ])

[<Fact>]
let ``Null for a mandatory argument of a non-null field must null the nullable field above it`` () =
    let expected = NameValueLookup.ofList [ "one", box 1; "optionalNode", null ]

    executeWithNull "query ($v: Int = 5) { one optionalNode { id mandatory(v: $v) } }"
    |> ensureDataAndErrors expected (fun errors ->
        Assert.Single errors
        |> ensureNullArgument [ "optionalNode"; "mandatory" ])

[<Fact>]
let ``Null for a mandatory argument of a non-null field must null the data when no field above it can be null`` () =
    let result = executeWithNull "query ($v: Int = 5) { one node { mandatory(v: $v) } }"

    ensureDirectNullData result <| fun errors ->
        Assert.Single errors |> ensureNullArgument [ "node"; "mandatory" ]

[<Fact>]
let ``Errors of arguments of fields inside a list must have the aliases and the indexes in their paths`` () =
    let item id = box (NameValueLookup.ofList [ "identifier", box id; "value", null ])
    let expected = NameValueLookup.ofList [ "items", box [ item 1; item 2 ] ]

    executeWithNull "query ($v: Int = 5) { items: nodes { identifier: id value: nullable(v: $v) } }"
    |> ensureDataAndErrors expected (fun errors ->
        Assert.Collection (
            errors,
            ensureNullArgument [ "items"; 0; "value" ],
            ensureNullArgument [ "items"; 1; "value" ]
        ))

[<Fact>]
let ``Null for a mandatory field of a literal input object must null only the field below the root that has it`` () =
    let expected = NameValueLookup.ofList [ "node", upcast NameValueLookup.ofList [ "id", box 1; "paged", null ] ]

    executeWithNull "query ($v: Int = 5) { node { id paged(page: { size: $v }) } }"
    |> ensureDataAndErrors expected (fun errors ->
        let error = Assert.Single errors
        error
        |> ensureCoercionErrorAt
            (ErrorSource.Argument "page")
            [ "size" ]
            "Non-nullable field 'size' expected value of type 'Int!', but got 'null'."
        equals (Include [ box "node"; "paged" ]) error.Path)

[<Fact>]
let ``Input object that its validator rejects must null only the field below the root that has it`` () =
    let expected = NameValueLookup.ofList [ "node", upcast NameValueLookup.ofList [ "id", box 1; "ranged", null ] ]

    executeOn schema.Value "{ node { id ranged(range: { limit: -1 }) } }" "{}"
    |> ensureDataAndErrors expected (fun errors ->
        let error = Assert.Single errors
        error
        |> ensureInputObjectValidationError (ErrorSource.Argument "range") "Limit must not be negative" [] "Range!"
        equals (Include [ box "node"; "ranged" ]) error.Path)

[<Fact>]
let ``Null for a mandatory argument of a field of a deferred fragment must be an error of its payload`` () =
    let result = executeWithNull "query ($v: Int = 5) { node { id ... @defer { nullable(v: $v) } } }"

    ensureDeferred result <| fun data errors deferred ->
        empty errors
        data |> equals (upcast NameValueLookup.ofList [ "node", upcast NameValueLookup.ofList [ "id", box 1 ] ])
        use sub = Observer.create deferred
        sub.WaitCompleted ()
        match Seq.toList sub.Received with
        | [ DeferredFragmentResult (ValueSome fragment, [ error ], path, _); DeferredFragmentCompleted _ ] ->
            fragment |> equals (upcast NameValueLookup.ofList [ "nullable", null ])
            equals [ box "node" ] path
            ensureNullArgument [ "node"; "nullable" ] error
        | events -> fail $"Unexpected events: %A{events}"
