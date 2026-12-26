/// The builders of expected syntax trees and the checks of parser results that several files of these tests use
[<AutoOpen>]
module internal FSharp.Data.GraphQL.Tests.ParserTests.Common

open FSharp.Data.GraphQL.Ast
open FSharp.Data.GraphQL.Parser

let wantDocument (result : Result<Document, string>) =
    match result with
    | Ok document -> document
    | Error message ->
        fail $"Expected the document to parse, but got: %s{message}"
        Unchecked.defaultof<_>

let wantError (result : Result<Document, string>) =
    match result with
    | Ok _ ->
        fail "Expected a syntax error, but the document parsed."
        ""
    | Error message -> message

let test ast query =
    let result = parse query
    equals ast result

let docN definitions = { Document.Definitions = definitions }
let doc1 definition = docN [ definition ]

let namedQueryWithVariablesAndSelections name variables selections =
    OperationDefinition { OperationType = Query
                          Name = ValueSome name
                          Directives = []
                          VariableDefinitions = variables
                          SelectionSet = selections }

let namedQueryWithVariableAndSelection name variable selection = namedQueryWithVariablesAndSelections name [ variable ] [ selection ]
let namedQueryWithSelections name = namedQueryWithVariablesAndSelections name []
let namedQuerWithSelection name selection = namedQueryWithSelections name [ selection ]

let queryWithVariablesAndSelections variables selections =
    OperationDefinition { OperationType = Query
                          Name = ValueNone
                          Directives = []
                          VariableDefinitions = variables
                          SelectionSet = selections }

let queryWithSelections selections = queryWithVariablesAndSelections [] selections
let queryWithSelection selection = queryWithSelections [ selection ]

let arg name value = { Argument.Name = name; Value = value }
let argInt name value = arg name (IntValue (int64 value))
let argString name value = arg name (StringValue value)
let argNull name = arg name NullValue
let fieldWithNameAndArgsAndSelections name arguments selections =
    Field { Name = name
            Alias = ValueNone
            Directives = []
            Arguments = arguments
            SelectionSet = selections }

let fieldWithNameArgsAndSelection name arguments selection = fieldWithNameAndArgsAndSelections name arguments [ selection ]
let fieldWithNameAndArgs name arguments = fieldWithNameAndArgsAndSelections name arguments []
let fieldWithNameAndSelections name = fieldWithNameAndArgsAndSelections name []
let fieldWithNameAndSelection name selection = fieldWithNameAndSelections name [ selection ]
let field name = fieldWithNameAndSelections name []

let withAlias alias x =
    match x with
    | Field f -> Field { f with Alias = ValueSome alias }
    | _ -> x

let fragment name typeCondition selections =
    FragmentDefinition { Name = ValueSome name
                         TypeCondition = ValueSome typeCondition
                         Directives = []
                         SelectionSet = selections }

let fragmentWithCondAndSelection name typeCondition selection = fragment name typeCondition [ selection ]

let inlieFragment typeCondition selections =
    InlineFragment { Name = ValueNone
                     TypeCondition = ValueSome typeCondition
                     Directives = []
                     SelectionSet = selections }

let inlineFragmentWithCondAndSelection typeCondition selection = inlieFragment typeCondition [ selection ]

let spreadWithDirectives name directives = FragmentSpread { Name = name; Directives = directives }

let spreadWithDirective name directive = spreadWithDirectives name [ directive ]
let spread name = spreadWithDirectives name []
let varType list nullable name = NamedType name
let valueType = varType false false
let refType = varType false true
let listType = varType true false

let var vtype defaultValue name = { VariableName = name; Type = vtype; DefaultValue = defaultValue }
let directive name arguments = { Directive.Name = name; Arguments = arguments }
let directive1 name argument = directive name [ argument ]
