/// The schema and the helpers that several files of these tests use
[<AutoOpen>]
module internal FSharp.Data.GraphQL.Tests.PlanningDoSTests.Common

open System
open System.Collections.Immutable
open System.Text
open System.Text.Json
open Xunit

open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Ast
open FSharp.Data.GraphQL.Tests
open FSharp.Data.GraphQL.Types

/// A value of the test schemas, resolved as the object type named by its Type
type Node = { Type : string; Id : string; Child : Node voption; Items : Node list }

#nowarn "40"

/// The interface Node, whose field child returns the interface itself
let nodeInterface () : InterfaceDef<Node> =
    let rec nodeType : InterfaceDef<Node> =
        DefineRec.Interface<Node>("Node", (fun () -> [ Define.Field ("id", StringType); Define.Field ("child", Nullable nodeType) ]))
    nodeType

#warnon "40"

/// An object type implementing the interface, whose field child returns the given type and whose field items lists nodes
let implementation (nodeType : InterfaceDef<Node>) (childType : OutputDef<Node option>) (name : string) =
    Define.Object<Node>(
        name = name,
        isTypeOf =
            (fun value ->
                match value with
                | :? Node as node -> String.Equals (node.Type, name, StringComparison.Ordinal)
                | _ -> false
            ),
        interfaces = [ nodeType ],
        fields = [
            Define.Field ("id", StringType, (fun _ node -> node.Id))
            Define.Field ("child", childType, (fun _ node -> node.Child |> ValueOption.toOption))
            Define.Field ("items", ListOf nodeType, (fun _ node -> node.Items :> Node seq))
        ]
    )

let schemaOf (nodeType : InterfaceDef<Node>) (implementations : ObjectDef<Node> seq) (root : Node) =
    let queryType =
        Define.Object<obj>(
            "Query",
            [
                Define.Field ("node", Nullable nodeType, (fun _ _ -> Some root))
                Define.Field ("hello", StringType, (fun _ _ -> "world"))
            ]
        )
    let config = {
        SchemaConfig.Default with
            Types = implementations |> Seq.cast<NamedDef> |> List.ofSeq
    }
    Schema (queryType, config = config)

let root = {
    Type = "A"
    Id = "1"
    Child =
        ValueSome {
            Type = "B"
            Id = "2"
            Child = ValueSome { Type = "C"; Id = "3"; Child = ValueNone; Items = [] }
            Items = []
        }
    Items = []
}

/// Node implemented by A, B and C, whose field child returns Node, with the given node as the root; a new schema each
/// time, because a middleware may change the schema of its executor
let nodeSchemaWith (root : Node) =
    let nodeType = nodeInterface ()
    let implementations =
        [| "A"; "B"; "C" |]
        |> Seq.map (implementation nodeType (Nullable nodeType))
    schemaOf nodeType implementations root

let nodeSchema () = nodeSchemaWith root

let executor = Executor (nodeSchema ())

/// Node implemented by A0 to A3, whose field child returns B0 to B3, and by B0 to B3, whose field child returns Node,
/// with the given node as the root
let covariantSchema (root : Node) =
    let nodeType = nodeInterface ()
    let bTypes = [| for i in 0..3 -> implementation nodeType (Nullable nodeType) $"B%i{i}" |]
    let implementations = seq {
        yield!
            bTypes
            |> Seq.mapi (fun i bType -> implementation nodeType (Nullable bType) $"A%i{i}")
        yield! bTypes
    }
    schemaOf nodeType implementations root

let covariantExecutor = Executor (covariantSchema root)

let noVariables = ImmutableDictionary<string, JsonElement>.Empty

/// Generous enough for slow CI machines, yet far below the minutes or hours that a quadratic or exponential planning takes
let timeout = TimeSpan.FromSeconds 10.0

let planIsolated (executor : Executor<obj>) (query : string) =
    match runOnSmallStack timeout (fun () -> executor.CreateExecutionPlan query) with
    | Ok plan -> plan
    | Error (struct (_, errors)) ->
        let messages = String.Join (Environment.NewLine, errors |> Seq.map _.Message)
        failwith $"Expected an execution plan, but the document was rejected:%s{Environment.NewLine}%s{messages}"

/// The context of planning the first operation of the document, which is not validated, so that the document can exceed the limits
/// of validation
let planningContextOf (schema : #ISchema) (document : string) : PlanningContext =
    let ast = Parser.parse document
    let operation =
        ast.Definitions
        |> List.pick (function
            | OperationDefinition operation -> Some operation
            | _ -> None
        )
    {
        Schema = schema :> ISchema
        RootDef = schema.Query
        Document = ast
        Operation = operation
        DocumentId = 0
        Metadata = Metadata.Empty
    }

/// Plans the first operation of the document without validating it, so that the document can exceed the limits of validation
let planWithoutValidation (schema : #ISchema) (document : string) =
    let context = planningContextOf schema document
    runOnSmallStack timeout (fun () -> Planning.planOperation context)

let executeIsolated (executor : Executor<obj>) (plan : ExecutionPlan) (variables : ImmutableDictionary<string, JsonElement>) =
    runOnSmallStack timeout (fun () ->
        executor.AsyncExecute (plan, getMockInputContext, variables = variables)
        |> sync
    )

/// The field nested to the depth, with the selection at the bottom
let nestedAround (depth : int) (field : string) (bottom : string) =
    let document = StringBuilder (depth * (field.Length + 6) + bottom.Length)
    for _ in 1..depth do
        document.Append $" %s{field} {{" |> ignore
    document.Append bottom |> ignore
    for _ in 1..depth do
        document.Append " }" |> ignore
    document.ToString ()

/// The field nested to the depth, selecting id at the bottom
let nestedChain (depth : int) (field : string) = nestedAround depth field " id"

/// The node field with the field nested to the depth under it
let nestedUnderNode (depth : int) (field : string) = $"{{ node {{%s{nestedChain depth field} }} }}"

/// The fields that the plan of the only field of a selection set has for an object of the type A
let fieldsUnder (fields : ExecutionInfo list) =
    match Assert.Single(fields).Kind with
    | ResolveAbstraction typeFields -> typeFields["A"]
    | kind -> failwith $"Expected the plan of an interface, but got %A{kind}"
