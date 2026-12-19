// Run by the tests of input collections in a process of its own: when a list whose items are collections of their own
// items makes the schema build the copier of the items forever, the stack overflows, which cannot be caught and ends the process
#r "FSharp.Data.GraphQL.Shared.dll"
#r "FSharp.Data.GraphQL.Server.dll"

open System.Collections.Immutable
open System.Text.Json
open FSharp.Data.GraphQL
open FSharp.Data.GraphQL.Types

/// A collection of its own items
type Node () =
    inherit ResizeArray<Node> ()

/// A collection of the items that are collections of it
type Ping () =
    inherit ResizeArray<Pong> ()

and Pong () =
    inherit ResizeArray<Ping> ()

let scalarOf<'Item when 'Item : not struct> (name : string) (create : unit -> 'Item) : ScalarDefinition<'Item> =
    Define.Scalar (
        name,
        (fun (_ : InputParameterValue) -> Ok (create ()) : Result<'Item, string>),
        fun (value : obj) ->
            match value with
            | :? 'Item as item -> Some item
            | _ -> None
    )

let nodeType = scalarOf "Node" Node
let pingType = scalarOf "Ping" Ping

let query =
    Define.Object<unit> (
        "Query",
        [
            Define.Field (
                "nodes",
                IntType,
                "",
                [ Define.Input ("values", (ListOf nodeType : ListOfDef<Node, list<Node>>)) ],
                fun ctx _ -> (ctx.Arg<list<Node>> "values").Length
            )
            // The lists of a variable are F# lists, which the arrays of this field are copied from
            Define.Field (
                "arrays",
                StringType,
                "",
                [ Define.Input ("values", (ListOf (ListOf nodeType : ListOfDef<Node, Node[]>) : ListOfDef<Node[], Node[][]>)) ],
                fun ctx _ -> String.concat " | " (ctx.Arg<Node[][]> "values" |> Seq.map (fun nodes -> string nodes.Length))
            )
            Define.Field (
                "pings",
                IntType,
                "",
                [ Define.Input ("values", (ListOf pingType : ListOfDef<Ping, list<Ping>>)) ],
                fun ctx _ -> (ctx.Arg<list<Ping>> "values").Length
            )
        ]
    )

let inputContext =
    { new IInputExecutionContext with
        member _.GetFile key = Error $"No file '%s{key}'" }

let executor = Executor (Schema query)

let run (document : string) (variables : string) =
    let variables = JsonSerializer.Deserialize<ImmutableDictionary<string, JsonElement>> variables
    let result =
        executor.AsyncExecute (document, (fun () -> inputContext), variables = variables)
        |> Async.RunSynchronously
    match result.Content with
    | Direct (ValueSome data, []) ->
        for KeyValue (name, value) in data do
            printfn "%s: %O" name value
    | content -> printfn "%A" content

run """{ nodes(values: ["a", "b"]) }""" "{}"
run "query ($values: [Node!]!) { nodes(values: $values) }" """{ "values": ["a", "b", "c"] }"""
run """{ arrays(values: [["a", "b"], ["c"]]) }""" "{}"
run "query ($values: [[Node!]!]!) { arrays(values: $values) }" """{ "values": [["a", "b"], ["c"]] }"""
run """{ pings(values: ["a", "b"]) }""" "{}"
run "query ($values: [Ping!]!) { pings(values: $values) }" """{ "values": ["a", "b", "c"] }"""
