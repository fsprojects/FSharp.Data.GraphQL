/// The client sends GraphQL names as the schema and the operation declare them. The provided types expose them with an
/// upper case first letter, which cannot be turned back into names such as <c>uRL</c> or <c>ID</c>. No server is needed:
/// the requests are recorded before they are sent.
module FSharp.Data.GraphQL.IntegrationTests.ClientFieldNameTests

open System
open System.Net.Http
open System.Net.Mime
open System.Text
open System.Text.Json.Nodes
open Xunit
open FSharp.Data.GraphQL
open Helpers

let [<Literal>] IntrospectionPath = "client_field_names_introspection.json"
let [<Literal>] private ServerUrl = "http://localhost/graphql"
let [<Literal>] private EchoResponse = """{"data":{"echo":"ok"}}"""
let [<Literal>] private UploadResponse = """{"data":{"upload":"ok"}}"""

type Provider = GraphQLProvider<IntrospectionPath, uploadInputTypeName = "Upload">

type OptionalParametersProvider =
    GraphQLProvider<IntrospectionPath, uploadInputTypeName = "Upload", explicitOptionalParameters = true>

let private compact (json : string) = (JsonNode.Parse json).ToJsonString ()

/// A request that passes the value as the input object
let private requestWith (input : obj) = {
    ServerUrl = ServerUrl
    HttpHeaders = [||]
    OperationName = None
    Query = "query Q($input: Input) { echo(input: $input) }"
    Variables = [| "input", input |]
}

type BaseInput () =
    member _.Name = "base"

/// Its property has another type than the one of the base class that it hides, so reflection gives both
type DerivedInput () =
    inherit BaseInput ()
    member _.Name = 1

/// The variables of the only request that the handler has recorded
let private variablesOf (handler : RecordingMessageHandler) =
    let request = Assert.Single handler.Requests
    (JsonNode.Parse request.Parts[MultipartRequestParts.Operations]).["variables"].ToJsonString ()

let private operation =
    Provider.Operation<"""query Q($ID: String, $iD: String, $input: Input) {
        echo(ID: $ID, iD: $iD, input: $input)
      }"""> ()

let private optionalParametersOperation =
    OptionalParametersProvider.Operation<"""query Q($ID: String, $iD: String, $input: Input) {
        echo(ID: $ID, iD: $iD, input: $input)
      }"""> ()

let private uploadOperation =
    Provider.Operation<"""query U($uRL: FileInput) {
        upload(uRL: $uRL)
      }"""> ()

let [<Literal>] private ExpectedVariables =
    """{"ID":"1","iD":"2","input":{"ID":"3","name":"n","nested":{"aPI":"a"},"uRL":"u"}}"""

[<Fact>]
let ``Should send variables and input object fields under the names the schema declares`` () =
    use handler = new RecordingMessageHandler (EchoResponse)
    use invoker = new HttpMessageInvoker (handler)
    let context =
        Provider.GetContext (serverUrl = ServerUrl, connectionFactory = (fun () -> new GraphQLClientConnection (invoker)))
    let input =
        Provider.Types.Input (uRL = "u", ID = "3", name = "n", nested = Provider.Types.NestedInput (aPI = "a"))

    operation.Run (context, "1", "2", input) |> ignore

    variablesOf handler |> equals ExpectedVariables

[<Fact>]
let ``Should send the schema names from a provider with explicit optional parameters`` () =
    use handler = new RecordingMessageHandler (EchoResponse)
    use invoker = new HttpMessageInvoker (handler)
    let context =
        OptionalParametersProvider.GetContext (
            serverUrl = ServerUrl,
            connectionFactory = (fun () -> new GraphQLClientConnection (invoker))
        )
    let input =
        OptionalParametersProvider.Types.Input (
            uRL = Some "u",
            ID = Some "3",
            name = Some "n",
            nested = Some (OptionalParametersProvider.Types.NestedInput (aPI = Some "a"))
        )

    optionalParametersOperation.Run (context, Some "1", Some "2", Some input) |> ignore

    variablesOf handler |> equals ExpectedVariables

[<Fact>]
let ``Should send the dictionary of a record under the names the schema declares`` () =
    use handler = new RecordingMessageHandler (EchoResponse)
    use invoker = new HttpMessageInvoker (handler)
    use connection = new GraphQLClientConnection (invoker)
    let input =
        Provider.Types.Input (uRL = "u", ID = "3", name = "n", nested = Provider.Types.NestedInput (aPI = "a"))

    use _ = GraphQLClient.sendRequest connection (requestWith (input.ToDictionary ()))

    variablesOf handler |> equals """{"input":{"ID":"3","name":"n","nested":{"aPI":"a"},"uRL":"u"}}"""

[<Fact>]
let ``Should not let a member be added to the dictionary of a record`` () =
    let input =
        Provider.Types.Input (uRL = "u", ID = "3", name = "n", nested = Provider.Types.NestedInput (aPI = "a"))
    let values = input.ToDictionary ()

    // A name that is added, such as name next to the property Name, would be sent as the name of another value
    Assert.True (values.IsReadOnly, "The dictionary of a record must be read-only")
    Assert.Throws<NotSupportedException> (fun () -> values["name"] <- box "other")
    |> ignore
    Assert.Throws<NotSupportedException> (fun () -> values.Add ("extra", box 1))
    |> ignore

[<Fact>]
let ``Should send the dictionary of a record without schema names under names that start with a lower case letter`` () =
    use handler = new RecordingMessageHandler (EchoResponse)
    use invoker = new HttpMessageInvoker (handler)
    use connection = new GraphQLClientConnection (invoker)
    // The records of a response are created like this, as are those of a program compiled with an earlier type provider
    let input = RecordBase ("Input", [| { Name = "URL"; Value = "u" }; { Name = "Name"; Value = "n" } |])

    use _ = GraphQLClient.sendRequest connection (requestWith (input.ToDictionary ()))

    variablesOf handler |> equals """{"input":{"name":"n","uRL":"u"}}"""

[<Fact>]
let ``Should not send members whose names become the same`` () =
    use handler = new RecordingMessageHandler (EchoResponse)
    use invoker = new HttpMessageInvoker (handler)
    use connection = new GraphQLClientConnection (invoker)
    let ensureRejected (input : obj) =
        let error =
            Assert.Throws<ArgumentException> (fun () -> GraphQLClient.sendRequest connection (requestWith input) |> ignore)
        Assert.Contains ("'url'", error.Message, StringComparison.Ordinal)

    ensureRejected (dict [ "URL", box "u"; "Url", box "v" ])
    ensureRejected {| URL = "u"; Url = "v" |}

    Assert.Empty handler.Requests

[<Fact>]
let ``Should send a property that hides one of the base class once`` () =
    use handler = new RecordingMessageHandler (EchoResponse)
    use invoker = new HttpMessageInvoker (handler)
    use connection = new GraphQLClientConnection (invoker)

    use _ = GraphQLClient.sendRequest connection (requestWith (DerivedInput ()))

    variablesOf handler |> equals """{"input":{"name":1}}"""

[<Fact>]
let ``Should map uploads to paths built from the names the schema declares`` () =
    use handler = new RecordingMessageHandler (UploadResponse)
    use invoker = new HttpMessageInvoker (handler)
    let context =
        Provider.GetContext (serverUrl = ServerUrl, connectionFactory = (fun () -> new GraphQLClientConnection (invoker)))
    use file = new Upload (Encoding.UTF8.GetBytes "a", "a.txt", "file", MediaTypeNames.Text.Plain)
    use nestedFile = new Upload (Encoding.UTF8.GetBytes "b", "b.txt", "nestedFile", MediaTypeNames.Text.Plain)
    let input =
        Provider.Types.FileInput (fILE = file, nested = Provider.Types.NestedFileInput (ID = nestedFile))

    uploadOperation.Run (context, input) |> ignore

    variablesOf handler |> equals """{"uRL":{"fILE":"file","nested":{"ID":"nestedFile"}}}"""
    let request = Assert.Single handler.Requests
    compact request.Parts[MultipartRequestParts.Map]
    |> equals """{"0":["variables.uRL.fILE"],"1":["variables.uRL.nested.ID"]}"""
