/// The client sends GraphQL names as the schema and the operation declare them. The provided types expose them with an
/// upper case first letter, which cannot be turned back into names such as <c>uRL</c> or <c>ID</c>. No server is needed:
/// the requests are recorded before they are sent.
module FSharp.Data.GraphQL.IntegrationTests.ClientFieldNameTests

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
    let request = {
        ServerUrl = ServerUrl
        HttpHeaders = [||]
        OperationName = None
        Query = "query Q($input: Input) { echo(input: $input) }"
        Variables = [| "input", box (input.ToDictionary ()) |]
    }

    use _ = GraphQLClient.sendRequest connection request

    variablesOf handler |> equals """{"input":{"ID":"3","name":"n","nested":{"aPI":"a"},"uRL":"u"}}"""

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
