/// The client sends GraphQL names as the schema and the operation declare them. The provided types expose them with an
/// upper case first letter, which cannot be turned back into names such as <c>uRL</c> or <c>ID</c>. No server is needed:
/// the requests are recorded before they are sent.
module FSharp.Data.GraphQL.IntegrationTests.ClientFieldNameTests

open System
open System.Collections.Generic
open System.Net
open System.Net.Http
open System.Net.Mime
open System.Text
open System.Text.Json.Nodes
open System.Threading.Tasks
open Xunit
open FSharp.Data.GraphQL
open Helpers

let [<Literal>] IntrospectionPath = "client_field_names_introspection.json"
let [<Literal>] private ServerUrl = "http://localhost/graphql"
let [<Literal>] private OperationsPart = "operations"
let [<Literal>] private MapPart = "map"

type Provider = GraphQLProvider<IntrospectionPath, uploadInputTypeName = "Upload">

type OptionalParametersProvider =
    GraphQLProvider<IntrospectionPath, uploadInputTypeName = "Upload", explicitOptionalParameters = true>

/// Records the parts of a request and answers it with a response of one string field
type private RecordingHandler (responseField : string) =
    inherit HttpMessageHandler ()

    /// The parts of a multipart request by their form names. The body of any other request is the operations part
    member val Parts = Dictionary<string, string> (StringComparer.Ordinal)

    override this.SendAsync (request, cancellationToken) = task {
        match request.Content with
        | :? MultipartContent as multipart ->
            for part in multipart do
                let! value = part.ReadAsStringAsync cancellationToken
                this.Parts.Add (part.Headers.ContentDisposition.Name.Trim '"', value)
        | content ->
            let! value = content.ReadAsStringAsync cancellationToken
            this.Parts.Add (OperationsPart, value)
        let body = $"""{{"data":{{"%s{responseField}":"ok"}}}}"""
        return
            new HttpResponseMessage (
                HttpStatusCode.OK,
                Content = new StringContent (body, Encoding.UTF8, MediaTypeNames.Application.Json)
            )
    }

let private compact (json : string) = (JsonNode.Parse json).ToJsonString ()

let private variablesOf (handler : RecordingHandler) =
    (JsonNode.Parse handler.Parts[OperationsPart]).["variables"].ToJsonString ()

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
    use handler = new RecordingHandler ("echo")
    use invoker = new HttpMessageInvoker (handler)
    let context =
        Provider.GetContext (serverUrl = ServerUrl, connectionFactory = (fun () -> new GraphQLClientConnection (invoker)))
    let input =
        Provider.Types.Input (uRL = "u", ID = "3", name = "n", nested = Provider.Types.NestedInput (aPI = "a"))

    operation.Run (context, "1", "2", input) |> ignore

    variablesOf handler |> equals ExpectedVariables

[<Fact>]
let ``Should send the schema names from a provider with explicit optional parameters`` () =
    use handler = new RecordingHandler ("echo")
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
    use handler = new RecordingHandler ("echo")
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
    use handler = new RecordingHandler ("upload")
    use invoker = new HttpMessageInvoker (handler)
    let context =
        Provider.GetContext (serverUrl = ServerUrl, connectionFactory = (fun () -> new GraphQLClientConnection (invoker)))
    use file = new Upload (Encoding.UTF8.GetBytes "a", "a.txt", "file", MediaTypeNames.Text.Plain)
    use nestedFile = new Upload (Encoding.UTF8.GetBytes "b", "b.txt", "nestedFile", MediaTypeNames.Text.Plain)
    let input =
        Provider.Types.FileInput (fILE = file, nested = Provider.Types.NestedFileInput (ID = nestedFile))

    uploadOperation.Run (context, input) |> ignore

    variablesOf handler |> equals """{"uRL":{"fILE":"file","nested":{"ID":"nestedFile"}}}"""
    compact handler.Parts[MapPart]
    |> equals """{"0":["variables.uRL.fILE"],"1":["variables.uRL.nested.ID"]}"""
