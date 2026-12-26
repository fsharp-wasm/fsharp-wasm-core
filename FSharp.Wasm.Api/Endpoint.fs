namespace FSharp.Wasm.Api

open FSharp.Wasm.Data

/// Why a call did not give its answer.  Status 0: no answer arrived.
type Fault =
    { Status: int
      Message: string
      Issues: Issue list }

module Fault =
    let create (status: int) (message: string) : Fault = { Status = status; Message = message; Issues = [] }

    let invalid (message: string) (issues: Issue list) : Fault = { Status = 400; Message = message; Issues = issues }
    let notSignedIn = create 401 "not signed in"
    let forbidden = create 403 "not allowed"
    let notFound = create 404 "not found"
    let conflict (message: string) = create 409 message

    let private issue : Codec<Issue> =
        Codec.record<Issue> {
            let! at = Codec.field "at" Codec.string _.At
            and! expected = Codec.field "expected" Codec.string _.Expected
            return { At = at; Expected = expected }
        }

    /// The body of a refusal: `{"error": "…", "issues": […]}`; the status is the one of HTTP.
    let body (status: int) : Codec<Fault> =
        Codec.record<Fault> {
            let! message = Codec.field "error" Codec.string _.Message
            and! issues = Codec.withDefault "issues" (Codec.list issue) [] _.Issues
            return { Status = status; Message = message; Issues = issues }
        }

/// What is known of an endpoint without its types: for documents and tools.
type Info =
    { Name: string
      Method: string
      Template: string
      Summary: string
      Status: int
      Params: ParamInfo list
      /// None: there is no body.
      Input: Json option
      Output: Json option }

/// One operation of an API: the contract a server and its clients share.
[<NoEquality; NoComparison>]
type Endpoint<'A, 'I, 'O> =
    { /// The name of the operation: of the function a model calls, of the operationId of OpenAPI.
      Name: string
      Method: string
      Route: Route<'A>
      Input: Codec<'I>
      Output: Codec<'O>
      /// The status of the answer.
      Status: int
      Summary: string }

module Endpoint =
    let create (method': string) (name: string) (route: Route<'A>) (input: Codec<'I>) (output: Codec<'O>) : Endpoint<'A, 'I, 'O> =
        { Name = name; Method = method'; Route = route; Input = input; Output = output; Status = 200; Summary = "" }

    let get name route output = create "GET" name route Codec.unit output
    let post name route input output = create "POST" name route input output
    let put name route input output = create "PUT" name route input output
    /// The input is a JSON Merge Patch (see `Codec.patch`).
    let patch name route output = create "PATCH" name route Codec.json output
    let delete name route output = create "DELETE" name route Codec.unit output

    let status (code: int) (e: Endpoint<'A, 'I, 'O>) = { e with Status = code }
    let summary (text: string) (e: Endpoint<'A, 'I, 'O>) = { e with Summary = text }

    let private body (codec: Codec<'T>) : Json option =
        if Json.field "type" codec.Schema |> Json.asString = Some "null" then None else Some codec.Schema

    let info (e: Endpoint<'A, 'I, 'O>) : Info =
        { Name = e.Name; Method = e.Method; Template = e.Route.Template; Summary = e.Summary; Status = e.Status; Params = e.Route.Params
          Input = body e.Input; Output = body e.Output }
