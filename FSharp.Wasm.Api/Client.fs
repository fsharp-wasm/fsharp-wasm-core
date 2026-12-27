namespace FSharp.Wasm.Api

/// What carries a request: method, url, headers, body, and the continuation for the status and the text (Error: no answer).  It is the shape of `Surreal.Http` of FSharp.Wasm.Store, so the
/// adapters of the platform are transports as they are: `Browser.Stores.http` in a browser, `FSharp.Wasm.Store.Files.Http.call` under .NET.
type Transport = string -> string -> (string * string) list -> string -> (Result<int * string, string> -> unit) -> unit

[<NoEquality; NoComparison>]
type Client =
    { Send: Transport
      /// The address in front of every route ("" in a page served by the API).
      Base: string
      Headers: (string * string) list }

module Client =
    let create (send: Transport) (baseUrl: string) : Client = { Send = send; Base = baseUrl; Headers = [] }

    let withHeader (name: string) (value: string) (client: Client) = { client with Headers = client.Headers @ [ name, value ] }

    /// Calls the endpoint.  A compiled module cannot wait for a promise, so the answer comes to `k`, once, under .NET too.
    let call (client: Client) (endpoint: Endpoint<'A, 'I, 'O>) (args: 'A) (input: 'I) (k: Result<'O, Fault> -> unit) : unit =
        let info = Endpoint.info endpoint
        let body = match info.Input with Some _ -> Codec.print endpoint.Input input | None -> ""
        let headers =
            ("accept", "application/json")
            :: (if body = "" then [] else [ "content-type", "application/json" ])
            @ client.Headers
        client.Send endpoint.Method (client.Base + Route.url endpoint.Route args) headers body (fun answer ->
            k (
                match answer with
                | Error reason -> Error(Fault.create 0 reason)
                | Ok(status, text) when status >= 200 && status < 300 ->
                    let read =
                        match info.Output with
                        | None -> endpoint.Output.Read FSharp.Wasm.Data.JNull
                        | Some _ -> Codec.parse endpoint.Output text
                    read |> Result.mapError (fun issues -> { Status = status; Message = "the answer does not fit"; Issues = issues })
                | Ok(status, text) ->
                    match Codec.parse (Fault.body status) text with
                    | Ok fault -> Error fault
                    | Error _ -> Error(Fault.create status text)
            ))
