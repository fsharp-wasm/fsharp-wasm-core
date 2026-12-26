namespace FSharp.Wasm.Store.Files

open System
open System.Net.Http
open System.Text
open FSharp.Wasm.Store

/// The `Surreal.Http` of a .NET host: a request with `HttpClient`.  `call` answers when the server has, on a thread of the pool (a host that draws on one thread takes the answer over, as a browser's
/// event does); `callBlocking` waits and answers before it returns, for a tool and a test.
module Http =

    let private client = new HttpClient()

    let private send (httpMethod: string) (url: string) (headers: (string * string) list) (body: string) : Result<int * string, string> =
        try
            use request = new HttpRequestMessage(HttpMethod(httpMethod), url)
            // a request without a body carries none: some servers refuse a GET with a content
            if body <> "" then request.Content <- new StringContent(body, Encoding.UTF8, "text/plain")
            for (name, value) in headers do
                if String.Equals(name, "Content-Type", StringComparison.OrdinalIgnoreCase) then
                    if not (isNull request.Content) then
                        // the type that was asked for; the body is written in UTF-8 whatever the type
                        let contentType = Headers.MediaTypeHeaderValue.Parse value
                        contentType.CharSet <- "utf-8"
                        request.Content.Headers.ContentType <- contentType
                else request.Headers.TryAddWithoutValidation(name, value) |> ignore
            use response = client.Send request
            use reader = new IO.StreamReader(response.Content.ReadAsStream(), Encoding.UTF8)
            Ok(int response.StatusCode, reader.ReadToEnd())
        with
        | :? HttpRequestException as e -> Error e.Message
        | :? Threading.Tasks.TaskCanceledException as e -> Error e.Message

    let callBlocking : Surreal.Http = fun httpMethod url headers body k -> k (send httpMethod url headers body)

    let call : Surreal.Http =
        fun httpMethod url headers body k ->
            Threading.Tasks.Task.Run(fun () -> k (send httpMethod url headers body)) |> ignore
