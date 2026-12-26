/// The HttpClient adapter of FSharp.Wasm.Store.Files against a server on this machine.  .NET only (the WebAssembly GC run has no sockets).
module FSharp.Wasm.Libs.HttpTests

open System.IO
open System.Net
open System.Net.Sockets
open System.Text
open Wasmecto
open FSharp.Wasm.Store.Files

/// Sends one request with the adapter and tells what arrived: the content type, the body and whether there was a content at all; and what the adapter answered.
let private exchange (httpMethod: string) (headers: (string * string) list) (body: string) =
    let port =
        use probe = new TcpListener(IPAddress.Loopback, 0)
        probe.Start()
        (probe.LocalEndpoint :?> IPEndPoint).Port
    let url = sprintf "http://127.0.0.1:%d/" port
    use server = new HttpListener()
    server.Prefixes.Add url
    server.Start()
    let arrived =
        async {
            let! context = server.GetContextAsync() |> Async.AwaitTask
            use reader = new StreamReader(context.Request.InputStream, Encoding.UTF8)
            let received = context.Request.ContentType, reader.ReadToEnd(), context.Request.HasEntityBody
            context.Response.StatusCode <- 201
            context.Response.Close()
            return received
        }
        |> Async.StartAsTask
    let mutable answer = Error "no answer"
    Http.callBlocking httpMethod url headers body (fun r -> answer <- r)
    arrived.Result, answer

let http =
    testList "Store: HTTP" [
        testCase "the content type is the one that was asked for" <| fun () ->
            let (contentType, body, _), answer = exchange "POST" [ "Content-Type", "application/json" ] "{\"a\":1}"
            Expect.equal (contentType, body) ("application/json; charset=utf-8", "{\"a\":1}") "JSON arrives as JSON"
            Expect.equal answer (Ok(201, "")) "and the answer comes back"
        testCase "a text is a text in UTF-8, and a request without a body carries none" <| fun () ->
            let (contentType, body, _), _ = exchange "POST" [ "Content-Type", "text/plain" ] "ü"
            Expect.equal (contentType, body) ("text/plain; charset=utf-8", "ü") "as before"
            let (contentType, _, hasBody), _ = exchange "GET" [ "Accept", "application/json" ] ""
            Expect.equal (contentType, hasBody) (null, false) "nothing"
      ]

let suites = [ http ]
