# FSharp.Wasm.Api

A JSON API is one set of F# values that the server and every client compile. Dated 2026-12-26.

```fsharp
type Todo = { Id: int; Text: string; Done: bool }

let todo : Codec<Todo> =
    Codec.record<Todo> {
        let! id = Codec.field "id" Codec.int _.Id
        and! text = Codec.field "text" Codec.string _.Text
        and! isDone = Codec.field "done" Codec.bool _.Done
        return { Id = id; Text = text; Done = isDone }
    }

let listTodos = Endpoint.get "listTodos" (Route.at "/api/todos") (Codec.list todo)
let toggleTodo = Endpoint.post "toggleTodo" (Route.one "/api/todos/{id}/toggle" Param.int) Codec.unit todo

// server: any host that hands over method, path, query and body
let handlers = [ Api.on listTodos (fun store () () -> Ok(load store)); Api.on toggleTodo (fun store id () -> toggle store id) ]
Api.serve handlers store incoming            // Reply option: None when the path is not of this API

// client: the transport is the platform's, the types are the contract's
let api = Client.create Browser.Stores.http ""
Client.call api toggleTodo 3 () (fun (answer: Result<Todo, Fault>) -> ...)
```

## Parts

| | |
| --- | --- |
| `Codec<'T>` | how a type is a JSON value: written, read and described as a JSON Schema, from one definition. `string`, `bool`, `int`, `int64` (up to 2^53), `float`, `unit`, `json`, `list`, `array`, `map`, `nullable`, `choice`, `union`, `convert`, `refine`, `record<'R>` with `field`, `optional`, `withDefault`; `patch` applies a JSON Merge Patch and reads the result again |
| `Issue` | what is wrong and where (a JSON Pointer). A read reports every issue at once |
| `Route<'A>` | `"/api/todos/{id}?since={since}"` with its parameters as a typed value; percent-encoding both ways |
| `Url`, `Form` | percent-encoding; `application/x-www-form-urlencoded` fields: queries, form bodies, what a redirect brings back |
| `Endpoint<'A, 'I, 'O>` | name, method, route, input and output codec, status |
| `Api` | `on` (a handler), `serve` (a request: 404 is the caller's, 405, 400 with the issues), `invoke` (a call by name with its arguments as one object) |
| `Client` | `call`: continuation style, since a compiled module cannot wait for a promise |
| `Describe` | `openApi` (3.1) and `tools` (the shape of MCP's `tools/list`) from the same endpoints |

## Where it runs

The library has no host of its own and no JavaScript. A transport has the shape of `Surreal.Http` of `FSharp.Wasm.Store`: `Browser.Stores.http` in a browser (fsharp-wasm-runtime),
`FSharp.Wasm.Store.Files.Http.call` under .NET. A server on the hosts of fsharp-wasm-edge uses `FSharp.Wasm.Server.Api` of fsharp-wasm-backend. Proven end to end on 2026-12-26 by
`tests/e2e/api.mjs` of the backend: the module on the Node host, the page in Chromium and a .NET program against it, one contract file. Not run: Deno, Bun, Cloudflare, Vercel.

## Limits

Handlers are synchronous (the hosts' modules are). No streaming, no binary bodies, no parameters in headers, no authentication of its own (`'C` carries what the server knows of the caller).
A query parameter is written `name={name}`. `serve` tries the handlers one after the other.
