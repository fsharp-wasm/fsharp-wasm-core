/// The API as documents other programs read, from the same contracts the server runs.
module FSharp.Wasm.Api.Describe

open FSharp.Wasm.Data

/// "/api/todos/{id}?since={since}" -> "/api/todos/{id}"
let private pathOf (template: string) =
    match template.IndexOf '?' with
    | -1 -> template
    | i -> template.Substring(0, i)

let private content (schema: Json) = JObj [ "application/json", JObj [ "schema", schema ] ]

let private operation (i: Info) : Json =
    let parameters =
        i.Params
        |> List.map (fun p ->
            JObj [ "name", JStr p.Name; "in", JStr(if p.InPath then "path" else "query"); "required", JBool p.Required; "schema", p.Schema ])
    let answer =
        match i.Output with
        | Some schema -> string i.Status, JObj [ "description", JStr "OK"; "content", content schema ]
        | None -> string (if i.Status = 200 then 204 else i.Status), JObj [ "description", JStr "No content" ]
    JObj(
        [ "operationId", JStr i.Name ]
        @ (if i.Summary = "" then [] else [ "summary", JStr i.Summary ])
        @ (if List.isEmpty parameters then [] else [ "parameters", JArr parameters ])
        @ (match i.Input with
           | Some schema -> [ "requestBody", JObj [ "required", JBool true; "content", content schema ] ]
           | None -> [])
        @ [ "responses", JObj [ answer ] ]
    )

/// OpenAPI 3.1.
let openApi (title: string) (version: string) (operations: Info list) : Json =
    let paths = operations |> List.map (fun i -> pathOf i.Template) |> List.distinct
    let item (path: string) =
        path,
        JObj(operations |> List.filter (fun i -> pathOf i.Template = path) |> List.map (fun i -> i.Method.ToLowerInvariant(), operation i))
    JObj [ "openapi", JStr "3.1.0"
           "info", JObj [ "title", JStr title; "version", JStr version ]
           "paths", JObj(List.map item paths) ]

/// The operations as tools of a model (the shape of MCP's tools/list): a call of one is `Api.invoke`.
let tools (operations: Info list) : Json =
    let tool (i: Info) =
        let parameters = i.Params |> List.map (fun p -> p.Name, p.Schema, p.Required)
        let body = match i.Input with Some schema -> [ "body", schema, true ] | None -> []
        let members = parameters @ body
        JObj [ "name", JStr i.Name
               "description", JStr(if i.Summary = "" then i.Method + " " + i.Template else i.Summary)
               "inputSchema",
               JObj [ "type", JStr "object"
                      "properties", JObj(members |> List.map (fun (name, schema, _) -> name, schema))
                      "required", JArr(members |> List.choose (fun (name, _, required) -> if required then Some(JStr name) else None)) ] ]
    JObj [ "tools", JArr(List.map tool operations) ]
