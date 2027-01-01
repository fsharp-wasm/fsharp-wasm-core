/// The tests of `Persist.JsonTree` and of FSharp.Wasm.Api: codecs, routes, a server and a client that share the contracts.  Under .NET and as WebAssembly GC.
module FSharp.Wasm.Libs.ApiTests

open Wasmecto
open FSharp.Wasm.Data
open FSharp.Wasm.Persist
open FSharp.Wasm.Api

let private tree (text: string) =
    match JsonTree.parse text with
    | Ok t -> t
    | Error e -> failwith e

let private written (r: Result<JsonTree, string>) =
    match r with
    | Ok t -> JsonTree.stringify t
    | Error e -> "error: " + e

let private changes (older: JsonTree) (newer: JsonTree) =
    let text = JsonTree.stringify
    JsonTree.diff older newer
    |> List.map (fun (place, change) ->
        match change with
        | Added v -> place + " + " + text v
        | Removed v -> place + " - " + text v
        | Changed(a, b) -> place + " " + text a + " > " + text b)

let private document = """{"name":"Lusaka","lines":[{"sku":"a","qty":1},{"sku":"b","qty":2}],"a/b":{"~":true}}"""

let jsonTree =
    testList "Persist.JsonTree" [
        testCase "text there and back, members by key, the last of two equal keys" <| fun () ->
            Expect.equal (JsonTree.stringify (tree """{"b":[1,null,true,"x"],"a":{},"b":2}""")) """{"a":{},"b":2}""" "canonical"
            Expect.isTrue (tree """{"x":1,"y":2}""" = tree """{"y":2,"x":1}""") "equal whatever the order"
        testCase "places are JSON pointers, with ~0 and ~1" <| fun () ->
            let t = tree document
            let at (p: string) = JsonTree.tryFind p t |> Option.map JsonTree.stringify
            Expect.equal (at "/lines/1/sku", at "/a~1b/~0", at "/lines/2", at "/lines/01", at "nope") (Some "\"b\"", Some "true", None, None, None) "found"
            Expect.equal (at "") (Some(JsonTree.stringify t)) "the whole"
        testCase "a write gives a new value; the old one is as it was" <| fun () ->
            let t = tree """{"xs":[1,2,3],"o":{"k":1}}"""
            Expect.equal (written (JsonTree.set "/xs/1" (JsonTree.Num 9.0) t)) """{"o":{"k":1},"xs":[1,9,3]}""" "replace"
            Expect.equal (written (JsonTree.set "/xs/-" (JsonTree.Num 4.0) t)) """{"o":{"k":1},"xs":[1,2,3,4]}""" "append"
            Expect.equal (written (JsonTree.set "/o/new" JsonTree.Null t)) """{"o":{"k":1,"new":null},"xs":[1,2,3]}""" "a new member"
            Expect.equal (written (JsonTree.remove "/xs/0" t)) """{"o":{"k":1},"xs":[2,3]}""" "from the front"
            Expect.equal (written (JsonTree.remove "/o/k" t)) """{"o":{},"xs":[1,2,3]}""" "a member"
            Expect.equal (JsonTree.stringify t) """{"o":{"k":1},"xs":[1,2,3]}""" "untouched"
        testCase "what cannot be written is refused" <| fun () ->
            let t = tree """{"xs":[1]}"""
            let refused (r: Result<JsonTree, string>) = Result.isError r
            Expect.isTrue (refused (JsonTree.set "/xs/3" JsonTree.Null t)) "past the end"
            Expect.isTrue (refused (JsonTree.set "/no/x" JsonTree.Null t)) "no holder"
            Expect.isTrue (refused (JsonTree.set "/xs/0/x" JsonTree.Null t)) "into a number"
            Expect.isTrue (refused (JsonTree.remove "/nothing" t)) "nothing to remove"
            Expect.isTrue (refused (JsonTree.set "xs" JsonTree.Null t)) "no pointer"
        testCase "merge patch as RFC 7386 has it" <| fun () ->
            let merged (target: string) (patch: string) = JsonTree.stringify (JsonTree.merge (tree patch) (tree target))
            Expect.equal (merged """{"a":"b","c":{"d":"e","f":"g"}}""" """{"a":"z","c":{"f":null}}""") """{"a":"z","c":{"d":"e"}}""" "the example of the RFC"
            Expect.equal (merged """{"a":[1,2]}""" """{"a":[3]}""") """{"a":[3]}""" "arrays are replaced"
            Expect.equal (merged """[1]""" """{"a":{"b":null}}""") """{"a":{}}""" "an object over what is none"
        testCase "diff names the places that differ and no more" <| fun () ->
            let older = tree document
            let newer =
                older
                |> JsonTree.set "/lines/1/qty" (JsonTree.Num 5.0)
                |> Result.bind (JsonTree.set "/lines/-" (tree """{"sku":"c"}"""))
                |> Result.bind (JsonTree.remove "/a~1b")
                |> Result.defaultValue older
            Expect.equal (changes older newer) [ "/a~1b - {\"~\":true}"; "/lines/1/qty 2 > 5"; "/lines/2 + {\"sku\":\"c\"}" ] "the places"
            Expect.equal (changes older older) [] "the same"
            Expect.equal (changes older (tree document)) [] "equal content built apart"
    ]

type Stage =
    | Open
    | Done

type Line = { Sku: string; Qty: int; Note: string option }

type Order = { Id: int; Stage: Stage; Lines: Line list; Paid: bool }

type Shape =
    | Point
    | Circle of float
    | Box of Line

let private stage : Codec<Stage> = Codec.choice [ "open", Open; "done", Done ]

let private line : Codec<Line> =
    Codec.record<Line> {
        let! sku = Codec.field "sku" (Codec.string |> Codec.refine "a text that is not empty" (fun s -> s <> "")) _.Sku
        and! qty = Codec.field "qty" Codec.int _.Qty
        and! note = Codec.optional "note" Codec.string _.Note
        return { Sku = sku; Qty = qty; Note = note }
    }

let private order : Codec<Order> =
    Codec.record<Order> {
        let! id = Codec.field "id" Codec.int _.Id
        and! stage = Codec.field "stage" stage _.Stage
        and! lines = Codec.field "lines" (Codec.list line) _.Lines
        and! paid = Codec.withDefault "paid" Codec.bool false _.Paid
        return { Id = id; Stage = stage; Lines = lines; Paid = paid }
    }

let private shape : Codec<Shape> =
    Codec.union "kind" [
        Codec.case "point" Codec.unit (fun () -> Point) (function Point -> Some() | _ -> None)
        Codec.case "circle" Codec.float Circle (function Circle r -> Some r | _ -> None)
        Codec.case "box" line Box (function Box l -> Some l | _ -> None)
    ]

let private one = { Id = 7; Stage = Open; Lines = [ { Sku = "a"; Qty = 2; Note = None } ]; Paid = false }

let codecs =
    testList "Api.Codec" [
        testCase "a record there and back; None is not written" <| fun () ->
            let text = Codec.print order one
            Expect.equal text """{"id":7,"stage":"open","lines":[{"sku":"a","qty":2}],"paid":false}""" "written"
            Expect.equal (Codec.parse order text) (Ok one) "read"
        testCase "every problem is said, each with its place" <| fun () ->
            match Codec.parse order """{"stage":"gone","lines":[{"sku":"a","qty":1},{"sku":"","qty":1.5}]}""" with
            | Ok _ -> Expect.isTrue false "it must not be read"
            | Error issues ->
                Expect.equal (issues |> List.map (fun i -> i.At)) [ "/id"; "/stage"; "/lines/1/sku"; "/lines/1/qty" ] "places"
        testCase "what is left out takes its default, members not named are ignored" <| fun () ->
            Expect.equal (Codec.parse order """{"id":7,"stage":"done","lines":[],"since":2027}""") (Ok { Id = 7; Stage = Done; Lines = []; Paid = false }) "read"
        testCase "text that is no JSON is one issue" <| fun () ->
            Expect.isTrue (match Codec.parse order "{" with Error [ i ] -> i.At = "" | _ -> false) "refused"
        testCase "whole numbers stay whole" <| fun () ->
            Expect.equal (Codec.parse Codec.int64 "9007199254740991") (Ok 9007199254740991L) "the largest a JSON number holds"
            Expect.isTrue (Result.isError (Codec.parse Codec.int64 "9007199254740994")) "beyond it"
            Expect.isTrue (Result.isError (Codec.parse Codec.int "2147483648")) "past 32 bits"
        testCase "a union names its case beside the members" <| fun () ->
            let there (v: Shape) = Codec.print shape v
            Expect.equal (there Point) """{"kind":"point"}""" "no data"
            Expect.equal (there (Circle 1.5)) """{"kind":"circle","value":1.5}""" "a number"
            Expect.equal (there (Box { Sku = "b"; Qty = 1; Note = None })) """{"kind":"box","sku":"b","qty":1}""" "a record"
            for v in [ Point; Circle 1.5; Box { Sku = "b"; Qty = 1; Note = Some "n" } ] do
                Expect.equal (Codec.parse shape (there v)) (Ok v) "back"
            Expect.isTrue (match Codec.parse shape """{"kind":"star"}""" with Error [ i ] -> i.At = "/kind" | _ -> false) "no case"
        testCase "map, array, nullable" <| fun () ->
            Expect.equal (Codec.parse (Codec.map Codec.int) """{"x":1,"y":2}""") (Ok [ "x", 1; "y", 2 ]) "map"
            Expect.equal (Codec.print (Codec.array (Codec.nullable Codec.int)) [| Some 1; None |]) "[1,null]" "array"
        testCase "the schema comes from the same definition" <| fun () ->
            Expect.equal (Json.stringify line.Schema) """{"type":"object","properties":{"sku":{"type":"string"},"qty":{"type":"integer","format":"int32"},"note":{"type":"string"}},"required":["sku","qty"]}""" "object"
        testCase "a merge patch is read by the codec, so it cannot make what is not an order" <| fun () ->
            let patched (patch: string) = Codec.patch order (Json.tryParse patch |> Option.get) one
            Expect.equal (patched """{"paid":true}""") (Ok { one with Paid = true }) "changed"
            Expect.isTrue (Result.isError (patched """{"stage":null}""")) "a member that has to be there"
    ]

// ───────────────────────────── an API: contracts, a server over them, a client over the server ─────────────────────────────
let private getOrder = Endpoint.get "getOrder" (Route.one "/api/orders/{id}" Param.int) order |> Endpoint.summary "One order"
let private findOrders =
    Endpoint.get "findOrders" (Route.two "/api/orders?stage={stage}&sku={sku}" (Param.optional (Param.choice [ "open", Open; "done", Done ])) (Param.optional Param.text)) (Codec.list order)
let private addOrder = Endpoint.post "addOrder" (Route.at "/api/orders") order order |> Endpoint.status 201
let private patchOrder = Endpoint.patch "patchOrder" (Route.one "/api/orders/{id}" Param.int) order
let private dropOrder = Endpoint.delete "dropOrder" (Route.one "/api/orders/{id}" Param.int) Codec.unit
let private tagged = Endpoint.get "tagged" (Route.one "/api/tags/{tag}" Param.text) Codec.string

/// The server's side: the orders in a list the handlers close over, who asks as the context.
let private handlers () : Handler<string> list =
    let mutable orders = [ one ]
    let find (id: int) = orders |> List.tryFind (fun o -> o.Id = id)
    let store (o: Order) = orders <- o :: (orders |> List.filter (fun x -> x.Id <> o.Id))
    [ Api.on getOrder (fun _ id () -> match find id with Some o -> Ok o | None -> Error Fault.notFound)
      Api.on findOrders (fun _ (stage, sku) () ->
        orders
        |> List.filter (fun o -> (match stage with Some s -> o.Stage = s | None -> true))
        |> List.filter (fun o -> (match sku with Some s -> o.Lines |> List.exists (fun l -> l.Sku = s) | None -> true))
        |> Ok)
      Api.on addOrder (fun who () o ->
        if who <> "clerk" then Error Fault.forbidden
        elif (find o.Id).IsSome then Error(Fault.conflict "there is an order with this id")
        else
            store o
            Ok o)
      Api.on patchOrder (fun _ id changes ->
        match find id with
        | None -> Error Fault.notFound
        | Some o ->
            match Codec.patch order changes o with
            | Ok next ->
                store next
                Ok next
            | Error issues -> Error(Fault.invalid "the patch does not fit" issues))
      Api.on dropOrder (fun _ id () ->
        orders <- orders |> List.filter (fun o -> o.Id <> id)
        Ok())
      Api.on tagged (fun _ tag () -> Ok tag) ]

/// A transport that calls the server in the same process, as HTTP would: the url split into path and query.
let private inProcess (served: Handler<string> list) (who: string) : Transport =
    fun httpMethod url _ body k ->
        let at = url.IndexOf '?'
        let path = if at < 0 then url else url.Substring(0, at)
        let query =
            if at < 0 then []
            else
                url.Substring(at + 1).Split('&')
                |> Array.map (fun pair -> let i = pair.IndexOf '=' in pair.Substring(0, i), pair.Substring(i + 1))
                |> List.ofArray
        match Api.serve served who { Method = httpMethod; Path = path; Query = query; Body = body } with
        | Some reply -> k (Ok(reply.Status, reply.Body))
        | None -> k (Ok(404, """{"error":"not found"}"""))

let private answered (client: Client) (endpoint: Endpoint<'A, 'I, 'O>) (args: 'A) (input: 'I) : Result<'O, Fault> =
    let mutable answer = Error(Fault.create 0 "no answer")
    Client.call client endpoint args input (fun r -> answer <- r)
    answer

let private statusOf (r: Result<'T, Fault>) =
    match r with
    | Ok _ -> 200
    | Error f -> f.Status

let api =
    testList "Api: server and client over one contract" [
        testCase "what the client sends is what the handler gets" <| fun () ->
            let client = Client.create (inProcess (handlers ()) "clerk") ""
            Expect.equal (answered client getOrder 7 ()) (Ok one) "get"
            let two = { one with Id = 8; Stage = Done }
            Expect.equal (answered client addOrder () two) (Ok two) "post"
            Expect.equal (answered client findOrders (Some Done, None) ()) (Ok [ two ]) "a query"
            Expect.equal (answered client findOrders (None, Some "a") () |> Result.map List.length) (Ok 2) "another"
            Expect.equal (answered client patchOrder 8 (JObj [ "paid", JBool true ]) |> Result.map (fun o -> o.Paid)) (Ok true) "patch"
            Expect.equal (answered client dropOrder 8 ()) (Ok()) "delete"
            Expect.equal (statusOf (answered client getOrder 8 ())) 404 "gone"
        testCase "refusals come back as faults with their status and places" <| fun () ->
            let served = handlers ()
            let client = Client.create (inProcess served "guest") ""
            Expect.equal (statusOf (answered client addOrder () { one with Id = 9 })) 403 "the context decides"
            Expect.equal (statusOf (answered (Client.create (inProcess served "clerk") "") addOrder () one)) 409 "there already"
            match answered client patchOrder 7 (JObj [ "lines", JStr "none" ]) with
            | Error f -> Expect.equal (f.Status, f.Issues |> List.map (fun i -> i.At)) (400, [ "/lines" ]) "the place"
            | Ok _ -> Expect.isTrue false "refused"
        testCase "texts in a path and a query are percent-encoded and come back" <| fun () ->
            let client = Client.create (inProcess (handlers ()) "clerk") ""
            let odd = "a/b c?d&e=f%g ü 🐘"
            Expect.equal (answered client tagged odd ()) (Ok odd) "path"
            Expect.equal (Url.encode "a b/ü") "a%20b%2F%C3%BC" "UTF-8"
            Expect.equal (Url.decode "100% a+b %C3%BC") "100% a+b ü" "a '%' of its own stays"
        testCase "what is no call of the API" <| fun () ->
            let served = handlers ()
            let status (httpMethod: string) (path: string) (query: (string * string) list) (body: string) =
                Api.serve served "clerk" { Method = httpMethod; Path = path; Query = query; Body = body } |> Option.map (fun r -> r.Status)
            Expect.equal (status "GET" "/api/nothing" [] "") None "not ours"
            Expect.equal (status "GET" "/api/orders/x" [] "") None "a text where a number stands is another path"
            Expect.equal (status "PUT" "/api/orders/7" [] "") (Some 405) "the path, not the method"
            Expect.equal (status "GET" "/api/orders" [ "stage", "lost" ] "") (Some 400) "a parameter that does not fit"
            Expect.equal (status "POST" "/api/orders" [] "{") (Some 400) "a body that is no JSON"
            Expect.equal (status "DELETE" "/api/orders/7" [] "") (Some 204) "no body"
        testCase "a client says when no answer arrived or the answer is something else" <| fun () ->
            let silent : Transport = fun _ _ _ _ k -> k (Error "offline")
            let page : Transport = fun _ _ _ _ k -> k (Ok(502, "<h1>Bad gateway</h1>"))
            let wrong : Transport = fun _ _ _ _ k -> k (Ok(200, "{}"))
            Expect.equal (statusOf (answered (Client.create silent "") getOrder 1 ())) 0 "offline"
            Expect.equal (answered (Client.create page "") getOrder 1 ()) (Error(Fault.create 502 "<h1>Bad gateway</h1>")) "not ours"
            Expect.isTrue (match answered (Client.create wrong "") getOrder 1 () with Error f -> f.Status = 200 && not f.Issues.IsEmpty | Ok _ -> false) "does not fit"
        testCase "an operation is called by name, as a model's tool call" <| fun () ->
            let served = handlers ()
            let invoked (name: string) (arguments: string) =
                let reply = Api.invoke served "clerk" name (Json.tryParse arguments |> Option.get)
                reply.Status, reply.Body
            Expect.equal (invoked "getOrder" """{"id":7}""") (200, Codec.print order one) "by name"
            Expect.equal (invoked "tagged" """{"tag":"a b"}""") (200, "\"a b\"") "a text as it is"
            Expect.equal (invoked "addOrder" """{"body":{"id":2,"stage":"open","lines":[]}}""" |> fst) 201 "with a body"
            Expect.equal (invoked "nothing" "{}" |> fst) 404 "no such operation"
        testCase "OpenAPI and tools from the same contracts" <| fun () ->
            let operations = handlers () |> List.map (fun h -> h.Info)
            let document = JsonTree.ofJson (Describe.openApi "Orders" "1" operations)
            let text (place: string) = JsonTree.tryFind place document |> Option.map JsonTree.stringify
            Expect.equal (text "/paths/~1api~1orders~1{id}/get/operationId") (Some "\"getOrder\"") "path and method"
            Expect.equal (text "/paths/~1api~1orders/get/parameters/0/in") (Some "\"query\"") "the query is not the path"
            Expect.equal (text "/paths/~1api~1orders/post/requestBody/content/application~1json/schema/required/0") (Some "\"id\"") "the body"
            Expect.isTrue ((text "/paths/~1api~1orders~1{id}/delete/responses/204").IsSome) "no content"
            let tools = JsonTree.ofJson (Describe.tools operations)
            Expect.equal (JsonTree.tryFind "/tools/0/inputSchema/required/0" tools |> Option.map JsonTree.stringify) (Some "\"id\"") "a tool's input"
    ]

let private form =
    testList "Api.Form" [
        testCase "fields are written percent-encoded and read back" <| fun () ->
            let fields = [ "a b", "x&y=z"; "ü", "100% + 1"; "a b", "" ]
            Expect.equal (Form.encode fields) "a%20b=x%26y%3Dz&%C3%BC=100%25%20%2B%201&a%20b=" "written"
            Expect.equal (Form.decode (Form.encode fields)) fields "read back, in order, twice the same name"
        testCase "what a browser or a provider sends" <| fun () ->
            Expect.equal (Form.decode "?q=a+b&flag&&n=1=2&%2B=%2b") [ "q", "a b"; "flag", ""; "n", "1=2"; "+", "+" ] "'?', '+', no '=', an empty pair"
            Expect.equal (Form.decode "") [] "nothing"
        testCase "fields added to an address" <| fun () ->
            Expect.equal (Form.query "/a" [ "x", "1" ]) "/a?x=1" "the first"
            Expect.equal (Form.query "/a?x=1" [ "y", "2" ]) "/a?x=1&y=2" "more"
            Expect.equal (Form.query "/a" []) "/a" "none"
    ]

let suites = [ jsonTree; codecs; api; form ]
