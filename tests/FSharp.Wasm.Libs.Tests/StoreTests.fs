/// The tests of FSharp.Wasm.Store: the memory store and its prefix, the debounced autosave, the versioned envelope, and the SurrealDB store against a fake server (the statements it sends are checked
/// to the letter; `tools/surreal` runs the same statements in a real SurrealDB engine).  Written with Wasmecto, run under .NET and as WebAssembly GC.
module FSharp.Wasm.Libs.StoreTests

open Wasmecto
open FSharp.Wasm.Data
open FSharp.Wasm.Store

/// What a store answered, made into a value: every store of the tests answers at once.
let private answer (run: (Result<'a, string> -> unit) -> unit) : Result<'a, string> =
    let box : Result<'a, string> option ref = ref None
    run (fun r -> box.Value <- Some r)
    match box.Value with
    | Some r -> r
    | None -> Error "no answer"

let private load (s: Store) (key: string) = answer (s.Load key)
let private save (s: Store) (key: string) (text: string) = answer (s.Save key text)
let private keys (s: Store) (prefix: string) = answer (s.Keys prefix)

let memory =
    testList "Store: memory" [
        testCase "a document is saved, loaded, replaced and removed; a key that is not there has no text" <| fun () ->
            let s = Store.memory ()
            Expect.equal (load s "a") (Ok None) "nothing yet"
            Expect.equal (save s "a" "one") (Ok()) "saved"
            Expect.equal (load s "a") (Ok(Some "one")) "loaded"
            save s "a" "two" |> ignore
            Expect.equal (load s "a") (Ok(Some "two")) "replaced"
            Expect.equal (answer (s.Remove "a")) (Ok()) "removed"
            Expect.equal (load s "a") (Ok None) "gone"
            Expect.equal (answer (s.Remove "a")) (Ok()) "removing what is not there is no failure"
        testCase "the keys with a prefix, in order" <| fun () ->
            let s = Store.memory ()
            for k in [ "plan/b"; "plan/a"; "notes/x"; "plan/c" ] do save s k "t" |> ignore
            Expect.equal (keys s "plan/") (Ok [ "plan/a"; "plan/b"; "plan/c" ]) "the plans, sorted"
            Expect.equal (keys s "") (Ok [ "notes/x"; "plan/a"; "plan/b"; "plan/c" ]) "all"
        testCase "a prefixed store keeps to its prefix: two applications in one store do not meet" <| fun () ->
            let shared = Store.memory ()
            let a, b = Store.prefixed "accounting/" shared, Store.prefixed "saas/" shared
            save a "doc" "A" |> ignore
            save b "doc" "B" |> ignore
            Expect.equal (load a "doc", load b "doc") (Ok(Some "A"), Ok(Some "B")) "each its own"
            Expect.equal (load shared "accounting/doc") (Ok(Some "A")) "under the prefix in the store below"
            Expect.equal (keys a "") (Ok [ "doc" ]) "its keys without the prefix"
        testCase "a store that is not there says why on every operation" <| fun () ->
            let s = Store.unavailable "private window"
            Expect.equal (load s "a") (Error "private window") "load"
            Expect.equal (save s "a" "x") (Error "private window") "save"
            Expect.equal (keys s "") (Error "private window") "keys"
    ]

let autosave =
    testList "Store: autosave" [
        testCase "a document that was not changed is not written; one that was is written once, when it has been quiet" <| fun () ->
            let s = Store.memory ()
            let a = Autosaver(s, "doc", 400.0, 2000.0, 0)
            let encoded = ref 0
            let encode () = encoded.Value <- encoded.Value + 1; "text"
            a.Observe(0, 100.0, encode)
            Expect.equal (a.State, a.Writes) (Clean, 0) "nothing changed"
            a.Observe(1, 1000.0, encode); a.Observe(2, 1100.0, encode); a.Observe(3, 1200.0, encode)
            Expect.equal a.State Waiting "changes wait"
            a.Observe(3, 1500.0, encode)
            Expect.equal (a.Writes, encoded.Value) (0, 0) "300 ms after the last change is not quiet enough, and nothing is encoded yet"
            a.Observe(3, 1600.0, encode)
            Expect.equal (a.Writes, encoded.Value, a.State) (1, 1, Saved) "400 ms: written once, encoded once"
            Expect.equal (load s "doc") (Ok(Some "text")) "and it is in the store"
            a.Observe(3, 5000.0, encode)
            Expect.equal a.Writes 1 "nothing more to write"
        testCase "a person who changes the document without a pause is saved after the longest wait" <| fun () ->
            let s = Store.memory ()
            let a = Autosaver(s, "doc", 400.0, 2000.0, 0)
            let mutable stamp = 0
            for t in 0 .. 29 do
                stamp <- stamp + 1
                a.Observe(stamp, 1000.0 + float t * 100.0, fun () -> "t" + string stamp)
            Expect.isTrue (a.Writes >= 1) "written during the typing"
            Expect.isTrue (a.Writes <= 2) "and not on every change"
        testCase "Flush writes what waits at once; a failure is a state, and the next change tries again; Reset makes a loaded document clean" <| fun () ->
            let s = Store.memory ()
            let a = Autosaver(s, "doc", 400.0, 2000.0, 0)
            a.Observe(1, 10.0, fun () -> "x")
            a.Flush(fun () -> "flushed")
            Expect.equal (load s "doc") (Ok(Some "flushed")) "flushed"
            let broken = Autosaver(Store.unavailable "quota", "doc", 100.0, 1000.0, 0)
            broken.Observe(1, 0.0, fun () -> "x"); broken.Observe(1, 200.0, fun () -> "x")
            Expect.equal broken.State (Failed "quota") "the failure is told"
            broken.Observe(2, 300.0, fun () -> "y")
            Expect.equal broken.State Waiting "and a change waits again"
            a.Reset(5)
            a.Observe(5, 9999.0, fun () -> "never")
            Expect.equal a.State Clean "a document that was loaded is clean"
    ]

let envelope =
    testList "Store: envelope" [
        testCase "a document is wrapped with its kind and version and read back" <| fun () ->
            let text = Envelope.wrap "accounting.plan" 2 (JObj [ "n", JNum 3.0 ])
            Expect.equal (Envelope.unwrap "accounting.plan" 2 text) (Ok(2, JObj [ "n", JNum 3.0 ])) "round trip"
            Expect.equal (Envelope.unwrap "accounting.plan" 5 text |> Result.map fst) (Ok 2) "an older version is read, and told"
        testCase "another kind, a newer version, something that is not JSON and an incomplete envelope are refused with a reason" <| fun () ->
            let text = Envelope.wrap "accounting.plan" 3 JNull
            let why r = (match r with Error e -> e | Ok _ -> "")
            Expect.stringContains (why (Envelope.unwrap "saas.workspace" 9 text)) "not a saas.workspace" "kind"
            Expect.stringContains (why (Envelope.unwrap "accounting.plan" 2 text)) "version 3" "newer"
            Expect.stringContains (why (Envelope.unwrap "accounting.plan" 2 "{")) "not JSON" "garbage"
            Expect.stringContains (why (Envelope.unwrap "accounting.plan" 2 "{\"kind\":\"accounting.plan\"}")) "no kind, version or body" "incomplete"
    ]

/// A server that is a function: it records the requests and answers each with the next scripted response.
let private fake (responses: Result<int * string, string> list) : Surreal.Http * (string * string * (string * string) list * string) ResizeArray =
    let seen = ResizeArray<string * string * (string * string) list * string>()
    let queue = ref responses
    let http (m: string) (url: string) (headers: (string * string) list) (body: string) (k: Result<int * string, string> -> unit) : unit =
        seen.Add((m, url, headers, body))
        match queue.Value with
        | r :: rest -> queue.Value <- rest; k r
        | [] -> k (Error "no more scripted answers")
    http, seen

let private config : Surreal.Config =
    { Url = "http://db.example:8000/"; Namespace = "app"; Database = "accounting"; Table = "doc"; Auth = Surreal.Basic("root", "secret") }

/// The answer of the server to a request: the definition of the table first (the store sends it with every request), then the rows of the statement.
let private ok (rows: string) = Ok(200, "[{\"time\":\"20µs\",\"status\":\"OK\",\"result\":null},{\"time\":\"120µs\",\"status\":\"OK\",\"result\":" + rows + "}]")

let surreal =
    testList "Store: SurrealDB" [
        testCase "base64 of the credentials: the vectors of RFC 4648, and text that is not ASCII is refused" <| fun () ->
            Expect.equal (Surreal.base64 "") (Some "") "empty"
            Expect.equal (Surreal.base64 "M") (Some "TQ==") "one"
            Expect.equal (Surreal.base64 "Ma") (Some "TWE=") "two"
            Expect.equal (Surreal.base64 "Man") (Some "TWFu") "three"
            Expect.equal (Surreal.base64 "root:secret") (Some "cm9vdDpzZWNyZXQ=") "credentials"
            Expect.equal (Surreal.base64 "ü:x") None "not ASCII"
        testCase "a record id is the table and the key between angle brackets; a key that cannot be one is refused" <| fun () ->
            Expect.equal (Surreal.recordId "doc" "accounting/plan-1") (Ok "doc:⟨accounting/plan-1⟩") "any other character is fine"
            Expect.isTrue (match Surreal.recordId "doc" "a⟩b" with Error _ -> true | Ok _ -> false) "the closing bracket"
            Expect.isTrue (match Surreal.recordId "doc" "a\nb" with Error _ -> true | Ok _ -> false) "a control character"
            Expect.isTrue (match Surreal.recordId "doc" "" with Error _ -> true | Ok _ -> false) "empty"
        testCase "Save sends one UPSERT with the key and the text as string literals, to /sql, with the namespace, the database and the credentials" <| fun () ->
            let http, seen = fake [ ok "[{\"id\":\"doc:⟨k⟩\",\"key\":\"k\",\"text\":\"t\"}]" ]
            let s = Surreal.store config http
            Expect.equal (save s "k" "say \"hi\"\n") (Ok()) "saved"
            let m, url, headers, body = seen.[0]
            Expect.equal (m, url) ("POST", "http://db.example:8000/sql") "the endpoint (a slash at the end of the address is not doubled)"
            Expect.equal body "DEFINE TABLE IF NOT EXISTS doc; UPSERT doc:⟨k⟩ CONTENT { key: \"k\", text: \"say \\\"hi\\\"\\n\" };" "the table is defined first, then the statement, to the letter"
            Expect.isTrue (headers |> List.contains ("Surreal-NS", "app") && headers |> List.contains ("Surreal-DB", "accounting")) "namespace and database"
            Expect.isTrue (headers |> List.contains ("NS", "app") && headers |> List.contains ("DB", "accounting")) "and for the servers of version 1"
            Expect.isTrue (headers |> List.contains ("Authorization", "Basic cm9vdDpzZWNyZXQ=")) "basic authentication"
            Expect.isTrue (headers |> List.contains ("Accept", "application/json")) "JSON back"
        testCase "Load selects the text of the record: the text when there is a row, none when there is not" <| fun () ->
            let http, seen = fake [ ok "[{\"text\":\"hello\"}]"; ok "[]" ]
            let s = Surreal.store config http
            Expect.equal (load s "k") (Ok(Some "hello")) "found"
            Expect.equal (load s "k") (Ok None) "not found"
            let _, _, _, body = seen.[0]
            Expect.equal body "DEFINE TABLE IF NOT EXISTS doc; SELECT text FROM doc:⟨k⟩;" "the statement"
        testCase "Remove deletes the record; Keys lists the keys of the table with a prefix, in order" <| fun () ->
            let http, seen = fake [ ok "[]"; ok "[{\"key\":\"plan/b\"},{\"key\":\"notes\"},{\"key\":\"plan/a\"}]" ]
            let s = Surreal.store config http
            Expect.equal (answer (s.Remove "k")) (Ok()) "removed"
            Expect.equal (keys s "plan/") (Ok [ "plan/a"; "plan/b" ]) "the plans"
            let bodies = seen |> Seq.map (fun (_, _, _, b) -> b) |> List.ofSeq
            Expect.equal bodies [ "DEFINE TABLE IF NOT EXISTS doc; DELETE doc:⟨k⟩;"; "DEFINE TABLE IF NOT EXISTS doc; SELECT key FROM doc;" ] "the statements"
        testCase "what goes wrong is said: a statement that failed, a request that the server refused, a server that cannot be reached, an answer that is no JSON, a key that is no record id" <| fun () ->
            let why r = (match r with Error e -> e | Ok _ -> "")
            let failed = Ok(200, "[{\"time\":\"1ms\",\"status\":\"OK\",\"result\":null},{\"time\":\"1ms\",\"status\":\"ERR\",\"detail\":\"The record 'doc:k' is malformed\"}]")
            let refused = Ok(401, "{\"code\":401,\"details\":\"Authentication failed\",\"description\":\"Your authentication details are invalid. Reauthenticate with valid authentication details and try again.\",\"information\":\"There was a problem with authentication\"}")
            let http, seen = fake [ failed; refused; Error "connection refused"; Ok(502, "<html>bad gateway</html>") ]
            let s = Surreal.store config http
            Expect.stringContains (why (load s "k")) "is malformed" "a statement that failed"
            Expect.stringContains (why (load s "k")) "authentication details are invalid" "a request that was refused"
            Expect.stringContains (why (load s "k")) "cannot be reached: connection refused" "no server"
            Expect.stringContains (why (load s "k")) "502" "not JSON"
            let before = seen.Count
            Expect.stringContains (why (load s "a⟩b")) "cannot hold" "a key that is no record id"
            Expect.equal seen.Count before "and no request is made for it"
        testCase "a table that is no name of a table makes a store that says so, and a bearer token is sent as it is" <| fun () ->
            let http, seen = fake [ ok "[]" ]
            let broken = Surreal.store { config with Table = "do c" } http
            Expect.isTrue (match load broken "k" with Error e -> e.Contains "no name of a table" | Ok _ -> false) "refused"
            Expect.equal seen.Count 0 "without a request"
            let s = Surreal.store { config with Auth = Surreal.Bearer "tok" } http
            load s "k" |> ignore
            let _, _, headers, _ = seen.[0]
            Expect.isTrue (headers |> List.contains ("Authorization", "Bearer tok")) "bearer"
    ]

let projects =
    testList "Store: projects" [
        testCase "ids and names are not given twice" <| fun () ->
            let meta id name : ProjectMeta = { Id = id; Name = name; Info = ""; Size = 0; Created = 0L; Modified = 0L }
            let items = [ meta "p4" "Plan"; meta "p2" "Plan 2" ]
            Expect.equal (Projects.nextId items) "p5" "above the largest"
            Expect.equal (Projects.numbered "Plan" items) "Plan 3" "the next free number"
            Expect.equal (Projects.numbered "Notes" items) "Notes" "free"
        testCase "the index is kept in a store, searched and ordered" <| fun () ->
            let meta id name at : ProjectMeta = { Id = id; Name = name; Info = "docs/" + name + ".md"; Size = 3; Created = 1L; Modified = at }
            let library =
                { Projects.empty with Current = "p1" }
                |> Projects.upsert (meta "p1" "Roadmap" 10L)
                |> Projects.upsert (meta "p2" "Notes" 30L)
                |> Projects.upsert (meta "p1" "Roadmap" 20L)
            let store = Store.memory ()
            let mutable loaded = None
            Projects.load store (fun r -> Expect.equal r (Ok Projects.empty) "nothing yet")
            Projects.save store library (fun _ -> ())
            Projects.load store (fun r -> loaded <- Some r)
            Expect.equal loaded (Some(Ok library)) "read back"
            Expect.equal (Projects.visible "" library |> List.map (fun m -> m.Id)) [ "p2"; "p1" ] "newest first"
            Expect.equal (Projects.visible "DOCS/road" library |> List.map (fun m -> m.Id)) [ "p1" ] "by info, any case"
            Expect.equal (Projects.remove "p1" library).Current "" "the open one went"
        testCase "a time has its calendar form" <| fun () ->
            Expect.equal (Dates.stamp 1798156800000L) "2026-12-25 00:00" "midnight"
            Expect.equal (Dates.stamp 951827340000L) "2000-02-29 12:29" "leap day"
            Expect.equal (Dates.stamp 0L) "" "not known"
    ]

/// A store that answers when the test says so, as IndexedDB and a server do: every answer waits in a queue until `release` is called.
let private later (inner: Store) : Store * (unit -> unit) =
    let queue : (unit -> unit) list ref = ref []
    let delayed (k: 'a -> unit) : 'a -> unit = fun r -> queue.Value <- queue.Value @ [ (fun () -> k r) ]
    let release () =
        let waiting = queue.Value
        queue.Value <- []
        for answer in waiting do answer ()
    { inner with
        Load = fun key k -> inner.Load key (delayed k)
        Save = fun key text k -> inner.Save key text (delayed k)
        Remove = fun key k -> inner.Remove key (delayed k)
        Keys = fun prefix k -> inner.Keys prefix (delayed k) }, release

let document =
    testList "Store: document" [
        testCase "a document that was never saved is opened as it is, and saved after a quiet moment, once" <| fun () ->
            let s = Store.memory ()
            let version = ref 0
            let told = ref []
            let d = Document(s, "plan", "plan", 400.0, 4000.0, (fun () -> version.Value), (fun () -> "v" + string version.Value), (fun _ -> Error "not here"), (fun t -> told.Value <- t :: told.Value))
            d.Open()
            Expect.isTrue d.Ready "nothing saved: ready"
            d.Frame 100.0
            Expect.equal d.Writes 0 "no change, no write"
            version.Value <- 1
            d.Frame 200.0; d.Frame 500.0
            Expect.equal d.Writes 0 "not quiet yet"
            d.Frame 700.0
            Expect.equal (d.Writes, load s "plan") (1, Ok(Some "v1")) "written once"
            Expect.equal told.Value [] "and nothing to tell"
        testCase "what was saved goes to restore, which makes it the document's clean state: opening is no change" <| fun () ->
            let s = Store.memory ()
            save s "plan" "saved text" |> ignore
            let restored = ref ""
            let version = ref 0
            let d = Document(s, "plan", "plan", 400.0, 4000.0, (fun () -> version.Value), (fun () -> "new"), (fun t -> restored.Value <- t; version.Value <- 7; Ok()), ignore)
            d.Open()
            Expect.equal restored.Value "saved text" "handed over"
            d.Frame 1000.0; d.Frame 5000.0
            Expect.equal (d.Writes, load s "plan") (0, Ok(Some "saved text")) "the stamp that restore made is the clean one: nothing is written"
        testCase "a text that cannot be opened is kept as <key>.refused, told once with the reason, and the next change saves over the key and not over the copy" <| fun () ->
            let s = Store.memory ()
            save s "plan" "from the future" |> ignore
            let told = ref []
            let version = ref 0
            let d = Document(s, "plan", "plan", 400.0, 4000.0, (fun () -> version.Value), (fun () -> "mine"), (fun _ -> Error "A newer version wrote it."), (fun t -> told.Value <- t :: told.Value))
            d.Open()
            Expect.equal (load s "plan.refused") (Ok(Some "from the future")) "kept"
            Expect.equal told.Value [ "A newer version wrote it. The saved text is kept as plan.refused." ] "told, with where it is"
            version.Value <- 1
            d.Frame 0.0; d.Frame 1000.0
            Expect.equal (load s "plan", load s "plan.refused") (Ok(Some "mine"), Ok(Some "from the future")) "the key has the new document, the copy is untouched"
        testCase "nothing is saved before the load has answered: what a store that answers later holds is not written over" <| fun () ->
            let inner = Store.memory ()
            save inner "plan" "the saved one" |> ignore
            let s, release = later inner
            let version = ref 0
            let restored = ref []
            let d = Document(s, "plan", "plan", 400.0, 4000.0, (fun () -> version.Value), (fun () -> "started anew"), (fun t -> restored.Value <- t :: restored.Value; Error "Steps had been taken already."), ignore)
            d.Open()
            version.Value <- 1                                       // the person did something while the store was answering
            d.Frame 0.0; d.Frame 2000.0
            Expect.isFalse d.Ready "not ready"
            Expect.equal (d.Writes, load inner "plan") (0, Ok(Some "the saved one")) "nothing was written"
            release ()
            Expect.isTrue d.Ready "the answer came"
            Expect.equal (load inner "plan.refused") (Ok(Some "the saved one")) "it was refused (steps had been taken) and so it is kept"
            d.Frame 3000.0; d.Frame 4000.0
            release ()
            Expect.equal (load inner "plan") (Ok(Some "started anew")) "and now the new document is saved"
        testCase "a load that fails blocks the document: it says so, and it never saves over what it could not read" <| fun () ->
            let broken = { Store.memory () with Load = fun _ k -> k (Error "the disk is gone") }
            let told = ref []
            let version = ref 0
            let d = Document(broken, "plan", "plan", 400.0, 4000.0, (fun () -> version.Value), (fun () -> "x"), (fun _ -> Ok()), (fun t -> told.Value <- t :: told.Value))
            d.Open()
            version.Value <- 1
            d.Frame 0.0; d.Frame 5000.0; d.Leave()
            Expect.isTrue d.Blocked "blocked"
            Expect.equal d.Writes 0 "not a write"
            Expect.equal told.Value [ "The saved plan could not be read: the disk is gone. It is not saved over." ] "told once"
        testCase "a save that fails is told once, and taken back when a save has gone through; Leave writes what waits" <| fun () ->
            let inner = Store.memory ()
            let failing = ref true
            let s = { inner with Save = fun key text k -> if failing.Value then k (Error "the quota is spent") else inner.Save key text k }
            let version = ref 0
            let told = ref []
            let d = Document(s, "plan", "plan", 400.0, 4000.0, (fun () -> version.Value), (fun () -> "v" + string version.Value), (fun _ -> Ok()), (fun t -> told.Value <- t :: told.Value))
            d.Open()
            version.Value <- 1
            d.Frame 0.0; d.Frame 500.0; d.Frame 600.0; d.Frame 700.0
            Expect.equal told.Value [ "The plan could not be saved: the quota is spent." ] "told once, not on every frame"
            failing.Value <- false
            version.Value <- 2
            d.Frame 1000.0; d.Frame 1500.0
            Expect.equal (load inner "plan") (Ok(Some "v2")) "the next change is written"
            d.Frame 1600.0
            Expect.equal told.Value [ ""; "The plan could not be saved: the quota is spent." ] "and the notice is taken back"
            version.Value <- 3
            d.Frame 2000.0
            d.Leave()
            Expect.equal (load inner "plan") (Ok(Some "v3")) "Leave wrote what was waiting"
    ]

let suites : Test list = [ memory; autosave; document; envelope; surreal; projects ]
