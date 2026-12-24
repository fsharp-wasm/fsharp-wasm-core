namespace FSharp.Wasm.Store

open FSharp.Wasm.Data

/// SurrealDB as a store: a document is a record `table:⟨key⟩` with the fields `key` and `text`.  The store talks to the server's HTTP endpoint `/sql` through any function that can make a request
/// (`Http`: `fetch` in a browser, `HttpClient` on a desktop, a fake in a test), so the library depends on no client and runs as WebAssembly GC.  It uses `UPSERT`, `SELECT` and `DELETE` of
/// SurrealQL 2 and 3 (the record id is written as a literal with angle brackets, because the functions that build one from text were renamed between the two) and no feature of the server that the
/// embedded engine lacks, so the same statements run in the server and in the engine that `tools/surreal` uses to check them.
module Surreal =

    type Auth =
        | NoAuth
        /// a user of the namespace or the database: HTTP basic authentication (ASCII only)
        | Basic of user: string * password: string
        /// the token that a sign-in gave
        | Bearer of token: string

    type Config =
        { /// the server, without a path: "http://127.0.0.1:8000"
          Url: string
          Namespace: string
          Database: string
          /// the table of the documents: letters, digits and underscores
          Table: string
          Auth: Auth }

    /// One request: the method, the URL, the headers, the body, and the answer (the status and the body of the response) or why there was none.
    type Http = string -> string -> (string * string) list -> string -> (Result<int * string, string> -> unit) -> unit

    let private base64Chars = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"

    /// Base64 of ASCII text (the credentials of a basic authentication); `None` when there is a character that is not ASCII.
    let base64 (text: string) : string option =
        if text |> Seq.exists (fun c -> int c > 127) then None
        else
            let bytes = text |> Seq.map int |> Array.ofSeq
            let sb = System.Text.StringBuilder()
            let mutable i = 0
            while i < bytes.Length do
                let b0 = bytes.[i]
                let b1 = if i + 1 < bytes.Length then bytes.[i + 1] else 0
                let b2 = if i + 2 < bytes.Length then bytes.[i + 2] else 0
                sb.Append(base64Chars.[b0 >>> 2]).Append(base64Chars.[((b0 &&& 3) <<< 4) ||| (b1 >>> 4)]) |> ignore
                sb.Append(if i + 1 < bytes.Length then string base64Chars.[((b1 &&& 15) <<< 2) ||| (b2 >>> 6)] else "=") |> ignore
                sb.Append(if i + 2 < bytes.Length then string base64Chars.[b2 &&& 63] else "=") |> ignore
                i <- i + 3
            Some(sb.ToString())

    let private validTable (t: string) : bool =
        t <> "" && not (System.Char.IsDigit t.[0]) && t |> Seq.forall (fun c -> System.Char.IsLetterOrDigit c || c = '_')

    /// The record id of a key, written as SurrealQL reads it, or why the key cannot be one: a key may hold any character but `⟩` and the control characters.
    let recordId (table: string) (key: string) : Result<string, string> =
        if key = "" then Error "a key is not empty"
        elif key |> Seq.exists (fun c -> c = '⟩' || c < ' ') then Error("the key " + Json.stringify (JStr key) + " has a character that a record id cannot hold")
        else Ok(table + ":⟨" + key + "⟩")

    /// A text as a SurrealQL string: a JSON string is one (the escapes of JSON are the escapes of SurrealQL).
    let literal (text: string) : string = Json.stringify (JStr text)

    let private headers (c: Config) : (string * string) list =
        [ "Accept", "application/json"
          "Content-Type", "text/plain"
          // the names of the server 2 and 3 and of the server 1
          "Surreal-NS", c.Namespace; "Surreal-DB", c.Database; "NS", c.Namespace; "DB", c.Database ]
        @ (match c.Auth with
           | NoAuth -> []
           | Bearer token -> [ "Authorization", "Bearer " + token ]
           | Basic(user, password) ->
               match base64 (user + ":" + password) with
               | Some b -> [ "Authorization", "Basic " + b ]
               | None -> [])

    /// What the server said to a statement of `/sql`: the rows of its result, or why it failed.  The answer is an array with one element for each statement: `{ "status": "OK", "result": … }` or
    /// `{ "status": "ERR", "detail": … }`; a failure of the request itself (a wrong password, a missing namespace) is an object with a `description` or `information`.
    let results (status: int) (body: string) : Result<Json list list, string> =
        match Json.parse body with
        | Error e -> Error("the server answered " + string status + " with something that is not JSON: " + e)
        | Ok(JArr statements) ->
            let one (s: Json) : Result<Json list, string> =
                match Json.field "status" s |> Json.asString with
                | Some "OK" -> (match Json.field "result" s with Some(JArr rows) -> Ok rows | Some JNull | None -> Ok [] | Some other -> Ok [ other ])
                | Some _ -> Error(Json.stringOr "detail" "the statement failed" s)
                | None -> Error "a statement has no status"
            let rec all (rest: Json list) (acc: Json list list) : Result<Json list list, string> =
                match rest with
                | [] -> Ok(List.rev acc)
                | s :: more -> (match one s with Ok rows -> all more (rows :: acc) | Error e -> Error e)
            all statements []
        | Ok other ->
            let why = [ "description"; "information"; "details"; "message" ] |> List.tryPick (fun f -> Json.field f other |> Json.asString)
            Error("the server answered " + string status + (match why with Some w -> ": " + w | None -> ""))

    /// One request: the table is defined first (`IF NOT EXISTS`), because SurrealDB 3 answers a `SELECT` from a table that has never been written to with an error and not with no rows, and a
    /// database that is new is where every application starts.  The answer of the definition is not the caller's: the results are those of `sql`.
    let private run (c: Config) (http: Http) (sql: string) (k: Result<Json list list, string> -> unit) : unit =
        http "POST" (c.Url.TrimEnd('/') + "/sql") (headers c) ("DEFINE TABLE IF NOT EXISTS " + c.Table + "; " + sql) (fun r ->
            match r with
            | Error e -> k (Error("the server cannot be reached: " + e))
            | Ok(status, body) ->
                match results status body with
                | Ok(_ :: rest) -> k (Ok rest)
                | Ok [] -> k (Error "the server answered with no results")
                | Error e -> k (Error e))

    /// The store of the documents of one table of one database of one server.
    let store (config: Config) (http: Http) : Store =
        let bad (reason: string) (k: Result<'a, string> -> unit) : unit = k (Error reason)
        if not (validTable config.Table) then
            let broken = Store.unavailable ("the table " + Json.stringify (JStr config.Table) + " is no name of a table")
            { broken with Name = "surrealdb" }
        else
            let withId (key: string) (k: Result<'a, string> -> unit) (f: string -> unit) : unit =
                match recordId config.Table key with
                | Ok id -> f id
                | Error e -> bad e k
            { Name = "surrealdb " + config.Url + " " + config.Namespace + "/" + config.Database
              Load =
                fun key k ->
                    withId key k (fun id ->
                        run config http ("SELECT text FROM " + id + ";") (fun r ->
                            match r with
                            | Error e -> k (Error e)
                            | Ok [ rows ] -> k (Ok(match rows with row :: _ -> Json.field "text" row |> Json.asString | [] -> None))
                            | Ok _ -> k (Error "the server answered with another number of results than statements")))
              Save =
                fun key text k ->
                    withId key k (fun id ->
                        let content = "{ key: " + literal key + ", text: " + literal text + " }"
                        run config http ("UPSERT " + id + " CONTENT " + content + ";") (fun r -> k (r |> Result.map ignore)))
              Remove =
                fun key k ->
                    withId key k (fun id -> run config http ("DELETE " + id + ";") (fun r -> k (r |> Result.map ignore)))
              Keys =
                fun prefix k ->
                    run config http ("SELECT key FROM " + config.Table + ";") (fun r ->
                        match r with
                        | Error e -> k (Error e)
                        | Ok [ rows ] ->
                            k (Ok(rows |> List.choose (fun row -> Json.field "key" row |> Json.asString) |> List.filter (fun x -> x.StartsWith prefix) |> List.sort))
                        | Ok _ -> k (Error "the server answered with another number of results than statements")) }
