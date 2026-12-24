open System
open FSharp.Wasm.Store
open FSharp.Wasm.Store.Files

let url = match Environment.GetEnvironmentVariable "SURREAL_URL" with null | "" -> "http://127.0.0.1:8123" | u -> u
let store = Surreal.store { Url = url; Namespace = "app"; Database = "check"; Table = "doc"; Auth = Surreal.NoAuth } Http.callBlocking

let answer (run: (Result<'a, string> -> unit) -> unit) : Result<'a, string> =
    let box : Result<'a, string> option ref = ref None
    run (fun r -> box.Value <- Some r)
    match box.Value with Some r -> r | None -> Error "no answer"

let mutable failures = 0
let check (name: string) (ok: bool) (detail: string) =
    if not ok then failures <- failures + 1
    printfn "%s %s%s" (if ok then "ok    " else "FAILED") name (if ok then "" else "  " + detail)

// texts that a SurrealQL string literal could get wrong
let texts =
    [ "plain"; ""; "with \"quotes\" and 'apostrophes'"; "back\\slash and \\n that is not a newline"; "line\nbreak\r\nand\ttab"
      "umlauts äöüß, euro €, CJK 日本語, emoji 😀 and a surrogate pair 𝄞"; "control \u0001\u001f and delete \u007f"; "{ \"json\": [1, 2, { \"in\": \"side\" }] }"
      "SurrealQL in it: '; DELETE doc; --"; "curly {braces} and $params and `backticks` and ⟨angle⟩ and ⟩"; String('x', 300000); "nul \u0000 byte" ]

let keys = [ "plain"; "accounting/plan-1"; "with space"; "über"; "日本語"; "a.b-c_d"; "100%"; "quote\"in key"; "x'y" ]

printfn "== the store against %s" url
for (i, t) in List.indexed texts do
    let name = sprintf "text %d (%d chars)" i t.Length
    answer (store.Save "k" t) |> ignore
    match answer (store.Load "k") with
    | Ok(Some back) -> check name (back = t) (sprintf "came back different: %A" (if back.Length < 80 then back else back.Substring(0, 80)))
    | other -> check name false (sprintf "%A" other)

for k in keys do
    let t = "text of " + k
    match answer (store.Save k t), answer (store.Load k) with
    | Ok(), Ok(Some back) -> check ("key " + k) (back = t) "text differs"
    | a, b -> check ("key " + k) false (sprintf "%A / %A" a b)

check "a key that is not there has no text" (answer (store.Load "never-saved") = Ok None) ""
answer (store.Save "replace" "one") |> ignore
answer (store.Save "replace" "two") |> ignore
check "a second save replaces the first" (answer (store.Load "replace") = Ok(Some "two")) ""
let listed = answer (store.Keys "")
check "Keys lists what was saved" (match listed with Ok ks -> keys |> List.forall (fun k -> List.contains k ks) && List.contains "replace" ks | Error _ -> false) (sprintf "%A" listed)
check "Keys with a prefix" (answer (store.Keys "accounting/") = Ok [ "accounting/plan-1" ]) (sprintf "%A" (answer (store.Keys "accounting/")))
check "Remove" (answer (store.Remove "replace") = Ok() && answer (store.Load "replace") = Ok None) ""
check "a key that is no record id is refused before any request" (match answer (store.Save "a⟩b" "x") with Error e -> e.Contains "cannot hold" | Ok _ -> false) ""
let wrongTable = Surreal.store { Url = url; Namespace = "app"; Database = "check"; Table = "doc"; Auth = Surreal.NoAuth } (fun _ _ _ _ k -> k (Error "connection refused"))
check "a server that cannot be reached is an Error" (match answer (wrongTable.Load "k") with Error e -> e.Contains "cannot be reached" | Ok _ -> false) ""
printfn "== %s" (if failures = 0 then "all passed" else sprintf "%d FAILED" failures)
exit (if failures = 0 then 0 else 1)
