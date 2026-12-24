/// The tests of FSharp.Wasm.Store.Files: the files of a directory as a store.  .NET only (the WebAssembly GC run has no file system).
module FSharp.Wasm.Libs.FileStoreTests

open System
open System.IO
open Wasmecto
open FSharp.Wasm.Store
open FSharp.Wasm.Store.Files

let private answer (run: (Result<'a, string> -> unit) -> unit) : Result<'a, string> =
    let box : Result<'a, string> option ref = ref None
    run (fun r -> box.Value <- Some r)
    match box.Value with Some r -> r | None -> Error "no answer"

let private inFreshDirectory (f: string -> unit) : unit =
    let dir = Path.Combine(Path.GetTempPath(), "fsharp-wasm-store-" + Guid.NewGuid().ToString("N"))
    try f dir
    finally (if Directory.Exists dir then Directory.Delete(dir, true))

let files =
    testList "Store: files" [
        testCase "a document is written to a file, read back, replaced and removed; the directory is made on the first write" <| fun () ->
            inFreshDirectory (fun dir ->
                let s = FileStore.create dir
                Expect.equal (answer (s.Load "plan")) (Ok None) "nothing, and no directory yet"
                Expect.isFalse (Directory.Exists dir) "reading does not make the directory"
                Expect.equal (answer (s.Save "plan" "ü€𝄞\r\n")) (Ok()) "saved"
                Expect.equal (answer (s.Load "plan")) (Ok(Some "ü€𝄞\r\n")) "the text is what was written, bytes for bytes (UTF-8, no BOM, no change of line ends)"
                Expect.equal (File.ReadAllBytes(Path.Combine(dir, "plan.doc")) |> Array.take 2) [| 0xC3uy; 0xBCuy |] "no byte order mark"
                answer (s.Save "plan" "second") |> ignore
                Expect.equal (answer (s.Load "plan")) (Ok(Some "second")) "replaced"
                Expect.equal (Directory.GetFiles dir |> Array.length) 1 "no file of the writing is left"
                Expect.equal (answer (s.Remove "plan")) (Ok()) "removed"
                Expect.equal (answer (s.Remove "plan")) (Ok()) "and again: no failure"
                Expect.equal (answer (s.Load "plan")) (Ok None) "gone")
        testCase "a key is never a path: slashes, dots and strange characters are names, and they come back as the keys they were" <| fun () ->
            inFreshDirectory (fun dir ->
                let s = FileStore.create dir
                let keys = [ "accounting/plan"; "../escape"; "a b"; "über"; ".hidden"; "100%"; "a:b?c*" ]
                for k in keys do answer (s.Save k ("text of " + k)) |> ignore
                for k in keys do Expect.equal (answer (s.Load k)) (Ok(Some("text of " + k))) ("round trip of " + k)
                Expect.equal (Directory.GetFiles dir |> Array.length) keys.Length "one file each, all inside the directory"
                Expect.isFalse (File.Exists(Path.Combine(Path.GetDirectoryName dir, "escape.doc"))) "nothing outside it"
                Expect.equal (answer (s.Keys "") |> Result.map Set.ofList) (Ok(Set.ofList keys)) "the keys are listed as they were written"
                Expect.equal (answer (s.Keys "accounting/")) (Ok [ "accounting/plan" ]) "with a prefix")
        testCase "file names and keys are each other's inverse for any text, and a file that is not one of ours is not a key" <| fun () ->
            for k in [ "a"; "A_b-c.d"; "ß"; "日本語"; "a%20b"; "😀/😀"; "x\ty" ] do
                Expect.equal (FileStore.keyOf (FileStore.fileName k)) (Some k) k
            Expect.equal (FileStore.keyOf "notes.txt") None "another extension"
            Expect.equal (FileStore.keyOf "bad%zz.doc") None "a broken escape"
        testCase "what cannot be done is an Error with a reason, not an exception" <| fun () ->
            inFreshDirectory (fun dir ->
                Directory.CreateDirectory dir |> ignore
                File.WriteAllText(Path.Combine(dir, "blocked.doc"), "x")
                let blocking = FileStore.create (Path.Combine(dir, "blocked.doc"))      // a file where the directory should be
                Expect.isTrue (match answer (blocking.Save "k" "v") with Error e -> e.Contains "cannot write" | Ok _ -> false) "saving into a file that is no directory"
                Expect.isTrue (match answer (blocking.Load "k") with Error _ -> true | Ok None -> true | Ok(Some _) -> false) "loading from it finds nothing or says why")
        testCase "a document in a prefixed store of files, and an autosave that writes it" <| fun () ->
            inFreshDirectory (fun dir ->
                let s = Store.prefixed "accounting/" (FileStore.create dir)
                let a = Autosaver(s, "plan", 100.0, 1000.0, 0)
                a.Observe(1, 0.0, fun () -> "v1")
                a.Observe(1, 150.0, fun () -> "v1")
                Expect.equal (answer (s.Load "plan")) (Ok(Some "v1")) "written by the autosave"
                Expect.isTrue (File.Exists(Path.Combine(dir, FileStore.fileName "accounting/plan"))) "in the file of the whole key")
    ]

let suites : Test list = [ files ]
