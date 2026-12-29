open System.IO
open FSharp.Wasm.Documents
open FSharp.Wasm.Info

let private read (path: string) = MarkdownElement.read (File.ReadAllText path)

[<EntryPoint>]
let main argv =
    match argv with
    | [| "write"; text; out |] ->
        File.WriteAllBytes(out, DocxWrite.write (Path.GetFileNameWithoutExtension out) PdfWrite.inlined (read text))
        0
    | [| "revise"; file; text; out |] ->
        match DocxWrite.revise { Author = "AI"; Date = "2026-12-29T12:00:00Z" } (File.ReadAllBytes file) (read text) with
        | Ok revised ->
            File.WriteAllBytes(out, revised)
            0
        | Error error ->
            eprintfn "%s: %s" file error
            1
    | _ ->
        eprintfn "write <markdown> <docx> | revise <docx> <markdown> <docx>"
        2
