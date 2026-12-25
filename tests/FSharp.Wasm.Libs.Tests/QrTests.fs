/// The tests of FSharp.Wasm.Qr.  Under .NET and as WebAssembly GC.
///
/// The fingerprints are of codes that were compared module by module with another encoder (npm `qrcode` 1.5.4, 2026-12-25: 476 texts in 158 of the 160 pairs of version
/// and level, all equal) and that a decoder reads: a change of a module changes them.
module FSharp.Wasm.Libs.QrTests

open Wasmecto
open FSharp.Wasm.Qr

let private fingerprint (c: Code) : int = c.Modules |> Array.fold (fun h d -> (h * 31 + (if d then 1 else 0)) % 1000003) 7

let private of' (level: Level) (text: string) : int * int =
    match Qr.encode level text with
    | Ok c -> c.Size, fingerprint c
    | Error e -> failwith e

let suites =
    [ testList "Qr" [
        testCase "a link, a text beyond ASCII, a long one: the codes another encoder makes" <| fun () ->
            Expect.equal (of' Medium "https://example.org/#key=AbC-123_xyz") (29, 89685) "a link"
            Expect.equal (of' High "Smart Invoice über ZRA €") (33, 345573) "UTF-8"
            Expect.equal (of' Low (System.String('a', 1000))) (105, 807561) "version 22"
        testCase "the smallest version that holds the text is taken, up to the largest" <| fun () ->
            let size (n: int) = match Qr.encode Low (System.String('a', n)) with Ok c -> c.Size | Error _ -> 0
            // 17 bytes are the most of version 1 at level L, 2953 of version 40
            Expect.equal (size 17, size 18, size 2953, size 2954) (21, 25, 177, 0) "capacities"
        testCase "the three finders and the dark module are where a reader looks for them" <| fun () ->
            match Qr.encode Quartile "x" with
            | Error e -> failwith e
            | Ok c ->
                // a finder: a dark ring, a light ring, a dark centre of three
                let finder (x: int) (y: int) =
                    seq { for dy in 0 .. 6 do
                            for dx in 0 .. 6 do
                                let ring = max (abs (dx - 3)) (abs (dy - 3))
                                yield c.Dark(x + dx, y + dy) = (ring <> 2) }
                    |> Seq.forall id
                Expect.equal (finder 0 0, finder (c.Size - 7) 0, finder 0 (c.Size - 7), c.Dark(8, c.Size - 8)) (true, true, true, true) "patterns"
      ] ]
