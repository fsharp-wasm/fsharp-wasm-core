/// The tests of the multi-line buffer and of the diff of FSharp.Wasm.Edit.
module FSharp.Wasm.Libs.LinesTests

open Wasmecto
open FSharp.Wasm.Edit

let private pos (l: int) (c: int) : Pos = { Line = l; Col = c }
let private splice (a: Pos) (b: Pos) (t: string) : Splice = { From = a; To = b; Text = t }
let private lines (s: string) = Lines.ofText s
let private text (l: string[]) = Lines.toText l

let mutable private seed = 11
let private next (n: int) =
    seed <- (seed * 1103515245 + 12345) &&& 0x7fffffff
    (seed >>> 8) % n

let private randomLines () : string[] =
    let words = [| "a"; "b"; "c"; ""; "x y" |]
    Array.init (1 + next 7) (fun _ -> words.[next words.Length])

/// The text after the key, and the caret.
let private typed (keys: string list) (start: string) : string * Pos =
    let b =
        keys
        |> List.fold (fun b k ->
            match Buffer.key false k b with
            | Some(Moved b') -> b'
            | Some(Changed(b', _)) -> b'
            | None -> b) (Buffer.selectAll (Buffer.create (lines start)) |> Buffer.move Forward Reach.Char false)
    text b.Lines, b.Caret

let splices =
    testList "Splice" [
        testCase "apply replaces, and its inverse gives the text back" <| fun () ->
            let before = lines "one\ntwo\nthree"
            let after, undo = Lines.apply (splice (pos 0 1) (pos 2 2) "X\nY") before
            Expect.equal (text after) "oX\nYree" "replaced"
            Expect.equal (text (fst (Lines.apply undo after))) (text before) "undone"
        testCase "random splices are undone" <| fun () ->
            let mutable ok = true
            for _ in 1 .. 1500 do
                let a = randomLines ()
                let p () = Lines.clamp a (pos (next a.Length) (next 4))
                let b, undo = Lines.apply (splice (p ()) (p ()) (text (randomLines ()))) a
                if text (fst (Lines.apply undo b)) <> text a then ok <- false
            Expect.isTrue ok "inverse"
        testCase "the ends of a mark follow an edit: inserted at an edge is outside, replaced is inside" <| fun () ->
            let s = splice (pos 1 2) (pos 1 4) "abc\nd"
            Expect.equal (Splice.move false s (pos 0 9)) (pos 0 9) "before"
            Expect.equal (Splice.move false s (pos 1 5)) (pos 2 2) "behind, same line"
            Expect.equal (Splice.move false s (pos 3 1)) (pos 4 1) "below"
            Expect.equal (Splice.move true s (pos 1 3)) (pos 1 2) "a start inside"
            Expect.equal (Splice.move false s (pos 1 3)) (pos 2 1) "an end inside"
            Expect.equal (Splice.move true s (pos 1 2), Splice.move false s (pos 1 4)) (pos 1 2, pos 2 1) "a mark that is replaced covers the new text"
            let insert = splice (pos 0 2) (pos 0 2) "++"
            Expect.equal (Splice.move false insert (pos 0 2)) (pos 0 2) "end of a mark stays"
            Expect.equal (Splice.move true insert (pos 0 2)) (pos 0 4) "start of a mark moves"
        testCase "find gives every place, across lines" <| fun () ->
            Expect.equal (Lines.find "a\nb" (lines "a\nbxa\nb")) [ pos 0 0; pos 1 2 ] "two"
            Expect.equal (Lines.find "aa" (lines "aaa")) [ pos 0 0; pos 0 1 ] "overlapping"
            Expect.equal (Lines.find "" (lines "a")) [] "nothing"
    ]

let buffer =
    testList "Buffer" [
        testCase "typing, deleting across lines and word steps" <| fun () ->
            Expect.equal (typed [ "End"; "!" ] "hi") ("hi!", pos 0 3) "typed"
            Expect.equal (typed [ "Home"; "Backspace" ] "a\nb") ("ab", pos 0 1) "joined"
            Expect.equal (typed [ "Ctrl+Backspace" ] "one two") ("one ", pos 0 4) "word"
            Expect.equal (typed [ "Ctrl+A"; "x" ] "a\nb\nc") ("x", pos 0 1) "replaced all"
        testCase "Enter continues a list and ends it on an empty item" <| fun () ->
            Expect.equal (typed [ "End"; "Enter"; "b" ] "- a") ("- a\n- b", pos 1 3) "bullet"
            Expect.equal (typed [ "End"; "Enter" ] "3. a") ("3. a\n4. ", pos 1 3) "number"
            Expect.equal (typed [ "End"; "Enter" ] "  - [x] a") ("  - [x] a\n  - [ ] ", pos 1 8) "task"
            Expect.equal (typed [ "End"; "Enter"; "Enter" ] "- a") ("- a\n", pos 1 0) "ended"
            Expect.equal (typed [ "End"; "Enter" ] "  code") ("  code\n  ", pos 1 2) "indent"
        testCase "Tab indents the selected lines, Shift takes it away" <| fun () ->
            let b = Buffer.selectAll (Buffer.create (lines "a\nb"))
            match Buffer.indent false b with
            | Changed(b2, _) ->
                Expect.equal (text b2.Lines) "  a\n  b" "in"
                Expect.equal (b2.Caret, b2.Anchor) (pos 1 3, pos 0 2) "selection follows"
                match Buffer.indent true b2 with
                | Changed(b3, _) -> Expect.equal (text b3.Lines) "a\nb" "out"
                | Moved _ -> failwith "nothing outdented"
            | Moved _ -> failwith "nothing indented"
    ]

let diff =
    testList "Diff" [
        testCase "the hunks of an insertion, a deletion and a change" <| fun () ->
            let h a b = Diff.hunks (lines a) (lines b) |> List.map (fun h -> h.OldStart, h.OldCount, h.NewStart, h.NewCount)
            Expect.equal (h "a\nb\nc" "a\nc") [ (1, 1, 1, 0) ] "deleted"
            Expect.equal (h "a\nc" "a\nb\nc") [ (1, 0, 1, 1) ] "inserted"
            Expect.equal (h "a\nb\nc\nd" "a\nB\nc\nD") [ (1, 1, 1, 1); (3, 1, 3, 1) ] "two"
            Expect.equal (h "a" "a") [] "same"
        testCase "the splices of random texts make the other one" <| fun () ->
            let mutable ok = true
            for _ in 1 .. 2000 do
                let a = randomLines ()
                let b = randomLines ()
                let made = Diff.splices a b |> List.fold (fun t s -> fst (Lines.apply s t)) a
                if text made <> text b then ok <- false
            Expect.isTrue ok "made"
        testCase "a changed word is a splice of that word only" <| fun () ->
            let s = Diff.splices (lines "keep\nthe old word here") (lines "keep\nthe new word here")
            Expect.equal s [ splice (pos 1 4) (pos 1 7) "new" ] "small"
    ]

let suites = [ splices; buffer; diff ]
