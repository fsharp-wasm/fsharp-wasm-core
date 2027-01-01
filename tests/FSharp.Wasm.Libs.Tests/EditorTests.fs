/// The tests of the headless editor of FSharp.Wasm.Edit.
module FSharp.Wasm.Libs.EditorTests

open Wasmecto
open FSharp.Wasm.Edit

let private at (l: int) (c: int) : Pos = { Line = l; Col = c }
let private key (name: string) = Command.Key(name, false)
let private keys (s: string) = [ for c in s -> key (string c) ]
let private after (start: string) (commands: Command list) = Editor.run commands (Editor.ofText start)
let private reads (start: string) (commands: Command list) = Editor.text (after start commands)

let editor =
    testList "Editor" [
        testCase "a word is one step to undo, and redo gives it back" <| fun () ->
            let typed = after "" (keys "one two")
            Expect.equal (Editor.text (Editor.undo typed)) "one" "the last word with its space"
            Expect.equal (Editor.text (Editor.run [ Command.Undo; Command.Undo ] typed)) "" "both words"
            Expect.equal (reads "" (keys "one two" @ [ key "Ctrl+Z"; key "Ctrl+Y" ])) "one two" "again"
        testCase "a move ends the word, and typing forgets what was undone" <| fun () ->
            let e = after "" (keys "ab" @ [ key "Left" ] @ keys "c")
            Expect.equal (Editor.text (Editor.undo e)) "ab" "only what came after the move"
            Expect.isFalse (Editor.canRedo (Editor.run (keys "d") (Editor.undo e))) "no redo"
        testCase "a paste is its own step, a run of Backspace one" <| fun () ->
            Expect.equal (reads "" (keys "a" @ [ Command.Type "bc"; Command.Undo ])) "a" "paste"
            Expect.equal (reads "" [ Command.Type "word"; key "End"; key "Backspace"; key "Backspace"; Command.Undo ]) "word" "deleted"
        testCase "Up and Down keep the column over a short line" <| fun () ->
            let e = after "abcdef\nx\nabcdef" [ Command.Place(at 0 4, false); key "Down"; key "Down" ]
            Expect.equal e.Buffer.Caret (at 2 4) "column kept"
        testCase "find goes round, replace all is one step" <| fun () ->
            let e = after "a-a-a" [ Command.Find("a", false); Command.Find("a", false) ]
            Expect.equal e.Buffer.Anchor (at 0 2) "the second"
            Expect.equal (reads "aaaa\naa" [ Command.ReplaceAll("aa", "b") ]) "bb\nb" "no overlap"
            Expect.equal (reads "a-a" [ Command.ReplaceAll("a", "xy"); Command.Undo ]) "a-a" "undone at once"
        testCase "lines are moved and doubled" <| fun () ->
            Expect.equal (reads "1\n2\n3" [ Command.MoveLines Forward ]) "2\n1\n3" "down"
            Expect.equal (reads "1\n2\n3" [ Command.MoveLines Back ]) "1\n2\n3" "not above the first"
            Expect.equal (reads "1\n2" [ Command.Duplicate ]) "1\n1\n2" "doubled"
        testCase "marks go on and off" <| fun () ->
            let bold = Command.Wrap("**", "**")
            let e = after "a word" [ Command.Select(at 0 2, at 0 6); bold ]
            Expect.equal (Editor.text e) "a **word**" "on"
            Expect.equal (Editor.selected e) "word" "still selected"
            Expect.equal (Editor.text (Editor.apply e bold)) "a word" "off"
        testCase "cut gives the selection, and a key that is none changes nothing" <| fun () ->
            let text, rest = Editor.cut (after "abc" [ Command.Select(at 0 0, at 0 2) ])
            Expect.equal (text, Editor.text rest) ("ab", "c") "cut"
            Expect.equal (after "abc" [ key "Escape" ]) (Editor.ofText "abc") "ignored"
    ]

let suites = [ editor ]
