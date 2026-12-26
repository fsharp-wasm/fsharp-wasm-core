/// The tests of FSharp.Wasm.Review.
module FSharp.Wasm.Libs.ReviewTests

open Wasmecto
open FSharp.Wasm.Edit
open FSharp.Wasm.Review

let private pos (l: int) (c: int) : Pos = { Line = l; Col = c }
let private range a b c d : Passage = { From = pos a b; To = pos c d }
let private splice a b c d (t: string) : Splice = { From = pos a b; To = pos c d; Text = t }
let private text (r: Review) = Lines.toText r.Lines
let private passage (r: Review) (id: int) =
    match (r.TryComment id).Value.Passage with
    | Some x -> Lines.between r.Lines x.From x.To
    | None -> "(whole)"

let private plan = "# Plan\n\nBuild the core first.\n\n## Goals\n\n- fast\n- small\n"

let private fresh () = Review(1, "plan.md", plan)

let mutable private seed = 29
let private next (n: int) =
    seed <- (seed * 1103515245 + 12345) &&& 0x7fffffff
    (seed >>> 8) % n

let anchors =
    testList "Review.Anchors" [
        testCase "a passage that is cut and pasted elsewhere keeps its comment" <| fun () ->
            let r = fresh ()
            let id = r.Add(Some(range 2 6 2 14), Kind.Change, "the kernel", You, 1L)
            // the paragraph with its blank line is taken out, and put at the end
            r.Splice("cut", [ splice 2 0 4 0 "" ])
            Expect.equal (Anchor.state r.Lines (r.TryComment id).Value) Lost "gone for now"
            r.Splice("paste", [ splice (r.Lines.Length - 1) 0 (r.Lines.Length - 1) 0 "\nBuild the core first.\n" ])
            Expect.equal (passage r id) "the core" "back on its words"
            Expect.equal (Anchor.state r.Lines (r.TryComment id).Value) Exact "as it was"
            r.Undo() |> ignore
            r.Undo() |> ignore
            Expect.equal (passage r id) "the core" "undone, where it was"
            Expect.equal (r.TryComment id).Value.Passage.Value.From.Line 2 "on its line"
        testCase "a passage moves with what is typed above, before and inside it, and undo brings both back" <| fun () ->
            let r = fresh ()
            let id = r.Add(Some(range 2 6 2 14), Kind.Change, "the kernel", You, 1L)
            Expect.equal (passage r id) "the core" "marked"
            r.Type(splice 0 0 0 0 "Intro\n\n")
            Expect.equal (passage r id) "the core" "lines above"
            r.Type(splice 4 0 4 0 "We ")
            Expect.equal (passage r id) "the core" "same line, before"
            Expect.equal (Anchor.state r.Lines (r.TryComment id).Value) Exact "as it was"
            r.Type(splice 4 13 4 13 "small ")
            Expect.equal (passage r id) "the small core" "inside"
            Expect.equal (Anchor.state r.Lines (r.TryComment id).Value) Edited "changed"
            r.Undo() |> ignore
            Expect.equal (text r) plan "typing was one step"
            Expect.equal (passage r id) "the core" "and the mark is back"
        testCase "what is typed at the edges of a passage stays outside it" <| fun () ->
            let r = fresh ()
            let id = r.Add(Some(range 2 6 2 14), Kind.Change, "x", You, 1L)
            r.Type(splice 2 14 2 14 "!")
            r.Type(splice 2 6 2 6 "?")
            Expect.equal (passage r id) "the core" "the same"
        testCase "a line split and joined again keeps the passage" <| fun () ->
            let r = fresh ()
            let id = r.Add(Some(range 2 6 2 20), Kind.Change, "x", You, 1L)
            r.Splice("split", [ splice 2 10 2 10 "\n" ])
            Expect.equal (passage r id) "the \ncore first" "over two lines"
            r.Splice("join", [ splice 2 10 3 0 "" ])
            Expect.equal (passage r id) "the core first" "one again"
        testCase "a removed passage is lost, undo restores it, and a moved one is found by its quote" <| fun () ->
            let r = fresh ()
            let id = r.Add(Some(range 6 2 6 6), Kind.Keep, "stay", You, 1L)
            r.Splice("cut", [ splice 6 0 7 0 "" ])
            Expect.equal (Anchor.state r.Lines (r.TryComment id).Value) Lost "gone"
            r.Undo() |> ignore
            Expect.equal (passage r id) "fast" "back"
            r.Revise([ splice 7 7 7 7 "\n- fast"; splice 6 0 7 0 "" ], [], [], Ai, 2L)
            Expect.equal (passage r id) "fast" "found where it went"
        testCase "random splices keep the lines of the document and the splice of strings the same, and undo returns to the start" <| fun () ->
            let r = fresh ()
            r.Add(Some(range 2 0 6 3), Kind.Change, "x", You, 1L) |> ignore
            r.Add(Some(range 4 1 4 1), Kind.Add, "y", You, 1L) |> ignore
            let mutable expected = r.Lines
            let mutable ok = true
            let mutable steps = 0
            let inserts = [| ""; "a"; "\n"; "xy\nz"; "\n\n"; "q\n" |]
            for _ in 1 .. 300 do
                let p () = Lines.clamp expected (pos (next expected.Length) (next 6))
                let a = p ()
                let s = { From = a; To = (if next 3 = 0 then p () else a); Text = inserts.[next inserts.Length] }
                expected <- fst (Lines.apply s expected)
                r.Splice("edit", [ s ])
                steps <- steps + 1
                if Lines.toText r.Lines <> Lines.toText expected then ok <- false
                for c in r.Comments do
                    let x = c.Passage.Value
                    if Anchor.normal r.Lines x <> x then ok <- false
            Expect.isTrue ok "same text, marks inside it"
            for _ in 1 .. steps do r.Undo() |> ignore
            Expect.equal (text r) plan "undone to the start"
    ]

let comments =
    testList "Review.Comments" [
        testCase "numbers, order, status, replies and delete, with undo" <| fun () ->
            let r = fresh ()
            let b = r.Add(Some(range 6 0 6 6), Kind.Remove, "drop", You, 1L)
            let a = r.Add(Some(range 0 0 0 6), Kind.Change, "title", You, 2L)
            let g = r.Add(None, Kind.Question, "who is it for?", You, 3L)
            Expect.equal (r.Comments |> List.map (fun c -> c.Number)) [ 3; 2; 1 ] "whole first, then by place"
            r.Reply(a, Ai, "done", 4L)
            r.SetStatus(a, Done)
            r.SetBody(b, "drop it")
            r.SetKind(g, Kind.Change)
            Expect.equal ((r.TryComment a).Value.Replies |> List.map (fun p -> p.Body), (r.TryComment a).Value.Status) ([ "done" ], Done) "reply"
            r.Delete b
            Expect.equal r.Comments.Length 2 "deleted"
            r.Undo() |> ignore
            Expect.equal ((r.TryComment b).Value.Body, r.Comments.Length) ("drop it", 3) "undone"
            let n = r.Add(None, Kind.Change, "z", You, 5L)
            Expect.equal (r.TryComment n).Value.Number 4 "a number is not used twice"
        testCase "saved and loaded it is the same" <| fun () ->
            let r = fresh ()
            let id = r.Add(Some(range 2 6 4 4), Kind.Change, "say \"why\"\nand how", You, 1700000000000L)
            r.Reply(id, Ai, "ok", 1700000000001L)
            r.Add(None, Kind.Question, "q", You, 2L) |> ignore
            let saved = Codec.encode r.Snapshot
            match Codec.decode saved with
            | Ok s ->
                let again = Review(2, s)
                Expect.equal (Codec.encode again.Snapshot) saved "round trip"
                again.Type(splice 0 0 0 0 "x")
                Expect.equal (again.Lines.[0]) "x# Plan" "and it goes on"
            | Error e -> failwith e
            Expect.isTrue (match Codec.decode "{}" with Error _ -> true | Ok _ -> false) "refused"
        testCase "the tree puts a comment under the headings of its passage" <| fun () ->
            let r = fresh ()
            r.Add(Some(range 6 2 6 6), Kind.Change, "a", You, 1L) |> ignore
            r.Add(None, Kind.Change, "b", You, 1L) |> ignore
            let t = Sections.tree (Sections.headings r.Snapshot.Lines) r.Snapshot
            Expect.equal t.Comments.Length 1 "whole"
            Expect.equal (t.Sections |> List.map (fun s -> s.Title, s.Comments.Length)) [ "Plan", 0 ] "outer"
            Expect.equal (t.Sections.Head.Sections |> List.map (fun s -> s.Title, s.Comments.Length)) [ "Goals", 1 ] "inner"
    ]

let exchange =
    testList "Review.Exchange" [
        testCase "the export marks the passages and states each comment" <| fun () ->
            let r = fresh ()
            r.Add(Some(range 2 6 2 14), Kind.Change, "name it", You, 1L) |> ignore
            r.Add(Some(range 2 0 2 14), Kind.Keep, "stays", You, 1L) |> ignore
            r.Add(Some(range 6 2 6 2), Kind.Add, "more", You, 1L) |> ignore
            let marked = Export.annotated r.Snapshot
            Expect.isTrue (marked.Contains "⟦C2⟧Build ⟦C1⟧the core⟦/C1⟧⟦/C2⟧ first.") "nested"
            Expect.isTrue (marked.Contains "- ⟦C3⟧⟦/C3⟧fast") "a place"
            let all = Export.bundle r.Snapshot
            Expect.isTrue (all.Contains "## C1 · CHANGE · line 3 · § Plan") "heading"
            Expect.isTrue (all.Contains "## C3 · ADD · line 7 · § Plan › Goals") "path"
            Expect.isTrue (all.Contains "Instruction: name it") "body"
        testCase "an answer is applied as one step, with answers as replies and a verdict per comment" <| fun () ->
            let r = fresh ()
            let change = r.Add(Some(range 2 6 2 14), Kind.Change, "kernel", You, 1L)
            let keep = r.Add(Some(range 6 2 6 6), Kind.Keep, "stays", You, 1L)
            let ask = r.Add(Some(range 0 2 0 6), Kind.Question, "which?", You, 1L)
            let answer =
                "Here you go.\n<document>\n# Plan\n\nBuild ⟦C1⟧the kernel⟦/C1⟧ first.\n\n## Goals\n\n- quick\n- small\n</document>\n<answers>\nC1: renamed\nC3: this one,\n  really\n</answers>"
            match Response.read r.Snapshot answer with
            | Error e -> failwith e
            | Ok x ->
                Expect.equal (x.Verdicts |> List.map (fun v -> v.Number, v.Outcome)) [ 3, Answered; 1, Applied; 2, Violated ] "verdicts"
                Expect.equal x.Unrequested.Length 1 "the change of the kept line was not asked for"
                Response.apply r false 9L x
                Expect.equal (r.TryComment change).Value.Status Done "what was done is marked"
                Expect.equal (text r) "# Plan\n\nBuild the kernel first.\n\n## Goals\n\n- quick\n- small\n" "applied"
                Expect.equal ((r.TryComment ask).Value.Replies |> List.map (fun p -> p.Body)) [ "this one,\nreally" ] "answered"
                Expect.equal (passage r change) "the kernel" "the mark follows"
                r.Undo() |> ignore
                Response.apply r true 10L x
                Expect.equal (text r) "# Plan\n\nBuild the kernel first.\n\n## Goals\n\n- fast\n- small\n" "only what was asked for"
                r.Undo() |> ignore
                Expect.equal (text r) plan "one step"
                Expect.equal ((r.TryComment ask).Value.Replies, passage r keep) ([], "fast") "replies and marks too"
                Expect.equal (r.TryComment change).Value.Status Open "and the status"
        testCase "work on a passage may take its neighbouring words along, and no more" <| fun () ->
            let r = Review(1, "x", "Ship the compiler in March.")
            let id = r.Add(Some { From = pos 0 21; To = pos 0 26 }, Kind.Change, "give a date", You, 1L)
            let read (line: string) =
                match Response.read r.Snapshot ("<document>\n" + line + "\n</document>") with
                | Error e -> failwith e
                | Ok x -> (x.Verdicts |> List.map (fun v -> v.Id, v.Outcome)), x.Unrequested.Length
            Expect.equal (read "Ship the compiler on 3 March.") ([ id, Applied ], 0) "the preposition goes with the date"
            Expect.equal (read "Ship the library in March.") ([ id, Untouched ], 1) "a word further off does not"
        testCase "what one did since a step is what another takes to follow, typing and undo among it" <| fun () ->
            let a, b = Review(1, "x", "one\ntwo"), Review(2, "x", "one\ntwo")
            let follow (from: int) =
                for p in a.Since from do b.Receive p
                a.Steps
            a.Type { From = pos 1 3; To = pos 1 3; Text = "!" }
            let id = a.Add(Some { From = pos 0 0; To = pos 0 3 }, Kind.Change, "say 1", You, 1L)
            let at = follow 0
            Expect.equal b.Lines a.Lines "the typed letter arrived"
            Expect.equal (b.TryComment id |> Option.map (fun c -> c.Body)) (Some "say 1") "and the comment, under the same id"
            b.Type { From = pos 0 0; To = pos 0 0; Text = ">" }
            a.Undo() |> ignore
            follow at |> ignore
            Expect.equal (b.TryComment id) None "the undo of the comment arrived"
            Expect.equal b.Lines.[0] ">one" "what the other typed stays"
            Expect.equal (b.Since 0 |> List.length) 1 "what was received is not passed on as one's own"
        testCase "an answer without a document is refused" <| fun () ->
            Expect.isTrue (match Response.read (fresh ()).Snapshot "sorry" with Error _ -> true | Ok _ -> false) "refused"
    ]

let suites = [ anchors; comments; exchange ]
