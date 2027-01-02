/// The tests of FSharp.Wasm.Nav: a place is a path of steps, a trail has back and forward, a zoom gesture is one entry, a place is checked against the data and written as a link by names.
/// Written with Wasmecto, run under .NET and as WebAssembly GC.
module FSharp.Wasm.Libs.NavTests

open Wasmecto
open FSharp.Wasm.Nav

/// (parent node or 0, name, id): the entrances of a node are its children; a range step leaves the node as it was.
let private entrances (edges: (int * string * int) list) : Entrances =
    fun path ->
        let parent = path |> List.rev |> List.tryPick (function Node(_, id) -> Some(int id) | _ -> None) |> Option.defaultValue 0
        edges |> List.filter (fun (p, _, _) -> p = parent) |> List.map (fun (_, name, id) -> name, Node("", string id))

let private edges =
    [ 0, "Accounting", 1; 0, "Plans", 2
      1, "2027", 10; 1, "2026", 11
      10, "B7", 100
      2, "Rollout", 20; 20, "Timeline", 200 ]

let private data = entrances edges
let private n (id: int) = Node("", string id)
let private at (steps: Step list) : Place = { Steps = steps }

let private trails =
    testList "Nav.Trail" [
        testCase "enter pushes, leave pops, back and forward walk the places, a new entry forgets forward" <| fun () ->
            let t = Trail.start Place.root |> Trail.enter (n 1) |> Trail.enter (n 10)
            Expect.equal t.Now (at [ n 1; n 10 ]) "entered"
            let l = Trail.leave t
            Expect.equal l.Now (at [ n 1 ]) "left"
            let b = Trail.back l
            Expect.equal b.Now (at [ n 1; n 10 ]) "back returns to where leave came from"
            let f = Trail.forward b
            Expect.equal f.Now (at [ n 1 ]) "forward again"
            let j = Trail.jump (at [ n 2 ]) b
            Expect.equal (Trail.canForward j) false "a new entry forgets forward"
            Expect.equal (Trail.back (Trail.back (Trail.back j))).Now Place.root "back to the root, and stays"
        testCase "the same place is no entry; leave at the root stays" <| fun () ->
            let t = Trail.start Place.root |> Trail.enter (n 1)
            Expect.equal (Trail.jump (at [ n 1 ]) t).Back.Length 1 "jump to where one is"
            Expect.equal (Trail.leave (Trail.leave t)).Back.Length 2 "leave at the root is no entry"
            Expect.equal (Place.leave Place.root) Place.root "root"
        testCase "a zoom gesture is one entry: back returns to where it began" <| fun () ->
            let t0 = Trail.start (at [ n 1 ])
            let t = t0 |> Trail.zoom "x" 0.0 100.0 |> Trail.zoom "x" 10.0 90.0 |> Trail.zoom "x" 20.0 80.0
            Expect.equal t.Now (at [ n 1; Range("x", 20.0, 80.0) ]) "the last tick"
            Expect.equal t.Back.Length 1 "one entry"
            Expect.equal (Trail.back t).Now (at [ n 1 ]) "back to before the zoom"
            let t2 = t |> Trail.settle |> Trail.zoom "x" 30.0 70.0
            Expect.equal t2.Back.Length 2 "the next gesture is an entry of its own"
            Expect.equal (Place.depth t2.Now) 2 "and the same axis is the same step, not a level deeper"
        testCase "another axis, or another step, ends the gesture" <| fun () ->
            let t = Trail.start Place.root |> Trail.zoom "x" 0.0 1.0 |> Trail.zoom "y" 0.0 1.0
            Expect.equal (Place.depth t.Now) 2 "a second axis is a second step"
            let e = Trail.start Place.root |> Trail.zoom "x" 0.0 1.0 |> Trail.enter (n 1) |> Trail.zoom "x" 5.0 6.0
            Expect.equal (Place.depth e.Now) 3 "a zoom after an enter does not replace the step below"
        testCase "a pinch ticks two axes and is still one step per axis and one history entry" <| fun () ->
            let t = [ 1 .. 10 ] |> List.fold (fun t i -> t |> Trail.zoom "x" 0.0 (float i) |> Trail.zoom "y" 0.0 (float i)) (Trail.start Place.root)
            Expect.equal (Place.depth t.Now) 2 "one step per axis"
            Expect.equal t.Back.Length 1 "one entry"
            Expect.equal t.Now (at [ Range("x", 0.0, 10.0); Range("y", 0.0, 10.0) ]) "the last ticks"
            Expect.equal (Trail.back t).Now Place.root "back returns to where the pinch began"
        testCase "zooming in and out of one axis is one step with another range, each gesture an entry" <| fun () ->
            let t = Trail.start Place.root |> Trail.zoom "x" 2.0 3.0 |> Trail.settle |> Trail.zoom "x" 0.0 10.0
            Expect.equal t.Now (at [ Range("x", 0.0, 10.0) ]) "wider, not deeper"
            Expect.equal (Place.depth t.Now) 1 "depth 1"
            Expect.equal t.Back.Length 2 "two gestures, two entries"
            Expect.equal (Trail.back t).Now (at [ Range("x", 2.0, 3.0) ]) "back is the narrow view"
        testCase "back remembers at most `limit` places" <| fun () ->
            let t = [ 1 .. 150 ] |> List.fold (fun t i -> Trail.jump (at [ n i ]) t) (Trail.start Place.root)
            Expect.equal t.Back.Length Trail.limit "limit"
            Expect.equal t.Now (at [ n 150 ]) "the newest"
        testCase "the same document embedded twice is two places" <| fun () ->
            let a = at [ n 1; Node("notes", "5") ]
            let b = at [ n 2; Node("notes", "5") ]
            Expect.equal (a = b) false "two steps: the parent differs"
            Expect.equal (Node("notes", "5") = Node("other", "5")) false "the same id in another document is another step"
    ]

let private places =
    testList "Nav.Place" [
        testCase "a place that is true has no break; names, breadcrumb and speech come from the data" <| fun () ->
            let p = at [ n 1; n 10; n 100 ]
            Expect.equal (Place.check data p) None "true"
            Expect.equal (Place.names data p) [ "Accounting"; "2027"; "B7" ] "names"
            Expect.equal (Place.speak data p) "Accounting, 2027, B7, level 3" "spoken"
            Expect.equal (Place.breadcrumb data p |> List.map fst) [ "Accounting"; "2027"; "B7" ] "breadcrumb"
            Expect.equal (Place.breadcrumb data p |> List.map (fun (_, q) -> Place.depth q)) [ 1; 2; 3 ] "each is a way out"
            Expect.equal (Place.speak data Place.root) "start, level 0" "root"
        testCase "a step that is gone shows where the path broke and the nearest place that exists, in words" <| fun () ->
            let smaller = entrances (edges |> List.filter (fun (_, _, id) -> id <> 10))
            let p = at [ n 1; n 10; n 100 ]
            match Place.check smaller p with
            | Some b ->
                Expect.equal b.At 1 "the second step"
                Expect.equal b.Gone (n 10) "what is gone"
                Expect.equal b.Nearest (at [ n 1 ]) "the nearest"
                Expect.equal (Place.say smaller b) "Step 2 (node 10) is gone; you are at Accounting." "in words"
            | None -> failwith "the path is broken"
            Expect.equal (Place.check smaller (at [ n 99 ])) (Some { At = 0; Gone = n 99; Nearest = Place.root }) "a first step"
            Expect.equal (Place.say smaller { At = 0; Gone = n 99; Nearest = Place.root }) "Step 1 (node 99) is gone; you are at the start." "at the start"
        testCase "a range is valid when it is finite and ordered" <| fun () ->
            Expect.equal (Place.check data (at [ n 1; Range("x", 1.0, 2.0) ])) None "ordered"
            Expect.isTrue (Place.check data (at [ Range("x", 2.0, 1.0) ])).IsSome "reversed"
            Expect.isTrue (Place.check data (at [ Range("x", nan, 1.0) ])).IsSome "nan"
            Expect.isTrue (Place.check data (at [ Range("x", 0.0, infinity) ])).IsSome "infinite"
    ]

let private links =
    testList "Nav.Link" [
        testCase "a link is names, and survives other ids" <| fun () ->
            let p = at [ n 1; n 10; n 100 ]
            let text = Place.link data p
            Expect.equal text "Accounting/2027/B7" "names"
            let renumbered = entrances (edges |> List.map (fun (p, name, id) -> (if p = 0 then 0 else p + 1000), name, id + 1000))
            Expect.equal (Place.ofLink renumbered text) (Ok(at [ n 1001; n 1010; n 1100 ])) "resolved against other ids"
        testCase "a range is in the link; slash, tilde and percent in a name are escaped" <| fun () ->
            let odd = entrances [ 0, "a/b", 1; 1, "~x%", 2 ]
            let p = at [ n 1; n 2; Range("t", 1.5, 2.5) ]
            let text = Place.link odd p
            Expect.equal text "a%2Fb/%7Ex%25/~t=1.5..2.5" "written"
            Expect.equal (Place.ofLink odd text) (Ok p) "read back"
        testCase "a name that is gone is said, with the nearest place" <| fun () ->
            match Place.ofLink data "Accounting/2030/B7" with
            | Error u ->
                Expect.equal u.At 1 "the segment"
                Expect.equal u.Segment "2030" "its text"
                Expect.equal u.Nearest (at [ n 1 ]) "nearest"
            | Ok _ -> failwith "2030 does not exist"
            Expect.equal (Place.ofLink data "") (Ok Place.root) "empty is the root"
            Expect.isTrue (match Place.ofLink data "Accounting/~x=1" with Error _ -> true | Ok _ -> false) "a range that is no range"
    ]

let private twins = entrances [ 0, "Doc", 1; 0, "Doc", 2; 0, "", 3; 0, "", 4; 1, "Timeline", 10; 2, "Timeline", 20 ]

let private faults =
    testList "Nav.Link" [
        testCase "two entrances with one name: the link of the second opens the second" <| fun () ->
            let second = at [ n 2; n 20 ]
            let text = Place.link twins second
            Expect.equal text "Doc~2/Timeline" "the second of that name, then the only timeline there"
            Expect.equal (Place.ofLink twins text) (Ok second) "resolved to the second"
            Expect.equal (Place.link twins (at [ n 1 ])) "Doc" "the first stays plain"
            Expect.equal (Place.ofLink twins "Doc") (Ok(at [ n 1 ])) "and opens the first"
        testCase "a node with no name has a link that is not the root's" <| fun () ->
            Expect.equal (Place.link twins (at [ n 3 ])) "~1" "the first unnamed"
            Expect.equal (Place.link twins (at [ n 4 ])) "~2" "the second"
            Expect.equal (Place.ofLink twins "~2") (Ok(at [ n 4 ])) "resolved"
            Expect.equal (Place.ofLink twins "") (Ok Place.root) "empty is still the root"
        testCase "a range that is not a range is not read: NaN, reversed, infinite" <| fun () ->
            for text in [ "~x=NaN..1"; "~x=5..1"; "~x=0..Infinity" ] do
                Expect.isTrue (match Place.ofLink data text with Error _ -> true | Ok _ -> false) text
            Expect.equal (Place.ofLink data "~x=1..2") (Ok(at [ Range("x", 1.0, 2.0) ])) "a true one"
        testCase "a place that is not true is written as its nearest true place, and tryLink says it is not" <| fun () ->
            let broken = at [ n 1; n 99 ]
            Expect.equal (Place.link data broken) "Accounting" "the nearest, not 'node 99'"
            Expect.equal (Place.tryLink data broken) (Error { At = 1; Gone = n 99; Nearest = at [ n 1 ] }) "said"
            Expect.equal (Place.tryLink data (at [ n 1 ])) (Ok "Accounting") "a true one"
        testCase "a range of floats that are not short survives the link" <| fun () ->
            let p = at [ Range("t", 0.1 + 0.2, 1.0 / 3.0 + 7.0) ]
            Expect.equal (Place.ofLink data (Place.link data p)) (Ok p) "round trip"
    ]

let private repairs =
    testList "Nav.repair" [
        testCase "after the data changed the trail is true again: cut to what exists, doubles are one, the current place stays" <| fun () ->
            let t = Trail.start Place.root |> Trail.enter (n 1) |> Trail.enter (n 10) |> Trail.enter (n 100)
            let smaller = entrances (edges |> List.filter (fun (_, _, id) -> id <> 10))
            let r = Trail.repair smaller t
            Expect.equal r.Now (at [ n 1 ]) "now"
            Expect.equal r.Back [ Place.root ] "the places that became [1] are the current one, the root is left"
            Expect.equal (Place.check smaller r.Now) None "true"
    ]

let suites = [ trails; places; links; faults; repairs ]
