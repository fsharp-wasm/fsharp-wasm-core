/// The tests of FSharp.Wasm.Graph: the engine (sources and calcs, once each and in order, the early cut-off, reads that differ from run to run, cycles, a long chain), the document
/// (patches, their inverses, the same graph in any order, lists, columns) and its history.  Written with Wasmecto, run under .NET and as WebAssembly GC.
module FSharp.Wasm.Libs.GraphTests

open Wasmecto
open FSharp.Wasm.Graph

let private quiet (_: int) (_: int) : unit = ()
let private calc (e: Engine) (f: unit -> int) : Calc<int> = Calc<int>(e, Same.int, -1, quiet, f)
let private source (e: Engine) (v: int) : Source<int> = Source<int>(e, v, Same.int)

let engine =
    testList "Graph.Engine" [
        testCase "a calc is made of what it reads, and runs again when that changes" <| fun () ->
            let e = Engine()
            let a = source e 2
            let b = source e 3
            let sum = calc e (fun () -> a.Value + b.Value)
            Expect.equal sum.Value 5 "first value"
            a.Set 10 |> ignore
            Expect.equal sum.Value 5 "nothing moves before the flush"
            let f = e.Flush()
            Expect.equal sum.Value 13 "after it"
            Expect.equal (f.Reached, f.Ran, f.Changed) (1, 1, 1) "one calc reached, ran, changed"
            Expect.isFalse (a.Set 10) "the same value is no change"
            Expect.equal (e.Flush()).Reached 0 "and reaches nothing"
        testCase "a calc runs once after the cells it reads, also in a diamond" <| fun () ->
            let e = Engine()
            let x = source e 1
            let mutable runs = 0
            let left = calc e (fun () -> x.Value + 1)
            let right = calc e (fun () -> x.Value * 10)
            let bottom = calc e (fun () -> runs <- runs + 1; left.Value + right.Value)
            runs <- 0
            x.Set 2 |> ignore
            let f = e.Flush()
            Expect.equal runs 1 "the bottom ran once, not twice"
            Expect.equal bottom.Value 23 "with both new values"
            Expect.equal f.Ran 3 "three runs"
        testCase "early cut-off: what reads a calc that came out the same does not run" <| fun () ->
            let e = Engine()
            let x = source e 5
            let positive = calc e (fun () -> if x.Value > 0 then 1 else 0)
            let mutable runs = 0
            let label = calc e (fun () -> runs <- runs + 1; positive.Value * 100)
            runs <- 0
            x.Set 6 |> ignore
            let f = e.Flush()
            Expect.equal runs 0 "label was not run: positive is still 1"
            Expect.equal (f.Reached, f.Ran, f.Changed) (2, 1, 0) "two reached, one ran, none changed: the cut-off saved one"
            x.Set -1 |> ignore
            e.Flush() |> ignore
            Expect.equal (runs, label.Value) (1, 0) "now it ran, and it is 0"
        testCase "what a calc reads can differ from run to run: the branch not taken is not a dependency" <| fun () ->
            let e = Engine()
            let useA = source e 1
            let a = source e 10
            let b = source e 20
            let mutable runs = 0
            let pick = calc e (fun () -> runs <- runs + 1; if useA.Value = 1 then a.Value else b.Value)
            runs <- 0
            b.Set 21 |> ignore
            e.Flush() |> ignore
            Expect.equal runs 0 "b is not read while a is picked"
            useA.Set 0 |> ignore
            e.Flush() |> ignore
            Expect.equal pick.Value 21 "now b"
            runs <- 0
            a.Set 11 |> ignore
            e.Flush() |> ignore
            Expect.equal runs 0 "and a is not read any more"
        testCase "calcs that read each other have the value of a cycle, and are themselves again when it is broken" <| fun () ->
            let e = Engine()
            let t = source e 1
            let other : Calc<int> option ref = ref None
            let b = calc e (fun () -> match other.Value with Some a -> a.Value + 1 | None -> 0)
            let a = calc e (fun () -> t.Value + b.Value)
            Expect.equal (a.Value, b.Value) (1, 0) "no cycle yet"
            other.Value <- Some a
            b.Invalidate()
            e.Flush() |> ignore
            Expect.equal (a.Value, b.Value) (-1, -1) "both are the cycle"
            other.Value <- None
            b.Invalidate()
            e.Flush() |> ignore
            Expect.equal (a.Value, b.Value) (1, 0) "the cycle is gone with its cause"
        testCase "a calc that reads itself is a cycle" <| fun () ->
            let e = Engine()
            let self : Calc<int> option ref = ref None
            let t = source e 1
            let c = calc e (fun () -> match self.Value with Some s -> s.Value + t.Value | None -> t.Value)
            self.Value <- Some c
            t.Set 2 |> ignore
            e.Flush() |> ignore
            Expect.equal c.Value -1 "itself"
        testCase "onChange hears the old and the new value, in the order of the flush, and not the first one" <| fun () ->
            let e = Engine()
            let x = source e 1
            let heard = ResizeArray<string>()
            let first = Calc<int>(e, Same.int, -1, (fun a b -> heard.Add("first " + string a + ">" + string b)), fun () -> x.Value + 1)
            let second = Calc<int>(e, Same.int, -1, (fun a b -> heard.Add("second " + string a + ">" + string b)), fun () -> first.Value * 2)
            Expect.equal heard.Count 0 "making them tells nobody"
            x.Set 5 |> ignore
            e.Flush() |> ignore
            Expect.equal (String.concat "; " heard) "first 2>6; second 4>12" "dependency order"
        testCase "a chain a hundred thousand long is a walk and not a call stack" <| fun () ->
            let e = Engine()
            let x = source e 0
            let n = 100000
            let chain = Array.zeroCreate<Calc<int>> n
            chain.[0] <- calc e (fun () -> x.Value + 1)
            for i in 1 .. n - 1 do
                let prev = chain.[i - 1]
                chain.[i] <- calc e (fun () -> prev.Value + 1)
            Expect.equal chain.[n - 1].Value n "made"
            x.Set 10 |> ignore
            let f = e.Flush()
            Expect.equal chain.[n - 1].Value (n + 10) "every one moved"
            Expect.equal f.Ran n "each ran once"
        testCase "invalidate: what the engine cannot see (a name of the host) is told" <| fun () ->
            let e = Engine()
            let mutable host = 1
            let c = calc e (fun () -> host * 10)
            let d = calc e (fun () -> c.Value + 1)
            host <- 2
            Expect.equal d.Value 11 "nothing moves by itself"
            c.Invalidate()
            e.Flush() |> ignore
            Expect.equal d.Value 21 "told, it does"
    ]

let private text (a: Atom) : string = Atom.toText a
let private itemsOf (d: Doc) (id: int) (f: string) : string = d.Items(id, f) |> Array.map text |> String.concat ","

/// Two actors that have both seen the node `id` (made by the first).
let private pair () : Doc * Doc * int =
    let a = Doc(1)
    let b = Doc(2)
    let made = a.Edit("make", fun tx -> tx.Create "Thing" |> ignore)
    b.Apply made.Patch |> ignore
    let id = match made.Patch.Ops with Create (id, _) :: _ -> id | _ -> -1
    (a, b, id)

let doc =
    testList "Graph.Doc" [
        testCase "a node has a kind and fields, and an edit is a patch with every edit stamped" <| fun () ->
            let d = Doc(1)
            let mutable id = 0
            let applied =
                d.Edit("name it", fun tx ->
                    id <- tx.Create "Account"
                    tx.Set(id, "name", Text "Revenue")
                    tx.Set(id, "level", Num 1.0)
                    tx.Set(id, "open", Bool true))
            Expect.equal (d.Kind id) "Account" "its kind"
            Expect.equal (d.Get(id, "name")) (Text "Revenue") "a text"
            Expect.equal (d.Get(id, "level")) (Num 1.0) "a number"
            Expect.equal (d.Get(id, "missing")) Nil "what was never set is nothing"
            Expect.equal applied.Patch.Ops.Length 4 "four edits"
            Expect.isTrue (applied.Patch.Ops |> List.forall (fun op -> match op with Set (_, _, _, s) -> s <> Stamp.none | _ -> true)) "every one stamped"
            Expect.equal (id % 1024) 1 "the id says who made it"
        testCase "the inverse of a patch takes the step back, and its inverse does it again" <| fun () ->
            let d = Doc(1)
            let mutable id = 0
            d.Edit("make", fun tx -> id <- tx.Create "Thing"; tx.Set(id, "x", Num 1.0)) |> ignore
            let step = d.Edit("change", fun tx -> tx.Set(id, "x", Num 2.0); tx.Set(id, "y", Text "new"))
            Expect.equal (d.Get(id, "x"), d.Get(id, "y")) (Num 2.0, Text "new") "changed"
            let back = d.Apply step.Inverse
            Expect.equal (d.Get(id, "x"), d.Get(id, "y")) (Num 1.0, Nil) "back"
            d.Apply back.Inverse |> ignore
            Expect.equal (d.Get(id, "x"), d.Get(id, "y")) (Num 2.0, Text "new") "and again"
        testCase "a patch taken elsewhere gives the same graph" <| fun () ->
            let a = Doc(1)
            let b = Doc(2)
            let mutable id = 0
            let p1 = a.Edit("one", fun tx -> id <- tx.Create "Thing"; tx.Set(id, "x", Num 1.0); tx.Put(id, "m", "k", Text "v"); tx.Insert(id, "l", 0, Text "a"))
            let p2 = a.Edit("two", fun tx -> tx.Append(id, "c", [| 1.0; 2.0 |]))
            b.Apply p1.Patch |> ignore
            b.Apply p2.Patch |> ignore
            Expect.equal (b.Get(id, "x"), b.Entry(id, "m", "k"), itemsOf b id "l") (Num 1.0, Text "v", "a") "register, map, list"
            Expect.equal (b.Count(id, "c")) 2 "column"
            Expect.equal (b.Apply p1.Patch).Inverse.Ops [] "the same patch again changes nothing: a stamp that is not newer, an item that is there"
        testCase "two edits of one field that did not see each other: the later stamp wins, in any order" <| fun () ->
            let (a, b, id) = pair ()
            let pa = a.Edit("a", fun tx -> tx.Set(id, "x", Text "from a"))
            let pb = b.Edit("b", fun tx -> tx.Set(id, "x", Text "from b"))
            a.Apply pb.Patch |> ignore
            b.Apply pa.Patch |> ignore
            Expect.equal (a.Get(id, "x")) (b.Get(id, "x")) "the same on both"
            Expect.equal (a.Get(id, "x")) (Text "from b") "the higher actor at the same clock"
            // and a later edit of the loser wins over both
            let later = a.Edit("later", fun tx -> tx.Set(id, "x", Text "later"))
            b.Apply later.Patch |> ignore
            Expect.equal (b.Get(id, "x")) (Text "later") "a clock that has seen both goes on from there"
        testCase "a list: places, and an item taken out" <| fun () ->
            let d = Doc(1)
            let mutable id = 0
            d.Edit("fill", fun tx -> id <- tx.Create "List"; (for i in 0 .. 2 do tx.Insert(id, "l", i, Text (string i)))) |> ignore
            Expect.equal (itemsOf d id "l") "0,1,2" "in order"
            d.Edit("front", fun tx -> tx.Insert(id, "l", 0, Text "f")) |> ignore
            Expect.equal (itemsOf d id "l") "f,0,1,2" "at the front"
            d.Edit("middle", fun tx -> tx.Insert(id, "l", 2, Text "m")) |> ignore
            Expect.equal (itemsOf d id "l") "f,0,m,1,2" "in the middle"
            let gone = d.Edit("remove", fun tx -> tx.Remove(id, "l", 2))
            Expect.equal (itemsOf d id "l") "f,0,1,2" "an item taken out"
            d.Apply gone.Inverse |> ignore
            Expect.equal (itemsOf d id "l") "f,0,m,1,2" "and put back where it was"
        testCase "concurrent inserts after the same item end in the same order whichever arrives first" <| fun () ->
            let (a, b, id) = pair ()
            let seed = a.Edit("seed", fun tx -> tx.Insert(id, "l", 0, Text "x"))
            b.Apply seed.Patch |> ignore
            let pa = a.Edit("a", fun tx -> tx.Insert(id, "l", 1, Text "A1"); tx.Insert(id, "l", 2, Text "A2"))
            let pb = b.Edit("b", fun tx -> tx.Insert(id, "l", 1, Text "B1"))
            a.Apply pb.Patch |> ignore
            b.Apply pa.Patch |> ignore
            Expect.equal (itemsOf a id "l") (itemsOf b id "l") "the same list on both"
            Expect.equal ((itemsOf a id "l").Split(',').Length) 4 "all four are there"
            Expect.stringStarts (itemsOf a id "l") "x," "after the item they were put behind"
        testCase "a map: keys, an entry that is read before it is there, and a key that goes" <| fun () ->
            let d = Doc(1)
            let mutable id = 0
            d.Edit("make", fun tx -> id <- tx.Create "Map") |> ignore
            let seen = ResizeArray<string>()
            let reader = Calc<string>(d.Engine, Same.text, "cycle", (fun _ n -> seen.Add n), fun () -> text (d.Entry(id, "m", "b")))
            let count = Calc<int>(d.Engine, Same.int, -1, (fun _ _ -> ()), fun () -> (d.Keys(id, "m")).Length)
            d.Edit("a", fun tx -> tx.Put(id, "m", "a", Num 1.0)) |> ignore
            Expect.equal seen.Count 0 "a key that the calc does not read does not reach it"
            Expect.equal count.Value 1 "but the keys changed"
            d.Edit("b", fun tx -> tx.Put(id, "m", "b", Text "here")) |> ignore
            Expect.equal (String.concat "," seen) "here" "the key it waited for"
            Expect.equal (String.concat "," (d.Keys(id, "m"))) "a,b" "the keys, in order"
            d.Edit("b gone", fun tx -> tx.Put(id, "m", "b", Nil)) |> ignore
            Expect.equal (String.concat "," (d.Keys(id, "m"))) "a" "a key that holds nothing is not a key"
            Expect.equal reader.Value "" "and the reader is empty again"
        testCase "a column: append, write, truncate, and what changed for a calc that follows the end" <| fun () ->
            let d = Doc(1)
            let mutable id = 0
            d.Edit("make", fun tx -> id <- tx.Create "Series") |> ignore
            // a calc that sums a column and keeps what it has summed: it adds only the new numbers while the column has only grown
            let mutable seen = 0
            let mutable total = 0.0
            let mutable epoch = -1
            let mutable scanned = 0
            let sum =
                Calc<float>(d.Engine, Same.float, nan, (fun _ _ -> ()), fun () ->
                    let n = d.Count(id, "v")
                    let e = d.Epoch(id, "v")
                    if e <> epoch || n < seen then
                        seen <- 0
                        total <- 0.0
                        epoch <- e
                    let data = d.Data(id, "v")
                    for i in seen .. n - 1 do
                        total <- total + data.[i]
                        scanned <- scanned + 1
                    seen <- n
                    total)
            d.Edit("one", fun tx -> tx.Append(id, "v", [| 1.0; 2.0; 3.0 |])) |> ignore
            d.Edit("two", fun tx -> tx.Append(id, "v", [| 4.0 |])) |> ignore
            Expect.equal (sum.Value, scanned) (10.0, 4) "each number was added once"
            d.Edit("over", fun tx -> tx.Write(id, "v", 1, [| 20.0 |])) |> ignore
            Expect.equal sum.Value 28.0 "a write is a new sum"
            Expect.equal scanned 8 "the whole column again"
            let cut = d.Edit("cut", fun tx -> tx.Truncate(id, "v", 2))
            Expect.equal (sum.Value, d.Count(id, "v")) (21.0, 2) "truncated"
            d.Apply cut.Inverse |> ignore
            Expect.equal (sum.Value, d.Count(id, "v")) (28.0, 4) "and the inverse puts the numbers back"
            for i in 1 .. 100 do d.Edit("grow", fun tx -> tx.Append(id, "v", [| 1.0 |])) |> ignore
            Expect.equal (d.Count(id, "v")) 104 "the array grew"
        testCase "an edit that arrives before the creation of its node is kept for it" <| fun () ->
            let a = Doc(1)
            let b = Doc(2)
            let mutable id = 0
            let create = a.Edit("create", fun tx -> id <- tx.Create "Thing")
            let set = a.Edit("set", fun tx -> tx.Set(id, "x", Num 5.0))
            b.Apply set.Patch |> ignore
            Expect.equal (b.Get(id, "x")) (Num 5.0) "kept"
            b.Apply create.Patch |> ignore
            Expect.equal (b.Kind id, b.Get(id, "x")) ("Thing", Num 5.0) "and the node is what it was"
        testCase "Nodes are the nodes that exist, and a calc over them runs when one comes or goes and for nothing else" <| fun () ->
            let d = Doc(1)
            let nodes = Calc<int[]>(d.Engine, Same.never, [||], (fun _ _ -> ()), fun () -> d.Nodes)
            let mutable a = 0
            let mutable b = 0
            let made = d.Edit("two", fun tx -> a <- tx.Create "A"; b <- tx.Create "B")
            Expect.equal nodes.Value (Array.sort [| a; b |]) "both are there"
            Expect.equal made.Flushed.Ran 1 "one run for the two"
            let named = d.Edit("name", fun tx -> tx.Set(a, "name", Text "a"))
            Expect.equal named.Flushed.Ran 0 "a field is not a node"
            let gone = d.Edit("delete", fun tx -> tx.Delete b)
            Expect.equal nodes.Value [| a |] "one is gone"
            Expect.equal gone.Flushed.Ran 1 "and the calc ran"
            let back = d.Apply gone.Inverse
            Expect.equal nodes.Value (Array.sort [| a; b |]) "the undo brings it back"
            Expect.equal back.Flushed.Ran 1 "and the calc ran"
        testCase "Links are the Refs of the fields, in a register, an entry of a map and an item of a list, and a calc over them is reached by a Ref and by nothing else" <| fun () ->
            let d = Doc(1)
            let links = Calc<(int * int)[]>(d.Engine, Same.never, [||], (fun _ _ -> ()), fun () -> d.Links)
            let mutable a = 0
            let mutable b = 0
            let mutable c = 0
            d.Edit("three", fun tx -> a <- tx.Create "N"; b <- tx.Create "N"; c <- tx.Create "N") |> ignore
            Expect.equal links.Value [||] "no link yet"
            let other = d.Edit("a number", fun tx -> tx.Set(a, "size", Num 3.0); tx.Set(b, "title", Text "b"))
            Expect.equal other.Flushed.Ran 0 "a number and a text are no link"
            d.Edit("register", fun tx -> tx.Set(a, "next", Ref b)) |> ignore
            Expect.equal links.Value [| (a, b) |] "a register"
            d.Edit("map", fun tx -> tx.Put(a, "by", "key", Ref c)) |> ignore
            Expect.equal links.Value [| (a, c); (a, b) |] "a map entry (the field `by` is before `next`)"
            d.Edit("list", fun tx -> tx.Insert(b, "kids", 0, Ref c)) |> ignore
            Expect.equal links.Value [| (a, c); (a, b); (b, c) |] "a list item"
            let moved = d.Edit("retarget", fun tx -> tx.Set(a, "next", Ref c))
            Expect.equal links.Value [| (a, c); (a, c); (b, c) |] "a register that points elsewhere"
            Expect.equal moved.Flushed.Ran 1 "one run"
            let cut = d.Edit("cut", fun tx -> tx.Set(a, "next", Nil))
            Expect.equal links.Value [| (a, c); (b, c) |] "a register that is cleared"
            d.Apply cut.Inverse |> ignore
            Expect.equal links.Value [| (a, c); (a, c); (b, c) |] "and its undo"
            d.Edit("list again", fun tx -> tx.Remove(b, "kids", 0)) |> ignore
            Expect.equal links.Value [| (a, c); (a, c) |] "an item taken out of a list is no link"
            let gone = d.Edit("delete", fun tx -> tx.Delete a)
            Expect.equal links.Value [||] "the links of a node that is deleted are not drawn"
            Expect.equal gone.Flushed.Ran 1 "one run"
        testCase "a calc over the graph runs for the edits that reach it, and the answer of the edit says how many it left alone" <| fun () ->
            let d = Doc(1)
            let mutable id = 0
            d.Edit("make", fun tx -> id <- tx.Create "Thing"; tx.Set(id, "x", Num 3.0)) |> ignore
            let positive = Calc<bool>(d.Engine, (fun a b -> a = b), false, (fun _ _ -> ()), fun () -> (match d.Get(id, "x") with Num n -> n > 0.0 | _ -> false))
            let label = Calc<string>(d.Engine, Same.text, "", (fun _ _ -> ()), fun () -> if positive.Value then "up" else "down")
            let a = d.Edit("4", fun tx -> tx.Set(id, "x", Num 4.0))
            Expect.equal (a.Flushed.Reached, a.Flushed.Ran, a.Flushed.Changed) (2, 1, 0) "positive ran, came out the same, and label was left alone"
            let b = d.Edit("-1", fun tx -> tx.Set(id, "x", Num -1.0))
            Expect.equal (b.Flushed.Reached, b.Flushed.Ran, b.Flushed.Changed) (2, 2, 2) "now both"
            Expect.equal label.Value "down" "label"
    ]

let timeline =
    testList "Graph.Timeline" [
        testCase "steps are undone and done again, and what was done again is gone after a new step" <| fun () ->
            let d = Doc(1)
            let t = Timeline(d)
            let mutable id = 0
            t.Do("make", fun tx -> id <- tx.Create "Thing"; tx.Set(id, "x", Num 1.0)) |> ignore
            t.Do("two", fun tx -> tx.Set(id, "x", Num 2.0)) |> ignore
            t.Do("three", fun tx -> tx.Set(id, "x", Num 3.0)) |> ignore
            Expect.equal (d.Get(id, "x")) (Num 3.0) "three steps"
            t.Undo() |> ignore
            Expect.equal (d.Get(id, "x")) (Num 2.0) "one back"
            t.Undo() |> ignore
            Expect.equal (d.Get(id, "x")) (Num 1.0) "two back: an earlier step undone after a later one on the same field"
            t.Redo() |> ignore
            Expect.equal (d.Get(id, "x")) (Num 2.0) "forward"
            t.Do("branch", fun tx -> tx.Set(id, "x", Num 9.0)) |> ignore
            Expect.isFalse t.CanRedo "a new step ends what could be done again"
            t.Undo() |> ignore
            t.Undo() |> ignore
            Expect.equal (d.Get(id, "x")) (Num 1.0) "back to the start of the field"
            t.Undo() |> ignore
            Expect.equal (d.Exists id) false "the first step took the node away"
            Expect.isFalse t.CanUndo "nothing more"
        testCase "what is typed in one go is one step to undo, until it is sealed or another step comes" <| fun () ->
            let d = Doc(1)
            let t = Timeline(d)
            let mutable id = 0
            t.Do("make", fun tx -> id <- tx.Create "Thing"; tx.Set(id, "x", Text "")) |> ignore
            let typed (s: string) = t.Extend("typing", fun tx -> tx.Set(id, "x", Text(Atom.toText (d.Get(id, "x")) + s))) |> ignore
            typed "a"
            typed "b"
            t.Seal()
            typed "c"
            typed "d"
            t.Undo() |> ignore
            Expect.equal (d.Get(id, "x")) (Text "ab") "the second word"
            t.Redo() |> ignore
            Expect.equal (d.Get(id, "x")) (Text "abcd") "again"
            typed "e"
            t.Undo() |> ignore
            Expect.equal (d.Get(id, "x")) (Text "abcd") "typing after a redo is a step of its own"
            t.Undo() |> ignore
            t.Undo() |> ignore
            Expect.equal (d.Get(id, "x")) (Text "") "the first word"
        testCase "a document made again from its patches does not give out an id it already has" <| fun () ->
            let a = Doc(5)
            let first = a.Edit("make", fun tx -> tx.Set(tx.Create "Thing", "n", Num 1.0))
            let again = Doc(5)
            again.Apply first.Patch |> ignore
            let second = again.Edit("make another", fun tx -> tx.Set(tx.Create "Thing", "n", Num 2.0))
            Expect.equal again.Nodes.Length 2 "two things, not one written over"
            Expect.equal [ for id in again.Nodes -> again.Get(id, "n") ] [ Num 1.0; Num 2.0 ] "each with its own value"
            Expect.equal second.Patch.Actor 5 "the same actor as before"
        testCase "the tape names an undo and a redo by the step they take back or do again" <| fun () ->
            let d = Doc(1)
            let t = Timeline(d)
            let mutable id = 0
            t.Do("make", fun tx -> id <- tx.Create "Thing") |> ignore
            t.Do("set x", fun tx -> tx.Set(id, "x", Num 1.0)) |> ignore
            t.Undo() |> ignore
            t.Redo() |> ignore
            t.Undo() |> ignore
            Expect.equal (t.Tape |> Array.map (fun e -> e.Label) |> String.concat ",") "make,set x,undo set x,redo set x,undo set x" "not undo undo, and not an undo for a redo"
        testCase "what happened to a node is its chain on the tape: the steps that touched it, undone ones and steps from elsewhere included, and not the others" <| fun () ->
            let a = Doc(1)
            let t = Timeline(a)
            let mutable x = 0
            let mutable y = 0
            t.Do("make", fun tx -> x <- tx.Create "Thing"; y <- tx.Create "Thing") |> ignore
            t.Do("x one", fun tx -> tx.Set(x, "n", Num 1.0)) |> ignore
            t.Do("y one", fun tx -> tx.Set(y, "n", Num 1.0)) |> ignore
            t.Do("x two", fun tx -> tx.Set(x, "n", Num 2.0)) |> ignore
            t.Undo() |> ignore
            let labels (id: int) = t.HistoryOf id |> List.map (fun e -> e.Label) |> String.concat ","
            Expect.equal (labels x) "undo x two,x two,x one,make" "x: newest first"
            Expect.equal (labels y) "y one,make" "y: nothing of x in it"
            Expect.equal (labels 99) "" "a node that was never touched"
        testCase "the tape as a value stays as it was when steps are added" <| fun () ->
            let t = Timeline(Doc(1))
            let mutable id = 0
            t.Do("make", fun tx -> id <- tx.Create "Thing") |> ignore
            let before = t.Journal
            t.Do("set", fun tx -> tx.Set(id, "n", Num 1.0)) |> ignore
            Expect.equal (FSharp.Wasm.Persist.Journal.count before, t.Tape.Length) (1, 2) "the version taken is one step, the tape is two"
        testCase "the tape has every step with its patch and its flush, and a step from elsewhere is on it and stays out of the undo" <| fun () ->
            let a = Doc(1)
            let ta = Timeline(a)
            let b = Doc(2)
            let tb = Timeline(b)
            let mutable id = 0
            let made = ta.Do("make", fun tx -> id <- tx.Create "Thing")
            tb.Receive made.Patch |> ignore
            let theirs = tb.Do("theirs", fun tx -> tx.Set(id, "x", Text "b"))
            ta.Receive theirs.Patch |> ignore
            ta.Do("mine", fun tx -> tx.Set(id, "y", Text "a")) |> ignore
            let tape = ta.Tape
            Expect.equal (tape |> Array.map (fun e -> e.Label) |> String.concat ",") "make,theirs,mine" "in order"
            Expect.equal (tape |> Array.map (fun e -> e.Remote) |> Array.toList) [ false; true; false ] "who"
            Expect.equal (tape |> Array.map (fun e -> e.Number) |> Array.toList) [ 1; 2; 3 ] "numbered"
            ta.Undo() |> ignore
            Expect.equal (a.Get(id, "y"), a.Get(id, "x")) (Nil, Text "b") "undo takes my step and not theirs"
            ta.Undo() |> ignore
            Expect.equal (a.Exists id, a.Get(id, "x")) (false, Text "b") "the next one is my own first step, not theirs"
    ]

let hybridClock =
    testList "Graph.Stamp (hybrid logical clock)" [
        testCase "an edit made later by the wall clock wins after hours offline, however many edits the others made meanwhile" <| fun () ->
            let a = Doc(1)
            let b = Doc(2)
            let t0 = Stamp.epoch + 1000000L
            let now = ref t0
            a.UseWallClock(fun () -> now.Value)
            b.UseWallClock(fun () -> now.Value)
            let mutable id = 0
            let made = a.Edit("make", fun tx -> id <- tx.Create "Thing"; tx.Set(id, "x", Num 0.0))
            b.Apply made.Patch |> ignore
            let theirs = ResizeArray<Patch>()
            for i in 1 .. 50 do
                now.Value <- t0 + int64 i * 1000L
                theirs.Add (b.Edit("online", fun tx -> tx.Set(id, "x", Num (float i)))).Patch
            now.Value <- t0 + 3600000L
            let mine = (a.Edit("offline", fun tx -> tx.Set(id, "x", Num 999.0))).Patch
            for p in theirs do a.Apply p |> ignore
            b.Apply mine |> ignore
            Expect.equal (a.Get(id, "x"), b.Get(id, "x")) (Num 999.0, Num 999.0) "the edit made an hour later wins on both sides"
        testCase "without a wall clock the stamps only count: the side with more edits behind it wins (a Lamport clock)" <| fun () ->
            let a = Doc(1)
            let b = Doc(2)
            let mutable id = 0
            let made = a.Edit("make", fun tx -> id <- tx.Create "Thing"; tx.Set(id, "x", Num 0.0))
            b.Apply made.Patch |> ignore
            let theirs = ResizeArray<Patch>()
            for i in 1 .. 50 do theirs.Add (b.Edit("online", fun tx -> tx.Set(id, "x", Num (float i)))).Patch
            let mine = (a.Edit("offline", fun tx -> tx.Set(id, "x", Num 999.0))).Patch
            for p in theirs do a.Apply p |> ignore
            b.Apply mine |> ignore
            Expect.equal (a.Get(id, "x"), b.Get(id, "x")) (Num 50.0, Num 50.0) "both sides agree, on the one with the higher count"
        testCase "stamps grow when the wall clock stands still or goes back, and say who and when" <| fun () ->
            let d = Doc(3)
            let now = ref (Stamp.epoch + 5000L)
            d.UseWallClock(fun () -> now.Value)
            let mutable id = 0
            d.Edit("make", fun tx -> id <- tx.Create "Thing") |> ignore
            let stamps = ResizeArray<int64>()
            for i in 1 .. 5000 do
                if i = 2500 then now.Value <- Stamp.epoch + 1000L
                match (d.Edit("set", fun tx -> tx.Set(id, "x", Num (float i)))).Patch.Ops with
                | [ Set (_, _, _, s) ] -> stamps.Add s
                | _ -> ()
            Expect.equal stamps.Count 5000 "five thousand stamps"
            let mutable growing = true
            for i in 1 .. stamps.Count - 1 do
                if stamps.[i] <= stamps.[i - 1] then growing <- false
            Expect.isTrue growing "strictly growing, also across the second the wall clock went back"
            Expect.equal (Stamp.actor stamps.[0]) 3 "the actor"
            Expect.equal (Stamp.unixMs (Stamp.clock stamps.[0])) (Stamp.epoch + 5000L) "the wall time, to the millisecond, while the clock follows it"
        testCase "the clock moves past a stamp it has seen from a later time than its own" <| fun () ->
            let a = Doc(1)
            let b = Doc(2)
            a.UseWallClock(fun () -> Stamp.epoch + 900000L)
            b.UseWallClock(fun () -> Stamp.epoch + 100000L)
            let mutable id = 0
            let made = a.Edit("make", fun tx -> id <- tx.Create "Thing"; tx.Set(id, "x", Num 1.0))
            b.Apply made.Patch |> ignore
            let mine = (b.Edit("after", fun tx -> tx.Set(id, "x", Num 2.0))).Patch
            a.Apply mine |> ignore
            Expect.equal (a.Get(id, "x"), b.Get(id, "x")) (Num 2.0, Num 2.0) "an edit made after seeing the other is after it, though the wall clock of b is behind"
    ]

// ── the properties the design stands on, checked on random histories ─────────────────────────────────────────────────────────────────────────────────────────────────────────────
// A deterministic sequence of numbers (the same under .NET and as WasmGC).
let private draw (seed: int64) =
    let s = ref seed
    fun (n: int) ->
        s.Value <- s.Value * 6364136223846793005L + 1442695040888963407L
        int ((s.Value >>> 33) &&& 0x7FFFFFFFL) % n

/// What a replica says about the nodes: whether each is there, a register, a map, a list and a column of it.  Two replicas that agree on this agree on everything the tests write.  (`Data` may be
/// longer than the column: the column is its `Count` first values.)
let private fingerprint (ids: int list) (d: Doc) : string =
    ids
    |> List.map (fun id ->
        let keys = d.Keys(id, "m") |> Array.sort
        let entries = keys |> Array.map (fun k -> k + "=" + text (d.Entry(id, "m", k))) |> String.concat ","
        String.concat "|" [ string id; (if d.Exists id then "1" else "0"); text (d.Get(id, "x")); entries; itemsOf d id "l"; d.Data(id, "c") |> Array.truncate (d.Count(id, "c")) |> Array.map string |> String.concat "," ])
    |> String.concat "\n"

/// Edits of one actor at one moment, chosen from what it sees: a register, an entry of a map, an item put in or taken out of a list, now and then a node taken out, and for the first actor
/// (a column has one writer) a value appended.
let private someEdits (ids: int[]) (pick: int -> int) (d: Doc) (actor: int) : Applied =
    d.Edit("a step", fun tx ->
        for _ in 0 .. pick 5 do
            let id = ids.[pick ids.Length]
            match pick 20 with
            | 0 | 1 | 2 | 3 -> tx.Set(id, "x", (if pick 2 = 0 then Num(float (pick 100)) else Text("t" + string (pick 100))))
            | 4 | 5 | 6 | 7 -> tx.Put(id, "m", "k" + string (pick 4), Text("v" + string (pick 100)))
            | 8 | 9 | 10 | 11 | 12 -> tx.Insert(id, "l", pick (1 + d.Items(id, "l").Length), Text("i" + string (pick 1000)))
            | 13 | 14 | 15 -> tx.Remove(id, "l", pick (1 + d.Items(id, "l").Length))
            | 16 -> if id <> ids.[0] && id <> ids.[1] then tx.Delete id
            | _ -> if actor = 1 then tx.Append(id, "c", [| float (pick 100) |]))

/// Four nodes, made by one replica: the patch and the ids it gave them (an id has the actor in it).
let private madeBy (d: Doc) : Applied * int[] =
    let applied = d.Edit("make", fun tx -> for _ in 1 .. 4 do tx.Create "Thing" |> ignore)
    applied, applied.Patch.Ops |> List.choose (fun o -> match o with Create (i, _) -> Some i | _ -> None) |> Array.ofList

let convergence =
    testList "Graph.Doc on random histories" [
        testCase "replicas that edit at the same time and then exchange their patches in any order end in the same state" <| fun () ->
            for seed in [ 11L; 29L; 83L; 101L; 977L ] do
                let pick = draw seed
                let replicas = [| Doc(1); Doc(2); Doc(3) |]
                let made, ids = madeBy replicas.[0]
                // the ids of the four nodes are the ones the first replica gave; the others learn them from the patch
                for r in 1 .. 2 do replicas.[r].Apply made.Patch |> ignore
                Expect.equal ids.Length 4 "four nodes"
                let fingerprint = fingerprint (List.ofArray ids)
                for round in 1 .. 40 do
                    // everyone edits what they see, without seeing the others
                    let patches = replicas |> Array.mapi (fun i d -> (someEdits ids pick d (i + 1)).Patch)
                    // then everyone takes the patches of the others, the ones of one actor in the order they were made and the actors interleaved at random
                    for r in 0 .. 2 do
                        let queues = [| for i in 0 .. 2 do if i <> r then yield ResizeArray<Patch>([ patches.[i] ]) |]
                        let mutable left = queues |> Array.sumBy (fun q -> q.Count)
                        while left > 0 do
                            let q = queues.[pick queues.Length]
                            if q.Count > 0 then
                                replicas.[r].Apply q.[0] |> ignore
                                q.RemoveAt 0
                                left <- left - 1
                    let f0 = fingerprint replicas.[0]
                    Expect.equal (fingerprint replicas.[1]) f0 $"seed {seed}, round {round}: the second replica has the state of the first"
                    Expect.equal (fingerprint replicas.[2]) f0 $"seed {seed}, round {round}: the third replica has the state of the first"
        testCase "a replica that takes every patch from an empty graph, in the order they were made, has the state the others have" <| fun () ->
            let pick = draw 5L
            let live = [| Doc(1); Doc(2) |]
            let all = ResizeArray<Patch>()
            let made, ids = madeBy live.[0]
            let fingerprint = fingerprint (List.ofArray ids)
            live.[1].Apply made.Patch |> ignore
            all.Add made.Patch
            for _ in 1 .. 60 do
                let a = someEdits ids pick live.[0] 1
                let b = someEdits ids pick live.[1] 2
                all.Add a.Patch
                all.Add b.Patch
                live.[0].Apply b.Patch |> ignore
                live.[1].Apply a.Patch |> ignore
            let fresh = Doc(9)
            for p in all do fresh.Apply p |> ignore
            Expect.equal (fingerprint fresh) (fingerprint live.[0]) "the replay is the live graph"
            Expect.equal (fingerprint live.[1]) (fingerprint live.[0]) "and the two live ones agree"
        testCase "the inverse of every step takes the graph back to what it was, for a long random history" <| fun () ->
            let pick = draw 3L
            let d = Doc(1)
            let _, ids = madeBy d
            let fingerprint = fingerprint (List.ofArray ids)
            for step in 1 .. 200 do
                let before = fingerprint d
                let applied = someEdits ids pick d 1
                let after = fingerprint d
                if after <> before then
                    // taking a step back and doing it again are edits like any other (new stamps, the old values), so the inverse of the inverse is the redo: the patch of the step itself would lose to the newer stamps
                    let undone = d.Apply applied.Inverse
                    Expect.equal (fingerprint d) before $"step {step}: the inverse restored what was there before"
                    d.Apply undone.Inverse |> ignore
                    Expect.equal (fingerprint d) after $"step {step}: and the inverse of the inverse did the step again"
    ]

/// The same as `fingerprint`, read from a snapshot.
let private worldFingerprint (ids: int list) (w: World) : string =
    ids
    |> List.map (fun id ->
        let keys = World.keys id "m" w
        let entries = keys |> Array.map (fun k -> k + "=" + text (World.entry id "m" k w)) |> String.concat ","
        String.concat "|" [ string id; (if World.exists id w then "1" else "0"); text (World.get id "x" w); entries; World.items id "l" w |> Array.map text |> String.concat ","; World.columnData id "c" w |> Array.map string |> String.concat "," ])
    |> String.concat "\n"

let snapshots =
    testList "Graph.Doc snapshots" [
        testCase "the snapshot is the state: after every step of a long random history it says what the live graph says" <| fun () ->
            let pick = draw 17L
            let d = Doc(1)
            d.TrackWorld true
            let _, ids = madeBy d
            let live, shot = fingerprint (List.ofArray ids), worldFingerprint (List.ofArray ids)
            for step in 1 .. 300 do
                someEdits ids pick d 1 |> ignore
                Expect.equal (shot d.Snapshot) (live d) $"step {step}"
        testCase "a snapshot stays as it was while the document goes on, and the graph it took is the graph of that moment" <| fun () ->
            let pick = draw 23L
            let d = Doc(1)
            d.TrackWorld true
            let _, ids = madeBy d
            let live, shot = fingerprint (List.ofArray ids), worldFingerprint (List.ofArray ids)
            for _ in 1 .. 40 do someEdits ids pick d 1 |> ignore
            let held = d.Snapshot
            let atThatMoment = live d
            for _ in 1 .. 200 do someEdits ids pick d 1 |> ignore
            Expect.equal (shot held) atThatMoment "the held snapshot is the graph of the moment it was taken"
            Expect.notEqual (live d) atThatMoment "and the graph went on"
        testCase "tracking from the middle builds the snapshot from what is there, and undoing and redoing keep it in step" <| fun () ->
            let pick = draw 31L
            let d = Doc(1)
            let _, ids = madeBy d
            let live, shot = fingerprint (List.ofArray ids), worldFingerprint (List.ofArray ids)
            for _ in 1 .. 60 do someEdits ids pick d 1 |> ignore
            d.TrackWorld true
            Expect.equal (shot d.Snapshot) (live d) "built from the live state"
            for step in 1 .. 100 do
                let applied = someEdits ids pick d 1
                if step % 3 = 0 then
                    let undone = d.Apply applied.Inverse
                    Expect.equal (shot d.Snapshot) (live d) $"step {step}: undone"
                    d.Apply undone.Inverse |> ignore
                Expect.equal (shot d.Snapshot) (live d) $"step {step}"
            d.TrackWorld false
            Expect.equal (shot d.Snapshot) (live d) "forgotten, the next snapshot is built from the live state again"
            for _ in 1 .. 20 do someEdits ids pick d 1 |> ignore
            Expect.equal (shot d.Snapshot) (live d) "and the one after it from what changed"
        testCase "without TrackWorld: the first snapshot is built, the next ones are made from what changed, and every one held stays as it was" <| fun () ->
            let pick = draw 53L
            let d = Doc(1)
            let _, ids = madeBy d
            let live, shot = fingerprint (List.ofArray ids), worldFingerprint (List.ofArray ids)
            let held = ResizeArray<World * string>()
            for round in 1 .. 60 do
                for _ in 1 .. (round % 7) + 1 do someEdits ids pick d 1 |> ignore
                if round % 3 <> 0 then held.Add((d.Snapshot, live d))
            Expect.isTrue (held.Count > 20) "there are snapshots to compare"
            for (w, was) in held do Expect.equal (shot w) was "a snapshot taken earlier says what the graph said then"
            Expect.equal (shot d.Snapshot) (live d) "and the last says what it says now"
        testCase "two snapshots with nothing between them are the same value, and a snapshot of a graph that was not touched does not make a new world" <| fun () ->
            let d = Doc(1)
            let _, ids = madeBy d
            let a = d.Snapshot
            let b = d.Snapshot
            Expect.isTrue (obj.ReferenceEquals(a, b)) "the same root"
        testCase "replicas that converged have the same snapshot" <| fun () ->
            let pick = draw 41L
            let a, b = Doc(1), Doc(2)
            a.TrackWorld true
            b.TrackWorld true
            let made, ids = madeBy a
            b.Apply made.Patch |> ignore
            let shot = worldFingerprint (List.ofArray ids)
            for _ in 1 .. 60 do
                let pa = (someEdits ids pick a 1).Patch
                let pb = (someEdits ids pick b 2).Patch
                a.Apply pb |> ignore
                b.Apply pa |> ignore
                Expect.equal (shot a.Snapshot) (shot b.Snapshot) "the same snapshot on both"
    ]

let timelineLimit =
    testList "Graph.Timeline limit" [
        testCase "a limit forgets the oldest steps to undo and keeps every step on the tape" <| fun () ->
            let d = Doc(1)
            let t = Timeline(d)
            t.Limit <- 3
            let mutable id = 0
            t.Do("make", fun tx -> id <- tx.Create "Thing"; tx.Set(id, "x", Num 0.0)) |> ignore
            for i in 1 .. 5 do t.Do("set", fun tx -> tx.Set(id, "x", Num (float i))) |> ignore
            Expect.equal t.Tape.Length 6 "the tape has all six steps"
            let mutable undone = 0
            while (t.Undo()).IsSome do undone <- undone + 1
            Expect.equal undone 3 "three steps can be undone"
            Expect.equal (d.Get(id, "x")) (Num 2.0) "back to what it was before the last three, no further"
            Expect.isFalse t.CanUndo "nothing more"
        testCase "redo still works after the limit, and a step after an undo is counted in the limit" <| fun () ->
            let d = Doc(1)
            let t = Timeline(d)
            t.Limit <- 2
            let mutable id = 0
            t.Do("make", fun tx -> id <- tx.Create "Thing"; tx.Set(id, "x", Num 0.0)) |> ignore
            t.Do("a", fun tx -> tx.Set(id, "x", Num 1.0)) |> ignore
            t.Do("b", fun tx -> tx.Set(id, "x", Num 2.0)) |> ignore
            t.Undo() |> ignore
            t.Redo() |> ignore
            Expect.equal (d.Get(id, "x")) (Num 2.0) "redone"
            t.Undo() |> ignore
            t.Undo() |> ignore
            Expect.isFalse t.CanUndo "two steps were all it kept"
            Expect.equal (d.Get(id, "x")) (Num 0.0) "the first two of three undone"
        testCase "letters typed under one label are one step to undo, as Edit.History folds a Replace of the same place under one key" <| fun () ->
            let d = Doc(1)
            let t = Timeline(d)
            t.Limit <- 2
            let mutable id = 0
            t.Do("make", fun tx -> id <- tx.Create "Thing"; tx.Set(id, "text", Text "")) |> ignore
            for w in [ "h"; "he"; "hel"; "hell"; "hello" ] do t.Extend("type", fun tx -> tx.Set(id, "text", Text w)) |> ignore
            Expect.equal t.Tape.Length 6 "every letter is on the tape"
            t.Undo() |> ignore
            Expect.equal (d.Get(id, "text")) (Text "") "one undo takes back the whole word"
        testCase "lowering the limit forgets at once, a limit of zero keeps nothing to undo" <| fun () ->
            let d = Doc(1)
            let t = Timeline(d)
            let mutable id = 0
            for i in 1 .. 4 do t.Do("s", fun tx -> (if i = 1 then id <- tx.Create "Thing"); tx.Set(id, "x", Num (float i))) |> ignore
            t.Limit <- 1
            Expect.isTrue t.CanUndo "one left"
            t.Limit <- 0
            Expect.isFalse t.CanUndo "none"
            t.Do("s", fun tx -> tx.Set(id, "x", Num 9.0)) |> ignore
            Expect.isFalse t.CanUndo "none is kept under a limit of zero"
    ]

let timelineTape =
    testList "Graph.Timeline tape" [
        testCase "a tape limit bounds the tape of a long session: 1000 steps hold at most twice the limit, the numbers go on, the newest are kept" <| fun () ->
            let d = Doc(1)
            let t = Timeline(d)
            t.TapeLimit <- 100
            let mutable id = 0
            t.Do("make", fun tx -> id <- tx.Create "Thing"; tx.Set(id, "x", Num 0.0)) |> ignore
            for i in 1 .. 999 do t.Do("set", fun tx -> tx.Set(id, "x", Num (float i))) |> ignore
            Expect.isTrue (t.Tape.Length <= 200 && t.Tape.Length >= 100) "between the limit and twice the limit"
            Expect.equal (Array.last t.Tape).Number 1000 "the last entry is the thousandth"
            Expect.equal (t.HistoryOf id).Length t.Tape.Length "the chain of the node is the kept entries"
            Expect.equal (d.Get(id, "x")) (Num 999.0) "the document is what it was"
            Expect.equal (t.Tape |> Array.pairwise |> Array.forall (fun (a, b) -> b.Number = a.Number + 1)) true "the kept entries are in order, one after the other"
        testCase "the undo goes on working on a tape that has forgotten its start" <| fun () ->
            let d = Doc(1)
            let t = Timeline(d)
            t.TapeLimit <- 10
            let mutable id = 0
            t.Do("make", fun tx -> id <- tx.Create "Thing"; tx.Set(id, "x", Num 0.0)) |> ignore
            for i in 1 .. 100 do t.Do("set", fun tx -> tx.Set(id, "x", Num (float i))) |> ignore
            t.Undo() |> ignore
            t.Undo() |> ignore
            Expect.equal (d.Get(id, "x")) (Num 98.0) "two back"
            Expect.equal (Array.last t.Tape).Label "undo set" "an undo is on the tape"
            Expect.isTrue (t.Tape.Length <= 20) "still bounded"
        testCase "by default nothing is forgotten" <| fun () ->
            let d = Doc(1)
            let t = Timeline(d)
            let mutable id = 0
            t.Do("make", fun tx -> id <- tx.Create "Thing"; tx.Set(id, "x", Num 0.0)) |> ignore
            for i in 1 .. 300 do t.Do("set", fun tx -> tx.Set(id, "x", Num (float i))) |> ignore
            Expect.equal t.Tape.Length 301 "all of it"
    ]

let suites = [ engine; doc; timeline; timelineLimit; timelineTape; hybridClock; convergence; snapshots ]
