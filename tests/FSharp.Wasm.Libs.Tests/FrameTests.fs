/// The tests of FSharp.Wasm.Frame: hierarchies, the cube of prefix sums against a plain loop, pivoting, drill-down and the formatting of amounts.  Written with Wasmecto, run
/// under .NET and as WebAssembly GC.
module FSharp.Wasm.Libs.FrameTests

open Wasmecto
open FSharp.Wasm.Frame

// a small chart of accounts and two years of months, as paths
let private accounts =
    [| [| "Revenue"; "Sales"; "4000 Sales EU" |]
       [| "Revenue"; "Sales"; "4010 Sales US" |]
       [| "Revenue"; "Services"; "4100 Consulting" |]
       [| "Expenses"; "People"; "6000 Salaries" |]
       [| "Expenses"; "People"; "6010 Training" |]
       [| "Expenses"; "Office"; "6200 Rent" |] |]

let private months =
    [| for y in [ "2025"; "2026" ] do
         for q in 1 .. 4 do
           for m in 1 .. 3 do
             yield [| y; "Q" + string q; (let n = (q - 1) * 3 + m in (if n < 10 then "0" else "") + string n) |] |]

/// A deterministic stream of numbers: the tests must give the same facts under .NET and as WasmGC.
let private lcg (seed: int) =
    let mutable s = uint32 seed
    fun () ->
        s <- s * 1664525u + 1013904223u
        int (s >>> 8)

let private facts (n: int) : Facts =
    let rows = Hierarchy.ofPaths accounts
    let cols = Hierarchy.ofPaths months
    let next = lcg 42
    let account = Array.init n (fun _ -> next () % rows.Leaves)
    let month = Array.init n (fun _ -> next () % cols.Leaves)
    // whole cents, so that sums are exact in floating point whatever the order
    let actual = Array.init n (fun _ -> float (next () % 200001 - 50000) / 100.0)
    let budget = Array.init n (fun i -> actual.[i] * 0.5)
    { Count = n
      Dimensions = [| { Name = "Account"; Tree = rows; Leaf = account }; { Name = "Period"; Tree = cols; Leaf = month } |]
      Measures = [| { Name = "Actual"; OverRows = Sum; OverCols = Sum }
                    { Name = "Closing"; OverRows = Sum; OverCols = Last }
                    { Name = "Opening"; OverRows = Sum; OverCols = First }
                    { Name = "Average"; OverRows = Avg; OverCols = Avg } |]
      Values = [| actual; actual; actual; budget |] }

/// What a cell is, by its definition: the leaves of the group, one by one.
let private naive (f: Facts) (m: int) (rowDim: int) (rowNode: int) (colDim: int) (colNode: int) : float =
    let r = f.Dimensions.[rowDim].Tree.Nodes.[rowNode]
    let k = f.Dimensions.[colDim].Tree.Nodes.[colNode]
    let me = f.Measures.[m]
    let nr = f.Dimensions.[rowDim].Tree.Leaves
    let nc = f.Dimensions.[colDim].Tree.Leaves
    let leaf : float[] = Array.zeroCreate (nr * nc)
    for i in 0 .. f.Count - 1 do
        let a = f.Dimensions.[rowDim].Leaf.[i]
        let b = f.Dimensions.[colDim].Leaf.[i]
        leaf.[a * nc + b] <- leaf.[a * nc + b] + f.Values.[m].[i]
    let rows = match me.OverRows with First -> [ r.Lo ] | Last -> [ r.Hi - 1 ] | _ -> [ r.Lo .. r.Hi - 1 ]
    let cols = match me.OverCols with First -> [ k.Lo ] | Last -> [ k.Hi - 1 ] | _ -> [ k.Lo .. k.Hi - 1 ]
    let mutable sum = 0.0
    for a in rows do
        for b in cols do
            sum <- sum + leaf.[a * nc + b]
    let sum = if me.OverRows = Avg then sum / float (r.Hi - r.Lo) else sum
    if me.OverCols = Avg then sum / float (k.Hi - k.Lo) else sum

let hierarchy =
    testList "Frame.Hierarchy" [
        testCase "paths become nodes whose leaves are contiguous ranges" <| fun () ->
            let h = Hierarchy.ofPaths accounts
            Expect.equal h.Leaves 6 "six accounts"
            let find (label: string) = h.Nodes |> Array.find (fun n -> n.Label = label)
            let sales = find "Sales"
            Expect.equal (sales.Lo, sales.Hi) (0, 2) "Sales covers the first two leaves"
            let expenses = find "Expenses"
            Expect.equal (expenses.Lo, expenses.Hi) (3, 6) "Expenses covers the last three"
            Expect.equal h.Nodes.[0].Hi 6 "the root covers all"
            Expect.equal (find "Revenue").Level 0 "top level"
            Expect.equal (find "4000 Sales EU").Level 2 "a leaf is two levels down"
            Expect.equal (Hierarchy.leafOf h [| "Expenses"; "Office"; "6200 Rent" |]) 5 "the leaf number of a path"
            Expect.equal (Hierarchy.leafOf h [| "Expenses"; "Office"; "nope" |]) -1 "none for a path that is not there"
            Expect.isTrue (Hierarchy.isLeaf h h.LeafNodes.[0]) "a leaf node"
        testCase "visible lists a node, and its children when it is open" <| fun () ->
            let h = Hierarchy.ofPaths accounts
            let labels (open': int -> bool) = Hierarchy.visible h open' |> Array.map (fun i -> h.Nodes.[i].Label) |> List.ofArray
            Expect.equal (labels (fun _ -> false)) [ "Revenue"; "Expenses" ] "everything folded: the top level"
            let revenue = (h.Nodes |> Array.find (fun n -> n.Label = "Revenue")).Id
            Expect.equal (labels (fun i -> i = revenue)) [ "Revenue"; "Sales"; "Services"; "Expenses" ] "one group open: its children appear after it"
            Expect.equal (labels (fun _ -> true)).Length 12 "everything open: 2 + 4 groups + 6 leaves"
        testCase "the same path twice in a row is one leaf; a group that is opened twice, or a path inside a path, is refused" <| fun () ->
            Expect.equal (Hierarchy.ofPaths [| [| "A"; "x" |]; [| "A"; "x" |]; [| "A"; "y" |] |]).Leaves 2 "the repeat merges"
            Expect.throws (fun () -> Hierarchy.ofPaths [| [| "A"; "x" |]; [| "B"; "y" |]; [| "A"; "z" |] |] |> ignore) "A is opened twice"
            Expect.throws (fun () -> Hierarchy.ofPaths [| [| "A" |]; [| "A"; "x" |] |] |> ignore) "A is a leaf and a group"
            Expect.throws (fun () -> Hierarchy.ofPaths [| [||] |] |> ignore) "an empty path"
            Expect.equal (Hierarchy.ofPaths [||]).Leaves 0 "no paths, no leaves"
        testCase "a single leaf is its own root's only child" <| fun () ->
            let h = Hierarchy.ofPaths [| [| "only" |] |]
            Expect.equal h.Leaves 1 "one"
            Expect.equal (Hierarchy.visible h (fun _ -> true)) [| 1 |] "the leaf"
            Expect.equal (h.Nodes.[1].Lo, h.Nodes.[1].Hi) (0, 1) "its range"
    ]

let cube =
    testList "Frame.Cube" [
        testCase "every pair of nodes agrees with the plain sum of its leaves, for every way to make a total" <| fun () ->
            let f = facts 3000
            let c = Facts.pivot f 0 1 [||]
            let mutable checked' = 0
            for m in 0 .. f.Measures.Length - 1 do
                for r in 1 .. f.Dimensions.[0].Tree.Nodes.Length - 1 do
                    for k in 1 .. f.Dimensions.[1].Tree.Nodes.Length - 1 do
                        let expected = naive f m 0 r 1 k
                        let got = Cube.value c m r k
                        if abs (expected - got) > 1e-6 then
                            failwith (sprintf "measure %s, row node %d, col node %d: %f instead of %f" f.Measures.[m].Name r k got expected)
                        checked' <- checked' + 1
            Expect.equal checked' 1632 "12 row nodes × 34 column nodes × 4 measures were compared"
        testCase "turning the table: rows and columns swapped give the same numbers" <| fun () ->
            let f = facts 2000
            let straight = Facts.pivot f 0 1 [||]
            let turned = Facts.pivot { f with Measures = f.Measures |> Array.map (fun m -> { m with OverRows = m.OverCols; OverCols = m.OverRows }) } 1 0 [||]
            // Sum over both axes does not depend on the order
            for r in 1 .. 6 do
                for k in 1 .. 8 do
                    Expect.approxEqual (Cube.value straight 0 r k) (Cube.value turned 0 k r) 1e-6 "the same total"
        testCase "the root of both is the total of everything; a leaf is itself" <| fun () ->
            let f = facts 1000
            let c = Facts.pivot f 0 1 [||]
            let everything = Array.sum f.Values.[0]
            Expect.approxEqual (Cube.value c 0 0 0) everything 1e-6 "all facts"
            let leafRow = f.Dimensions.[0].Tree.LeafNodes.[2]
            let leafCol = f.Dimensions.[1].Tree.LeafNodes.[5]
            let direct = Seq.zip f.Dimensions.[0].Leaf f.Dimensions.[1].Leaf |> Seq.mapi (fun i (a, b) -> if a = 2 && b = 5 then f.Values.[0].[i] else 0.0) |> Seq.sum
            Expect.approxEqual (Cube.value c 0 leafRow leafCol) direct 1e-9 "one cell"
        testCase "formulas are computed from the totals; a division by zero is not a number" <| fun () ->
            let f = facts 1500
            let c = Facts.pivot f 0 1 [| "Variance", Sub(M "Actual", M "Average"); "Ratio", Div(M "Average", M "Actual"); "Zero", Div(Num 1.0, Sub(M "Actual", M "Actual")) |]
            let variance = Cube.measureIndex c "Variance"
            Expect.equal variance 4 "after the four measures"
            Expect.approxEqual (Cube.value c variance 1 1) (Cube.value c 0 1 1 - Cube.value c 3 1 1) 1e-9 "actual minus average"
            let zero = Cube.measureIndex c "Zero"
            Expect.isTrue (let x = Cube.value c zero 1 1 in x <> x) "nan"
            Expect.throws (fun () -> Facts.pivot f 0 1 [| "Bad", M "Nope" |] |> ignore) "a formula about a measure that is not there"
        testCase "entries lists the facts under a cell, and they add up to its total" <| fun () ->
            let f = facts 4000
            let c = Facts.pivot f 0 1 [||]
            let revenue = (f.Dimensions.[0].Tree.Nodes |> Array.find (fun n -> n.Label = "Revenue")).Id
            let q3 = (f.Dimensions.[1].Tree.Nodes |> Array.find (fun n -> n.Label = "Q3" && n.Parent > 0 && f.Dimensions.[1].Tree.Nodes.[n.Parent].Label = "2026")).Id
            let found = Facts.entries f 0 revenue 1 q3
            Expect.isTrue (found.Length > 0) "there are some"
            Expect.approxEqual (found |> Array.sumBy (fun i -> f.Values.[0].[i])) (Cube.value c 0 revenue q3) 1e-6 "they add up"
            Expect.equal (Facts.entries f 0 0 1 0).Length f.Count "the root is every fact"
        testCase "replacing leaf cells: the totals of the groups that hold them move by the difference, the others do not" <| fun () ->
            let f = facts 3000
            let c = Facts.pivot f 0 1 [||]
            let rows = f.Dimensions.[0].Tree
            let cols = f.Dimensions.[1].Tree
            let before = Cube.leaf c 0 2 5
            Expect.approxEqual before (Cube.value c 0 rows.LeafNodes.[2] cols.LeafNodes.[5]) 1e-9 "the leaf read back is the value of the leaf node"
            let changed = Cube.withLeaves c 0 [| (2, 5, 1000.0); (0, 0, -50.0) |]
            Expect.approxEqual (Cube.leaf changed 0 2 5) 1000.0 1e-6 "the new value"
            Expect.approxEqual (Cube.leaf changed 0 0 0) -50.0 1e-6 "the other one"
            // a group that holds the first leaf only, and a group that holds none of the two
            let d1 = 1000.0 - before
            for r in 1 .. rows.Nodes.Length - 1 do
                for k in 1 .. cols.Nodes.Length - 1 do
                    let rn = rows.Nodes.[r]
                    let kn = cols.Nodes.[k]
                    let holds (a: int) (b: int) = rn.Lo <= a && a < rn.Hi && kn.Lo <= b && b < kn.Hi
                    let expected = Cube.value c 0 r k + (if holds 2 5 then d1 else 0.0) + (if holds 0 0 then -50.0 - Cube.leaf c 0 0 0 else 0.0)
                    Expect.approxEqual (Cube.value changed 0 r k) expected 1e-6 (sprintf "group %d x %d" r k)
            Expect.approxEqual (Cube.value changed 0 0 0) (Cube.value c 0 0 0 + d1 + (-50.0 - Cube.leaf c 0 0 0)) 1e-6 "the total of everything"
            Expect.equal (Cube.value changed 1 1 1) (Cube.value c 1 1 1) "another measure is the same"
            Expect.approxEqual (Cube.value c 0 rows.LeafNodes.[2] cols.LeafNodes.[5]) before 1e-12 "and the cube that was is not changed"
        testCase "a leaf that is replaced twice is the last value, and the same value again changes nothing" <| fun () ->
            let f = facts 1500
            let c = Facts.pivot f 0 1 [||]
            let twice = Cube.withLeaves c 0 [| (1, 1, 5.0); (1, 1, 7.0) |]
            Expect.approxEqual (Cube.leaf twice 0 1 1) 7.0 1e-9 "the last one"
            let same = Cube.withLeaves c 0 [| (3, 4, Cube.leaf c 0 3 4) |]
            Expect.approxEqual (Cube.value same 0 0 0) (Cube.value c 0 0 0) 1e-9 "nothing moved"
        testCase "an empty cube has zeros" <| fun () ->
            let rows = Hierarchy.ofPaths accounts
            let cols = Hierarchy.ofPaths months
            let c = Cube.build rows cols [| { Name = "Actual"; OverRows = Sum; OverCols = Sum } |] [||] [||] [||] [| [||] |]
            Expect.equal (Cube.value c 0 1 1) 0.0 "nothing"
    ]

let format =
    testList "Frame.Format" [
        testCase "amounts: thousands, two decimals, rounding, the sign" <| fun () ->
            Expect.equal (Format.amount 0.0) "0.00" "zero"
            Expect.equal (Format.amount 1234567.891) "1,234,567.89" "grouped"
            Expect.equal (Format.amount 999.999) "1,000.00" "rounds up across a group"
            Expect.equal (Format.amount -42.5) "-42.50" "negative"
            Expect.equal (Format.amount -0.004) "0.00" "no minus on zero"
            Expect.equal ([ 784049.3600000002; 682967569.2600001; 100.0; -0.5; 12.05; -0.004; nan; infinity ] |> List.map Format.editable)
                [ "784049.36"; "682967569.26"; "100"; "-0.5"; "12.05"; "0"; ""; "" ] "editable: whole cents, only the digits it needs"
            Expect.equal (Format.amount 100.0) "100.00" "three digits need no comma"
            Expect.equal (Format.amount 1000.0) "1,000.00" "four digits"
            Expect.equal (Format.amount 12345678901.23) "12,345,678,901.23" "billions"
            Expect.equal (Format.amount nan) "–" "not a number"
        testCase "counts and times" <| fun () ->
            Expect.equal (Format.count 0L) "0" "zero"
            Expect.equal (Format.count 999L) "999" "no comma"
            Expect.equal (Format.count 1000000L) "1,000,000" "a million"
            Expect.equal (Format.count -12345L) "-12,345" "negative"
            Expect.equal (Format.millis 3.44) "3.4" "one decimal"
            Expect.equal (Format.millis 0.04) "0.0" "below a tenth"
            Expect.equal (Format.millis 12.0) "12.0" "whole"
            Expect.equal (Format.millis 99.96) "100.0" "rounds up across a ten"
    ]

// ── tables ──
let private ok (r: Result<Table, string>) : Table = (match r with Ok t -> t | Error e -> failwith e)
let private err (r: Result<Table, string>) : string = (match r with Error e -> e | Ok _ -> "")

let private products =
    ok (Table.make [ "Sku", Texts [| "A-1"; "A-2"; "B-1"; "B-2"; "C-1" |]
                     "Group", Texts [| "chairs"; "chairs"; "tables"; "tables"; "lamps" |]
                     "Price", Ints [| 4900L; 5900L; 12000L; 9900L; 2500L |]
                     "Weight", Floats [| 3.5; 4.0; 22.5; 18.0; 1.2 |]
                     "Live", Bools [| true; true; false; true; true |] ])

let table =
    testList "Table" [
        testCase "a table is columns of one length, named once" <| fun () ->
            Expect.equal products.Count 5 "rows"
            Expect.equal (Table.names products) [ "Sku"; "Group"; "Price"; "Weight"; "Live" ] "names"
            Expect.stringContains (err (Table.make [ "a", Ints [| 1L |]; "b", Ints [| 1L; 2L |] ])) "b has 2 rows" "uneven"
            Expect.stringContains (err (Table.make [ "a", Ints [| 1L |]; "a", Ints [| 2L |] ])) "twice" "a name twice"
            Expect.stringContains (err (Table.make [ "", Ints [||] ])) "no name" "a column without a name"
            Expect.equal (Table.empty.Count, (Table.make []) |> Result.map (fun t -> t.Count)) (0, Ok 0) "no columns, no rows"
        testCase "filter and take keep the rows in their order; slice is a page" <| fun () ->
            let price = Table.ints "Price" products
            let cheap = Table.filter (fun i -> price.[i] < 6000L) products
            Expect.equal (Table.texts "Sku" cheap) [| "A-1"; "A-2"; "C-1" |] "under 60"
            Expect.equal (Table.texts "Sku" (Table.take [| 4; 0; 0 |] products)) [| "C-1"; "A-1"; "A-1" |] "a row may be taken twice"
            Expect.equal (Table.texts "Sku" (Table.slice 3 10 products)) [| "B-2"; "C-1" |] "a page at the end is short"
            Expect.equal (Table.slice 9 2 products).Count 0 "past the end is empty"
        testCase "sort: by one key or several, each up or down, stable, the number by its value and the text by its units" <| fun () ->
            let by keys = Table.texts "Sku" (ok (Table.sortBy keys products))
            Expect.equal (by [ "Price", Desc ]) [| "B-1"; "B-2"; "A-2"; "A-1"; "C-1" |] "price down"
            Expect.equal (by [ "Group", Asc; "Price", Desc ]) [| "A-2"; "A-1"; "C-1"; "B-1"; "B-2" |] "group, then price down"
            Expect.equal (by [ "Live", Asc ]) [| "B-1"; "A-1"; "A-2"; "B-2"; "C-1" |] "false before true, ties keep their order"
            Expect.equal (by [ "Weight", Asc ]) [| "C-1"; "A-1"; "A-2"; "B-2"; "B-1" |] "floats"
            let nan = ok (Table.make [ "x", Floats [| 2.0; nan; 1.0 |] ])
            Expect.equal (Table.floats "x" (ok (Table.sortBy [ "x", Asc ] nan))).[0] 1.0 "a number first"
            Expect.isTrue (System.Double.IsNaN (Table.floats "x" (ok (Table.sortBy [ "x", Asc ] nan))).[2]) "what is not a number last"
            Expect.stringContains (err (Table.sortBy [ "Nope", Asc ] products)) "no column Nope" "an unknown column"
        testCase "view: the places of the rows that are kept, in the order of a sort and its tie-breakers, turned round when it goes down" <| fun () ->
            let live = Table.bools "Live" products
            let rows (keep: int -> bool) sort ties = (match Table.view keep sort ties products with Ok r -> r | Error e -> failwith e)
            Expect.equal (rows (fun _ -> true) None [ "Sku" ]) [| 0; 1; 2; 3; 4 |] "no sort: the tie-breakers, going up"
            Expect.equal (rows (fun _ -> true) (Some("Price", true)) [ "Sku" ]) [| 4; 0; 1; 3; 2 |] "by price up"
            Expect.equal (rows (fun _ -> true) (Some("Price", false)) [ "Sku" ]) [| 2; 3; 1; 0; 4 |] "and down: all of it turned round"
            Expect.equal (rows (fun i -> live.[i]) (Some("Group", true)) [ "Price" ]) [| 0; 1; 4; 3 |] "the kept rows only, a tie broken by the next column (chairs 4900 before 5900, tables 9900)"
            Expect.equal (rows (fun _ -> true) (Some("Group", false)) [ "Sku" ]) [| 3; 2; 4; 1; 0 |] "down turns the ties round too"
            Expect.equal (rows (fun _ -> false) None [ "Sku" ]) [||] "nothing kept, nothing shown"
            Expect.stringContains (match Table.view (fun _ -> true) (Some("Nope", true)) [] products with Error e -> e | Ok _ -> "") "Nope" "a column that is not there"
        testCase "group by: the key columns, the groups in the order they appear, counts, sums, means, extremes" <| fun () ->
            let g = ok (Table.groupBy [ "Group" ] [ "n", Reduce.Count; "total", Reduce.Sum "Price"; "mean weight", Reduce.Mean "Weight"; "dearest", Reduce.Max "Price"; "first sku", Reduce.Min "Sku" ] products)
            Expect.equal (Table.names g) [ "Group"; "n"; "total"; "mean weight"; "dearest"; "first sku" ] "columns"
            Expect.equal (Table.texts "Group" g) [| "chairs"; "tables"; "lamps" |] "first seen"
            Expect.equal (Table.ints "n" g) [| 2L; 2L; 1L |] "count"
            Expect.equal (Table.ints "total" g) [| 10800L; 21900L; 2500L |] "a sum of whole numbers is whole"
            Expect.equal (Table.floats "mean weight" g) [| 3.75; 20.25; 1.2 |] "mean"
            Expect.equal (Table.ints "dearest" g) [| 5900L; 12000L; 2500L |] "max keeps the type"
            Expect.equal (Table.texts "first sku" g) [| "A-1"; "B-1"; "C-1" |] "min of text"
            let two = ok (Table.groupBy [ "Group"; "Live" ] [ "n", Reduce.Count ] products)
            Expect.equal (Table.ints "n" two) [| 2L; 1L; 1L; 1L |] "two keys: (chairs, true) (tables, false) (tables, true) (lamps, true)"
            Expect.equal (Table.ints "n" (ok (Table.groupBy [] [ "n", Reduce.Count ] products))) [| 5L |] "no key: one group"
            Expect.stringContains (err (Table.groupBy [ "Group" ] [ "x", Reduce.Sum "Sku" ] products)) "needs a column of numbers" "a sum of text"
        testCase "group by tells keys apart that are alike as text" <| fun () ->
            let t = ok (Table.make [ "a", Texts [| "a"; "a|b"; "a" |]; "b", Texts [| "b|c"; "c"; "b|c" |]; "v", Ints [| 1L; 2L; 3L |] ])
            let g = ok (Table.groupBy [ "a"; "b" ] [ "s", Reduce.Sum "v" ] t)
            Expect.equal (Table.ints "s" g) [| 4L; 2L |] "two groups, not one"
        testCase "join: inner and left, many partners, a name that is taken, the key of the right left out" <| fun () ->
            let stock = ok (Table.make [ "Sku", Texts [| "B-1"; "A-1"; "A-1"; "Z-9" |]; "Qty", Ints [| 3L; 5L; 7L; 1L |]; "Price", Ints [| 1L; 2L; 3L; 4L |] ])
            let inner = ok (Table.join Inner "Sku" "Sku" stock products)
            Expect.equal (Table.texts "Sku" inner) [| "A-1"; "A-1"; "B-1" |] "rows of the left that have a partner, a row once for each partner"
            Expect.equal (Table.ints "Qty" inner) [| 5L; 7L; 3L |] "the partners in the order of the right"
            Expect.equal (Table.names inner) [ "Sku"; "Group"; "Price"; "Weight"; "Live"; "Qty"; "right.Price" ] "a taken name is called right.…"
            let left = ok (Table.join Left "Sku" "Sku" stock products)
            Expect.equal (Table.texts "Sku" left) [| "A-1"; "A-1"; "A-2"; "B-1"; "B-2"; "C-1" |] "every row of the left"
            Expect.equal (Table.ints "Qty" left) [| 5L; 7L; 0L; 3L; 0L; 0L |] "where there is no partner: the zero of the type"
            Expect.stringContains (err (Table.join Inner "Price" "Sku" stock products)) "not of one type" "keys of two types"
            Expect.stringContains (err (Table.join Inner "Nope" "Sku" stock products)) "no column Nope" "an unknown key"
        testCase "select, add" <| fun () ->
            let two = ok (Table.select [ "Weight"; "Sku" ] products)
            Expect.equal (Table.names two) [ "Weight"; "Sku" ] "in the order asked for"
            let more = ok (Table.add "Vat" (Ints (Table.ints "Price" products |> Array.map (fun p -> p * 19L / 100L))) products)
            Expect.equal (Table.ints "Vat" more).[0] 931L "a new column"
            let replaced = ok (Table.add "Price" (Ints [| 1L; 2L; 3L; 4L; 5L |]) products)
            Expect.equal (Table.ints "Price" replaced) [| 1L; 2L; 3L; 4L; 5L |] "a column of that name is replaced"
            Expect.stringContains (err (Table.add "x" (Ints [| 1L |]) products)) "1 rows" "a column of another length"
            Expect.stringContains (err (Table.select [ "Nope" ] products)) "no column Nope" "an unknown column"
        testCase "CSV: a table is written with its header, and read back with the types the columns have" <| fun () ->
            let text = Table.toCsv products
            Expect.equal text "Sku,Group,Price,Weight,Live\r\nA-1,chairs,4900,3.5,true\r\nA-2,chairs,5900,4,true\r\nB-1,tables,12000,22.5,false\r\nB-2,tables,9900,18,true\r\nC-1,lamps,2500,1.2,true\r\n" "the text"
            let back = ok (Table.ofCsv text)
            Expect.equal (Table.texts "Sku" back) (Table.texts "Sku" products) "text"
            Expect.equal (Table.ints "Price" back) (Table.ints "Price" products) "whole numbers are Ints"
            Expect.equal (Table.floats "Weight" back) [| 3.5; 4.0; 22.5; 18.0; 1.2 |] "numbers with a fraction are Floats (4 and 18 among them)"
            Expect.equal (Table.bools "Live" back) (Table.bools "Live" products) "true and false are Bools"
            Expect.stringContains (err (Table.ofCsv "a,b\n1")) "record 2 has 1 fields" "a ragged record"
            Expect.stringStarts (err (Table.ofCsv "a,b\n\"1")) "2:1:" "what is not CSV says where"
            let quoted = ok (Table.ofCsv "name,note\r\n\"Ada, L.\",\"two\r\nlines\"\r\n")
            Expect.equal (Table.texts "note" quoted) [| "two\r\nlines" |] "a field with a line break"
            Expect.equal (ok (Table.ofCsv "")).Count 0 "nothing is an empty table"
        testCase "a million rows are grouped and sorted in the time of a plain loop (2000 here, checked against one)" <| fun () ->
            let n = 2000
            let mutable seed = 7
            let next () = (seed <- (seed * 1103515245 + 12345) &&& 0x7fffffff; seed >>> 8)
            let g = Array.init n (fun _ -> "g" + string (next () % 13))
            let v = Array.init n (fun _ -> int64 (next () % 1000))
            let t = ok (Table.make [ "g", Texts g; "v", Ints v ])
            let sums = ok (Table.groupBy [ "g" ] [ "s", Reduce.Sum "v"; "n", Reduce.Count ] t)
            let expected = g |> Array.mapi (fun i k -> k, v.[i]) |> Array.groupBy fst |> Array.map (fun (k, xs) -> k, (xs |> Array.sumBy snd), int64 xs.Length)
            Expect.equal (Array.zip (Table.texts "g" sums) (Array.zip (Table.ints "s" sums) (Table.ints "n" sums)) |> Array.map (fun (k, (s, c)) -> k, s, c)) expected "the same groups, sums and counts"
            let sorted = ok (Table.sortBy [ "v", Desc; "g", Asc ] t)
            let sv = Table.ints "v" sorted
            Expect.isTrue (sv |> Array.pairwise |> Array.forall (fun (a, b) -> a >= b)) "sorted down"
    ]

// a diamond with a tail, a cycle apart from it and a node with nothing
let private links =
    [ "a", "b", 1.0; "a", "c", 4.0; "b", "c", 1.0; "b", "d", 5.0; "c", "d", 1.0
      "x", "y", 1.0; "y", "z", 1.0; "z", "x", 1.0 ]

let private network =
    testList "Frame.Network" [
        testCase "names are numbered as they appear, and an edge table is a graph" <| fun () ->
            let g = Network.make [ "lonely" ] links
            Expect.equal g.Names [| "lonely"; "a"; "b"; "c"; "d"; "x"; "y"; "z" |] "the given names first, then the ends of the edges"
            Expect.equal (Network.edges g) 8 "every link"
            let t = ok (Table.make [ "from", Texts [| "a"; "b" |]; "to", Texts [| "b"; "c" |]; "w", Ints [| 2L; 3L |] ])
            let gone = Network.ofTable "from" "gone" None t
            let text = Network.ofTable "from" "to" (Some "from") t
            match Network.ofTable "from" "to" (Some "w") t with
            | Ok h -> Expect.equal (h.Names, h.Weights) ([| "a"; "b"; "c" |], [| 2.0; 3.0 |]) "names and weights of the rows"
            | Error e -> failwith e
            Expect.isTrue (match gone with Error e -> e.Contains "gone" | Ok _ -> false) "a column that is not there is named"
            Expect.isTrue (match text with Error e -> e.Contains "numbers" | Ok _ -> false) "a weight is a number"
        testCase "components, layers, order and cycles" <| fun () ->
            let g = Network.make [ "lonely" ] links
            Expect.equal (Network.components g) [| 0; 1; 1; 1; 1; 2; 2; 2 |] "three parts"
            Expect.equal (Network.layers g) [| 0; 0; 1; 2; 3; 0; 1; 2 |] "the longest way to each node, the edge that closes the cycle aside"
            Expect.equal (Network.backEdges g |> Array.filter id).Length 1 "one edge closes the one cycle"
            Expect.isTrue (match Network.topological g with Error _ -> true | Ok _ -> false) "a graph with a cycle has no order"
            let dag = Network.make [] [ "b", "c", 1.0; "a", "b", 1.0 ]
            Expect.equal (match Network.topological dag with Ok o -> o |> Array.map (fun v -> dag.Names.[v]) | Error _ -> [||]) [| "a"; "b"; "c" |] "every edge goes forward"
        testCase "the cheapest way is not the one with the fewest edges" <| fun () ->
            let g = Network.make [] links
            let dist, _ = Network.shortest true 0 g
            Expect.equal (Array.sub dist 0 4) [| 0.0; 1.0; 2.0; 3.0 |] "the distances from a"
            Expect.equal (Network.path true 0 3 g) (Some [| 0; 1; 2; 3 |]) "a b c d"
            Expect.equal (Network.path true 3 0 g) None "against the edges there is no way"
            Expect.equal (Network.path false 3 0 g) (Some [| 3; 2; 1; 0 |]) "with the edges both ways there is"
            Expect.equal (Network.path true 0 4 g) None "another part is not reached"
        testCase "ranks: PageRank sums to one, betweenness counts the ways through a node" <| fun () ->
            let g = Network.make [] links
            let rank = Network.pageRank 0.85 100 g
            Expect.isTrue (abs (Array.sum rank - 1.0) < 1.0e-9) "a distribution"
            Expect.isTrue (rank.[3] > rank.[0]) "what many point to ranks above what nothing points to"
            let line = Network.make [] [ "a", "b", 1.0; "b", "c", 1.0; "c", "d", 1.0 ]
            Expect.equal (Network.betweenness false line) [| 0.0; 2.0; 2.0; 0.0 |] "the two in the middle of a line of four"
            Expect.equal (Network.betweenness true line) [| 0.0; 2.0; 2.0; 0.0 |] "and the same along the edges"
        testCase "two cliques joined by one edge are two communities" <| fun () ->
            let clique (names: string list) = [ for i, a in List.indexed names do for b in List.skip (i + 1) names -> a, b, 1.0 ]
            let g = Network.make [] (clique [ "a"; "b"; "c"; "d" ] @ clique [ "e"; "f"; "g"; "h" ] @ [ "d", "e", 1.0 ])
            Expect.equal (Network.communities g) [| 0; 0; 0; 0; 1; 1; 1; 1 |] "one community a clique"
            Expect.equal (Network.communities Network.empty) [||] "nothing has none"
        testCase "a spanning forest reaches every node once, from the nodes nothing points to" <| fun () ->
            let g = Network.make [ "lonely" ] links
            Expect.equal (Network.forest g) [| -1; -1; 1; 1; 2; -1; 5; 6 |] "lonely and a are roots, the cycle starts at its first node"
            let t = Network.toTable g
            Expect.equal (t.Count, Table.ints "out" t |> Array.sum) (8, 8L) "a row a node, and every edge leaves one"
        testCase "the hierarchy of the columns of a table" <| fun () ->
            let t = ok (Table.make [ "region", Texts [| "South"; "North"; "South"; "South" |]; "city", Texts [| "Rome"; "Oslo"; "Bari"; "Rome" |]; "sales", Ints [| 1L; 2L; 3L; 4L |] ])
            match Table.hierarchy [ "region"; "city" ] (Some "sales") t with
            | Ok(h, values) ->
                Expect.equal (h.Nodes |> Array.map (fun n -> n.Label)) [| ""; "North"; "Oslo"; "South"; "Bari"; "Rome" |] "grouped by region, then city"
                Expect.equal values [| 2.0; 3.0; 5.0 |] "the sales of every city"
            | Error e -> failwith e
            Expect.isTrue (match Table.hierarchy [] None t with Error e -> e.Contains "level" | Ok _ -> false) "no level is no hierarchy"
    ]

let suites = [ hierarchy; cube; format; table; network ]
