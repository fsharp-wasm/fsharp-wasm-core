/// The tests of FSharp.Wasm.Persist: the vector against a plain array for every length around the powers of 32, the snapshots that stay as they were while the writer goes on (the point of
/// the structure), the sharing that a write leaves (a million elements, one write: all leaves but one are the same objects) and the comparison that skips what two versions share.
/// Written with Wasmecto, run under .NET and as WebAssembly GC.
module FSharp.Wasm.Libs.PersistTests

open Wasmecto
open FSharp.Wasm.Persist

/// A deterministic sequence of numbers (the same under .NET and as WasmGC).
let private rng (seed: int64) =
    let s = ref seed
    fun (n: int) ->
        s.Value <- s.Value * 6364136223846793005L + 1442695040888963407L
        int ((s.Value >>> 33) &&& 0x7FFFFFFFL) % n

let private pushAll (xs: int[]) = Array.fold (fun v x -> Vec.push x v) Vec.empty xs

let vec =
    testList "Persist.Vec" [
        testCase "an empty vector has nothing in it" <| fun () ->
            Expect.equal (Vec.length Vec.empty<int>) 0 "length"
            Expect.equal (Vec.tryGet 0 Vec.empty<int>) None "no element"
            Expect.equal (Vec.toArray Vec.empty<int>) [||] "no array"
        testCase "pushing gives the same elements as the array, at every length around the powers of 32" <| fun () ->
            for n in [ 1; 2; 31; 32; 33; 63; 64; 65; 1023; 1024; 1025; 1056; 2000; 32768; 32769 ] do
                let xs = Array.init n (fun i -> i * 7 + 1)
                let v = pushAll xs
                Expect.equal (Vec.length v) n "length"
                Expect.equal (Vec.toArray v) xs $"all {n} elements in order"
                Expect.equal (Vec.get (n - 1) v) xs.[n - 1] "the last"
                Expect.equal (Vec.tryGet n v) None "one past the end"
        testCase "ofArray builds the same vector as pushing, and it can be pushed to and popped from afterwards" <| fun () ->
            for n in [ 1; 31; 32; 33; 1024; 1025; 5000 ] do
                let xs = Array.init n (fun i -> i)
                let v = Vec.ofArray xs
                Expect.equal (Vec.toArray v) xs $"{n} elements"
                let grown = Vec.push -1 v
                Expect.equal (Vec.get n grown, Vec.length grown) (-1, n + 1) "pushed after ofArray"
                Expect.equal (Vec.toArray (Vec.pop grown)) xs "and popped again"
        testCase "set replaces one element and leaves the vector it came from as it was" <| fun () ->
            let a = Vec.ofArray (Array.init 100000 id)
            let b = Vec.set 54321 -1 a
            Expect.equal (Vec.get 54321 a) 54321 "the old version is untouched"
            Expect.equal (Vec.get 54321 b) -1 "the new version has it"
            Expect.equal (Vec.get 54320 b, Vec.get 54322 b) (54320, 54322) "its neighbours too"
        testCase "pop takes the last element and the trie loses a level when the root has one child" <| fun () ->
            let v = pushAll (Array.init 1025 id)
            Expect.equal v.Shift 10 "1025 elements are two levels above the leaves"
            let w = Vec.pop v
            Expect.equal (Vec.length w, w.Shift) (1024, 5) "back to one level above the leaves"
            Expect.equal (Vec.toArray w) (Array.init 1024 id) "the same elements"
            Expect.equal (Vec.length (Vec.pop (Vec.push 1 Vec.empty))) 0 "one pushed, one popped"
        testCase "against random pushes, pops and sets: every version keeps the elements it had" <| fun () ->
            let draw = rng 20261217L
            let mutable v = Vec.empty<int>
            let mutable model : int list = []         // the last element first
            let history = ResizeArray<Vec<int> * int[]>()
            for step in 1 .. 3000 do
                let r = draw 10
                if r < 6 || model.IsEmpty then
                    v <- Vec.push step v
                    model <- step :: model
                elif r < 8 then
                    v <- Vec.pop v
                    model <- List.tail model
                else
                    let i = draw (List.length model)
                    v <- Vec.set i -step v
                    model <- List.rev model |> List.mapi (fun k x -> if k = i then -step else x) |> List.rev
                if step % 100 = 0 then history.Add((v, Array.ofList (List.rev model)))
            Expect.equal (Vec.toArray v) (Array.ofList (List.rev model)) "the last version"
            for (version, expected) in history do
                Expect.equal (Vec.toArray version) expected "a version taken earlier is as it was"
        testCase "fold and iter visit the elements in order" <| fun () ->
            let v = Vec.ofArray (Array.init 2500 id)
            Expect.equal (Vec.fold (fun s x -> s + x) 0 v) (2500 * 2499 / 2) "the sum"
            let seen = ResizeArray<int>()
            Vec.iter seen.Add v
            Expect.equal (Seq.toArray seen) (Array.init 2500 id) "in order"
    ]

let sharing =
    testList "Persist.Vec sharing" [
        testCase "a write to a million elements leaves every leaf but one the same object" <| fun () ->
            let a = Vec.ofArray (Array.init 1000000 id)
            let b = Vec.set 654321 -1 a
            Expect.equal a.Shift 15 "a million elements: three levels above the leaves"
            Expect.equal (Vec.leafCount a - Vec.sharedLeaves a b) 1 "one leaf was copied"
            Expect.equal (Vec.leafCount b) (Vec.leafCount a) "the same number of leaves"
        testCase "a push copies the right-hand edge only" <| fun () ->
            let a = Vec.ofArray (Array.init 100001 id)                 // the last leaf holds one element
            let b = Vec.push -1 a
            Expect.equal (Vec.leafCount a - Vec.sharedLeaves a b) 1 "only the last leaf is a new object"
            let full = Vec.ofArray (Array.init 100000 id)              // 3125 full leaves: the push starts a new one and copies none
            let more = Vec.push -1 full
            Expect.equal (Vec.sharedLeaves full more, Vec.leafCount more - Vec.leafCount full) (Vec.leafCount full, 1) "every old leaf is shared, one leaf is new"
        testCase "changed names exactly the indices that differ, and skips the subtrees two versions share" <| fun () ->
            let a = Vec.ofArray (Array.init 100000 id)
            let b = Vec.set 99999 -1 (Vec.set 54321 -1 (Vec.set 0 -1 a))
            Expect.equal (Vec.changed (=) a b) [ 0; 54321; 99999 ] "three writes, three indices"
            Expect.equal (Vec.changed (=) a a) [] "a version is the same as itself"
            Expect.equal (Vec.changed (fun _ _ -> true) a b) [] "what `equal` says is equal is equal"
        testCase "changed counts an index that only one of the versions has, also when the heights differ" <| fun () ->
            let a = Vec.ofArray (Array.init 1024 id)
            Expect.equal (Vec.changed (=) a (Vec.push 7 a)) [ 1024 ] "one more element, one level more"
            Expect.equal (Vec.changed (=) (Vec.push 7 a) a) [ 1024 ] "and the other way round"
            Expect.equal (Vec.changed (=) a (Vec.set 3 -1 (Vec.push 7 a))) [ 3; 1024 ] "a write and a push"
            let c = Vec.ofArray (Array.init 100 id)
            Expect.equal (Vec.changed (=) c (Vec.pop (Vec.pop c))) [ 98; 99 ] "two elements fewer"
    ]

/// A diff as plain data: `Diff` has no equality, and what a test compares is the key and what happened to it.
let private show (d: (int * Diff<int>) list) : (int * string) list =
    d |> List.map (fun (k, x) -> k, (match x with Added v -> sprintf "+%d" v | Removed v -> sprintf "-%d" v | Changed(a, b) -> sprintf "%d>%d" a b))

/// What `diff` must say about two sets of bindings, worked out the plain way.
let private expectedDiff (a: System.Collections.Generic.Dictionary<int, int>) (b: System.Collections.Generic.Dictionary<int, int>) : (int * string) list =
    let keys = Seq.append a.Keys b.Keys |> Seq.distinct |> Seq.sort |> Seq.toList
    [ for k in keys do
        match a.ContainsKey k, b.ContainsKey k with
        | true, false -> yield k, sprintf "-%d" a.[k]
        | false, true -> yield k, sprintf "+%d" b.[k]
        | true, true when a.[k] <> b.[k] -> yield k, sprintf "%d>%d" a.[k] b.[k]
        | _ -> () ]

let private sortedBindings (m: System.Collections.Generic.Dictionary<int, int>) : (int * int) list =
    m |> Seq.map (fun kv -> kv.Key, kv.Value) |> Seq.sortBy fst |> Seq.toList

let private ofKeys (keys: int[]) : IntMap<int> = Array.fold (fun m k -> IntMap.add k (k * 2) m) IntMap.empty keys

let intMap =
    testList "Persist.IntMap" [
        testCase "an empty map has nothing in it" <| fun () ->
            Expect.equal (IntMap.count IntMap.empty<int>) 0 "count"
            Expect.isTrue (IntMap.isEmpty IntMap.empty<int>) "isEmpty"
            Expect.equal (IntMap.tryFind 5 IntMap.empty<int>) None "tryFind"
            Expect.equal (IntMap.toList IntMap.empty<int>) [] "toList"
        testCase "a key is found at every boundary of the bits: zero, the powers of two, the negatives, the ends of int" <| fun () ->
            let keys = [| 0; 1; 31; 32; 33; 1023; 1024; 32767; 32768; 65536; 1 <<< 20; 1 <<< 25; 1 <<< 30; -1; -2; -32; -33; System.Int32.MaxValue; System.Int32.MinValue |]
            let m = ofKeys keys
            Expect.equal (IntMap.count m) keys.Length "count"
            for k in keys do Expect.equal (IntMap.tryFind k m) (Some(k * 2)) (sprintf "key %d" k)
            for k in [ 2; 34; 1025; -3; 12345 ] do Expect.equal (IntMap.tryFind k m) None (sprintf "key %d is not in it" k)
            Expect.equal (IntMap.toList m |> List.map fst) (keys |> Array.sort |> Array.toList) "toList is by key"
        testCase "adding a key that is there replaces its value and keeps the count" <| fun () ->
            let m = IntMap.add 7 700 (ofKeys [| 1; 7; 9 |])
            Expect.equal (IntMap.count m) 3 "count"
            Expect.equal (IntMap.find 7 m) 700 "the new value"
        testCase "a write leaves the map it came from as it was" <| fun () ->
            let a = ofKeys [| 1; 2; 3; 40; 500 |]
            let b = IntMap.remove 2 (IntMap.add 3 -3 (IntMap.add 77 77 a))
            Expect.equal (IntMap.toList a) [ 1, 2; 2, 4; 3, 6; 40, 80; 500, 1000 ] "the old version"
            Expect.equal (IntMap.toList b) [ 1, 2; 3, -3; 40, 80; 77, 77; 500, 1000 ] "the new one"
        testCase "removing a key that is not there, and updating one that is not there, give the same map" <| fun () ->
            let a = ofKeys [| 1; 2; 3; 100 |]
            Expect.isTrue (obj.ReferenceEquals(IntMap.remove 4 a, a)) "remove"
            Expect.isTrue (obj.ReferenceEquals(IntMap.update 4 (fun v -> v + 1) a, a)) "update"
            Expect.equal (IntMap.find 3 (IntMap.update 3 (fun v -> v + 1) a)) 7 "update of a key that is there"
        testCase "the shape is a function of the keys: the order they came in and what was removed on the way do not show" <| fun () ->
            let draw = rng 11L
            let keys = Array.init 3000 (fun _ -> draw 200000 - 100000) |> Array.distinct
            let shuffled = keys |> Array.sortBy (fun _ -> draw 1000000)
            let a = ofKeys keys
            let b = ofKeys shuffled
            Expect.equal (IntMap.nodes a) (IntMap.nodes b) "the same number of nodes"
            Expect.equal (show (IntMap.diff (=) a b)) [] "nothing differs"
            // a map built, then thinned, is the map of what is left
            let drop = keys |> Array.filter (fun k -> k % 3 = 0)
            let thinned = Array.fold (fun m k -> IntMap.remove k m) a drop
            let direct = ofKeys (keys |> Array.filter (fun k -> k % 3 <> 0))
            Expect.equal (IntMap.count thinned) (IntMap.count direct) "the same count"
            Expect.equal (IntMap.nodes thinned) (IntMap.nodes direct) "the same number of nodes: a branch left with one leaf is that leaf"
            Expect.equal (show (IntMap.diff (=) thinned direct)) [] "nothing differs"
            Expect.equal (IntMap.count (Array.fold (fun m k -> IntMap.remove k m) a keys)) 0 "everything removed: the map is empty"
        testCase "against random writes and removals: every version keeps the bindings it had" <| fun () ->
            let draw = rng 23L
            let model = System.Collections.Generic.Dictionary<int, int>()
            let mutable m = IntMap.empty<int>
            let history = ResizeArray<IntMap<int> * (int * int) list>()
            for step in 1 .. 4000 do
                let k = draw 600 - 300
                match draw 10 with
                | r when r < 6 ->
                    m <- IntMap.add k step m
                    model.[k] <- step
                | r when r < 8 ->
                    m <- IntMap.remove k m
                    model.Remove k |> ignore
                | _ ->
                    m <- IntMap.update k (fun v -> v + 1) m
                    if model.ContainsKey k then model.[k] <- model.[k] + 1
                if step % 200 = 0 then history.Add((m, sortedBindings model))
            Expect.equal (IntMap.toList m) (sortedBindings model) "the last version"
            Expect.equal (IntMap.count m) model.Count "its count"
            for (version, expected) in history do
                Expect.equal (IntMap.toList version) expected "a version taken earlier is as it was"
        testCase "fold and iter visit every binding once" <| fun () ->
            let m = ofKeys (Array.init 2500 (fun i -> i * 7 - 3000))
            Expect.equal (IntMap.fold (fun s _ v -> s + v) 0 m) (Array.sum (Array.init 2500 (fun i -> (i * 7 - 3000) * 2))) "the sum of the values"
            let seen = ResizeArray<int>()
            IntMap.iter (fun k _ -> seen.Add k) m
            Expect.equal (Seq.sort seen |> Seq.toList) (Array.init 2500 (fun i -> i * 7 - 3000) |> Array.toList) "every key once"
    ]

let intMapSharing =
    testList "Persist.IntMap sharing and diff" [
        testCase "a write to a map of 200 000 ids copies the path and nothing else" <| fun () ->
            let a = ofKeys (Array.init 200000 id)
            let b = IntMap.add 123456 -1 a
            let copied = IntMap.nodes a - IntMap.sharedWith a b
            Expect.isTrue (copied >= 2 && copied <= 6) (sprintf "the path, %d nodes, was copied" copied)
            Expect.equal (IntMap.nodes b) (IntMap.nodes a) "the same number of nodes"
            let c = IntMap.add 200000 1 a
            Expect.isTrue (IntMap.nodes c - IntMap.sharedWith a c <= 7) "a key that is new copies a path too"
        testCase "diff names exactly what differs, as the plain comparison does" <| fun () ->
            let draw = rng 5L
            for _ in 1 .. 30 do
                let a = System.Collections.Generic.Dictionary<int, int>()
                let b = System.Collections.Generic.Dictionary<int, int>()
                let mutable ma = IntMap.empty<int>
                let mutable mb = IntMap.empty<int>
                for _ in 1 .. 200 do
                    let k = draw 400 - 200
                    a.[k] <- k
                    ma <- IntMap.add k k ma
                mb <- ma
                for k in a.Keys do b.[k] <- a.[k]
                for _ in 1 .. 12 do
                    let k = draw 500 - 250
                    match draw 3 with
                    | 0 -> mb <- IntMap.add k (k + 1000) mb; b.[k] <- k + 1000
                    | 1 -> mb <- IntMap.remove k mb; b.Remove k |> ignore
                    | _ -> mb <- IntMap.add k k mb; b.[k] <- k
                Expect.equal (show (IntMap.diff (=) ma mb)) (expectedDiff a b) "the diff of two versions"
                Expect.equal (show (IntMap.diff (=) mb ma)) (expectedDiff b a) "and the other way round"
        testCase "diff skips what two versions share: one change in 100 000 compares a few values" <| fun () ->
            let a = ofKeys (Array.init 100000 id)
            let b = IntMap.add 54321 -1 a
            let calls = ref 0
            let d = IntMap.diff (fun x y -> calls.Value <- calls.Value + 1; x = y) a b
            Expect.equal (show d) [ 54321, sprintf "%d>%d" (54321 * 2) -1 ] "the one change"
            Expect.isTrue (calls.Value <= 3) (sprintf "%d comparisons of values, not 100 000" calls.Value)
            Expect.equal (show (IntMap.diff (=) a a)) [] "a version is the same as itself"
            Expect.equal (show (IntMap.diff (fun _ _ -> true) a b)) [] "what `equal` says is equal is equal"
        testCase "diff of a map with an empty one, and with a map that is a lot smaller" <| fun () ->
            let a = ofKeys [| 1; 2; 3 |]
            Expect.equal (show (IntMap.diff (=) IntMap.empty a)) [ 1, "+2"; 2, "+4"; 3, "+6" ] "all added"
            Expect.equal (show (IntMap.diff (=) a IntMap.empty)) [ 1, "-2"; 2, "-4"; 3, "-6" ] "all removed"
            let big = ofKeys (Array.init 5000 id)
            let small = ofKeys [| 7 |]
            Expect.equal (IntMap.diff (=) big small |> List.length) 4999 "a leaf against a whole tree"
            Expect.equal (IntMap.diff (=) small big |> List.length) 4999 "and the other way round"
    ]

let journal =
    testList "Persist.Journal" [
        testCase "events are in the order they happened, and a key's chain has only its own, the newest first" <| fun () ->
            let j = Journal.empty |> Journal.append [ 1 ] "a" |> Journal.append [ 2 ] "b" |> Journal.append [ 1; 2 ] "c" |> Journal.append [] "d" |> Journal.append [ 1; 1 ] "e"
            Expect.equal (Journal.toArray j) [| "a"; "b"; "c"; "d"; "e" |] "the tape"
            Expect.equal (Journal.count j) 5 "five events"
            Expect.equal (Journal.chain 1 j) [ "e"; "c"; "a" ] "key 1 (a key given twice counts once)"
            Expect.equal (Journal.chain 2 j) [ "c"; "b" ] "key 2"
            Expect.equal (Journal.chain 3 j) [] "a key that never happened"
            Expect.equal (Journal.latest 2 j, Journal.latest 3 j) (Some "c", None) "the newest of a key"
            Expect.equal (Journal.countOf 1 j) 3 "how many"
            Expect.equal (Journal.since 3 j) [| "d"; "e" |] "what a reader that has seen three has yet to see"
            Expect.equal (Journal.since 9 j) [||] "nothing past the end"
        testCase "a version a reader holds does not change when the writer appends" <| fun () ->
            let a = Journal.empty |> Journal.append [ 7 ] 1 |> Journal.append [ 7 ] 2
            let b = a |> Journal.append [ 7 ] 3
            Expect.equal (Journal.toArray a) [| 1; 2 |] "the reader's version"
            Expect.equal (Journal.chain 7 a) [ 2; 1 ] "its chain"
            Expect.equal (Journal.toArray b) [| 1; 2; 3 |] "the writer's"
        testCase "a chain against a plain list of events, over thousands of events and many keys" <| fun () ->
            let draw = rng 77L
            let mutable j = Journal.empty
            let all = ResizeArray<int * int list>()
            for n in 0 .. 3999 do
                let keys = [ for _ in 0 .. draw 3 -> draw 40 ]
                j <- Journal.append keys n j
                all.Add((n, List.distinct keys))
            for k in 0 .. 39 do
                let expected = all |> Seq.filter (fun (_, ks) -> List.contains k ks) |> Seq.map fst |> Seq.rev |> List.ofSeq
                Expect.equal (Journal.chain k j) expected $"key {k}"
        testCase "a version taken after 100 000 appends shares what it did not write" <| fun () ->
            let big = Seq.fold (fun j n -> Journal.append [ n % 100 ] n j) Journal.empty (seq { 0 .. 99999 })
            let next = Journal.append [ 5 ] -1 big
            Expect.isTrue (Journal.sharedWith big next >= Vec.leafCount big.Slots - 1) "all leaves but the last are the same objects"
    ]

let equality =
    testList "Persist equality" [
        testCase "two vectors are equal when they hold the same elements in the same order, however they were built" <| fun () ->
            let a = pushAll [| 1 .. 100 |]
            let b = Vec.ofArray [| 1 .. 100 |]
            Expect.isTrue (a = b) "pushed one by one, and made at once"
            Expect.isFalse (a = Vec.push 101 b) "one more"
            Expect.isFalse (a = Vec.set 50 0 b) "one changed"
            Expect.isTrue (Vec.empty<int> = Vec.empty<int>) "nothing"
        testCase "two maps are equal when they have the same bindings, whatever order they were added in and whatever was removed on the way" <| fun () ->
            let keys = [| 3; 40; 41; 7; 1000; 33; 64; 65; 2; 99999 |]
            let a = ofKeys keys
            let b = ofKeys (Array.rev keys)
            Expect.isTrue (a = b) "added in the other order"
            Expect.isTrue (ofKeys (Array.filter ((<>) 40) keys) = IntMap.remove 40 a) "a map from which a key was taken out is the map that never had it"
            Expect.isTrue (a = IntMap.add 40 80 (IntMap.remove 40 a)) "a key taken out and put back is where it was"
            Expect.isFalse (a = IntMap.add 3 0 a) "a value changed"
            Expect.isFalse (a = IntMap.remove 3 a) "a key gone"
        testCase "two journals are equal when the same events happened in the same order to the same keys" <| fun () ->
            let build (events: (int list * int) list) = List.fold (fun j (keys, e) -> Journal.append keys e j) Journal.empty events
            let events = [ [ 1; 2 ], 10; [ 2 ], 11; [], 12; [ 1 ], 13 ]
            Expect.isTrue (build events = build events) "the same events"
            Expect.isFalse (build events = build (List.rev events)) "the same events in another order"
            Expect.isFalse (build events = build [ [ 1; 2 ], 10; [ 2 ], 11; [], 12; [ 2 ], 13 ]) "one concerning another key"
            Expect.isTrue (Journal.empty<int> = Journal.empty<int>) "none"
    ]

let strMap =
    testList "Persist.StrMap" [
        testCase "a text map against a Dictionary: thousands of random adds, replacements and removals, and a version kept on the way" <| fun () ->
            let draw = rng 4242L
            let reference = System.Collections.Generic.Dictionary<string, int>()
            let mutable m = StrMap.empty<int>
            let mutable kept = StrMap.empty<int>
            let mutable keptCount = 0
            for step in 0 .. 5999 do
                let key = "key" + string (draw 700)
                if draw 4 = 0 then
                    reference.Remove key |> ignore
                    m <- StrMap.remove key m
                else
                    let v = draw 1000
                    reference.[key] <- v
                    m <- StrMap.add key v m
                if step = 3000 then (kept <- m; keptCount <- reference.Count)
            Expect.equal (StrMap.count m) reference.Count "the count"
            for kv in reference do
                Expect.equal (StrMap.tryFind kv.Key m) (Some kv.Value) ("found " + kv.Key)
            Expect.equal (StrMap.tryFind "never" m) None "a key that was never there"
            Expect.equal (StrMap.toList m |> List.length) reference.Count "toList has every binding"
            Expect.equal (StrMap.count kept) keptCount "the version kept on the way has the count it had"
        testCase "keys that share a hash are two keys, and taking one out leaves the other" <| fun () ->
            // find two texts of one hash by search: the hash has 30 bits, so a few tens of thousands of texts are enough
            let seen = System.Collections.Generic.Dictionary<int, string>()
            let mutable pair = None
            let mutable i = 0
            while pair.IsNone && i < 400000 do
                let k = "c" + string i
                let h = StrMap.hash k
                match seen.TryGetValue h with
                | true, other -> pair <- Some(other, k)
                | _ -> seen.[h] <- k
                i <- i + 1
            match pair with
            | None -> ()
            | Some(a, b) ->
                let m = StrMap.empty |> StrMap.add a 1 |> StrMap.add b 2
                Expect.equal (StrMap.count m, StrMap.tryFind a m, StrMap.tryFind b m) (2, Some 1, Some 2) "both are there"
                let r = StrMap.remove a m
                Expect.equal (StrMap.count r, StrMap.tryFind a r, StrMap.tryFind b r) (1, None, Some 2) "one is gone, the other stays"
        testCase "two text maps are equal when they have the same keys and values, whatever the order they were built in" <| fun () ->
            let a = StrMap.ofSeq [ "x", 1; "y", 2; "z", 3 ]
            let b = StrMap.ofSeq [ "z", 3; "x", 1; "y", 2 ]
            Expect.isTrue (a = b) "the same bindings"
            Expect.isFalse (a = StrMap.add "y" 9 b) "a value changed"
            Expect.isTrue (StrMap.remove "q" a = a) "a key that was not there"
        testCase "also when two of the keys share a hash" <| fun () ->
            Expect.equal (StrMap.hash "k4uzx") (StrMap.hash "kf2ad") "the two keys collide"
            let a = StrMap.ofSeq [ "k4uzx", 1; "kf2ad", 2 ]
            let b = StrMap.ofSeq [ "kf2ad", 2; "k4uzx", 1 ]
            Expect.isTrue (a = b) "the order of insertion does not show"
    ]

let suites = [ vec; sharing; intMap; intMapSharing; journal; equality; strMap ]
