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

let suites = [ vec; sharing ]
