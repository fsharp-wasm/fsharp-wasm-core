namespace FSharp.Wasm.Persist

/// A node of the trie.  A `Leaf` is a key with its value and sits as high as the key is the only one below that prefix; a `Branch` has a bitmap of the 32 slots that are used and one child for each,
/// in the order of the bits.  A node is never changed after it was made: a write makes new nodes along one path.
[<NoComparison>]
type MapNode<'T> =
    | Empty
    | Leaf of key: int * value: 'T
    | Branch of bitmap: uint32 * children: MapNode<'T>[]

/// What differs between two versions of a map, for one key.
[<NoEquality; NoComparison>]
type Diff<'T> =
    | Added of 'T
    | Removed of 'T
    | Changed of before: 'T * after: 'T

/// A persistent map from `int` (a node id, a slot number) to a value: a trie that takes five bits of the key at every level, from the lowest, and keeps only the slots that are used (a bitmap and a
/// packed array).  A write copies the path from the root to one leaf (at most seven small arrays; four for a million dense ids) and shares everything else, so a reader holds a frozen version while the
/// writer goes on, and two versions are compared by skipping every subtree they share.  The shape of a trie depends on its keys only, not on the order they were added in, so two maps are equal when they have
/// the same bindings (the comparison reads every one of them; `diff` is the cheap one).
[<NoComparison>]
type IntMap<'T> = { Count: int; Root: MapNode<'T> }

module IntMap =
    [<Literal>]
    let private bits = 5

    [<GeneralizableValue>]
    let empty<'T> : IntMap<'T> = { Count = 0; Root = Empty }

    let count (m: IntMap<'T>) : int = m.Count

    let isEmpty (m: IntMap<'T>) : bool = m.Count = 0

    /// The number of bits set (the number of children that sit before a slot, when the bits above it are cleared).
    let private popcount (x: uint32) : int =
        let a = x - ((x >>> 1) &&& 0x55555555u)
        let b = (a &&& 0x33333333u) + ((a >>> 2) &&& 0x33333333u)
        let c = (b + (b >>> 4)) &&& 0x0F0F0F0Fu
        int ((c * 0x01010101u) >>> 24)

    /// The five bits of `key` that choose the slot at this level.
    let private fragment (key: int) (shift: int) : int = int ((uint32 key >>> shift) &&& 31u)

    let private bitOf (key: int) (shift: int) : uint32 = 1u <<< fragment key shift

    /// Where the child of a slot is in the packed array.
    let private indexOf (bitmap: uint32) (bit: uint32) : int = popcount (bitmap &&& (bit - 1u))

    let private tryFindIn (key: int) (node: MapNode<'T>) : 'T voption =
        let mutable n = node
        let mutable shift = 0
        let mutable found = ValueNone
        let mutable go = true
        while go do
            match n with
            | Empty -> go <- false
            | Leaf(k, v) ->
                if k = key then found <- ValueSome v
                go <- false
            | Branch(bitmap, cs) ->
                let bit = bitOf key shift
                if bitmap &&& bit = 0u then go <- false
                else
                    n <- cs.[indexOf bitmap bit]
                    shift <- shift + bits
        found

    let tryFind (key: int) (m: IntMap<'T>) : 'T option =
        match tryFindIn key m.Root with
        | ValueSome v -> Some v
        | ValueNone -> None

    let containsKey (key: int) (m: IntMap<'T>) : bool = tryFindIn key m.Root <> ValueNone

    let find (key: int) (m: IntMap<'T>) : 'T =
        match tryFindIn key m.Root with
        | ValueSome v -> v
        | ValueNone -> failwith "IntMap.find: the key is not in the map"

    // ---- arrays of children, copied with one child changed -----------------------------------------------------------------------------------------------------------

    let private replaceAt (cs: MapNode<'T>[]) (i: int) (x: MapNode<'T>) : MapNode<'T>[] =
        let ys = Array.copy cs
        ys.[i] <- x
        ys

    let private insertAt (cs: MapNode<'T>[]) (i: int) (x: MapNode<'T>) : MapNode<'T>[] =
        let ys = Array.zeroCreate (cs.Length + 1)
        for j in 0 .. i - 1 do ys.[j] <- cs.[j]
        ys.[i] <- x
        for j in i .. cs.Length - 1 do ys.[j + 1] <- cs.[j]
        ys

    let private removeAt (cs: MapNode<'T>[]) (i: int) : MapNode<'T>[] =
        let ys = Array.zeroCreate (cs.Length - 1)
        for j in 0 .. i - 1 do ys.[j] <- cs.[j]
        for j in i + 1 .. cs.Length - 1 do ys.[j - 1] <- cs.[j]
        ys

    // ---- add ------------------------------------------------------------------------------------------------------------------------------------------------------------

    /// Two leaves with different keys under one prefix: a branch for as many levels as their fragments agree, and then one slot each.
    let rec private join (shift: int) (k1: int) (v1: 'T) (k2: int) (v2: 'T) : MapNode<'T> =
        let f1 = fragment k1 shift
        let f2 = fragment k2 shift
        if f1 = f2 then Branch(1u <<< f1, [| join (shift + bits) k1 v1 k2 v2 |])
        elif f1 < f2 then Branch((1u <<< f1) ||| (1u <<< f2), [| Leaf(k1, v1); Leaf(k2, v2) |])
        else Branch((1u <<< f1) ||| (1u <<< f2), [| Leaf(k2, v2); Leaf(k1, v1) |])

    let rec private addAt (shift: int) (key: int) (value: 'T) (node: MapNode<'T>) : MapNode<'T> =
        match node with
        | Empty -> Leaf(key, value)
        | Leaf(k, v) -> if k = key then Leaf(key, value) else join shift k v key value
        | Branch(bitmap, cs) ->
            let bit = bitOf key shift
            let i = indexOf bitmap bit
            if bitmap &&& bit = 0u then Branch(bitmap ||| bit, insertAt cs i (Leaf(key, value)))
            else Branch(bitmap, replaceAt cs i (addAt (shift + bits) key value cs.[i]))

    /// The map with `key` bound to `value`: an existing binding is replaced.
    let add (key: int) (value: 'T) (m: IntMap<'T>) : IntMap<'T> =
        { Count = (if containsKey key m then m.Count else m.Count + 1); Root = addAt 0 key value m.Root }

    /// `f` applied to the value of `key`; a key that is not in the map leaves the map as it is (the same object).
    let update (key: int) (f: 'T -> 'T) (m: IntMap<'T>) : IntMap<'T> =
        match tryFindIn key m.Root with
        | ValueSome v -> { m with Root = addAt 0 key (f v) m.Root }
        | ValueNone -> m

    // ---- remove ---------------------------------------------------------------------------------------------------------------------------------------------------------

    /// A branch that is left with one leaf is that leaf: a leaf sits as high as it can, whatever order the keys came in, which is what makes the shape a function of the keys.
    let private tidy (bitmap: uint32) (cs: MapNode<'T>[]) : MapNode<'T> =
        match cs with
        | [| Leaf _ as only |] -> only
        | _ -> Branch(bitmap, cs)

    let rec private removeAt' (shift: int) (key: int) (node: MapNode<'T>) : MapNode<'T> =
        match node with
        | Empty -> node
        | Leaf(k, _) -> if k = key then Empty else node
        | Branch(bitmap, cs) ->
            let bit = bitOf key shift
            if bitmap &&& bit = 0u then node
            else
                let i = indexOf bitmap bit
                let child = cs.[i]
                let child' = removeAt' (shift + bits) key child
                if obj.ReferenceEquals(child, child') then node
                else
                    match child' with
                    | Empty -> tidy (bitmap &&& ~~~bit) (removeAt cs i)
                    | _ -> tidy bitmap (replaceAt cs i child')

    /// The map without `key`; a key that is not in it leaves the map as it is (the same object).
    let remove (key: int) (m: IntMap<'T>) : IntMap<'T> =
        if containsKey key m then { Count = m.Count - 1; Root = removeAt' 0 key m.Root } else m

    // ---- reading it all -------------------------------------------------------------------------------------------------------------------------------------------------

    let rec private foldNode (f: 's -> int -> 'T -> 's) (s: 's) (node: MapNode<'T>) : 's =
        match node with
        | Empty -> s
        | Leaf(k, v) -> f s k v
        | Branch(_, cs) -> Array.fold (foldNode f) s cs

    /// In the order of the trie (the lowest five bits of the key decide first), which is not the order of the keys: `toList` is.
    let fold (f: 's -> int -> 'T -> 's) (s: 's) (m: IntMap<'T>) : 's = foldNode f s m.Root

    let iter (f: int -> 'T -> unit) (m: IntMap<'T>) : unit = fold (fun () k v -> f k v) () m

    /// The bindings by key, the smallest first.
    let toList (m: IntMap<'T>) : (int * 'T) list =
        fold (fun acc k v -> (k, v) :: acc) [] m |> List.sortBy fst

    let ofSeq (xs: seq<int * 'T>) : IntMap<'T> = Seq.fold (fun m (k, v) -> add k v m) empty xs

    // ---- what two versions share ----------------------------------------------------------------------------------------------------------------------------------------

    let rec private nodeCount (node: MapNode<'T>) : int =
        match node with
        | Empty -> 0
        | Leaf _ -> 1
        | Branch(_, cs) -> 1 + Array.fold (fun n c -> n + nodeCount c) 0 cs

    /// The number of nodes (leaves and branches) of the map.
    let nodes (m: IntMap<'T>) : int = nodeCount m.Root

    /// The nodes of `b` that are the very objects of `a`: what a write left alone.
    let rec private sharedNodes (a: MapNode<'T>) (b: MapNode<'T>) : int =
        if obj.ReferenceEquals(a, b) then nodeCount a
        else
            match a, b with
            | Branch(ba, ca), Branch(bb, cb) ->
                let mutable n = 0
                let mutable bits' = ba &&& bb
                // the slots both have, found by the bits they have in common
                for slot in 0 .. 31 do
                    let bit = 1u <<< slot
                    if bits' &&& bit <> 0u then n <- n + sharedNodes ca.[indexOf ba bit] cb.[indexOf bb bit]
                n
            | _ -> 0

    let sharedWith (a: IntMap<'T>) (b: IntMap<'T>) : int = sharedNodes a.Root b.Root

    // ---- diff -----------------------------------------------------------------------------------------------------------------------------------------------------------

    /// Everything below a node as `Added` (it is only in the newer version) or as `Removed`.
    let rec private collect (wrap: 'T -> Diff<'T>) (node: MapNode<'T>) (acc: (int * Diff<'T>) list) : (int * Diff<'T>) list =
        match node with
        | Empty -> acc
        | Leaf(k, v) -> (k, wrap v) :: acc
        | Branch(_, cs) -> Array.fold (fun a c -> collect wrap c a) acc cs

    /// A leaf of one version against a subtree of the other: the leaf's key is in the subtree (then they are compared) or not (then it is the only difference of its side).
    let private leafAgainst (equal: 'T -> 'T -> bool) (leafIsOlder: bool) (key: int) (value: 'T) (subtree: MapNode<'T>) (acc: (int * Diff<'T>) list) : (int * Diff<'T>) list =
        let others = collect (fun v -> if leafIsOlder then Added v else Removed v) subtree []
        match List.tryFind (fun (k, _) -> k = key) others with
        | None -> (key, (if leafIsOlder then Removed value else Added value)) :: others @ acc
        | Some(_, d) ->
            let rest = others |> List.filter (fun (k, _) -> k <> key)
            let other = (match d with Added v | Removed v -> v | Changed(_, v) -> v)
            let before, after = if leafIsOlder then value, other else other, value
            (if equal before after then rest else (key, Changed(before, after)) :: rest) @ acc

    let rec private diffNodes (equal: 'T -> 'T -> bool) (a: MapNode<'T>) (b: MapNode<'T>) (acc: (int * Diff<'T>) list) : (int * Diff<'T>) list =
        if obj.ReferenceEquals(a, b) then acc
        else
            match a, b with
            | Empty, _ -> collect Added b acc
            | _, Empty -> collect Removed a acc
            | Leaf(ka, va), Leaf(kb, vb) ->
                if ka = kb then (if equal va vb then acc else (ka, Changed(va, vb)) :: acc)
                else (ka, Removed va) :: (kb, Added vb) :: acc
            | Leaf(k, v), Branch _ -> leafAgainst equal true k v b acc
            | Branch _, Leaf(k, v) -> leafAgainst equal false k v a acc
            | Branch(ba, ca), Branch(bb, cb) ->
                let mutable out = acc
                for slot in 0 .. 31 do
                    let bit = 1u <<< slot
                    let inA = ba &&& bit <> 0u
                    let inB = bb &&& bit <> 0u
                    if inA && inB then out <- diffNodes equal ca.[indexOf ba bit] cb.[indexOf bb bit] out
                    elif inA then out <- collect Removed ca.[indexOf ba bit] out
                    elif inB then out <- collect Added cb.[indexOf bb bit] out
                out

    /// What differs between two versions of a map, by key, the smallest first: what was added, what was removed, and what is bound to another value (`equal` says when two values are the same).
    /// A subtree that both versions share is skipped without a look, so the work is the size of the change and the height of the tree, not the size of the map.
    let diff (equal: 'T -> 'T -> bool) (older: IntMap<'T>) (newer: IntMap<'T>) : (int * Diff<'T>) list =
        diffNodes equal older.Root newer.Root [] |> List.sortBy fst
