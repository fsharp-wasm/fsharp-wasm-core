namespace FSharp.Wasm.Persist

/// A node of the trie: a leaf holds up to 32 elements, a branch up to 32 children.  A node is never changed after it was made: a write makes new nodes along one path.
[<NoComparison>]
type Node<'T> =
    | Leaf of 'T[]
    | Branch of Node<'T>[]

/// A persistent vector: the elements in a trie of 32-way nodes, filled from the left.  `Shift` is the level of the root (0 for a single leaf, 5 above it, 10 above that), so a million
/// elements are four levels deep.  Every operation gives a new vector and leaves the old one as it was, which is what lets a reader hold a snapshot without a lock or a copy.  Two vectors are equal when they
/// hold the same elements in the same order: the shape of the trie follows the length alone, so equal elements are equal tries (the comparison reads every element; `sharedLeaves` is the cheap one).
[<NoComparison>]
type Vec<'T> = { Count: int; Shift: int; Root: Node<'T> }

module Vec =
    [<Literal>]
    let private bits = 5
    [<Literal>]
    let private width = 32
    [<Literal>]
    let private mask = 31

    [<GeneralizableValue>]
    let empty<'T> : Vec<'T> = { Count = 0; Shift = 0; Root = Leaf [||] }

    let length (v: Vec<'T>) : int = v.Count

    /// What a trie whose root is on this level holds.
    let private capacity (shift: int) : int = 1 <<< (shift + bits)

    let private replace (xs: 'a[]) (i: int) (x: 'a) : 'a[] =
        let ys = Array.copy xs
        ys.[i] <- x
        ys

    let private append (xs: 'a[]) (x: 'a) : 'a[] = Array.append xs [| x |]

    let tryGet (i: int) (v: Vec<'T>) : 'T option =
        if i < 0 || i >= v.Count then None
        else
            let mutable node = v.Root
            let mutable level = v.Shift
            while level > 0 do
                (match node with
                 | Branch cs -> node <- cs.[(i >>> level) &&& mask]
                 | Leaf _ -> ())
                level <- level - bits
            match node with
            | Leaf xs -> Some xs.[i &&& mask]
            | Branch _ -> None

    let get (i: int) (v: Vec<'T>) : 'T =
        match tryGet i v with
        | Some x -> x
        | None -> failwith "Vec.get: the index is outside the vector"

    let rec private setAt (node: Node<'T>) (level: int) (i: int) (x: 'T) : Node<'T> =
        match node with
        | Leaf xs -> Leaf(replace xs (i &&& mask) x)
        | Branch cs ->
            let k = (i >>> level) &&& mask
            Branch(replace cs k (setAt cs.[k] (level - bits) i x))

    /// A vector with the element at `i` replaced: the nodes from the root to that leaf are copied (one array of at most 32 for each level), all others are shared with `v`.
    let set (i: int) (x: 'T) (v: Vec<'T>) : Vec<'T> =
        if i < 0 || i >= v.Count then failwith "Vec.set: the index is outside the vector"
        else { v with Root = setAt v.Root v.Shift i x }

    /// A path of nodes from `level` down to a leaf that holds `x`.
    let rec private pathTo (level: int) (x: 'T) : Node<'T> =
        if level = 0 then Leaf [| x |] else Branch [| pathTo (level - bits) x |]

    let rec private pushAt (node: Node<'T>) (level: int) (i: int) (x: 'T) : Node<'T> =
        match node with
        | Leaf xs -> Leaf(append xs x)
        | Branch cs ->
            let k = (i >>> level) &&& mask
            if k < cs.Length then Branch(replace cs k (pushAt cs.[k] (level - bits) i x))
            else Branch(append cs (pathTo (level - bits) x))

    /// A vector with `x` after the last element: only the right-hand edge of the trie is copied, and the trie grows a level when the root is full.
    let push (x: 'T) (v: Vec<'T>) : Vec<'T> =
        if v.Count = capacity v.Shift then
            { Count = v.Count + 1; Shift = v.Shift + bits; Root = Branch [| v.Root; pathTo v.Shift x |] }
        else
            { v with Count = v.Count + 1; Root = pushAt v.Root v.Shift v.Count x }

    /// The node without its last element, or None when nothing is left of it.
    let rec private popAt (node: Node<'T>) (level: int) (i: int) : Node<'T> option =
        match node with
        | Leaf xs -> if xs.Length <= 1 then None else Some(Leaf(Array.sub xs 0 (xs.Length - 1)))
        | Branch cs ->
            let k = (i >>> level) &&& mask
            match popAt cs.[k] (level - bits) i with
            | Some child -> Some(Branch(replace cs k child))
            | None -> if cs.Length = 1 then None else Some(Branch(Array.sub cs 0 (cs.Length - 1)))

    /// A vector without its last element; the trie loses a level when the root is left with one child.
    let pop (v: Vec<'T>) : Vec<'T> =
        if v.Count = 0 then failwith "Vec.pop: the vector is empty"
        elif v.Count = 1 then empty
        else
            match popAt v.Root v.Shift (v.Count - 1) with
            | Some(Branch cs) when v.Shift > 0 && cs.Length = 1 -> { Count = v.Count - 1; Shift = v.Shift - bits; Root = cs.[0] }
            | Some root -> { v with Count = v.Count - 1; Root = root }
            | None -> empty

    let rec private build (nodes: Node<'T>[]) (shift: int) : Vec<'T> =
        if nodes.Length = 1 then { Count = 0; Shift = shift; Root = nodes.[0] }
        else
            build (Array.init ((nodes.Length + width - 1) / width) (fun c -> Branch(Array.sub nodes (c * width) (min width (nodes.Length - c * width))))) (shift + bits)

    /// A vector of the elements of an array, built bottom-up in one pass (a leaf of 32, then a branch of 32 leaves, and so on) instead of one push after the other.
    let ofArray (xs: 'T[]) : Vec<'T> =
        if xs.Length = 0 then empty
        else
            let leaves = Array.init ((xs.Length + width - 1) / width) (fun c -> Leaf(Array.sub xs (c * width) (min width (xs.Length - c * width))))
            { build leaves 0 with Count = xs.Length }

    let ofSeq (xs: 'T seq) : Vec<'T> = ofArray (Array.ofSeq xs)

    let rec private fill (dst: 'T[]) (node: Node<'T>) (at: int) : int =
        match node with
        | Leaf xs ->
            Array.blit xs 0 dst at xs.Length
            at + xs.Length
        | Branch cs -> Array.fold (fun a c -> fill dst c a) at cs

    let toArray (v: Vec<'T>) : 'T[] =
        let dst = Array.zeroCreate v.Count
        fill dst v.Root 0 |> ignore
        dst

    let toList (v: Vec<'T>) : 'T list = List.ofArray (toArray v)

    let rec private foldNode (f: 's -> 'T -> 's) (s: 's) (node: Node<'T>) : 's =
        match node with
        | Leaf xs -> Array.fold f s xs
        | Branch cs -> Array.fold (foldNode f) s cs

    let fold (f: 's -> 'T -> 's) (s: 's) (v: Vec<'T>) : 's = foldNode f s v.Root

    let iter (f: 'T -> unit) (v: Vec<'T>) : unit = fold (fun () x -> f x) () v

    // ── comparing two versions ───────────────────────────────────────────────────────────────

    /// Whether two nodes are the same object: what two versions that were not changed between share.
    let private same' (a: Node<'T>) (b: Node<'T>) : bool = obj.ReferenceEquals(a, b)

    let rec private leavesIn (node: Node<'T>) : int =
        match node with
        | Leaf _ -> 1
        | Branch cs -> Array.sumBy leavesIn cs

    /// The number of leaves of the trie.
    let leafCount (v: Vec<'T>) : int = leavesIn v.Root

    let rec private sharedIn (a: Node<'T>) (b: Node<'T>) : int =
        if same' a b then leavesIn a
        else
            match a, b with
            | Branch xs, Branch ys -> Array.sum (Array.init (min xs.Length ys.Length) (fun k -> sharedIn xs.[k] ys.[k]))
            | _ -> 0

    /// How many leaves two vectors of the same height have in common (the same object at the same place): what a write left alone.
    let sharedLeaves (a: Vec<'T>) (b: Vec<'T>) : int = if a.Shift = b.Shift then sharedIn a.Root b.Root else 0

    let rec private walk (equal: 'T -> 'T -> bool) (acc: ResizeArray<int>) (a: Node<'T>) (b: Node<'T>) (level: int) (start: int) (limit: int) : unit =
        if not (same' a b) && start < limit then
            match a, b with
            | Leaf xs, Leaf ys ->
                for k in 0 .. (min (min xs.Length ys.Length) (limit - start)) - 1 do
                    if not (equal xs.[k] ys.[k]) then acc.Add(start + k)
            | Branch xs, Branch ys ->
                for k in 0 .. (min xs.Length ys.Length) - 1 do
                    walk equal acc xs.[k] ys.[k] (level - bits) (start + (k <<< level)) limit
            | _ -> ()

    /// The indices at which two versions differ, in order: an index that only one of them has counts as different, and for two elements `equal` decides.  A subtree that both versions
    /// share is skipped as a whole (one reference comparison), so comparing a version with the one a single write made costs the height of the trie, not the length of the vector.
    /// (Two vectors of different height are compared element by element.)
    let changed (equal: 'T -> 'T -> bool) (a: Vec<'T>) (b: Vec<'T>) : int list =
        let common = min a.Count b.Count
        let acc = ResizeArray<int>()
        if a.Shift = b.Shift then walk equal acc a.Root b.Root a.Shift 0 common
        else
            for i in 0 .. common - 1 do
                if not (equal (get i a) (get i b)) then acc.Add i
        for i in common .. (max a.Count b.Count) - 1 do
            acc.Add i
        List.ofSeq acc
