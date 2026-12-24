/// FSharp.Wasm.Core — the F# `Set` of a program compiled to WebAssembly GC.
/// Written in F#, compiled by the fsharp-wasm backend, which instantiates it per element type: `Set<string>` is a `SetHandle<string>`.
/// A weight-balanced tree, the same as the map's (see Map.fs): `add`, `remove` and `contains` are O(log n) and `count` is O(1).  The comparison is a
/// function kept in the handle.  The members of the .NET type (`s.Contains x`, `s.Count`) are the `FSharpSet__…` functions at the end.
// fsz compiles this file into every program, where a top-level name would be taken away from the program's own
#if FSZ
module FSharp.Wasm.Core.SetModule
#else
module SetModule
#endif

type SetNode<'T> =
    | Empty
    | Node of value: 'T * left: SetNode<'T> * right: SetNode<'T> * size: int

type SetHandle<'T> =
    { Root: SetNode<'T>; Cmp: 'T -> 'T -> int }

// ─── The tree ────────────────────────────────────────────────────────────────

let private size (node: SetNode<'T>) : int =
    match node with
    | Empty -> 0
    | Node(_, _, _, n) -> n

let private bin (x: 'T) (l: SetNode<'T>) (r: SetNode<'T>) : SetNode<'T> = Node(x, l, r, size l + size r + 1)

let private balance (x: 'T) (l: SetNode<'T>) (r: SetNode<'T>) : SetNode<'T> =
    let sl = size l
    let sr = size r
    if sl + sr <= 1 then Node(x, l, r, sl + sr + 1)
    elif sr > 3 * sl then
        match r with
        | Node(rx, rl, rr, _) ->
            if size rl < 2 * size rr then bin rx (bin x l rl) rr
            else
                match rl with
                | Node(mx, ml, mr, _) -> bin mx (bin x l ml) (bin rx mr rr)
                | Empty -> bin rx (bin x l rl) rr
        | Empty -> bin x l r
    elif sl > 3 * sr then
        match l with
        | Node(lx, ll, lr, _) ->
            if size lr < 2 * size ll then bin lx ll (bin x lr r)
            else
                match lr with
                | Node(mx, ml, mr, _) -> bin mx (bin lx ll ml) (bin x mr r)
                | Empty -> bin lx ll (bin x lr r)
        | Empty -> bin x l r
    else Node(x, l, r, sl + sr + 1)

let rec private nodeAdd (cmp: 'T -> 'T -> int) (value: 'T) (node: SetNode<'T>) : SetNode<'T> =
    match node with
    | Empty -> Node(value, Empty, Empty, 1)
    | Node(x, l, r, n) ->
        let c = cmp value x
        if c < 0 then balance x (nodeAdd cmp value l) r
        elif c > 0 then balance x l (nodeAdd cmp value r)
        else Node(value, l, r, n)

let rec private nodeContains (cmp: 'T -> 'T -> int) (value: 'T) (node: SetNode<'T>) : bool =
    match node with
    | Empty -> false
    | Node(x, l, r, _) ->
        let c = cmp value x
        if c < 0 then nodeContains cmp value l
        elif c > 0 then nodeContains cmp value r
        else true

let rec private nodeMin (node: SetNode<'T>) : 'T =
    match node with
    | Node(x, Empty, _, _) -> x
    | Node(_, l, _, _) -> nodeMin l
    | Empty -> invalidArg "set" "The set is empty"

let rec private nodeMax (node: SetNode<'T>) : 'T =
    match node with
    | Node(x, _, Empty, _) -> x
    | Node(_, _, r, _) -> nodeMax r
    | Empty -> invalidArg "set" "The set is empty"

let rec private removeMin (node: SetNode<'T>) : SetNode<'T> =
    match node with
    | Node(_, Empty, r, _) -> r
    | Node(x, l, r, _) -> balance x (removeMin l) r
    | Empty -> Empty

let rec private removeMax (node: SetNode<'T>) : SetNode<'T> =
    match node with
    | Node(_, l, Empty, _) -> l
    | Node(x, l, r, _) -> balance x l (removeMax r)
    | Empty -> Empty

let private glue (l: SetNode<'T>) (r: SetNode<'T>) : SetNode<'T> =
    match l with
    | Empty -> r
    | _ ->
        match r with
        | Empty -> l
        | _ -> if size l > size r then balance (nodeMax l) (removeMax l) r else balance (nodeMin r) l (removeMin r)

let rec private nodeRemove (cmp: 'T -> 'T -> int) (value: 'T) (node: SetNode<'T>) : SetNode<'T> =
    match node with
    | Empty -> Empty
    | Node(x, l, r, _) ->
        let c = cmp value x
        if c < 0 then balance x (nodeRemove cmp value l) r
        elif c > 0 then balance x l (nodeRemove cmp value r)
        else glue l r

let rec private nodeFold (folder: 'S -> 'T -> 'S) (state: 'S) (node: SetNode<'T>) : 'S =
    match node with
    | Empty -> state
    | Node(x, l, r, _) -> nodeFold folder (folder (nodeFold folder state l) x) r

let rec private nodeFoldBack (folder: 'T -> 'S -> 'S) (node: SetNode<'T>) (state: 'S) : 'S =
    match node with
    | Empty -> state
    | Node(x, l, r, _) -> nodeFoldBack folder l (folder x (nodeFoldBack folder r state))

let rec private nodeIter (action: 'T -> unit) (node: SetNode<'T>) : unit =
    match node with
    | Empty -> ()
    | Node(x, l, r, _) ->
        nodeIter action l
        action x
        nodeIter action r

let rec private nodeExists (predicate: 'T -> bool) (node: SetNode<'T>) : bool =
    match node with
    | Empty -> false
    | Node(x, l, r, _) -> nodeExists predicate l || predicate x || nodeExists predicate r

let rec private nodeForAll (predicate: 'T -> bool) (node: SetNode<'T>) : bool =
    match node with
    | Empty -> true
    | Node(x, l, r, _) -> nodeForAll predicate l && predicate x && nodeForAll predicate r

let rec private nodeToListAcc (acc: 'T list) (node: SetNode<'T>) : 'T list =
    match node with
    | Empty -> acc
    | Node(x, l, r, _) -> nodeToListAcc (x :: nodeToListAcc acc r) l

// ─── Public API (on the handle) ──────────────────────────────────────────────

/// An empty set with the given comparison, which every later operation on it (and on the sets made from it) uses.
let empty (cmp: 'T -> 'T -> int) : SetHandle<'T> = { Root = Empty; Cmp = cmp }

let isEmpty (s: SetHandle<'T>) : bool =
    match s.Root with
    | Empty -> true
    | _ -> false

let add (value: 'T) (s: SetHandle<'T>) : SetHandle<'T> = { s with Root = nodeAdd s.Cmp value s.Root }

let contains (value: 'T) (s: SetHandle<'T>) : bool = nodeContains s.Cmp value s.Root

let remove (value: 'T) (s: SetHandle<'T>) : SetHandle<'T> = { s with Root = nodeRemove s.Cmp value s.Root }

let count (s: SetHandle<'T>) : int = size s.Root

let fold (folder: 'S -> 'T -> 'S) (state: 'S) (s: SetHandle<'T>) : 'S = nodeFold folder state s.Root

let foldBack (folder: 'T -> 'S -> 'S) (s: SetHandle<'T>) (state: 'S) : 'S = nodeFoldBack folder s.Root state

let iter (action: 'T -> unit) (s: SetHandle<'T>) : unit = nodeIter action s.Root

let filter (predicate: 'T -> bool) (s: SetHandle<'T>) : SetHandle<'T> =
    { s with Root = nodeFold (fun acc x -> if predicate x then nodeAdd s.Cmp x acc else acc) Empty s.Root }

let partition (predicate: 'T -> bool) (s: SetHandle<'T>) : SetHandle<'T> * SetHandle<'T> =
    filter predicate s, filter (fun x -> not (predicate x)) s

let exists (predicate: 'T -> bool) (s: SetHandle<'T>) : bool = nodeExists predicate s.Root

let forAll (predicate: 'T -> bool) (s: SetHandle<'T>) : bool = nodeForAll predicate s.Root

/// `Set.map`: the set of the mapped elements, under the comparison of the result's element type (Fable appends it, as to `ofList`).
let map (mapping: 'T -> 'U) (s: SetHandle<'T>) (cmp: 'U -> 'U -> int) : SetHandle<'U> =
    { Root = nodeFold (fun acc x -> nodeAdd cmp (mapping x) acc) Empty s.Root; Cmp = cmp }

let union (a: SetHandle<'T>) (b: SetHandle<'T>) : SetHandle<'T> =
    { a with Root = nodeFold (fun acc x -> nodeAdd a.Cmp x acc) a.Root b.Root }

let intersect (a: SetHandle<'T>) (b: SetHandle<'T>) : SetHandle<'T> = filter (fun x -> nodeContains b.Cmp x b.Root) a

/// The elements of `a` that `b` does not have.
let difference (a: SetHandle<'T>) (b: SetHandle<'T>) : SetHandle<'T> = filter (fun x -> not (nodeContains b.Cmp x b.Root)) a

let isSubset (a: SetHandle<'T>) (b: SetHandle<'T>) : bool = nodeForAll (fun x -> nodeContains b.Cmp x b.Root) a.Root

let isSuperset (a: SetHandle<'T>) (b: SetHandle<'T>) : bool = isSubset b a

let isProperSubset (a: SetHandle<'T>) (b: SetHandle<'T>) : bool = size a.Root < size b.Root && isSubset a b

/// The elements in ascending order.
let toList (s: SetHandle<'T>) : 'T list = nodeToListAcc [] s.Root

/// A seq is a list for this target, so `Set.toSeq` is `toList`.
let toSeq (s: SetHandle<'T>) : 'T list = toList s

let toArray (s: SetHandle<'T>) : 'T[] = List.toArray (toList s)

/// The set of the elements, under the given comparison (Fable appends it to the calls that make a set and the compiler hands it over first).
let ofList (cmp: 'T -> 'T -> int) (xs: 'T list) : SetHandle<'T> = List.fold (fun acc x -> add x acc) (empty cmp) xs

let ofSeq (cmp: 'T -> 'T -> int) (xs: 'T list) : SetHandle<'T> = ofList cmp xs

let ofArray (cmp: 'T -> 'T -> int) (xs: 'T[]) : SetHandle<'T> = Array.fold (fun acc x -> add x acc) (empty cmp) xs

let singleton (cmp: 'T -> 'T -> int) (x: 'T) : SetHandle<'T> = add x (empty cmp)

let minElement (s: SetHandle<'T>) : 'T = nodeMin s.Root

let maxElement (s: SetHandle<'T>) : 'T = nodeMax s.Root

// ─── The members of the type (`s.Contains x`, `s.Count`) and the operators (`s1 + s2`), under the name the front end gives their calls (`Type__member`, `Type_operator`) ────

let FSharpSet__get_Count (s: SetHandle<'T>) : int = count s
let FSharpSet__get_IsEmpty (s: SetHandle<'T>) : bool = isEmpty s
let FSharpSet__Contains (s: SetHandle<'T>) (value: 'T) : bool = contains value s
let FSharpSet__Add (s: SetHandle<'T>) (value: 'T) : SetHandle<'T> = add value s
let FSharpSet__Remove (s: SetHandle<'T>) (value: 'T) : SetHandle<'T> = remove value s
let FSharpSet__IsSubsetOf (s: SetHandle<'T>) (other: SetHandle<'T>) : bool = isSubset s other
let FSharpSet__IsSupersetOf (s: SetHandle<'T>) (other: SetHandle<'T>) : bool = isSuperset s other
let FSharpSet__get_MinimumElement (s: SetHandle<'T>) : 'T = minElement s
let FSharpSet__get_MaximumElement (s: SetHandle<'T>) : 'T = maxElement s
let FSharpSet_op_Addition (a: SetHandle<'T>) (b: SetHandle<'T>) : SetHandle<'T> = union a b
let FSharpSet_op_Subtraction (a: SetHandle<'T>) (b: SetHandle<'T>) : SetHandle<'T> = difference a b
