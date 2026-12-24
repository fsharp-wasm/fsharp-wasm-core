/// FSharp.Wasm.Core — the F# `Map` of a program compiled to WebAssembly GC.
/// Written in F#, compiled by the fsharp-wasm backend, which instantiates it per key and value type: `Map<string,int>` is a `MapHandle<string,int>`.
/// A weight-balanced tree (Adams; the rotations of Haskell's `Data.Map`, delta 3 and ratio 2): `add`, `remove` and `tryFind` are O(log n), `count` is O(1)
/// (every node knows the size of its subtree), and keys that arrive in order do not make a list of it.  The comparison is a function kept in the handle, so a
/// map of any key the program can compare is the same code; the members of the .NET type (`m.Count`, `m.[k]`, `m.ContainsKey k`) are the `FSharpMap__…`
/// functions at the end, which is the name the front end gives a call of them.
// fsz compiles this file into every program, where a top-level name would be taken away from the program's own
#if FSZ
module FSharp.Wasm.Core.MapModule
#else
module MapModule
#endif

type MapNode<'K, 'V> =
    | Empty
    | Node of key: 'K * value: 'V * left: MapNode<'K, 'V> * right: MapNode<'K, 'V> * size: int

type MapHandle<'K, 'V> =
    { Root: MapNode<'K, 'V>; Cmp: 'K -> 'K -> int }

// ─── The tree ────────────────────────────────────────────────────────────────

let private size (node: MapNode<'K, 'V>) : int =
    match node with
    | Empty -> 0
    | Node(_, _, _, _, n) -> n

let private bin (k: 'K) (v: 'V) (l: MapNode<'K, 'V>) (r: MapNode<'K, 'V>) : MapNode<'K, 'V> =
    Node(k, v, l, r, size l + size r + 1)

/// The node for `k` between `l` and `r` when one of them may be too heavy by one insertion or removal: a rotation, single or double, brings it back.
let private balance (k: 'K) (v: 'V) (l: MapNode<'K, 'V>) (r: MapNode<'K, 'V>) : MapNode<'K, 'V> =
    let sl = size l
    let sr = size r
    if sl + sr <= 1 then Node(k, v, l, r, sl + sr + 1)
    elif sr > 3 * sl then
        match r with
        | Node(rk, rv, rl, rr, _) ->
            if size rl < 2 * size rr then bin rk rv (bin k v l rl) rr
            else
                match rl with
                | Node(mk, mv, ml, mr, _) -> bin mk mv (bin k v l ml) (bin rk rv mr rr)
                | Empty -> bin rk rv (bin k v l rl) rr
        | Empty -> bin k v l r
    elif sl > 3 * sr then
        match l with
        | Node(lk, lv, ll, lr, _) ->
            if size lr < 2 * size ll then bin lk lv ll (bin k v lr r)
            else
                match lr with
                | Node(mk, mv, ml, mr, _) -> bin mk mv (bin lk lv ll ml) (bin k v mr r)
                | Empty -> bin lk lv ll (bin k v lr r)
        | Empty -> bin k v l r
    else Node(k, v, l, r, sl + sr + 1)

let rec private nodeAdd (cmp: 'K -> 'K -> int) (key: 'K) (value: 'V) (node: MapNode<'K, 'V>) : MapNode<'K, 'V> =
    match node with
    | Empty -> Node(key, value, Empty, Empty, 1)
    | Node(k, v, l, r, n) ->
        let c = cmp key k
        if c < 0 then balance k v (nodeAdd cmp key value l) r
        elif c > 0 then balance k v l (nodeAdd cmp key value r)
        else Node(key, value, l, r, n)

let rec private nodeTryFind (cmp: 'K -> 'K -> int) (key: 'K) (node: MapNode<'K, 'V>) : 'V option =
    match node with
    | Empty -> None
    | Node(k, v, l, r, _) ->
        let c = cmp key k
        if c < 0 then nodeTryFind cmp key l
        elif c > 0 then nodeTryFind cmp key r
        else Some v

let rec private nodeContainsKey (cmp: 'K -> 'K -> int) (key: 'K) (node: MapNode<'K, 'V>) : bool =
    match node with
    | Empty -> false
    | Node(k, _, l, r, _) ->
        let c = cmp key k
        if c < 0 then nodeContainsKey cmp key l
        elif c > 0 then nodeContainsKey cmp key r
        else true

let rec private minKey (node: MapNode<'K, 'V>) : 'K =
    match node with
    | Node(k, _, Empty, _, _) -> k
    | Node(_, _, l, _, _) -> minKey l
    | Empty -> raise (System.Collections.Generic.KeyNotFoundException "The map is empty")

let rec private minValue (node: MapNode<'K, 'V>) : 'V =
    match node with
    | Node(_, v, Empty, _, _) -> v
    | Node(_, _, l, _, _) -> minValue l
    | Empty -> raise (System.Collections.Generic.KeyNotFoundException "The map is empty")

let rec private maxKey (node: MapNode<'K, 'V>) : 'K =
    match node with
    | Node(k, _, _, Empty, _) -> k
    | Node(_, _, _, r, _) -> maxKey r
    | Empty -> raise (System.Collections.Generic.KeyNotFoundException "The map is empty")

let rec private maxValue (node: MapNode<'K, 'V>) : 'V =
    match node with
    | Node(_, v, _, Empty, _) -> v
    | Node(_, _, _, r, _) -> maxValue r
    | Empty -> raise (System.Collections.Generic.KeyNotFoundException "The map is empty")

let rec private removeMin (node: MapNode<'K, 'V>) : MapNode<'K, 'V> =
    match node with
    | Node(_, _, Empty, r, _) -> r
    | Node(k, v, l, r, _) -> balance k v (removeMin l) r
    | Empty -> Empty

let rec private removeMax (node: MapNode<'K, 'V>) : MapNode<'K, 'V> =
    match node with
    | Node(_, _, l, Empty, _) -> l
    | Node(k, v, l, r, _) -> balance k v l (removeMax r)
    | Empty -> Empty

/// Two trees that were the children of a node that goes: the one whose end is nearer takes the place.
let private glue (l: MapNode<'K, 'V>) (r: MapNode<'K, 'V>) : MapNode<'K, 'V> =
    match l with
    | Empty -> r
    | _ ->
        match r with
        | Empty -> l
        | _ ->
            if size l > size r then balance (maxKey l) (maxValue l) (removeMax l) r
            else balance (minKey r) (minValue r) l (removeMin r)

let rec private nodeRemove (cmp: 'K -> 'K -> int) (key: 'K) (node: MapNode<'K, 'V>) : MapNode<'K, 'V> =
    match node with
    | Empty -> Empty
    | Node(k, v, l, r, _) ->
        let c = cmp key k
        if c < 0 then balance k v (nodeRemove cmp key l) r
        elif c > 0 then balance k v l (nodeRemove cmp key r)
        else glue l r

let rec private nodeFold (folder: 'S -> 'K -> 'V -> 'S) (state: 'S) (node: MapNode<'K, 'V>) : 'S =
    match node with
    | Empty -> state
    | Node(k, v, l, r, _) -> nodeFold folder (folder (nodeFold folder state l) k v) r

let rec private nodeFoldBack (folder: 'K -> 'V -> 'S -> 'S) (node: MapNode<'K, 'V>) (state: 'S) : 'S =
    match node with
    | Empty -> state
    | Node(k, v, l, r, _) -> nodeFoldBack folder l (folder k v (nodeFoldBack folder r state))

let rec private nodeIter (action: 'K -> 'V -> unit) (node: MapNode<'K, 'V>) : unit =
    match node with
    | Empty -> ()
    | Node(k, v, l, r, _) ->
        nodeIter action l
        action k v
        nodeIter action r

/// The values changed, the shape kept: the tree of the result is the tree of the source.
let rec private nodeMapValues (mapping: 'K -> 'V -> 'U) (node: MapNode<'K, 'V>) : MapNode<'K, 'U> =
    match node with
    | Empty -> Empty
    | Node(k, v, l, r, n) -> Node(k, mapping k v, nodeMapValues mapping l, nodeMapValues mapping r, n)

let rec private nodeExists (predicate: 'K -> 'V -> bool) (node: MapNode<'K, 'V>) : bool =
    match node with
    | Empty -> false
    | Node(k, v, l, r, _) -> nodeExists predicate l || predicate k v || nodeExists predicate r

let rec private nodeForAll (predicate: 'K -> 'V -> bool) (node: MapNode<'K, 'V>) : bool =
    match node with
    | Empty -> true
    | Node(k, v, l, r, _) -> nodeForAll predicate l && predicate k v && nodeForAll predicate r

let rec private nodeToListAcc (acc: ('K * 'V) list) (node: MapNode<'K, 'V>) : ('K * 'V) list =
    match node with
    | Empty -> acc
    | Node(k, v, l, r, _) -> nodeToListAcc ((k, v) :: nodeToListAcc acc r) l

// ─── Public API (on the handle) ──────────────────────────────────────────────

/// An empty map with the given comparison, which every later operation on it (and on the maps made from it) uses.
let empty (cmp: 'K -> 'K -> int) : MapHandle<'K, 'V> = { Root = Empty; Cmp = cmp }

let isEmpty (m: MapHandle<'K, 'V>) : bool =
    match m.Root with
    | Empty -> true
    | _ -> false

/// The map with `key` bound to `value` (replaced when it was bound).
let add (key: 'K) (value: 'V) (m: MapHandle<'K, 'V>) : MapHandle<'K, 'V> = { m with Root = nodeAdd m.Cmp key value m.Root }

let tryFind (key: 'K) (m: MapHandle<'K, 'V>) : 'V option = nodeTryFind m.Cmp key m.Root

let find (key: 'K) (m: MapHandle<'K, 'V>) : 'V =
    match nodeTryFind m.Cmp key m.Root with
    | Some v -> v
    | None -> raise (System.Collections.Generic.KeyNotFoundException "The given key was not present in the dictionary.")

let containsKey (key: 'K) (m: MapHandle<'K, 'V>) : bool = nodeContainsKey m.Cmp key m.Root

/// The map without `key` (the same map when it was not there).
let remove (key: 'K) (m: MapHandle<'K, 'V>) : MapHandle<'K, 'V> = { m with Root = nodeRemove m.Cmp key m.Root }

let count (m: MapHandle<'K, 'V>) : int = size m.Root

/// The map with the binding of `key` changed by `f` (`None` for none: one is made when `f` answers `Some`, taken out when it answers `None`).
let change (key: 'K) (f: 'V option -> 'V option) (m: MapHandle<'K, 'V>) : MapHandle<'K, 'V> =
    match f (nodeTryFind m.Cmp key m.Root) with
    | Some v -> add key v m
    | None -> remove key m

/// In ascending key order.
let fold (folder: 'S -> 'K -> 'V -> 'S) (state: 'S) (m: MapHandle<'K, 'V>) : 'S = nodeFold folder state m.Root

/// In descending key order.
let foldBack (folder: 'K -> 'V -> 'S -> 'S) (m: MapHandle<'K, 'V>) (state: 'S) : 'S = nodeFoldBack folder m.Root state

let iter (action: 'K -> 'V -> unit) (m: MapHandle<'K, 'V>) : unit = nodeIter action m.Root

/// `Map.map`: the values changed, the keys and the comparison kept.
let mapValues (mapping: 'K -> 'V -> 'U) (m: MapHandle<'K, 'V>) : MapHandle<'K, 'U> =
    { Root = nodeMapValues mapping m.Root; Cmp = m.Cmp }

let filter (predicate: 'K -> 'V -> bool) (m: MapHandle<'K, 'V>) : MapHandle<'K, 'V> =
    { m with Root = nodeFold (fun acc k v -> if predicate k v then nodeAdd m.Cmp k v acc else acc) Empty m.Root }

/// The bindings that satisfy the predicate, and the ones that do not.
let partition (predicate: 'K -> 'V -> bool) (m: MapHandle<'K, 'V>) : MapHandle<'K, 'V> * MapHandle<'K, 'V> =
    filter predicate m, filter (fun k v -> not (predicate k v)) m

let exists (predicate: 'K -> 'V -> bool) (m: MapHandle<'K, 'V>) : bool = nodeExists predicate m.Root

let forAll (predicate: 'K -> 'V -> bool) (m: MapHandle<'K, 'V>) : bool = nodeForAll predicate m.Root

/// The key of the first binding (in key order) that satisfies the predicate.
let tryFindKey (predicate: 'K -> 'V -> bool) (m: MapHandle<'K, 'V>) : 'K option =
    nodeFold (fun found k v -> match found with Some _ -> found | None -> if predicate k v then Some k else None) None m.Root

let findKey (predicate: 'K -> 'V -> bool) (m: MapHandle<'K, 'V>) : 'K =
    match tryFindKey predicate m with
    | Some k -> k
    | None -> raise (System.Collections.Generic.KeyNotFoundException "An index satisfying the predicate was not found in the collection.")

/// The first result (in key order) that `chooser` finds.
let tryPick (chooser: 'K -> 'V -> 'U option) (m: MapHandle<'K, 'V>) : 'U option =
    nodeFold (fun found k v -> match found with Some _ -> found | None -> chooser k v) None m.Root

let pick (chooser: 'K -> 'V -> 'U option) (m: MapHandle<'K, 'V>) : 'U =
    match tryPick chooser m with
    | Some x -> x
    | None -> raise (System.Collections.Generic.KeyNotFoundException "An index satisfying the predicate was not found in the collection.")

let minKeyValue (m: MapHandle<'K, 'V>) : 'K * 'V = minKey m.Root, minValue m.Root

let maxKeyValue (m: MapHandle<'K, 'V>) : 'K * 'V = maxKey m.Root, maxValue m.Root

/// The bindings in ascending key order.
let toList (m: MapHandle<'K, 'V>) : ('K * 'V) list = nodeToListAcc [] m.Root

/// A seq is a list for this target, so `Map.toSeq` is `toList`.
let toSeq (m: MapHandle<'K, 'V>) : ('K * 'V) list = toList m

let toArray (m: MapHandle<'K, 'V>) : ('K * 'V)[] = List.toArray (toList m)

/// The map of the pairs, the later of two pairs of one key winning.  Fable appends the comparison to the calls that make a map and the compiler hands it over first.
let ofList (cmp: 'K -> 'K -> int) (pairs: ('K * 'V) list) : MapHandle<'K, 'V> =
    List.fold (fun acc (k, v) -> add k v acc) (empty cmp) pairs

let ofSeq (cmp: 'K -> 'K -> int) (pairs: ('K * 'V) list) : MapHandle<'K, 'V> = ofList cmp pairs

let ofArray (cmp: 'K -> 'K -> int) (pairs: ('K * 'V)[]) : MapHandle<'K, 'V> =
    Array.fold (fun acc (k, v) -> add k v acc) (empty cmp) pairs

// ─── The members of the type (`m.Count`, `m.[k]`, `m.Add(k, v)`), under the name the front end gives their calls ──────

let FSharpMap__get_Count (m: MapHandle<'K, 'V>) : int = count m
let FSharpMap__get_IsEmpty (m: MapHandle<'K, 'V>) : bool = isEmpty m
let FSharpMap__get_Item (m: MapHandle<'K, 'V>) (key: 'K) : 'V = find key m
let FSharpMap__ContainsKey (m: MapHandle<'K, 'V>) (key: 'K) : bool = containsKey key m
let FSharpMap__TryFind (m: MapHandle<'K, 'V>) (key: 'K) : 'V option = tryFind key m
let FSharpMap__Add (m: MapHandle<'K, 'V>) (key: 'K) (value: 'V) : MapHandle<'K, 'V> = add key value m
let FSharpMap__Remove (m: MapHandle<'K, 'V>) (key: 'K) : MapHandle<'K, 'V> = remove key m
