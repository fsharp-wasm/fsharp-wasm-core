/// FSharp.Wasm.Core — the functions of F#'s `Seq` module that the compiler has no inline form of (see List.fs: the file a call's import names is the one that defines it).
/// A `seq` is a strict list at run time, so each is the function of `List` over the elements; what F# raises on enumeration is raised at the call.
module SeqExtras

let private over (f: 'a list -> 'b list) (source: seq<'a>) : seq<'b> = f (List.ofSeq source) :> seq<'b>

let where (predicate: 'a -> bool) (source: seq<'a>) : seq<'a> = over (List.filter predicate) source
let indexed (source: seq<'a>) : seq<int * 'a> = over List.indexed source
let scan (folder: 's -> 'a -> 's) (state: 's) (source: seq<'a>) : seq<'s> = over (List.scan folder state) source
let permute (indexMap: int -> int) (source: seq<'a>) : seq<'a> = over (List.permute indexMap) source
let cache (source: seq<'a>) : seq<'a> = over id source
let readOnly (source: seq<'a>) : seq<'a> = over id source

let removeAt (index: int) (source: seq<'a>) : seq<'a> = over (List.removeAt index) source
let removeManyAt (index: int) (count: int) (source: seq<'a>) : seq<'a> = over (List.removeManyAt index count) source
let updateAt (index: int) (value: 'a) (source: seq<'a>) : seq<'a> = over (List.updateAt index value) source
let insertAt (index: int) (value: 'a) (source: seq<'a>) : seq<'a> = over (List.insertAt index value) source
let insertManyAt (index: int) (values: seq<'a>) (source: seq<'a>) : seq<'a> = over (List.insertManyAt index values) source

let reduceBack (f: 'a -> 'a -> 'a) (source: seq<'a>) : 'a = List.reduceBack f (List.ofSeq source)
let findBack (predicate: 'a -> bool) (source: seq<'a>) : 'a = List.findBack predicate (List.ofSeq source)
let tryFindBack (predicate: 'a -> bool) (source: seq<'a>) : 'a option = List.tryFindBack predicate (List.ofSeq source)
let findIndexBack (predicate: 'a -> bool) (source: seq<'a>) : int = List.findIndexBack predicate (List.ofSeq source)
let tryFindIndexBack (predicate: 'a -> bool) (source: seq<'a>) : int option = List.tryFindIndexBack predicate (List.ofSeq source)

let map3 (f: 'a -> 'b -> 'c -> 'd) (xs: seq<'a>) (ys: seq<'b>) (zs: seq<'c>) : seq<'d> =
    // as far as the shortest goes
    let rec go (acc: 'd list) (xs: 'a list) (ys: 'b list) (zs: 'c list) : 'd list =
        match xs, ys, zs with
        | x :: xt, y :: yt, z :: zt -> go (f x y z :: acc) xt yt zt
        | _ -> List.rev acc
    go [] (List.ofSeq xs) (List.ofSeq ys) (List.ofSeq zs) :> seq<'d>

let zip3 (xs: seq<'a>) (ys: seq<'b>) (zs: seq<'c>) : seq<'a * 'b * 'c> = map3 (fun (x: 'a) (y: 'b) (z: 'c) -> x, y, z) xs ys zs

/// The columns of the rows: column `i` has the element `i` of every row that reaches so far.
let transpose (rows: seq<seq<'a>>) : seq<seq<'a>> =
    let rec go (columns: seq<'a> list) (rows: 'a list list) : seq<'a> list =
        match List.filter (fun (r: 'a list) -> not (List.isEmpty r)) rows with
        | [] -> List.rev columns
        | live -> go ((List.map (fun (r: 'a list) -> List.head r) live :> seq<'a>) :: columns) (List.map (fun (r: 'a list) -> List.tail r) live)
    go [] [ for row in rows -> List.ofSeq row ] :> seq<seq<'a>>

let contains (value: 'a) (source: seq<'a>) : bool = List.contains value (List.ofSeq source)
let allPairs (xs: seq<'a>) (ys: seq<'b>) : seq<'a * 'b> = List.allPairs (List.ofSeq xs) (List.ofSeq ys) :> seq<'a * 'b>
let compareWith (comparer: 'a -> 'a -> int) (xs: seq<'a>) (ys: seq<'a>) : int = List.compareWith comparer (List.ofSeq xs) (List.ofSeq ys)

let mapFold (f: 's -> 'a -> 'b * 's) (state: 's) (source: seq<'a>) : seq<'b> * 's =
    let mapped, final = List.mapFold f state (List.ofSeq source)
    (mapped :> seq<'b>), final

let mapFoldBack (f: 'a -> 's -> 'b * 's) (source: seq<'a>) (state: 's) : seq<'b> * 's =
    let mapped, final = List.mapFoldBack f (List.ofSeq source) state
    (mapped :> seq<'b>), final

let scanBack (f: 'a -> 's -> 's) (source: seq<'a>) (state: 's) : seq<'s> = List.scanBack f (List.ofSeq source) state :> seq<'s>

/// As far as the shortest goes, as F#'s `Seq` functions of two and three do.
let private zipShortest (xs: seq<'a>) (ys: seq<'b>) : ('a * 'b) list =
    let rec go (acc: ('a * 'b) list) (xs: 'a list) (ys: 'b list) : ('a * 'b) list =
        match xs, ys with
        | x :: xt, y :: yt -> go ((x, y) :: acc) xt yt
        | _ -> List.rev acc
    go [] (List.ofSeq xs) (List.ofSeq ys)

/// `Seq.mapi2` (the front end calls it `mapIndexed2`).
let mapIndexed2 (f: int -> 'a -> 'b -> 'c) (xs: seq<'a>) (ys: seq<'b>) : seq<'c> =
    List.mapi (fun (i: int) (x: 'a, y: 'b) -> f i x y) (zipShortest xs ys) :> seq<'c>

/// `Seq.foldBack2`: from the right, over the pairs there are.
let foldBack2 (f: 'a -> 'b -> 's -> 's) (xs: seq<'a>) (ys: seq<'b>) (state: 's) : 's =
    List.foldBack (fun (x: 'a, y: 'b) (s: 's) -> f x y s) (zipShortest xs ys) state

