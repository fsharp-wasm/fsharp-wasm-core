/// FSharp.Wasm.Core — the functions of F#'s `List` module that the compiler has no inline form of.  Written in F#, instantiated per element type by the compiler as any generic function of the
/// library (a call of `List.zip3` is a call of `zip3` here, because this file is the one the call's import names).  They follow F#'s own: the lists of `mapi2`, `zip3`, `foldBack2` and `transpose`
/// must have one length, or an `ArgumentException` is thrown.
module ListExtras

let private different (name: string) : 'a = invalidArg name "The lists had different lengths."

/// `List.mapi2` (the front end calls it `mapIndexed2`): the function gets the index as well.
let mapIndexed2 (f: int -> 'a -> 'b -> 'c) (xs: 'a list) (ys: 'b list) : 'c list =
    let rec go (i: int) (acc: 'c list) (xs: 'a list) (ys: 'b list) : 'c list =
        match xs with
        | [] -> (match ys with [] -> List.rev acc | _ -> different "list2")
        | x :: xt -> (match ys with y :: yt -> go (i + 1) (f i x y :: acc) xt yt | [] -> different "list2")
    go 0 [] xs ys

let zip3 (xs: 'a list) (ys: 'b list) (zs: 'c list) : ('a * 'b * 'c) list =
    let rec go (acc: ('a * 'b * 'c) list) (xs: 'a list) (ys: 'b list) (zs: 'c list) : ('a * 'b * 'c) list =
        match xs with
        | [] -> (match ys, zs with [], [] -> List.rev acc | _ -> different "list2")
        | x :: xt ->
            match ys with
            | y :: yt -> (match zs with z :: zt -> go ((x, y, z) :: acc) xt yt zt | [] -> different "list3")
            | [] -> different "list2"
    go [] xs ys zs

/// `List.foldBack2 f xs ys state`: from the right, the two lists in step.
let foldBack2 (f: 'a -> 'b -> 's -> 's) (xs: 'a list) (ys: 'b list) (state: 's) : 's =
    if List.length xs <> List.length ys then different "list2"
    else List.fold2 (fun (s: 's) (x: 'a) (y: 'b) -> f x y s) state (List.rev xs) (List.rev ys)

/// `List.transpose [ [1; 2]; [3; 4] ]` is `[ [1; 3]; [2; 4] ]`.
let transpose (lists: 'a list list) : 'a list list =
    match lists with
    | [] -> []
    | first :: _ ->
        let n = List.length first
        if List.exists (fun (l: 'a list) -> List.length l <> n) lists then different "lists"
        else
            let rows = lists |> List.map List.toArray |> List.toArray
            List.init n (fun (i: int) -> [ for row in rows -> row.[i] ])

/// Every pair of an element of the first list and one of the second, the first list's element varying slowest.
let allPairs (xs: 'a list) (ys: 'b list) : ('a * 'b) list = [ for x in xs do for y in ys -> (x, y) ]

/// `List.mapFold f state xs`: the mapped list and the state after the last element.
let mapFold (f: 's -> 'a -> 'b * 's) (state: 's) (xs: 'a list) : 'b list * 's =
    let step (acc: 'b list, s: 's) (x: 'a) : 'b list * 's =
        let y, s' = f s x
        (y :: acc, s')
    let mapped, final = List.fold step ([], state) xs
    List.rev mapped, final

/// `List.scanBack (+) [1; 2; 3] 0` is `[6; 5; 3; 0]`.
let scanBack (f: 'a -> 's -> 's) (xs: 'a list) (state: 's) : 's list =
    List.fold (fun (acc: 's list) (x: 'a) -> f x (List.head acc) :: acc) [ state ] (List.rev xs)

/// The first non-zero answer of the comparer along the two lists; the shorter list is the lesser when they agree as far as it goes.
let compareWith (comparer: 'a -> 'a -> int) (xs: 'a list) (ys: 'a list) : int =
    let rec go (xs: 'a list) (ys: 'a list) : int =
        match xs with
        | [] -> (match ys with [] -> 0 | _ -> -1)
        | x :: xt ->
            match ys with
            | [] -> 1
            | y :: yt ->
                let c = comparer x y
                if c <> 0 then c else go xt yt
    go xs ys

// ── by index: a new list; `ArgumentException` when the index leaves the list, as F#'s own ──

let private outside () : 'a = invalidArg "index" "index must be within bounds of the list"

/// The first `index` elements, the last of them first, and the rest.
let private cut (index: int) (xs: 'a list) : 'a list * 'a list =
    let rec go (i: int) (front: 'a list) (rest: 'a list) : 'a list * 'a list =
        if i = index then front, rest
        else match rest with
             | x :: tail -> go (i + 1) (x :: front) tail
             | [] -> outside ()
    if index < 0 then outside () else go 0 [] xs

/// `front`, which `cut` left the last element first, before `rest`.
let private join (front: 'a list) (rest: 'a list) : 'a list = List.fold (fun (acc: 'a list) (x: 'a) -> x :: acc) rest front

let removeAt (index: int) (xs: 'a list) : 'a list =
    let front, rest = cut index xs
    match rest with
    | _ :: tail -> join front tail
    | [] -> outside ()

let updateAt (index: int) (value: 'a) (xs: 'a list) : 'a list =
    let front, rest = cut index xs
    match rest with
    | _ :: tail -> join front (value :: tail)
    | [] -> outside ()

let insertAt (index: int) (value: 'a) (xs: 'a list) : 'a list =
    let front, rest = cut index xs
    join front (value :: rest)

let insertManyAt (index: int) (values: seq<'a>) (xs: 'a list) : 'a list =
    let front, rest = cut index xs
    join front (List.append (List.ofSeq values) rest)

/// A count below zero removes nothing, as in F#, where only `index + count` then has to lie in the list.
let removeManyAt (index: int) (count: int) (xs: 'a list) : 'a list =
    let rec drop (n: int) (rest: 'a list) : 'a list =
        if n <= 0 then rest
        else match rest with
             | _ :: tail -> drop (n - 1) tail
             | [] -> outside ()
    if index < 0 then outside ()
    else
        let front, rest = cut (max 0 (index + min 0 count)) xs
        join front (drop count rest)

let splitAt (index: int) (xs: 'a list) : 'a list * 'a list =
    if index < 0 then invalidArg "index" "The input must be non-negative."
    else
        let rec go (i: int) (front: 'a list) (rest: 'a list) : 'a list * 'a list =
            if i = index then List.rev front, rest
            else match rest with
                 | x :: tail -> go (i + 1) (x :: front) tail
                 | [] -> invalidOp "The input list does not have enough elements."
        go 0 [] xs

// ── from the back, running states, three lists ──

let where (predicate: 'a -> bool) (xs: 'a list) : 'a list = List.filter predicate xs

/// The states, the first one before any element.
let scan (folder: 's -> 'a -> 's) (state: 's) (xs: 'a list) : 's list =
    List.rev (List.fold (fun (states: 's list) (x: 'a) -> folder (List.head states) x :: states) [ state ] xs)

let reduceBack (f: 'a -> 'a -> 'a) (xs: 'a list) : 'a = List.reduce (fun (acc: 'a) (x: 'a) -> f x acc) (List.rev xs)

let findBack (predicate: 'a -> bool) (xs: 'a list) : 'a = List.find predicate (List.rev xs)
let tryFindBack (predicate: 'a -> bool) (xs: 'a list) : 'a option = List.tryFind predicate (List.rev xs)
let findIndexBack (predicate: 'a -> bool) (xs: 'a list) : int = Array.findIndexBack predicate (List.toArray xs)
let tryFindIndexBack (predicate: 'a -> bool) (xs: 'a list) : int option = Array.tryFindIndexBack predicate (List.toArray xs)

let map3 (f: 'a -> 'b -> 'c -> 'd) (xs: 'a list) (ys: 'b list) (zs: 'c list) : 'd list =
    List.map (fun (x: 'a, y: 'b, z: 'c) -> f x y z) (zip3 xs ys zs)

let unzip3 (triples: ('a * 'b * 'c) list) : 'a list * 'b list * 'c list =
    List.foldBack (fun (x: 'a, y: 'b, z: 'c) (xs: 'a list, ys: 'b list, zs: 'c list) -> x :: xs, y :: ys, z :: zs) triples ([], [], [])

/// The element at `i` goes to `indexMap i`; `ArgumentException` when that is not a permutation.
let permute (indexMap: int -> int) (xs: 'a list) : 'a list =
    let source = List.toArray xs
    let moved : 'a[] = Array.copy source
    let filled : bool[] = Array.zeroCreate source.Length
    for i in 0 .. source.Length - 1 do
        let j = indexMap i
        if j < 0 || j >= source.Length then invalidArg "indexMap" "The function did not compute a permutation."
        moved.[j] <- source.[i]
        filled.[j] <- true
    if Array.contains false filled then invalidArg "indexMap" "The function did not compute a permutation."
    else List.ofArray moved

/// `List.mapFoldBack f xs state`: from the right; the mapped list is in the order of `xs`.
let mapFoldBack (f: 'a -> 's -> 'b * 's) (xs: 'a list) (state: 's) : 'b list * 's =
    List.foldBack (fun (x: 'a) (mapped: 'b list, s: 's) -> let y, next = f x s in y :: mapped, next) xs ([], state)
