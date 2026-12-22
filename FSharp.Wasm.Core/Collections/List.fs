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
