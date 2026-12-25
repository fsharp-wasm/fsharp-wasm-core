/// FSharp.Wasm.Core — the functions of F#'s `Array` module that the compiler has no inline form of (see List.fs: the file a call's import names is the one that defines it).
/// The arrays of `foldBack2` and `transpose` must have one length, or an `ArgumentException` is thrown.
module ArrayExtras

let private different (name: string) : 'a = invalidArg name "The arrays had different lengths."

/// `Array.allPairs`: every pair of an element of the first and one of the second, the first's varying slowest.
let allPairs (xs: 'a[]) (ys: 'b[]) : ('a * 'b)[] =
    let result = Array.zeroCreate (xs.Length * ys.Length)
    for i in 0 .. xs.Length - 1 do
        for j in 0 .. ys.Length - 1 do
            result.[i * ys.Length + j] <- (xs.[i], ys.[j])
    result

/// The first non-zero answer of the comparer along the two arrays; the shorter is the lesser when they agree as far as it goes.
let compareWith (comparer: 'a -> 'a -> int) (xs: 'a[]) (ys: 'a[]) : int =
    let n = min xs.Length ys.Length
    let mutable i = 0
    let mutable result = 0
    while result = 0 && i < n do
        result <- comparer xs.[i] ys.[i]
        i <- i + 1
    if result <> 0 then result else compare xs.Length ys.Length

let foldBack2 (f: 'a -> 'b -> 's -> 's) (xs: 'a[]) (ys: 'b[]) (state: 's) : 's =
    if xs.Length <> ys.Length then different "array2"
    else
        let mutable s = state
        for i in xs.Length - 1 .. -1 .. 0 do
            s <- f xs.[i] ys.[i] s
        s

/// `Array.mapFold f state xs`: the mapped array and the state after the last element.
let mapFold (f: 's -> 'a -> 'b * 's) (state: 's) (xs: 'a[]) : 'b[] * 's =
    let result = Array.zeroCreate xs.Length
    let mutable s = state
    for i in 0 .. xs.Length - 1 do
        let y, s' = f s xs.[i]
        result.[i] <- y
        s <- s'
    result, s

/// `Array.mapFoldBack f xs state`: from the right; the mapped array is in the order of `xs`.
let mapFoldBack (f: 'a -> 's -> 'b * 's) (xs: 'a[]) (state: 's) : 'b[] * 's =
    let result = Array.zeroCreate xs.Length
    let mutable s = state
    for i in xs.Length - 1 .. -1 .. 0 do
        let y, s' = f xs.[i] s
        result.[i] <- y
        s <- s'
    result, s

/// `Array.scanBack (+) [| 1; 2; 3 |] 0` is `[| 6; 5; 3; 0 |]`.
let scanBack (f: 'a -> 's -> 's) (xs: 'a[]) (state: 's) : 's[] =
    let result = Array.zeroCreate (xs.Length + 1)
    result.[xs.Length] <- state
    for i in xs.Length - 1 .. -1 .. 0 do
        result.[i] <- f xs.[i] result.[i + 1]
    result

let private outside () : 'a = invalidArg "index" "index must be within bounds of the array"

let insertManyAt (index: int) (values: seq<'a>) (xs: 'a[]) : 'a[] =
    if index < 0 || index > xs.Length then outside ()
    else Array.concat [ Array.sub xs 0 index; Array.ofSeq values; Array.sub xs index (xs.Length - index) ]

let removeManyAt (index: int) (count: int) (xs: 'a[]) : 'a[] =
    if index < 0 || index > xs.Length - count then outside ()
    else Array.init (xs.Length - count) (fun (i: int) -> if i < index then xs.[i] else xs.[i + count])

let map3 (f: 'a -> 'b -> 'c -> 'd) (xs: 'a[]) (ys: 'b[]) (zs: 'c[]) : 'd[] =
    if xs.Length <> ys.Length || xs.Length <> zs.Length then different "array3"
    else Array.init xs.Length (fun (i: int) -> f xs.[i] ys.[i] zs.[i])

let permute (indexMap: int -> int) (xs: 'a[]) : 'a[] = List.toArray (List.permute indexMap (List.ofArray xs))

let singleton (x: 'a) : 'a[] = Array.create 1 x

/// `Array.transpose`: the columns of the rows, which must have one length.
let transpose (rows: seq<'a[]>) : 'a[][] =
    let source : 'a[][] = Array.ofSeq rows
    if source.Length = 0 then [||]
    else
        let width = source.[0].Length
        for row in source do
            if row.Length <> width then different "arrays"
        Array.init width (fun (i: int) -> Array.init source.Length (fun (j: int) -> source.[j].[i]))
