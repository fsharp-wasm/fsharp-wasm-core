namespace FSharp.Wasm.Persist

/// A persistent map from text: an `IntMap` keyed by a hash of the text, each slot holding the few keys that share it (nearly always one).  The map of the standard library is for keys that can be
/// compared by the compiler's generic comparison; this one needs only text, is the same under .NET and as WebAssembly GC (the hash is whole-number arithmetic that wraps the same way), shares what a write
/// does not touch, and two versions of it are as cheap to keep as two of `IntMap`.  Two maps are equal when they have the same keys with the same values: the keys of a slot are kept in their
/// order, so that the order of insertion does not show.
[<NoComparison>]
type StrMap<'T> = { Count: int; Slots: IntMap<(string * 'T)[]> }

module StrMap =

    [<GeneralizableValue>]
    let empty<'T> : StrMap<'T> = { Count = 0; Slots = IntMap.empty }

    let count (m: StrMap<'T>) : int = m.Count

    /// 31 bits of FNV-1a over the UTF-16 units of the text.
    let hash (key: string) : int =
        let mutable h = -2128831035
        for c in key do h <- (h ^^^ int c) * 16777619
        h &&& 0x3FFFFFFF

    let tryFind (key: string) (m: StrMap<'T>) : 'T option =
        match IntMap.tryFind (hash key) m.Slots with
        | Some bucket ->
            let mutable found = None
            for (k, v) in bucket do
                if k = key then found <- Some v
            found
        | None -> None

    let containsKey (key: string) (m: StrMap<'T>) : bool = (tryFind key m).IsSome

    let private byKey (a: string, _) (b: string, _) = System.String.CompareOrdinal(a, b)

    /// The map with the key bound to the value (replaced when it was there).
    let add (key: string) (value: 'T) (m: StrMap<'T>) : StrMap<'T> =
        let h = hash key
        match IntMap.tryFind h m.Slots with
        | Some bucket ->
            match Array.tryFindIndex (fun (k, _) -> k = key) bucket with
            | Some i ->
                let copy = Array.copy bucket
                copy.[i] <- (key, value)
                { m with Slots = IntMap.add h copy m.Slots }
            | None -> { Count = m.Count + 1; Slots = IntMap.add h (Array.sortWith byKey (Array.append bucket [| (key, value) |])) m.Slots }
        | None -> { Count = m.Count + 1; Slots = IntMap.add h [| (key, value) |] m.Slots }

    /// The map without the key (the same map when it was not there).
    let remove (key: string) (m: StrMap<'T>) : StrMap<'T> =
        let h = hash key
        match IntMap.tryFind h m.Slots with
        | Some bucket ->
            match Array.tryFindIndex (fun (k, _) -> k = key) bucket with
            | Some _ ->
                let rest = bucket |> Array.filter (fun (k, _) -> k <> key)
                { Count = m.Count - 1; Slots = (if rest.Length = 0 then IntMap.remove h m.Slots else IntMap.add h rest m.Slots) }
            | None -> m
        | None -> m

    /// In the order of the trie, which is not the order of the keys: `toList` is.
    let fold (f: 's -> string -> 'T -> 's) (s: 's) (m: StrMap<'T>) : 's =
        IntMap.fold (fun acc _ bucket -> Array.fold (fun a (k, v) -> f a k v) acc bucket) s m.Slots

    /// The bindings, by key (code unit by code unit).
    let toList (m: StrMap<'T>) : (string * 'T) list = fold (fun acc k v -> (k, v) :: acc) [] m |> List.sortWith byKey

    let ofSeq (xs: seq<string * 'T>) : StrMap<'T> = Seq.fold (fun m (k, v) -> add k v m) empty xs

    /// What differs between two versions, by key: added, removed, or bound to another value (`equal` says when two values are the same).  A subtree both share is skipped without a look
    /// (`IntMap.diff`, on the slots).
    let diff (equal: 'T -> 'T -> bool) (older: StrMap<'T>) (newer: StrMap<'T>) : (string * Diff<'T>) list =
        let sameBucket (a: (string * 'T)[]) (b: (string * 'T)[]) =
            a.Length = b.Length && Array.forall2 (fun (ka, va) (kb, vb) -> ka = kb && equal va vb) a b
        let lookup (key: string) (bucket: (string * 'T)[]) = bucket |> Array.tryFind (fun (k, _) -> k = key) |> Option.map snd
        let slot (change: Diff<(string * 'T)[]>) : (string * Diff<'T>) list =
            match change with
            | Added bucket -> [ for (k, v) in bucket -> k, Added v ]
            | Removed bucket -> [ for (k, v) in bucket -> k, Removed v ]
            | Changed(before, after) ->
                [ for (k, v) in before do
                    match lookup k after with
                    | None -> yield k, Removed v
                    | Some w -> if not (equal v w) then yield k, Changed(v, w)
                  for (k, w) in after do
                    if (lookup k before).IsNone then yield k, Added w ]
        IntMap.diff sameBucket older.Slots newer.Slots |> List.collect (fun (_, change) -> slot change) |> List.sortWith byKey
