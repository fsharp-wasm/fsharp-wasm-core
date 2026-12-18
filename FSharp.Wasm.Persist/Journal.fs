namespace FSharp.Wasm.Persist

/// One event of a journal: what happened, the keys it concerns (the nodes it touched), and for each key the slot of that key's previous event (-1 when it is the first).
type Slot<'T> = { Event: 'T; Keys: int[]; Prevs: int[] }

/// An append-only journal that stays as it was when it is written to.  The events are in the order they happened, and every key has a chain through them, so that "what happened to this node"
/// follows the events of that node (as many steps as there are) and never scans the journal.  A journal is a value: the version a reader holds is frozen while the writer appends, which is also
/// what makes a snapshot of a whole document one reference.
type Journal<'T> = { Slots: Vec<Slot<'T>>; Heads: IntMap<int> }

module Journal =

    let empty<'T> : Journal<'T> = { Slots = Vec.empty; Heads = IntMap.empty }

    let count (j: Journal<'T>) : int = Vec.length j.Slots

    let private distinct (keys: int list) : int[] =
        let seen = ResizeArray<int>()
        for k in keys do
            if not (seen.Contains k) then seen.Add k
        seen.ToArray()

    /// Note an event for the given keys (none is fine: it is then only on the tape).  A key given twice counts once.
    let append (keys: int list) (event: 'T) (j: Journal<'T>) : Journal<'T> =
        let ks = distinct keys
        let at = count j
        let prevs = ks |> Array.map (fun k -> match IntMap.tryFind k j.Heads with Some i -> i | None -> -1)
        { Slots = Vec.push { Event = event; Keys = ks; Prevs = prevs } j.Slots
          Heads = Array.fold (fun h k -> IntMap.add k at h) j.Heads ks }

    let tryGet (i: int) (j: Journal<'T>) : 'T option = Vec.tryGet i j.Slots |> Option.map (fun s -> s.Event)

    let private prevOf (key: int) (s: Slot<'T>) : int =
        let mutable at = -1
        for i in 0 .. s.Keys.Length - 1 do
            if s.Keys.[i] = key then at <- s.Prevs.[i]
        at

    /// The events that concern a key, the newest first.
    let chain (key: int) (j: Journal<'T>) : 'T list =
        let rec go (i: int) (acc: 'T list) : 'T list =
            if i < 0 then List.rev acc
            else
                let s = Vec.get i j.Slots
                go (prevOf key s) (s.Event :: acc)
        match IntMap.tryFind key j.Heads with
        | Some head -> go head []
        | None -> []

    /// The newest event that concerns a key.
    let latest (key: int) (j: Journal<'T>) : 'T option =
        match IntMap.tryFind key j.Heads with
        | Some head -> Some (Vec.get head j.Slots).Event
        | None -> None

    /// How many events concern a key.
    let countOf (key: int) (j: Journal<'T>) : int = List.length (chain key j)

    /// The events from slot `first` on, in the order they happened: what a reader that has seen the first `first` events has yet to see.
    let since (first: int) (j: Journal<'T>) : 'T[] =
        let n = count j
        Array.init (max 0 (n - max 0 first)) (fun i -> (Vec.get (max 0 first + i) j.Slots).Event)

    /// Every event in the order it happened.
    let toArray (j: Journal<'T>) : 'T[] = since 0 j

    /// How many slots two versions of a journal share (the leaves of their vectors): what a snapshot costs is what it does not share.
    let sharedWith (a: Journal<'T>) (b: Journal<'T>) : int = Vec.sharedLeaves a.Slots b.Slots
