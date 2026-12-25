namespace FSharp.Wasm.Graph

open System.Collections.Generic
open FSharp.Wasm.Persist

/// What a field holds at its smallest: nothing, a flag, a number, text, or the id of a node.  A list of atoms, a map of atoms and a column of numbers are fields of their own; an atom that is a
/// `Ref` makes the graph a graph (the node it names can be anything, also a list or a table).
type Atom =
    | Nil
    | Bool of bool
    | Num of float
    | Text of string
    | Ref of int

module Atom =
    let same (a: Atom) (b: Atom) : bool =
        match a, b with
        | Num x, Num y -> Same.float x y
        | _ -> a = b

    /// The text of an atom, for people and for a plain reading of a field.
    let toText (a: Atom) : string =
        match a with
        | Nil -> ""
        | Bool b -> if b then "true" else "false"
        | Num n -> if n = System.Math.Floor n && abs n < 1.0e15 then string (int64 n) else string n
        | Text s -> s
        | Ref id -> "#" + string id

/// The order of two edits of the same field: the later one wins, and of two at the same time the one of the higher actor.  A stamp is a hybrid logical clock and the actor.  The clock follows the wall
/// time when there is one (milliseconds since 2026-01-01, shifted by 12 bits for a counter), so that an edit made later by the clock on the wall wins also after hours without a connection, and it moves
/// past every stamp it has seen, so that an edit never gets an earlier stamp than what it was made after.  Without a wall time the clock only counts, which is a Lamport clock.  The counter carries into
/// the milliseconds, so it never runs out.  `none` is "not stamped yet": the graph stamps the edit when it takes it.
module Stamp =
    let none : int64 = 0L
    /// 2026-01-01T00:00:00Z in milliseconds since 1970: 41 bits of milliseconds last until 2095.
    let epoch : int64 = 1767225600000L
    /// The clock of a wall time given in milliseconds since 1970 (the counter is zero).
    let ofUnixMs (ms: int64) : int64 = (ms - epoch) <<< 12
    /// The wall time of a clock, in milliseconds since 1970 (as far as the clock follows one).
    let unixMs (clock: int64) : int64 = (clock >>> 12) + epoch
    /// The clock that follows `last` when the wall clock reads `wall` (a clock, see `ofUnixMs`): the wall clock when it is ahead, otherwise one more than `last`.
    let next (wall: int64) (last: int64) : int64 = if wall > last then wall else last + 1L
    let make (clock: int64) (actor: int) : int64 = clock * 1024L + int64 actor
    let clock (s: int64) : int64 = s / 1024L
    let actor (s: int64) : int = int (s % 1024L)

/// One edit of the graph.  Every edit is data: it can be written down, sent and applied again, and its inverse is made when it is applied (the graph knows what it replaced).
///
/// `Set` and `Put` are last-writer-wins by stamp, so two edits made without seeing each other give the same value in any order.  A list is addressed by the item before the new one (`Insert`),
/// as a sequence CRDT does it, and items are never taken out of it, only marked (`Drop`, `Restore`).  A column grows (`Append`) or is written over (`Write`, `Truncate`): it has one writer.
type Op =
    | Create of id: int * kind: string
    | Delete of id: int
    | Revive of id: int
    | Set of id: int * field: string * value: Atom * stamp: int64
    | Put of id: int * field: string * key: string * value: Atom * stamp: int64
    | Insert of id: int * field: string * after: int64 * item: int64 * value: Atom
    | Drop of id: int * field: string * item: int64
    | Restore of id: int * field: string * item: int64
    | Append of id: int * field: string * values: float[]
    | Truncate of id: int * field: string * length: int
    | Write of id: int * field: string * at: int * values: float[]

/// An item of a list as a snapshot keeps it: its stamp, its value, and whether it was taken out (an item is only marked).
type SnapItem = { Stamp: int64; Atom: Atom; Dead: bool }

/// A field of a node in a snapshot.  A register has its value and the stamp of the edit that wrote it, a map has a value and a stamp for every key (a key that went has `Nil`), a list has its items in the
/// order of the sequence CRDT, and a column is a persistent vector.
type FieldSnap =
    | Reg of value: Atom * stamp: int64
    | Entries of StrMap<Atom * int64>
    | Items of SnapItem[]
    /// the values, and the epoch of the live column they were read at (an append does not change it: the tail is pushed; anything else makes the vector again)
    | Col of data: Vec<float> * epoch: int

/// A node in a snapshot.
type NodeSnap = { Kind: string; Created: bool; Alive: bool; Fields: StrMap<FieldSnap> }

/// The whole graph at one moment, as a value: a map from node id to node on the persistent structures, so that holding one costs what changed since and a reader (a worker, an agent, a test) sees it
/// frozen while the document goes on.  `Doc.Snapshot` hands it out.
type World = { Nodes: IntMap<NodeSnap> }

module World =
    let empty : World = { Nodes = IntMap.empty }

    let private field (id: int) (name: string) (w: World) : FieldSnap option =
        match IntMap.tryFind id w.Nodes with
        | Some n -> StrMap.tryFind name n.Fields
        | None -> None

    /// The nodes that are there (made and not taken out), by id.
    let nodes (w: World) : int[] =
        IntMap.fold (fun acc id n -> if n.Alive then id :: acc else acc) [] w.Nodes |> List.sort |> Array.ofList

    let exists (id: int) (w: World) : bool = match IntMap.tryFind id w.Nodes with Some n -> n.Alive | None -> false
    let kind (id: int) (w: World) : string = match IntMap.tryFind id w.Nodes with Some n -> n.Kind | None -> ""
    let get (id: int) (name: string) (w: World) : Atom = match field id name w with Some (Reg (v, _)) -> v | _ -> Nil
    let entry (id: int) (name: string) (key: string) (w: World) : Atom =
        match field id name w with
        | Some (Entries m) -> (match StrMap.tryFind key m with Some (v, _) -> v | None -> Nil)
        | _ -> Nil
    /// The keys that have a value, by key.
    let keys (id: int) (name: string) (w: World) : string[] =
        match field id name w with
        | Some (Entries m) -> StrMap.toList m |> List.filter (fun (_, (v, _)) -> v <> Nil) |> List.map fst |> Array.ofList
        | _ -> [||]
    /// The items of a list that are not taken out, in order.
    let items (id: int) (name: string) (w: World) : Atom[] =
        match field id name w with
        | Some (Items xs) -> xs |> Array.filter (fun i -> not i.Dead) |> Array.map (fun i -> i.Atom)
        | _ -> [||]
    let column (id: int) (name: string) (w: World) : Vec<float> = match field id name w with Some (Col (v, _)) -> v | _ -> Vec.empty
    let columnData (id: int) (name: string) (w: World) : float[] = column id name w |> Vec.toArray

/// A step of someone: what they did (`Ops`, in order) and a word for it (`Label`).
type Patch = { Actor: int; Label: string; Ops: Op list }

/// A value and the stamp of the edit that wrote it.
type internal Register = { Source: Source<Atom>; mutable Stamp: int64 }

/// A map: a register per key, and a count that changes whenever a key comes or goes.
type internal Entries = { Registers: Dictionary<string, Register>; Keys: Source<int> }

type internal Item = { Stamp: int64; mutable Atom: Atom; mutable Dead: bool }

/// A list in the order of the sequence CRDT, with the items that were taken out kept (marked), and a count that changes with every edit of the list.
type internal Items = { Items: ResizeArray<Item>; Version: Source<int>; mutable Newest: int64 }

/// A column of numbers: `Count` of them in `Data` (which may be longer).  `Epoch` changes when something that was there changed or went (an append does not change it).
type internal Col = { mutable Data: float[]; mutable Count: int; mutable Epoch: int; Version: Source<int> }

type internal Field =
    | One of Register
    | Many of Entries
    | List of Items
    | Column of Col

type internal NodeState = { Id: int; mutable Kind: string; mutable Created: bool; Fields: Dictionary<string, Field>; Alive: Source<bool> }

/// What a patch did: the patch as it was taken (every edit stamped), the patch that undoes it, and what the flush of the engine reached.
type Applied = { Patch: Patch; Inverse: Patch; Flushed: Flushed }

/// The graph: nodes with fields, edited by patches, and the engine that keeps what is derived from it.
///
/// A node has a kind and fields: a register (`Set`), a map from text to atoms (`Put`), a list (`Insert`), or a column of numbers (`Append`).  A calc reads them through the `Doc` (`Get`, `Entry`,
/// `Keys`, `Items`, `Count`, `Data`) and so depends on exactly what it read.  An edit is `Edit` (a step of this actor) or `Apply` (a patch made elsewhere, or an inverse), and ends with one flush of
/// the engine.  A node is never forgotten (`Delete` marks it), an id is never made twice (the actor is part of it), and an edit that arrives for a node before its `Create` is kept for it.
type Doc(actor: int) =
    let engine = Engine()
    let nodes = Dictionary<int, NodeState>()
    let mutable clock = 0L
    let mutable counter = 0
    /// the wall time in milliseconds since 1970, or 0 when there is none (the clock then only counts)
    let mutable wall : unit -> int64 = fun () -> 0L

    let atoms () : Source<Atom> = Source<Atom>(engine, Nil, Atom.same)
    let counts () : Source<int> = Source<int>(engine, 0, Same.int)

    /// changes when a node comes or goes (made, deleted, brought back): what `Nodes` depends on
    let shape = counts ()
    /// changes when a `Ref` is set, put, inserted, taken out or brought back, or is written over: what `Links` depends on
    let refs = counts ()
    let isRef (a: Atom) : bool = match a with Ref _ -> true | _ -> false

    let node (id: int) : NodeState =
        match nodes.TryGetValue id with
        | true, n -> n
        | _ ->
            let n = { Id = id; Kind = ""; Created = false; Fields = Dictionary<string, Field>(); Alive = Source<bool>(engine, true, (fun a b -> a = b)) }
            nodes.[id] <- n
            n

    let register (id: int) (field: string) : Register =
        let n = node id
        match n.Fields.TryGetValue field with
        | true, One r -> r
        | _ ->
            let r = { Source = atoms (); Stamp = Stamp.none }
            n.Fields.[field] <- One r
            r

    let entries (id: int) (field: string) : Entries =
        let n = node id
        match n.Fields.TryGetValue field with
        | true, Many e -> e
        | _ ->
            let e = { Registers = Dictionary<string, Register>(); Keys = counts () }
            n.Fields.[field] <- Many e
            e

    let entry (e: Entries) (key: string) : Register =
        match e.Registers.TryGetValue key with
        | true, r -> r
        | _ ->
            let r = { Source = atoms (); Stamp = Stamp.none }
            e.Registers.[key] <- r
            r

    let items (id: int) (field: string) : Items =
        let n = node id
        match n.Fields.TryGetValue field with
        | true, List l -> l
        | _ ->
            let l = { Items = ResizeArray<Item>(); Version = counts (); Newest = Stamp.none }
            n.Fields.[field] <- List l
            l

    let column (id: int) (field: string) : Col =
        let n = node id
        match n.Fields.TryGetValue field with
        | true, Column c -> c
        | _ ->
            let c = { Data = Array.zeroCreate 16; Count = 0; Epoch = 0; Version = counts () }
            n.Fields.[field] <- Column c
            c

    let tick () : int64 =
        let ms = wall ()
        clock <- Stamp.next (if ms = 0L then 0L else Stamp.ofUnixMs ms) clock
        Stamp.make clock actor

    /// The clock moves past every stamp it has seen; an edit that is not stamped yet gets the next one.
    let stamped (stamp: int64) : int64 =
        if stamp = Stamp.none then tick ()
        else
            if Stamp.clock stamp > clock then clock <- Stamp.clock stamp
            stamp

    let bump (s: Source<int>) = s.Set(s.Peek + 1) |> ignore

    // from the end, and not at all for a stamp newer than every item: a list grows at its end mostly, and a text of many lines is loaded by appending them
    let indexOfItem (l: Items) (stamp: int64) : int =
        let mutable at = if stamp > l.Newest then -1 else l.Items.Count - 1
        while at >= 0 && l.Items.[at].Stamp <> stamp do at <- at - 1
        at

    // The persistent world that `Snapshot` hands out.  It is not kept in step with every edit: it is built from the live state when it is first asked for, and from then on an edit only notes
    // what it touched (`dirty`: a node, and in it a field, or an entry of a map as `field` + NUL + `key`), and the next `Snapshot` makes the world again from exactly that.  What a snapshot
    // costs is what changed since the one before, and a document nobody takes a snapshot of pays nothing.
    let mutable world : World option = None
    let dirty = Dictionary<int, HashSet<string>>()

    /// Do one edit: the edit as it was taken (stamped), and the edits that undo it (none when it changed nothing).
    let applyLive (op: Op) : Op * Op list =
        match op with
        | Create (id, kind) ->
            // a document made again from its patches meets the ids it gave out before: `NewId` goes on after them
            if id % 1024 = actor && id / 1024 > counter then counter <- id / 1024
            let n = node id
            n.Kind <- kind
            if n.Created then (op, [])
            else
                n.Created <- true
                bump shape
                (op, [ Delete id ])
        | Delete id ->
            let n = node id
            if n.Alive.Peek then
                n.Alive.Set false |> ignore
                bump shape
                (op, [ Revive id ])
            else (op, [])
        | Revive id ->
            let n = node id
            if n.Alive.Peek then (op, [])
            else
                n.Alive.Set true |> ignore
                bump shape
                (op, [ Delete id ])
        | Set (id, field, value, stamp0) ->
            let stamp = stamped stamp0
            let r = register id field
            if stamp > r.Stamp then
                let before = r.Source.Peek
                r.Stamp <- stamp
                r.Source.Set value |> ignore
                if isRef before || isRef value then bump refs
                (Set (id, field, value, stamp), [ Set (id, field, before, Stamp.none) ])
            else (Set (id, field, value, stamp), [])
        | Put (id, field, key, value, stamp0) ->
            let stamp = stamped stamp0
            let e = entries id field
            let r = entry e key
            if stamp > r.Stamp then
                let before = r.Source.Peek
                r.Stamp <- stamp
                r.Source.Set value |> ignore
                if (before = Nil) <> (value = Nil) then bump e.Keys
                if isRef before || isRef value then bump refs
                (Put (id, field, key, value, stamp), [ Put (id, field, key, before, Stamp.none) ])
            else (Put (id, field, key, value, stamp), [])
        | Insert (id, field, after, item0, value) ->
            let item = stamped item0
            let l = items id field
            if indexOfItem l item >= 0 then (Insert (id, field, after, item, value), [])
            else
                let mutable at = if after = Stamp.none then 0 else (let i = indexOfItem l after in if i < 0 then l.Items.Count else i + 1)
                // an item that was put after the same one later goes first, with whatever hangs on it (those have later stamps still)
                while at < l.Items.Count && l.Items.[at].Stamp > item do at <- at + 1
                l.Items.Insert(at, { Stamp = item; Atom = value; Dead = false })
                if item > l.Newest then l.Newest <- item
                bump l.Version
                if isRef value then bump refs
                (Insert (id, field, after, item, value), [ Drop (id, field, item) ])
        | Drop (id, field, item) ->
            let l = items id field
            let i = indexOfItem l item
            if i >= 0 && not l.Items.[i].Dead then
                l.Items.[i].Dead <- true
                bump l.Version
                if isRef l.Items.[i].Atom then bump refs
                (op, [ Restore (id, field, item) ])
            else (op, [])
        | Restore (id, field, item) ->
            let l = items id field
            let i = indexOfItem l item
            if i >= 0 && l.Items.[i].Dead then
                l.Items.[i].Dead <- false
                bump l.Version
                if isRef l.Items.[i].Atom then bump refs
                (op, [ Drop (id, field, item) ])
            else (op, [])
        | Append (id, field, values) ->
            let c = column id field
            let before = c.Count
            let need = before + values.Length
            if need > c.Data.Length then
                let grown : float[] = Array.zeroCreate (max need (c.Data.Length * 2))
                Array.blit c.Data 0 grown 0 before
                c.Data <- grown
            Array.blit values 0 c.Data before values.Length
            c.Count <- need
            bump c.Version
            (op, [ Truncate (id, field, before) ])
        | Truncate (id, field, length) ->
            let c = column id field
            if length >= c.Count || length < 0 then (op, [])
            else
                let removed = Array.sub c.Data length (c.Count - length)
                c.Count <- length
                c.Epoch <- c.Epoch + 1
                bump c.Version
                (op, [ Append (id, field, removed) ])
        | Write (id, field, at, values) ->
            let c = column id field
            if at < 0 || at + values.Length > c.Count then (op, [])
            else
                let before = Array.sub c.Data at values.Length
                Array.blit values 0 c.Data at values.Length
                c.Epoch <- c.Epoch + 1
                bump c.Version
                (op, [ Write (id, field, at, before) ])


    let snapItem (i: Item) : SnapItem = { SnapItem.Stamp = i.Stamp; Atom = i.Atom; Dead = i.Dead }

    let columnOf (c: Col) : Vec<float> = Vec.ofArray (Array.sub c.Data 0 c.Count)

    /// A field of a node as the world keeps it, read from the live state; `before` is what the world had of it, which a column and a map reuse.
    let fieldSnap (before: FieldSnap option) (live: Field) : FieldSnap =
        match live with
        | One r -> Reg (r.Source.Peek, r.Stamp)
        | Many e -> Entries (e.Registers |> Seq.fold (fun m r -> StrMap.add r.Key (r.Value.Source.Peek, r.Value.Stamp) m) StrMap.empty)
        | List l -> Items (l.Items |> Seq.map snapItem |> Array.ofSeq)
        | Column c ->
            match before with
            | Some (Col (v, epoch)) when epoch = c.Epoch && Vec.length v <= c.Count ->
                let mutable grown = v
                for i in Vec.length v .. c.Count - 1 do grown <- Vec.push c.Data.[i] grown
                Col (grown, epoch)
            | _ -> Col (columnOf c, c.Epoch)

    let nodeSnap (n: NodeState) : NodeSnap =
        { Kind = n.Kind; Created = n.Created; Alive = n.Alive.Peek
          Fields = n.Fields |> Seq.fold (fun m f -> StrMap.add f.Key (fieldSnap None f.Value) m) StrMap.empty }

    // the sets of tags of the nodes that were flushed are kept for the next ones: a document that is snapshotted often would otherwise make one per node and per snapshot
    let spare = Stack<HashSet<string>>()

    /// What an edit touched, noted for the next snapshot: the node, and its field.  An entry of a map is noted by its key only when the map is a large one (more than 16 keys): a small one is
    /// made again whole, which costs less than the text of the tag.
    let touch (op: Op) : unit =
        let note (id: int) (tag: string) =
            match dirty.TryGetValue id with
            | true, tags -> if tag <> "" then tags.Add tag |> ignore
            | _ ->
                let tags = if spare.Count > 0 then spare.Pop() else HashSet<string>()
                if tag <> "" then tags.Add tag |> ignore
                dirty.[id] <- tags
        match op with
        | Create (id, _) | Delete id | Revive id -> note id ""
        | Set (id, field, _, _) | Insert (id, field, _, _, _) | Drop (id, field, _) | Restore (id, field, _)
        | Append (id, field, _) | Truncate (id, field, _) | Write (id, field, _, _) -> note id field
        | Put (id, field, key, _, _) ->
            if (entries id field).Registers.Count > 16 then note id (field + "\000" + key) else note id field

    /// The world as of now: the one before with what changed since made again from the live state.
    let flush () : World =
        match world with
        | None ->
            let built = { Nodes = nodes |> Seq.fold (fun m kv -> IntMap.add kv.Key (nodeSnap kv.Value) m) IntMap.empty }
            dirty.Clear()
            world <- Some built
            built
        | Some w when dirty.Count = 0 -> w
        | Some w ->
            let mutable all = w.Nodes
            for kv in dirty do
                match nodes.TryGetValue kv.Key with
                | true, live ->
                    match IntMap.tryFind kv.Key all with
                    | None -> all <- IntMap.add kv.Key (nodeSnap live) all
                    | Some current ->
                        let mutable fields = current.Fields
                        for tag in kv.Value do
                            let cut = tag.IndexOf '\000'
                            let field, key = (if cut < 0 then tag, "" else tag.Substring(0, cut), tag.Substring(cut + 1))
                            match live.Fields.TryGetValue field with
                            | true, Many e when cut >= 0 ->
                                let before = match StrMap.tryFind field fields with Some (Entries m) -> m | _ -> StrMap.empty
                                match e.Registers.TryGetValue key with
                                | true, r -> fields <- StrMap.add field (Entries (StrMap.add key (r.Source.Peek, r.Stamp) before)) fields
                                | _ -> ()
                            | true, f -> fields <- StrMap.add field (fieldSnap (StrMap.tryFind field fields) f) fields
                            | _ -> ()
                        all <- IntMap.add kv.Key { Kind = live.Kind; Created = live.Created; Alive = live.Alive.Peek; Fields = fields } all
                | _ -> ()
            for tags in dirty.Values do
                tags.Clear()
                spare.Push tags
            dirty.Clear()
            let next = { Nodes = all }
            world <- Some next
            next

    let apply (op: Op) : Op * Op list =
        let result = applyLive op
        if world.IsSome then touch op
        result

    member _.Engine : Engine = engine
    member _.Actor : int = actor

    /// A new id for a node: a count of this actor's own, and the actor, so that two actors never make the same one.
    member _.NewId() : int =
        counter <- counter + 1
        counter * 1024 + actor

    /// A stamp for an edit of this actor, later than everything it has seen.
    member _.Tick() : int64 = tick ()

    // ---- reading: inside a calc, what is read is what the calc depends on ----

    /// The nodes that exist (made, and not deleted), by id; the calc depends on which nodes there are, not on what is in them.
    member _.Nodes : int[] =
        shape.Value |> ignore
        [| for kv in nodes do
             if kv.Value.Created && kv.Value.Alive.Peek then yield kv.Key |]
        |> Array.sort

    /// The links of the graph: `(a, b)` for every `Ref b` in a field of the node `a` (a register, an entry of a map, an item of a list that is there), by the id of `a` and the name of the field.
    /// The calc depends on which nodes there are and which links, and is not reached by an edit of anything else; a link to a node that is gone is still there (it is what the field says).
    member _.Links : (int * int)[] =
        shape.Value |> ignore
        refs.Value |> ignore
        [| for id in (nodes.Keys |> Seq.sort) do
             let n = nodes.[id]
             if n.Created && n.Alive.Peek then
                 for kv in (n.Fields |> Seq.sortBy (fun kv -> kv.Key)) do
                     match kv.Value with
                     | One r ->
                         match r.Source.Peek with
                         | Ref t -> yield (id, t)
                         | _ -> ()
                     | Many e ->
                         for kv2 in (e.Registers |> Seq.sortBy (fun kv2 -> kv2.Key)) do
                             match kv2.Value.Source.Peek with
                             | Ref t -> yield (id, t)
                             | _ -> ()
                     | List l ->
                         for it in l.Items do
                             if not it.Dead then
                                 match it.Atom with
                                 | Ref t -> yield (id, t)
                                 | _ -> ()
                     | Column _ -> () |]

    member _.Exists(id: int) : bool =
        match nodes.TryGetValue id with
        | true, n -> n.Alive.Value
        | _ -> false

    member _.Kind(id: int) : string =
        match nodes.TryGetValue id with
        | true, n -> n.Kind
        | _ -> ""

    /// A register.
    member _.Get(id: int, field: string) : Atom = (register id field).Source.Value

    /// One entry of a map: the calc depends on that key only (also when the key is not there yet).
    member _.Entry(id: int, field: string, key: string) : Atom = (entry (entries id field) key).Source.Value

    /// The keys of a map that hold something, in order; the calc depends on which keys there are.
    member _.Keys(id: int, field: string) : string[] =
        let e = entries id field
        e.Keys.Value |> ignore
        [ for kv in e.Registers do
            if kv.Value.Source.Peek <> Nil then yield kv.Key ]
        |> List.sort
        |> Array.ofList

    /// The items of a list that are there, in order.
    member _.Items(id: int, field: string) : Atom[] =
        let l = items id field
        l.Version.Value |> ignore
        [| for it in l.Items do
             if not it.Dead then yield it.Atom |]

    /// How many numbers a column holds; the calc depends on the column.
    member _.Count(id: int, field: string) : int =
        let c = column id field
        c.Version.Value |> ignore
        c.Count

    /// The numbers of a column, as the array it keeps (it holds `Count` numbers and may be longer): do not write into it.
    member _.Data(id: int, field: string) : float[] =
        let c = column id field
        c.Version.Value |> ignore
        c.Data

    /// Changes whenever something of a column that was there changed or went; it does not change with an append.
    member _.Epoch(id: int, field: string) : int =
        let c = column id field
        c.Version.Value |> ignore
        c.Epoch

    // ---- writing ----

    /// Apply a patch (a patch made elsewhere, or an inverse): its edits in order, then one flush.  An edit that is not stamped is stamped now; an edit of a stamp that lost against a later one
    /// changes nothing.  The answer has the patch as it was taken, with every edit stamped: what another place needs to take the same step.
    /// Let the stamps follow a wall clock (milliseconds since 1970, `Date.now` in a browser, the host's clock on an edge): what is edited later by that clock wins, also after a long time without a
    /// connection.  Without one the stamps only count.
    member _.UseWallClock(now: unit -> int64) : unit = wall <- now

    /// Build the persistent world now (`true`) and note what changes from here on, or forget it (`false`).  It is not needed: the first `Snapshot` does the same.  It is for a document whose
    /// first snapshot should not be the one that takes the time (the world of 100 000 nodes is built in a few hundred milliseconds).
    member _.TrackWorld(on: bool) : unit =
        if on then flush () |> ignore
        else
            world <- None
            dirty.Clear()

    /// The graph as it is now, as a value that stays as it is: what a worker or an agent reads while the document goes on, what a checkpoint keeps, and what `IntMap.diff` compares with another
    /// (it skips what two versions share).  The first one is built from the live state; each after it is made from what changed since the one before, so it costs that and not the size of the
    /// document; and a document nobody takes a snapshot of pays nothing for them.  The live state stays what the engine runs on (its calcs are incremental, and a write is a write in place).
    member _.Snapshot : World = flush ()

    member _.Apply(patch: Patch) : Applied =
        let taken = ResizeArray<Op>()
        let inverse = ResizeArray<Op>()
        for op in patch.Ops do
            let (done', undo) = apply op
            taken.Add done'
            for u in undo do inverse.Insert(0, u)
        let flushed = engine.Flush()
        { Patch = { patch with Ops = List.ofSeq taken }; Inverse = { Actor = actor; Label = "undo " + patch.Label; Ops = List.ofSeq inverse }; Flushed = flushed }

    /// One step of this actor: `build` says what to change, and every change takes effect at once (a read inside `build` sees the edits before it); the engine runs when `build` is done.
    member this.Edit(label: string, build: Tx -> unit) : Applied =
        let tx = Tx(this)
        build tx
        let flushed = engine.Flush()
        { Patch = { Actor = actor; Label = label; Ops = tx.Ops }; Inverse = { Actor = actor; Label = "undo " + label; Ops = tx.Inverse }; Flushed = flushed }

    /// Do one edit now, without a flush: for a `Tx`.
    member internal _.Do(op: Op) : Op * Op list = apply op

    /// The stamps of the items of a list that are there (for the edits that name an item).
    member internal _.Stamps(id: int, field: string) : int64[] =
        let l = items id field
        [| for it in l.Items do
             if not it.Dead then yield it.Stamp |]

/// The edits of one step: each is applied to the graph at once (so that a read sees it) and written down as an `Op` with its stamp.
and Tx(doc: Doc) =
    let ops = ResizeArray<Op>()
    let inverse = ResizeArray<Op>()
    let run (op: Op) =
        let (done', undo) = doc.Do op
        ops.Add done'
        for u in undo do inverse.Insert(0, u)

    member _.Ops : Op list = List.ofSeq ops
    member _.Inverse : Op list = List.ofSeq inverse

    /// A new node of a kind; its id.
    member _.Create(kind: string) : int =
        let id = doc.NewId()
        run (Create (id, kind))
        id

    member _.Delete(id: int) : unit = run (Delete id)
    member _.Set(id: int, field: string, value: Atom) : unit = run (Set (id, field, value, Stamp.none))
    member _.Put(id: int, field: string, key: string, value: Atom) : unit = run (Put (id, field, key, value, Stamp.none))

    /// Put an item into a list at a place (0 is the front, the length is the end).
    member _.Insert(id: int, field: string, at: int, value: Atom) : unit =
        let stamps = doc.Stamps(id, field)
        let after = if at <= 0 || stamps.Length = 0 then Stamp.none else stamps.[min at stamps.Length - 1]
        run (Insert (id, field, after, Stamp.none, value))

    /// Take the item at a place out of a list.
    member _.Remove(id: int, field: string, at: int) : unit =
        let stamps = doc.Stamps(id, field)
        if at >= 0 && at < stamps.Length then run (Drop (id, field, stamps.[at]))

    member _.Append(id: int, field: string, values: float[]) : unit = run (Append (id, field, values))
    member _.Write(id: int, field: string, at: int, values: float[]) : unit = run (Write (id, field, at, values))
    member _.Truncate(id: int, field: string, length: int) : unit = run (Truncate (id, field, length))
