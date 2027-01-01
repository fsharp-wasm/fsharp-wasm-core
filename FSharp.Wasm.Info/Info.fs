/// An element as nodes of a `Graph.Doc`, the living form of a document: its changes are patches (undone, sent as GGBP, merged), and calcs of the engine can depend on any node of it.
module FSharp.Wasm.Info.Info

open FSharp.Wasm.Graph

[<Literal>]
let private Props = "p"

[<Literal>]
let private Kids = "kids"

/// The nodes that an element became, with where each was read: what turns a place of the source into a node.
type Placed = { Id: int; Origin: Origin voption; Kids: Placed list }

module Placed =
    /// The node that the last element to begin at or before a place of the source became (`root` before the first).
    let at (line: int) (col: int) (root: Placed) : int =
        let rec walk (found: int) (p: Placed) =
            let found =
                match p.Origin with
                | ValueSome o when o.Line < line || (o.Line = line && o.Col <= col) -> p.Id
                | _ -> found
            p.Kids |> List.fold walk found
        walk root.Id root

/// What a document holds now, with the ids.
type private Held = { Id: int; Value: Element; Below: Held list }

let rec private held (doc: Doc) (id: int) : Held =
    let below =
        [ for a in doc.Items(id, Kids) do
              match a with
              // a child that someone else deleted keeps its place in the list, as a kind nothing matches, until the next update takes it out
              | Ref k when doc.Exists k -> yield held doc k
              | Ref k -> yield { Id = k; Value = Element.leaf "" []; Below = [] }
              | _ -> () ]
    let props = [ for name in doc.Keys(id, Props) -> name, doc.Entry(id, Props, name) ]
    { Id = id
      Value = { Kind = doc.Kind id; Props = props; Kids = below |> List.choose (fun h -> if h.Value.Kind = "" then None else Some h.Value); Origin = ValueNone }
      Below = below }

/// The element that the node `root` holds.
let read (doc: Doc) (root: int) : Element = (held doc root).Value

let rec private make (tx: Tx) (e: Element) : Placed =
    let id = tx.Create e.Kind
    for name, v in e.Props do tx.Put(id, Props, name, v)
    let kids =
        e.Kids |> List.mapi (fun i k ->
            let p = make tx k
            tx.Insert(id, Kids, i, Ref p.Id)
            p)
    { Id = id; Origin = e.Origin; Kids = kids }

let rec private drop (tx: Tx) (h: Held) : unit =
    tx.Delete h.Id
    List.iter (drop tx) h.Below

/// How much of two texts is the same at the start and at the end, from 0 to 1: cheap, and right for the edit of one place.
let private similarity (a: string) (b: string) : float =
    let n = min a.Length b.Length
    let mutable head = 0
    while head < n && a.[head] = b.[head] do head <- head + 1
    let mutable tail = 0
    while tail < n - head && a.[a.Length - 1 - tail] = b.[b.Length - 1 - tail] do tail <- tail + 1
    let longest = max a.Length b.Length
    if longest = 0 then 1.0 else float (head + tail) / float longest

/// Which old child each new one continues (-1: it is new), and whether it stays where it is.  The children that stay are the alignment of both lists, in order, that keeps the most: equal ones
/// count for more than any two that are only alike, and only a kind continues itself.  An equal one that changed its place is found afterwards and moves with its id.
let private align (old: Element[]) (next: Element[]) : (int * bool)[] =
    let result : (int * bool)[] = Array.create next.Length (-1, false)
    let n, m = old.Length, next.Length
    // the ends that did not change need no table: one edit in a long list is a table of one by one
    let mutable head = 0
    while head < n && head < m && Element.same old.[head] next.[head] do
        result.[head] <- (head, true)
        head <- head + 1
    let mutable tail = 0
    while tail < n - head && tail < m - head && Element.same old.[n - 1 - tail] next.[m - 1 - tail] do
        result.[m - 1 - tail] <- (n - 1 - tail, true)
        tail <- tail + 1
    let rows, cols = n - head - tail, m - head - tail
    if rows > 0 && cols > 0 then
        let was = Array.init rows (fun i -> Element.plainText old.[head + i])
        let now = Array.init cols (fun j -> Element.plainText next.[head + j])
        let score (i: int) (j: int) : float =
            let a, b = old.[head + i], next.[head + j]
            if a.Kind <> b.Kind then -1.0
            elif Element.same a b then 2.0
            else 0.01 + similarity was.[i] now.[j]
        let width = cols + 1
        let best : float[] = Array.zeroCreate ((rows + 1) * width)
        let pair : float[] = Array.zeroCreate (rows * cols)
        for i in 1 .. rows do
            for j in 1 .. cols do
                let s = score (i - 1) (j - 1)
                pair.[(i - 1) * cols + j - 1] <- s
                let skip = max best.[(i - 1) * width + j] best.[i * width + j - 1]
                best.[i * width + j] <- (if s < 0.0 then skip else max skip (best.[(i - 1) * width + j - 1] + s))
        let mutable i = rows
        let mutable j = cols
        while i > 0 && j > 0 do
            let s = pair.[(i - 1) * cols + j - 1]
            if s >= 0.0 && best.[i * width + j] = best.[(i - 1) * width + j - 1] + s then
                result.[head + j - 1] <- (head + i - 1, true)
                i <- i - 1
                j <- j - 1
            elif best.[i * width + j] = best.[(i - 1) * width + j] then i <- i - 1
            else j <- j - 1
    // what moved
    let used : bool[] = Array.zeroCreate n
    for from, _ in result do
        if from >= 0 then used.[from] <- true
    for j in 0 .. m - 1 do
        if fst result.[j] < 0 then
            let mutable i = 0
            while i < n && (used.[i] || not (Element.same old.[i] next.[j])) do i <- i + 1
            if i < n then
                used.[i] <- true
                result.[j] <- (i, false)
    result

let rec private settle (tx: Tx) (now: Held) (next: Element) : Placed =
    let id = now.Id
    for name, v in next.Props do
        if not (Atom.same v (Element.prop name now.Value)) then tx.Put(id, Props, name, v)
    for name, _ in now.Value.Props do
        if Element.prop name next = Nil then tx.Put(id, Props, name, Nil)
    let old = Array.ofList now.Below
    let wanted = Array.ofList next.Kids
    let from = align (old |> Array.map (fun h -> h.Value)) wanted
    let stays : bool[] = Array.zeroCreate old.Length
    let used : bool[] = Array.zeroCreate old.Length
    for i, inPlace in from do
        if i >= 0 then
            used.[i] <- true
            if inPlace then stays.[i] <- true
    // from the back, so that the places before stay what they are
    for i in old.Length - 1 .. -1 .. 0 do
        if not stays.[i] then
            tx.Remove(id, Kids, i)
            if not used.[i] then drop tx old.[i]
    let kids =
        [ for j in 0 .. wanted.Length - 1 do
              let i, inPlace = from.[j]
              let placed =
                  if i < 0 then make tx wanted.[j]
                  else settle tx old.[i] wanted.[j]
              if i < 0 || not inPlace then tx.Insert(id, Kids, j, Ref placed.Id)
              yield placed ]
    { Id = id; Origin = next.Origin; Kids = kids }

/// Put an element into a document as new nodes, in one step of its actor.
let create (doc: Doc) (e: Element) : Placed * Applied =
    let mutable placed = { Id = 0; Origin = ValueNone; Kids = [] }
    let applied = doc.Edit("create", fun tx -> placed <- make tx e)
    placed, applied

/// Lay a new reading over what the node `root` holds, in one step of the actor: only what differs is written, and what continues keeps its id.  A root of another kind is not continued: `next`
/// must have the kind of the root.
let update (doc: Doc) (root: int) (next: Element) : Placed * Applied =
    let now = held doc root
    let mutable placed = { Id = root; Origin = next.Origin; Kids = [] }
    let applied = doc.Edit("update", fun tx -> placed <- settle tx now next)
    placed, applied

/// `update` as a function of the step that is being made, for a `Timeline`: `t.Do("move", fun tx -> placed <- updateIn doc root next tx)` makes the change a step of its actor's history (undone, done
/// again, on the tape).  What the node holds is read when this is called, so call it inside the step, before anything in it is written.
let updateIn (doc: Doc) (root: int) (next: Element) (tx: Tx) : Placed = settle tx (held doc root) next
