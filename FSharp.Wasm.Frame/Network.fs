namespace FSharp.Wasm.Frame

open System
open System.Collections.Generic

/// A directed graph over named nodes, as arrays: edge `e` runs from node `From.[e]` to node `To.[e]` and weighs `Weights.[e]` (a flow, a cost, the strength of a tie: the algorithm says which).
/// It is the shape of an edge table, of the links of a data graph and of what a graph layout reads.
type Network =
    { Names: string[]
      From: int[]
      To: int[]
      Weights: float[] }

/// The neighbours of every node, as compressed sparse rows: those of node `v` are `Nodes.[Start.[v] .. Start.[v + 1] - 1]`, reached over the edges `Edges` at the same places.
type Adjacency =
    { Start: int[]
      Nodes: int[]
      Edges: int[] }

module Network =

    let empty : Network = { Names = [||]; From = [||]; To = [||]; Weights = [||] }

    let nodes (n: Network) : int = n.Names.Length
    let edges (n: Network) : int = n.From.Length
    let index (name: string) (n: Network) : int option = n.Names |> Array.tryFindIndex (fun x -> x = name)

    /// A graph of the `names` (in that order) and the `links` (from, to, weight).  An end that is not among the names is added after them, in the order it appears.
    let make (names: string seq) (links: (string * string * float) seq) : Network =
        let all = ResizeArray<string>()
        let ids = Dictionary<string, int>()
        let id (name: string) : int =
            match ids.TryGetValue name with
            | true, i -> i
            | _ ->
                let i = all.Count
                ids.[name] <- i
                all.Add name
                i
        for name in names do id name |> ignore
        let es = [| for (a, b, w) in links -> struct (id a, id b, w) |]
        { Names = all.ToArray()
          From = es |> Array.map (fun (struct (a, _, _)) -> a)
          To = es |> Array.map (fun (struct (_, b, _)) -> b)
          Weights = es |> Array.map (fun (struct (_, _, w)) -> w) }

    /// The edge table `t` as a graph: a row is an edge from the value of `from` to the value of `target`, weighing the number in `weight` (1 without one).
    let ofTable (from: string) (target: string) (weight: string option) (t: Table) : Result<Network, string> =
        let need (name: string) =
            match Table.column name t with
            | Some c -> Ok c
            | None -> Error("there is no column " + name)
        let weights : Result<int -> float, string> =
            match weight with
            | None -> Ok(fun _ -> 1.0)
            | Some w ->
                match need w with
                | Error e -> Error e
                | Ok((Ints _ | Floats _) as c) -> Ok(fun r -> (Column.number c r).Value)
                | Ok _ -> Error("the weight " + w + " needs a column of numbers")
        match need from, need target, weights with
        | Error e, _, _ | _, Error e, _ | _, _, Error e -> Error e
        | Ok a, Ok b, Ok w -> Ok(make [] (Seq.init t.Count (fun r -> Column.text a r, Column.text b r, w r)))

    /// The neighbours along the edges (`directed`), or in both directions.  Within a node they are in the order of the edges.
    let adjacency (directed: bool) (n: Network) : Adjacency =
        let count = nodes n
        let start = Array.zeroCreate<int> (count + 1)
        let each (f: int -> int -> int -> unit) =
            for e in 0 .. n.From.Length - 1 do
                f n.From.[e] n.To.[e] e
                if not directed && n.From.[e] <> n.To.[e] then f n.To.[e] n.From.[e] e
        each (fun a _ _ -> start.[a + 1] <- start.[a + 1] + 1)
        for v in 1 .. count do start.[v] <- start.[v] + start.[v - 1]
        let cursor = Array.copy start
        let targets = Array.zeroCreate<int> start.[count]
        let over = Array.zeroCreate<int> start.[count]
        each (fun a b e ->
            targets.[cursor.[a]] <- b
            over.[cursor.[a]] <- e
            cursor.[a] <- cursor.[a] + 1)
        { Start = start; Nodes = targets; Edges = over }

    /// How many edges come in and go out of every node.
    let degrees (n: Network) : int[] * int[] =
        let into = Array.zeroCreate<int> (nodes n)
        let out = Array.zeroCreate<int> (nodes n)
        for e in 0 .. n.From.Length - 1 do
            out.[n.From.[e]] <- out.[n.From.[e]] + 1
            into.[n.To.[e]] <- into.[n.To.[e]] + 1
        into, out

    /// Labels renumbered 0, 1, 2 ... in the order they first appear.
    let private renumber (labels: int[]) : int[] * int =
        let seen = Dictionary<int, int>()
        let out =
            labels |> Array.map (fun l ->
                match seen.TryGetValue l with
                | true, i -> i
                | _ ->
                    let i = seen.Count
                    seen.[l] <- i
                    i)
        out, seen.Count

    /// The connected component of every node (the direction of the edges does not matter), numbered in the order of the nodes.
    let components (n: Network) : int[] =
        let parent = Array.init (nodes n) id
        let rec root (v: int) : int =
            if parent.[v] = v then v
            else
                parent.[v] <- parent.[parent.[v]]
                root parent.[v]
        for e in 0 .. n.From.Length - 1 do
            let a = root n.From.[e]
            let b = root n.To.[e]
            if a <> b then parent.[max a b] <- min a b
        Array.init (nodes n) root |> renumber |> fst

    /// The edges that close a cycle (a depth-first walk from every node in turn finds them): without them the graph is acyclic.  A loop is one of them.
    let backEdges (n: Network) : bool[] =
        let adj = adjacency true n
        let back = Array.zeroCreate<bool> (edges n)
        // 0 not seen, 1 on the path, 2 done
        let state = Array.zeroCreate<int> (nodes n)
        let next = Array.copy adj.Start
        let path = Stack<int>()
        for first in 0 .. nodes n - 1 do
            if state.[first] = 0 then
                state.[first] <- 1
                path.Push first
                while path.Count > 0 do
                    let v = path.Peek()
                    if next.[v] < adj.Start.[v + 1] then
                        let k = next.[v]
                        next.[v] <- k + 1
                        let u = adj.Nodes.[k]
                        if state.[u] = 1 then back.[adj.Edges.[k]] <- true
                        elif state.[u] = 0 then
                            state.[u] <- 1
                            path.Push u
                    else
                        state.[v] <- 2
                        path.Pop() |> ignore
        back

    /// The longest-path layer of every node: a node without a predecessor is in layer 0, any other one layer after its last predecessor.  Edges that close a cycle are not counted.
    let layers (n: Network) : int[] =
        let back = backEdges n
        let adj = adjacency true n
        let waiting = Array.zeroCreate<int> (nodes n)
        for e in 0 .. edges n - 1 do
            if not back.[e] then waiting.[n.To.[e]] <- waiting.[n.To.[e]] + 1
        let layer = Array.zeroCreate<int> (nodes n)
        let ready = Queue<int>()
        for v in 0 .. nodes n - 1 do
            if waiting.[v] = 0 then ready.Enqueue v
        while ready.Count > 0 do
            let v = ready.Dequeue()
            for k in adj.Start.[v] .. adj.Start.[v + 1] - 1 do
                if not back.[adj.Edges.[k]] then
                    let u = adj.Nodes.[k]
                    layer.[u] <- max layer.[u] (layer.[v] + 1)
                    waiting.[u] <- waiting.[u] - 1
                    if waiting.[u] = 0 then ready.Enqueue u
        layer

    /// The nodes in an order in which every edge goes forward, or the nodes of the cycle-closing edges when there is none.
    let topological (n: Network) : Result<int[], int[]> =
        let back = backEdges n
        if Array.contains true back then
            Error(Array.init (edges n) id |> Array.filter (fun e -> back.[e]) |> Array.map (fun e -> n.From.[e]) |> Array.distinct)
        else
            let layer = layers n
            Ok(Array.init (nodes n) id |> Array.sortBy (fun v -> layer.[v], v))

    /// The cheapest way from `source` to every node, the weight of an edge being its cost (a negative one counts as nothing): the distances (infinity: unreachable) and the edge by
    /// which each node is reached (-1: none).  Dijkstra with a binary heap.
    let shortest (directed: bool) (source: int) (n: Network) : float[] * int[] =
        let adj = adjacency directed n
        let dist = Array.create (nodes n) Double.PositiveInfinity
        let via = Array.create (nodes n) -1
        let heap = ResizeArray<struct (float * int)>()
        let key (i: int) = let (struct (d, _)) = heap.[i] in d
        let swap (i: int) (j: int) =
            let t = heap.[i]
            heap.[i] <- heap.[j]
            heap.[j] <- t
        let push (d: float) (v: int) =
            heap.Add(struct (d, v))
            let mutable i = heap.Count - 1
            while i > 0 && key i < key ((i - 1) / 2) do
                swap i ((i - 1) / 2)
                i <- (i - 1) / 2
        let pop () =
            let top = heap.[0]
            heap.[0] <- heap.[heap.Count - 1]
            heap.RemoveAt(heap.Count - 1)
            let mutable i = 0
            let mutable moving = true
            while moving do
                let l = 2 * i + 1
                let small = if l + 1 < heap.Count && key (l + 1) < key l then l + 1 else l
                if small < heap.Count && key small < key i then
                    swap i small
                    i <- small
                else moving <- false
            top
        if source >= 0 && source < nodes n then
            dist.[source] <- 0.0
            push 0.0 source
        while heap.Count > 0 do
            let (struct (d, v)) = pop ()
            if d <= dist.[v] then
                for k in adj.Start.[v] .. adj.Start.[v + 1] - 1 do
                    let u = adj.Nodes.[k]
                    let e = adj.Edges.[k]
                    let next = d + max 0.0 n.Weights.[e]
                    if next < dist.[u] then
                        dist.[u] <- next
                        via.[u] <- e
                        push next u
        dist, via

    /// The nodes of the cheapest way from `source` to `target`, both included; None when there is none.
    let path (directed: bool) (source: int) (target: int) (n: Network) : int[] option =
        if source < 0 || source >= nodes n || target < 0 || target >= nodes n then None
        else
            let dist, via = shortest directed source n
            if Double.IsPositiveInfinity dist.[target] then None
            else
                let way = ResizeArray<int>()
                let mutable v = target
                way.Add v
                while v <> source do
                    let e = via.[v]
                    v <- (if n.To.[e] = v then n.From.[e] else n.To.[e])
                    way.Add v
                way.Reverse()
                Some(way.ToArray())

    /// PageRank by power iteration (`damping` 0.85 is the classic), the weight of an edge being its share of what its node gives.  The ranks add up to 1; what a node without
    /// edges holds is spread over all of them.
    let pageRank (damping: float) (iterations: int) (n: Network) : float[] =
        let count = nodes n
        if count = 0 then [||]
        else
            let out = Array.zeroCreate<float> count
            for e in 0 .. edges n - 1 do out.[n.From.[e]] <- out.[n.From.[e]] + max 0.0 n.Weights.[e]
            let mutable rank = Array.create count (1.0 / float count)
            for _ in 1 .. iterations do
                let mutable sink = 0.0
                for v in 0 .. count - 1 do
                    if out.[v] = 0.0 then sink <- sink + rank.[v]
                let next = Array.create count ((1.0 - damping + damping * sink) / float count)
                for e in 0 .. edges n - 1 do
                    let a = n.From.[e]
                    if out.[a] > 0.0 then next.[n.To.[e]] <- next.[n.To.[e]] + damping * rank.[a] * max 0.0 n.Weights.[e] / out.[a]
                rank <- next
            rank

    /// How many cheapest paths (counted in edges) run through every node (Brandes).  Undirected paths are counted once.
    let betweenness (directed: bool) (n: Network) : float[] =
        let count = nodes n
        let adj = adjacency directed n
        let through = Array.zeroCreate<float> count
        let dist = Array.zeroCreate<int> count
        let ways = Array.zeroCreate<float> count
        let owed = Array.zeroCreate<float> count
        let order = Array.zeroCreate<int> count
        for s in 0 .. count - 1 do
            for v in 0 .. count - 1 do
                dist.[v] <- -1
                ways.[v] <- 0.0
                owed.[v] <- 0.0
            dist.[s] <- 0
            ways.[s] <- 1.0
            order.[0] <- s
            let mutable head = 0
            let mutable tail = 1
            while head < tail do
                let v = order.[head]
                head <- head + 1
                for k in adj.Start.[v] .. adj.Start.[v + 1] - 1 do
                    let u = adj.Nodes.[k]
                    if dist.[u] < 0 then
                        dist.[u] <- dist.[v] + 1
                        order.[tail] <- u
                        tail <- tail + 1
                    if dist.[u] = dist.[v] + 1 then ways.[u] <- ways.[u] + ways.[v]
            for i in tail - 1 .. -1 .. 1 do
                let w = order.[i]
                for k in adj.Start.[w] .. adj.Start.[w + 1] - 1 do
                    let u = adj.Nodes.[k]
                    if dist.[u] = dist.[w] + 1 then owed.[w] <- owed.[w] + ways.[w] / ways.[u] * (1.0 + owed.[u])
                through.[w] <- through.[w] + owed.[w]
        if directed then through else through |> Array.map (fun x -> x * 0.5)

    /// The community of every node by modularity (Louvain: move nodes to the neighbouring community that gains most, then do the same with the communities as nodes), the direction of
    /// the edges aside and their weights as the strength of the tie.  Deterministic: the nodes are visited in their order.
    let communities (n: Network) : int[] =
        let rec level (g: Network) : int[] =
            let count = nodes g
            let adj = adjacency false g
            let weight (e: int) = max 0.0 g.Weights.[e]
            let degree = Array.zeroCreate<float> count
            for e in 0 .. edges g - 1 do
                degree.[g.From.[e]] <- degree.[g.From.[e]] + weight e
                degree.[g.To.[e]] <- degree.[g.To.[e]] + weight e
            let total = Array.sum degree
            let community = Array.init count id
            let sum = Array.copy degree
            let link = Array.zeroCreate<float> count
            let near = ResizeArray<int>()
            let mutable moving = total > 0.0
            let mutable passes = 0
            while moving && passes < 32 do
                moving <- false
                passes <- passes + 1
                for v in 0 .. count - 1 do
                    let own = community.[v]
                    near.Clear()
                    for k in adj.Start.[v] .. adj.Start.[v + 1] - 1 do
                        let u = adj.Nodes.[k]
                        if u <> v then
                            let c = community.[u]
                            if link.[c] = 0.0 then near.Add c
                            link.[c] <- link.[c] + weight adj.Edges.[k]
                    sum.[own] <- sum.[own] - degree.[v]
                    let gain (c: int) = link.[c] - sum.[c] * degree.[v] / total
                    let mutable best = own
                    let mutable most = gain own
                    for c in near do
                        let x = gain c
                        if x > most + 1.0e-12 then
                            best <- c
                            most <- x
                    sum.[best] <- sum.[best] + degree.[v]
                    if best <> own then
                        community.[v] <- best
                        moving <- true
                    for c in near do link.[c] <- 0.0
                    link.[own] <- 0.0
            let ids, found = renumber community
            if found = count then ids
            else
                let merged =
                    level
                        { Names = Array.create found ""
                          From = g.From |> Array.map (fun v -> ids.[v])
                          To = g.To |> Array.map (fun v -> ids.[v])
                          Weights = g.Weights }
                ids |> Array.map (fun c -> merged.[c])
        level n |> renumber |> fst

    /// A spanning forest along the edges, breadth first: the parent of every node (-1 for a root).  The roots are the nodes without a predecessor, then whatever they do not reach.
    let forest (n: Network) : int[] =
        let adj = adjacency true n
        let into, _ = degrees n
        let parent = Array.create (nodes n) -1
        let seen = Array.zeroCreate<bool> (nodes n)
        let queue = Queue<int>()
        let grow () =
            while queue.Count > 0 do
                let v = queue.Dequeue()
                for k in adj.Start.[v] .. adj.Start.[v + 1] - 1 do
                    let u = adj.Nodes.[k]
                    if not seen.[u] then
                        seen.[u] <- true
                        parent.[u] <- v
                        queue.Enqueue u
        let root (v: int) =
            if not seen.[v] then
                seen.[v] <- true
                queue.Enqueue v
        for v in 0 .. nodes n - 1 do
            if into.[v] = 0 then root v
        grow ()
        for v in 0 .. nodes n - 1 do
            root v
            grow ()
        parent

    /// The nodes and what is known of them, as a table: name, edges in and out, component, community, PageRank and betweenness.
    let toTable (n: Network) : Table =
        let into, out = degrees n
        let ints (a: int[]) = Ints(a |> Array.map int64)
        { Names = [| "node"; "in"; "out"; "component"; "community"; "pagerank"; "betweenness" |]
          Columns = [| Texts n.Names; ints into; ints out; ints (components n); ints (communities n); Floats(pageRank 0.85 50 n); Floats(betweenness true n) |]
          Count = nodes n }
