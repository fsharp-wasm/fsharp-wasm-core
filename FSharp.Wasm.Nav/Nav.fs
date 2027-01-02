/// Where the focus is, as data (docs/navigation.md, part 4a).  A **place** is a path of **steps**, root first; a step is a node in its parent (an embed, a row, a cell: not the target it leads to, so the same
/// document embedded twice is two steps) or a zoomed range of an axis (a range is not an id).  A **trail** is a place with its back and forward.  A place is **checked against the data**, and written as a **link** by names
/// (ids are local to one document and do not survive a saved text).  No geometry, no widgets, no document type: what can be entered from a place is a function that the host gives (`Entrances`).
/// The type is `Nav.Place`; `Edit.Place` (Before/After/Into) is an insertion point for a drop and is another thing.
namespace FSharp.Wasm.Nav

open System
open System.Text

/// One step.  `Node(doc, id)`: the node `id` (text: a tree's ids, a cell's name, a number written out) of the document that the path so far has opened; `doc` is the Store key of that document, "" for the one the path is in.  `Range(axis, lo, hi)`: a zoomed range of a chart or a grid axis.
type Step =
    | Node of doc: string * id: string
    | Range of axis: string * lo: float * hi: float

/// A path of steps, root first.  The empty place is the root.
type Place = { Steps: Step list }

/// What can be entered from the place that a path of steps leads to, with the names a person reads: the host answers this from its data (for a `Graph.Doc`, the children of a node with their names).
type Entrances = Step list -> (string * Step) list

/// Where a place stopped being true: the step at `At` (from 0) is gone, and `Nearest` is the longest prefix that still exists.
type Broken = { At: int; Gone: Step; Nearest: Place }

/// Where a link stopped being readable: the segment at `At` names nothing that can be entered there.
type Unresolved = { At: int; Segment: string; Nearest: Place }

module Place =
    let root : Place = { Steps = [] }
    let depth (p: Place) : int = List.length p.Steps
    let enter (step: Step) (p: Place) : Place = { Steps = p.Steps @ [ step ] }
    /// The place one step out; the root stays.
    let leave (p: Place) : Place = match List.rev p.Steps with _ :: rest -> { Steps = List.rev rest } | [] -> p
    let last (p: Place) : Step option = match List.rev p.Steps with s :: _ -> Some s | [] -> None

    let private num (v: float) : string = string v

    /// What a step says when the data does not name it: "node 7", "range x 1 to 5".
    let stepText (s: Step) : string =
        match s with
        | Node("", id) -> "node " + id
        | Node(doc, id) -> "node " + id + " of " + doc
        | Range(axis, lo, hi) -> "range " + axis + " " + num lo + " to " + num hi

    /// The name of a step at the end of `before`: the data's, else what the step says of itself.
    let nameOf (data: Entrances) (before: Step list) (s: Step) : string =
        match s with
        | Range(axis, lo, hi) -> axis + " " + num lo + "–" + num hi
        | Node _ -> match data before |> List.tryFind (fun (_, e) -> e = s) with Some(name, _) -> name | None -> stepText s

    let private prefixes (p: Place) : (Step list * Step) list =
        p.Steps |> List.mapi (fun i s -> List.truncate i p.Steps, s)

    /// The names of the steps, root first.
    let names (data: Entrances) (p: Place) : string list = prefixes p |> List.map (fun (before, s) -> nameOf data before s)

    /// The way out at each level: the breadcrumb, each name with the place that it leads to.
    let breadcrumb (data: Entrances) (p: Place) : (string * Place) list =
        prefixes p |> List.mapi (fun i (before, s) -> nameOf data before s, { Steps = List.truncate (i + 1) p.Steps })

    /// For a screen reader and the window title: "Accounting, 2027, cell B7, level 3".
    let speak (data: Entrances) (p: Place) : string =
        match names data p with
        | [] -> "start, level 0"
        | ns -> String.Join(", ", ns) + ", level " + string (depth p)

    /// A range is true when both ends are numbers, finite, and in order: it has no identity to look up.
    let validRange (lo: float) (hi: float) : bool = not (Double.IsNaN lo || Double.IsNaN hi || Double.IsInfinity lo || Double.IsInfinity hi) && lo <= hi

    let private exists (data: Entrances) (before: Step list) (s: Step) : bool =
        match s with
        | Range(_, lo, hi) -> validRange lo hi
        | Node _ -> data before |> List.exists (fun (_, e) -> e = s)

    /// The place against the data: None when every step can be entered where it stands, else the first step that cannot, and the nearest place that exists.
    let check (data: Entrances) (p: Place) : Broken option =
        prefixes p
        |> List.mapi (fun i (before, s) -> i, before, s)
        |> List.tryFind (fun (_, before, s) -> not (exists data before s))
        |> Option.map (fun (i, before, s) -> { At = i; Gone = s; Nearest = { Steps = before } })

    /// A broken path in words: where it broke, what is gone, where one is instead.
    let say (data: Entrances) (b: Broken) : string =
        let near = match names data b.Nearest with [] -> "the start" | ns -> String.Join(" / ", ns)
        "Step " + string (b.At + 1) + " (" + stepText b.Gone + ") is gone; you are at " + near + "."

    /// The nearest place that exists: the place itself when it is true, else its longest true prefix.
    let nearest (data: Entrances) (p: Place) : Place = match check data p with Some b -> b.Nearest | None -> p

    // ---- the link: names, not ids ----

    let private escape (name: string) : string =
        let sb = StringBuilder()
        for c in name do
            match c with
            | '%' -> sb.Append("%25") |> ignore
            | '/' -> sb.Append("%2F") |> ignore
            | '~' -> sb.Append("%7E") |> ignore
            | '=' -> sb.Append("%3D") |> ignore
            | _ -> sb.Append(c) |> ignore
        sb.ToString()

    let private unescape (s: string) : string = s.Replace("%2F", "/").Replace("%7E", "~").Replace("%3D", "=").Replace("%25", "%")

    /// One segment for a node: its name, with `~n` when the name is not enough: the n-th of several siblings that are called the same (the first stays plain), and every node with no name (`~1`, `~2`: an empty segment would read as the root).
    let private segment (data: Entrances) (before: Step list) (s: Step) : string =
        let siblings = data before
        let name = nameOf data before s
        let same = siblings |> List.filter (fun (n, _) -> n = name) |> List.map snd
        let k = (match List.tryFindIndex (fun e -> e = s) same with Some i -> i + 1 | None -> 1)
        if name = "" then "~" + string k
        elif k = 1 then escape name
        else escape name + "~" + string k

    /// The place as text, by names: `plans/rollout/timeline`; the second of two equal names is `timeline~2`, a node with no name `~1`; a range is `~axis=lo..hi`.  Ids are not written.
    /// A place that is not true is written as its nearest true place (`tryLink` says so instead).
    let link (data: Entrances) (p: Place) : string =
        let p = nearest data p
        prefixes p
        |> List.map (fun (before, s) ->
            match s with
            | Range(axis, lo, hi) -> "~" + escape axis + "=" + num lo + ".." + num hi
            | Node _ -> segment data before s)
        |> String.concat "/"

    /// The link of a place that is true, else where it is not.
    let tryLink (data: Entrances) (p: Place) : Result<string, Broken> =
        match check data p with
        | Some b -> Error b
        | None -> Ok(link data p)

    let private parseRange (segment: string) : Step option =
        let body = segment.Substring 1
        let eq = body.LastIndexOf '='
        let dots = body.IndexOf("..", eq + 1)
        if eq < 0 || dots < 0 then None
        else
            let parse (t: string) = match Double.TryParse(t, Globalization.NumberStyles.Float, Globalization.CultureInfo.InvariantCulture) with | true, v -> Some v | _ -> None
            match parse (body.Substring(eq + 1, dots - eq - 1)), parse (body.Substring(dots + 2)) with
            | Some lo, Some hi when validRange lo hi -> Some(Range(unescape (body.Substring(0, eq)), lo, hi))
            | _ -> None

    /// The place that a link names, resolved against the data: each segment is looked up by name among what can be entered there (the first of equal names).
    let ofLink (data: Entrances) (text: string) : Result<Place, Unresolved> =
        let segments = if text = "" then [] else List.ofArray (text.Split '/')
        let rec go (i: int) (acc: Step list) (rest: string list) : Result<Place, Unresolved> =
            match rest with
            | [] -> Ok { Steps = List.rev acc }
            | seg :: more ->
                let before = List.rev acc
                let nth (name: string) (k: int) = data before |> List.filter (fun (n, _) -> n = name) |> List.tryItem (k - 1) |> Option.map snd
                let step =
                    if seg.StartsWith "~" && seg.Contains "=" then parseRange seg
                    else
                        let at = seg.LastIndexOf '~'
                        match (if at < 0 then None else (match Int32.TryParse(seg.Substring(at + 1)) with | true, k when k >= 1 -> Some k | _ -> None)) with
                        | Some k -> nth (unescape (seg.Substring(0, at))) k
                        | None -> nth (unescape seg) 1
                match step with
                | Some s -> go (i + 1) (s :: acc) more
                | None -> Error { At = i; Segment = seg; Nearest = { Steps = before } }
        go 0 [] segments

/// A place with where it came from and where it can go again.  While a zoom gesture goes on, its steps replace each other in the place and make one entry of the history.
type Trail = { Now: Place; Back: Place list; Forward: Place list; Zooming: bool }

module Trail =
    /// The most places that back remembers.
    let limit = 100

    let start (place: Place) : Trail = { Now = place; Back = []; Forward = []; Zooming = false }
    let canBack (t: Trail) : bool = not (List.isEmpty t.Back)
    let canForward (t: Trail) : bool = not (List.isEmpty t.Forward)

    /// Go to a place as a new entry: the old one is pushed on back, forward is forgotten.  The same place is no entry.
    let jump (place: Place) (t: Trail) : Trail =
        if place = t.Now then { t with Zooming = false }
        else { Now = place; Back = List.truncate limit (t.Now :: t.Back); Forward = []; Zooming = false }

    let enter (step: Step) (t: Trail) : Trail = jump (Place.enter step t.Now) t
    let leave (t: Trail) : Trail = jump (Place.leave t.Now) t

    /// One tick of a zoom gesture (a wheel tick, a pinch, a drag): the trailing run of `Range` steps of a place holds **one step per axis**, so a tick replaces its axis there (a pinch that ticks x and y stays two steps) and only an axis that is not there yet
    /// is entered.  The ticks of one gesture are **one** history entry (back returns to where the gesture began); after `settle` the next gesture is a new entry again, and zooming out of an axis is the same step with a wider range, not a level deeper.
    let zoom (axis: string) (lo: float) (hi: float) (t: Trail) : Trail =
        let step = Range(axis, lo, hi)
        let steps = t.Now.Steps
        let runStart = steps |> List.rev |> List.takeWhile (function Range _ -> true | _ -> false) |> List.length |> fun run -> List.length steps - run
        let own = steps |> List.indexed |> List.tryFind (fun (i, s) -> i >= runStart && (match s with Range(a, _, _) -> a = axis | _ -> false))
        let next =
            match own with
            | Some(i, _) -> { Steps = steps |> List.mapi (fun j s -> if j = i then step else s) }
            | None -> Place.enter step t.Now
        if t.Zooming then { t with Now = next } else { jump next t with Zooming = true }

    /// The gesture is over: the next zoom is an entry of its own.
    let settle (t: Trail) : Trail = { t with Zooming = false }

    let back (t: Trail) : Trail =
        match t.Back with
        | p :: rest -> { Now = p; Back = rest; Forward = t.Now :: t.Forward; Zooming = false }
        | [] -> t

    let forward (t: Trail) : Trail =
        match t.Forward with
        | p :: rest -> { Now = p; Back = List.truncate limit (t.Now :: t.Back); Forward = rest; Zooming = false }
        | [] -> t

    /// After the data changed: the trail is true again, each place cut to where it still exists (places that became the same place are one; the current place is never dropped).
    let repair (data: Entrances) (t: Trail) : Trail =
        let fix = Place.nearest data
        let now = fix t.Now
        let dedupe (places: Place list) = places |> List.map fix |> List.fold (fun acc p -> match acc with q :: _ when q = p -> acc | _ -> p :: acc) [] |> List.rev |> List.filter (fun p -> p <> now)
        { t with Now = now; Back = dedupe t.Back; Forward = dedupe t.Forward }
