/// Word files written from elements, and revised in place: what a person or a model changed in the text goes back into the original as tracked changes, and everything else of the file stays.
namespace FSharp.Wasm.Documents

open System
open System.Collections.Generic
open System.Text
open FSharp.Wasm.Data
open FSharp.Wasm.Info
open FSharp.Wasm.Graph

/// Who changed something and when, as the reviewing pane of Word shows it; `Date` as "2026-12-29T12:00:00Z".
type Reviser = { Author: string; Date: string }

[<RequireQualifiedAccess>]
module DocxWrite =

    let private Limit = 64 * 1024 * 1024

    let private el (name: string) (attributes: (string * string) list) (children: XmlNode list) = XmlNode.Element(name, attributes, children)
    let private leaf (name: string) (value: string) = el name [ "w:val", value ] []
    let private mark (name: string) = el name [] []

    /// A `w:t` (or `w:delText`) keeps its spaces.
    let private textNode (name: string) (text: string) = el name [ "xml:space", "preserve" ] [ XmlNode.Text text ]

    /// The content of a run for a text: tabs and line ends are elements of their own.
    let private content (name: string) (text: string) : XmlNode list =
        let out = ResizeArray<XmlNode>()
        let mutable from = 0
        let flush (upTo: int) =
            if upTo > from then out.Add(textNode name (text.Substring(from, upTo - from)))
        for i in 0 .. text.Length - 1 do
            if text.[i] = '\t' || text.[i] = '\n' then
                flush i
                out.Add(mark (if text.[i] = '\t' then "w:tab" else "w:br"))
                from <- i + 1
        flush text.Length
        List.ofSeq out

    let private run (properties: XmlNode list) (children: XmlNode list) =
        el "w:r" [] ((if properties.IsEmpty then [] else [ el "w:rPr" [] properties ]) @ children)

    let private Ns = "http://schemas.openxmlformats.org/"
    let private Relationship = Ns + "officeDocument/2006/relationships/"

    let private relation (id: string) (kind: string) (target: string) (external: bool) : XmlNode =
        el "Relationship"
            ([ "Id", id; "Type", (if kind.StartsWith "http" then kind else Relationship + kind); "Target", target ] @ (if external then [ "TargetMode", "External" ] else []))
            []

    /// Runs that lead somewhere: to a place in the file by its name, or to an address the package keeps a relation for.
    let private linked (relate: string -> string) (target: string) (runs: XmlNode list) : XmlNode list =
        match target with
        | "" -> runs
        | name when name.StartsWith "#" -> [ el "w:hyperlink" [ "w:anchor", name.Substring 1 ] runs ]
        | address -> [ el "w:hyperlink" [ "r:id", relate address ] runs ]

    /// The looks of text: what an element says, and the marks a run has for it.
    let private Looks : ((Element -> bool) * XmlNode list) list =
        [ Element.flag "code", [ el "w:rFonts" [ "w:ascii", "Courier New"; "w:hAnsi", "Courier New" ] [] ]
          Element.flag "bold", [ mark "w:b" ]
          Element.flag "italic", [ mark "w:i" ]
          Element.flag "strike", [ mark "w:strike" ]
          (fun e -> Element.str "link" e <> ""), [ leaf "w:color" "0563C1"; leaf "w:u" "single" ] ]

    /// The order the schema wants the properties of a run in.
    let private RunOrder =
        [| "rStyle"; "rFonts"; "b"; "bCs"; "i"; "iCs"; "caps"; "smallCaps"; "strike"; "dstrike"; "outline"; "shadow"; "emboss"; "imprint"; "noProof"; "snapToGrid"; "vanish"; "webHidden"; "color"
           "spacing"; "w"; "kern"; "position"; "sz"; "szCs"; "highlight"; "u"; "effect"; "bdr"; "shd"; "fitText"; "vertAlign"; "rtl"; "cs"; "em"; "lang"; "eastAsianLayout"; "specVanish"; "oMath" |]
        |> Array.map ((+) "w:")

    let private sorted (properties: XmlNode list) =
        properties |> List.sortBy (fun p -> match Array.IndexOf(RunOrder, Xml.name p) with -1 -> RunOrder.Length | at -> at)

    let private without (marks: XmlNode list) (properties: XmlNode list) =
        properties |> List.filter (fun p -> marks |> List.forall (fun m -> Xml.name m <> Xml.name p))

    /// Whether the properties of a run show a look: each of its marks is there and not switched off.
    let private shows (marks: XmlNode list) (properties: XmlNode list) =
        marks
        |> List.forall (fun m ->
            properties
            |> List.exists (fun p ->
                Xml.name p = Xml.name m && (match Xml.attribute "w:val" p with Some("0" | "false" | "none") -> false | _ -> true)))

    /// `properties` with the marks of what `piece` is added.
    let private dress (properties: XmlNode list) (piece: Element) : XmlNode list =
        Looks |> List.fold (fun now (has, marks) -> if has piece then without marks now @ marks else now) properties |> sorted

    /// The properties of the run that new text takes the place of, or follows: what the text is, is set, what it is not, is unset, everything else stays.
    let private relook (properties: XmlNode list) (piece: Element) : XmlNode list =
        Looks
        |> List.fold (fun now (has, marks) ->
            let wanted = has piece
            if wanted = shows marks now then now
            elif wanted then without marks now @ marks
            else without marks now) properties
        |> sorted

    // ── The paragraphs of a document of elements ────────────────────────────────

    /// One paragraph of paper, wherever it stands in the tree: its runs, and what it is.
    type private Paragraph =
        { Leaves: Element list
          Role: Element
          /// How deep in lists, and whether that list counts; none outside a list.
          Item: (int * bool) voption }
        /// The elements of the paragraph, each with the text it shows.
        member this.Shown : (string * Element) list =
            [ for e in this.Leaves ->
                (if e.Kind = Kind.Break then (if Element.flag "hard" e then "\n" else " ")
                 elif e.Kind = Kind.Image then ""
                 else Element.plainText e),
                e ]
        member this.Text = this.Shown |> List.map fst |> String.concat ""
        /// What lies from `from` up to `upTo` of the text, cut where one element ends and the next begins.
        member this.Pieces(from: int, upTo: int) : (string * Element) list =
            let mutable at = 0
            [ for text, e in this.Shown do
                  let a, b = max from at, min upTo (at + text.Length)
                  if a < b then yield text.Substring(a - at, b - a), e
                  at <- at + text.Length ]

    let private lineElements (text: string) (role: Element) =
        [ for line in text.Split('\n') -> { Leaves = [ Element.text line ]; Role = role; Item = ValueNone } ]

    /// The paragraphs of a document in reading order, as Word has them: items and cells are paragraphs, a line of code is one.
    let rec private paragraphs (item: (int * bool) voption) (node: Element) : Paragraph list =
        match node.Kind with
        | Kind.Heading
        | Kind.Paragraph -> [ { Leaves = node.Kids; Role = node; Item = item } ]
        | Kind.Cell -> [ { Leaves = node.Kids; Role = node; Item = ValueNone } ]
        | Kind.Code -> lineElements (Element.plainText node) node
        | Kind.FrontMatter -> []
        | Kind.List ->
            let depth = match item with ValueSome(d, _) -> d + 1 | ValueNone -> 0
            let numbered = Element.prop "start" node <> Nil
            node.Kids |> List.collect (fun i -> List.collect (paragraphs (ValueSome(depth, numbered))) i.Kids)
        | _ -> List.collect (paragraphs item) node.Kids

    // ── Revising ────────────────────────────────────────────────────────────────

    /// Words and what is between them, one token each, so that a change is told word by word.
    let private tokens (text: string) : string[] =
        let out = ResizeArray<string>()
        let mutable from = 0
        let kind (c: char) = if Char.IsLetterOrDigit c then 0 elif c = ' ' then 1 else 2
        for i in 1 .. text.Length do
            // a mark stands alone, so that "it." and "it!" differ in their mark only
            if i = text.Length || kind text.[i] <> kind text.[from] || kind text.[from] = 2 then
                out.Add(text.Substring(from, i - from))
                from <- i
        out.ToArray()

    /// The pairs of equal entries of two sequences, as many as can be in order (the longest common subsequence).
    let private common (equal: int -> int -> bool) (n: int) (m: int) : (int * int) list =
        // what both begin and end with is common, so that the table is only as large as what differs
        let mutable head = 0
        while head < n && head < m && equal head head do head <- head + 1
        let mutable tail = 0
        while tail < n - head && tail < m - head && equal (n - 1 - tail) (m - 1 - tail) do tail <- tail + 1
        let a, b = n - head - tail, m - head - tail
        let middle =
            if a = 0 || b = 0 || int64 a * int64 b > 4_000_000L then []
            else
                let table : int[] = Array.zeroCreate ((a + 1) * (b + 1))
                let at (i: int) (j: int) = i * (b + 1) + j
                for i in a - 1 .. -1 .. 0 do
                    for j in b - 1 .. -1 .. 0 do
                        table.[at i j] <-
                            if equal (head + i) (head + j) then table.[at (i + 1) (j + 1)] + 1
                            else max table.[at (i + 1) j] table.[at i (j + 1)]
                let rec walk (i: int) (j: int) (found: (int * int) list) =
                    if i >= a || j >= b then List.rev found
                    elif equal (head + i) (head + j) then walk (i + 1) (j + 1) ((head + i, head + j) :: found)
                    elif table.[at (i + 1) j] >= table.[at i (j + 1)] then walk (i + 1) j found
                    else walk i (j + 1) found
                walk 0 0 []
        [ for i in 0 .. head - 1 -> i, i ] @ middle @ [ for i in tail - 1 .. -1 .. 0 -> n - 1 - i, m - 1 - i ]

    /// A change of a text: from `At` on, `Removed` units go, and `Length` units of the new text from `From` on come.
    [<Struct>]
    type private Change = { At: int; Removed: int; From: int; Length: int }

    let private changes (before: string) (after: string) : Change list =
        let a = tokens before
        let b = tokens after
        let starts = Array.scan (fun at (t: string) -> at + t.Length) 0 a
        let came = Array.scan (fun at (t: string) -> at + t.Length) 0 b
        let found = ResizeArray<Change>()
        let mutable i = 0
        let mutable j = 0
        for x, y in common (fun x y -> a.[x] = b.[y]) a.Length b.Length @ [ a.Length, b.Length ] do
            if x > i || y > j then
                let next = { At = starts.[i]; Removed = starts.[x] - starts.[i]; From = came.[j]; Length = came.[y] - came.[j] }
                // two changes with only a space between them read as one
                match (if found.Count = 0 then ValueNone else ValueSome found.[found.Count - 1]) with
                | ValueSome last when String.IsNullOrWhiteSpace(before.Substring(last.At + last.Removed, next.At - last.At - last.Removed)) ->
                    found.[found.Count - 1] <- { last with Removed = next.At + next.Removed - last.At; Length = next.From + next.Length - last.From }
                | _ -> found.Add next
            i <- x + 1
            j <- y + 1
        List.ofSeq found

    /// What a child of a run stands for in the text of its paragraph.
    let private unit (node: XmlNode) : string =
        match Xml.name node with
        | "w:t" -> Xml.text node
        | "w:tab" -> "\t"
        | "w:br"
        | "w:cr" -> "\n"
        | "w:noBreakHyphen" -> "-"
        | _ -> ""

    /// The elements of a paragraph that hold runs of its text; what was deleted before is not part of it.
    let private holds (name: string) = name = "w:hyperlink" || name = "w:ins" || name = "w:smartTag" || name = "w:sdt" || name = "w:sdtContent" || name = "w:fldSimple"

    let rec private textOf (node: XmlNode) : string =
        match node with
        | XmlNode.Element("w:r", _, children) -> children |> List.map unit |> String.concat ""
        | XmlNode.Element(name, _, children) when name = "w:p" || holds name -> children |> List.map textOf |> String.concat ""
        | _ -> ""

    /// The tracked changes of one file: every mark has a number of its own.
    type private Track(by: Reviser) =
        let mutable next = 9000
        member _.Mark(name: string, children: XmlNode list) : XmlNode =
            next <- next + 1
            el name [ "w:id", string next; "w:author", by.Author; "w:date", by.Date ] children

        member this.Inserted(properties: XmlNode list, text: string) = this.Mark("w:ins", [ run properties (content "w:t" text) ])

    /// The new text of a change as tracked runs, one for each element it comes from: the look of the run it follows, changed by what tells it apart from the text beside it.  `wrappable`: it
    /// stands in the paragraph itself, where a new link may be put around it.
    let private fresh (track: Track) (relate: string -> string) (wanted: Paragraph) (change: Change) (look: XmlNode list) (wrappable: bool) : XmlNode list =
        let upTo = change.From + change.Length
        let beside =
            (if change.From > 0 then wanted.Pieces(change.From - 1, change.From) else wanted.Pieces(upTo, upTo + 1))
            |> List.tryHead
            |> function
                | Some(_, e) -> ValueSome e
                | None -> ValueNone
        let link (e: Element) = Element.str "link" e
        wanted.Pieces(change.From, upTo)
        |> List.collect (fun (text, piece) ->
            let runs = [ track.Inserted(relook look piece, text) ]
            if wrappable && link piece <> (match beside with ValueSome e -> link e | ValueNone -> "") then linked relate (link piece) runs else runs)

    /// The runs of a paragraph with its changes tracked: each run is cut where a change begins or ends, and keeps its look.
    let private revisedRuns (track: Track) (added: Change -> XmlNode list -> bool -> XmlNode list) (edits: Change list) (paragraph: XmlNode) : XmlNode =
        let queue = Queue<Change>()
        for edit in edits do queue.Enqueue edit
        let mutable at = 0
        // the look of the last run that was passed, which new text takes where it follows
        let mutable look : XmlNode list = []
        let rec walk (wrappable: bool) (node: XmlNode) : XmlNode list =
            match node with
            | XmlNode.Element("w:r", attributes, children) ->
                let properties = match Xml.child "w:rPr" node with Some p -> Xml.children p | None -> []
                let out = ResizeArray<XmlNode>()
                // what the run holds that is kept, and what is deleted, gathered until the other kind begins
                let kept = ResizeArray<XmlNode>()
                let gone = ResizeArray<XmlNode>()
                let flushKept () =
                    if kept.Count > 0 then
                        out.Add(el "w:r" attributes ((if properties.IsEmpty then [] else [ el "w:rPr" [] properties ]) @ List.ofSeq kept))
                        kept.Clear()
                let flushGone () =
                    if gone.Count > 0 then
                        out.Add(track.Mark("w:del", [ run properties (List.ofSeq gone) ]))
                        gone.Clear()
                let start = at
                // what replaces takes the look of what it replaces; what is put in between two runs, that of the one it follows
                let insert (change: Change) =
                    if change.Length > 0 then
                        flushKept ()
                        flushGone ()
                        out.AddRange(added change (if change.Removed = 0 && change.At = start && start > 0 then look else properties) wrappable)
                for child in children do
                    let text = unit child
                    if Xml.name child = "w:rPr" then ()
                    elif text = "" then
                        flushGone ()
                        kept.Add child
                    else
                        let mutable from = 0
                        while from < text.Length do
                            let here = at + from
                            match (if queue.Count = 0 then ValueNone else ValueSome(queue.Peek())) with
                            | ValueSome c when here >= c.At && here < c.At + c.Removed ->
                                let upTo = min text.Length (c.At + c.Removed - at)
                                flushKept ()
                                if Xml.name child = "w:t" then gone.Add(textNode "w:delText" (text.Substring(from, upTo - from))) else gone.Add child
                                from <- upTo
                                // the replacement follows what it replaces
                                if at + upTo = c.At + c.Removed then
                                    queue.Dequeue() |> ignore
                                    insert c
                            | ValueSome c when c.Removed = 0 && here = c.At ->
                                queue.Dequeue() |> ignore
                                insert c
                            | next ->
                                let upTo = match next with ValueSome c when c.At < at + text.Length -> c.At - at | _ -> text.Length
                                flushGone ()
                                if Xml.name child = "w:t" then kept.Add(textNode "w:t" (text.Substring(from, upTo - from))) else kept.Add child
                                from <- upTo
                        at <- at + text.Length
                flushKept ()
                flushGone ()
                if at > start then look <- properties
                List.ofSeq out
            | XmlNode.Element(name, attributes, children) when holds name ->
                let wrappable = wrappable && (name = "w:smartTag" || name = "w:sdt" || name = "w:sdtContent")
                [ el name attributes (List.collect (walk wrappable) children) ]
            | other -> [ other ]
        match paragraph with
        | XmlNode.Element(name, attributes, children) ->
            let made = List.collect (walk true) children
            // what is added at the end of the paragraph
            el name attributes (made @ [ for c in queue do yield! added c look true ])
        | text -> text

    let private propertiesOf (paragraph: XmlNode) : XmlNode list =
        match Xml.child "w:pPr" paragraph with
        | Some p -> Xml.children p
        | None -> []

    /// What a paragraph is laid out as: its properties without the look of its end, its section and what they were before.
    let private layout (paragraph: XmlNode) : XmlNode list =
        propertiesOf paragraph |> List.filter (fun p -> let n = Xml.name p in n <> "w:rPr" && n <> "w:sectPr" && n <> "w:pPrChange")

    /// The paragraph with other properties, given in the order of the schema: layout, look of the end, section, what they were before.
    let private dressed (layout: XmlNode list) (ending: XmlNode list) (previous: XmlNode list) (paragraph: XmlNode) : XmlNode =
        match paragraph with
        | XmlNode.Element(name, attributes, children) ->
            let section = propertiesOf paragraph |> List.filter (fun p -> Xml.name p = "w:sectPr")
            let look = if ending.IsEmpty then [] else [ el "w:rPr" [] ending ]
            el name attributes (el "w:pPr" [] (layout @ look @ section @ previous) :: (children |> List.filter (fun n -> Xml.name n <> "w:pPr")))
        | text -> text

    let private endingOf (paragraph: XmlNode) = propertiesOf paragraph |> List.filter (fun p -> Xml.name p = "w:rPr") |> List.collect Xml.children

    /// The paragraph with its end tracked: a paragraph that is gone, or new, is so with its line end.
    let private marked (track: Track) (name: string) (paragraph: XmlNode) : XmlNode =
        dressed (layout paragraph) (track.Mark(name, []) :: endingOf paragraph) [] paragraph

    type private Fate =
        | Stays
        | Goes
        | Comes

    /// Marks the ends of the paragraphs that go or come among the blocks of a body or a cell.  Where nothing can merge into the last of them (a table follows, or nothing), the end of the paragraph
    /// before is marked in its place, as Word and LibreOffice write it, and the surviving end takes the layout of the side that stays.
    let private seal (track: Track) (blocks: (XmlNode * Fate) list) : XmlNode list =
        let nodes, fates = blocks |> Array.ofList |> Array.unzip
        let out = Array.copy nodes
        /// The paragraph or table next to `from` in the direction of `step`.
        let neighbour (from: int) (step: int) =
            let mutable i = from + step
            while i >= 0 && i < nodes.Length && Xml.name nodes.[i] <> "w:p" && Xml.name nodes.[i] <> "w:tbl" do i <- i + step
            if i >= 0 && i < nodes.Length then ValueSome i else ValueNone
        let mutable i = 0
        while i < nodes.Length do
            let fate = fates.[i]
            let mutable last = i
            while fate <> Stays && last + 1 < nodes.Length && fates.[last + 1] = fate do last <- last + 1
            if fate <> Stays then
                let name = if fate = Comes then "w:ins" else "w:del"
                let stranded = match neighbour last 1 with ValueNone -> true | ValueSome after -> Xml.name nodes.[after] = "w:tbl"
                match neighbour i -1 with
                | ValueSome b when stranded && fates.[b] = Stays && Xml.name nodes.[b] = "w:p" ->
                    out.[b] <- marked track name nodes.[b]
                    for k in i .. last - 1 do out.[k] <- marked track name nodes.[k]
                    let mine, theirs = layout nodes.[last], layout nodes.[b]
                    let now, was = if fate = Comes then mine, theirs else theirs, mine
                    if now <> was then out.[last] <- dressed now (endingOf nodes.[last]) [ track.Mark("w:pPrChange", [ el "w:pPr" [] was ]) ] nodes.[last]
                | _ ->
                    for k in i .. last do out.[k] <- marked track name nodes.[k]
            i <- last + 1
        List.ofArray out

    /// How alike two paragraphs are: the share of the words of both that they have in common.
    let private alike (a: string) (b: string) : float =
        let words (s: string) = tokens s |> Array.filter (fun t -> Char.IsLetterOrDigit t.[0])
        let x, y = words a, words b
        if x.Length = 0 || y.Length = 0 then 0.0
        else float (common (fun i j -> x.[i] = y.[j]) x.Length y.Length).Length * 2.0 / float (x.Length + y.Length)

    /// What becomes of the paragraphs of the file: each is kept, changed or deleted, and new ones are put in after the one they follow (-1: at the beginning).
    type private Plan =
        { Changed: Dictionary<int, Paragraph * Change list>
          Deleted: HashSet<int>
          After: Dictionary<int, ResizeArray<Paragraph>> }

    let private normal (text: string) = text.Trim()

    let private plan (before: string[]) (after: Paragraph[]) : Plan =
        let made = { Changed = Dictionary(); Deleted = HashSet(); After = Dictionary() }
        // empty paragraphs of the file are room between others: they are left as they are
        let written = [| for i in 0 .. before.Length - 1 do if normal before.[i] <> "" then yield i |]
        let texts = after |> Array.map (fun p -> p.Text)
        let wanted = [| for i in 0 .. after.Length - 1 do if normal texts.[i] <> "" then yield i |]
        let add (at: int) (p: Paragraph) =
            match made.After.TryGetValue at with
            | true, list -> list.Add p
            | _ -> made.After.[at] <- ResizeArray [ p ]
        let mutable i = 0
        let mutable j = 0
        let equal x y = normal before.[written.[x]] = normal texts.[wanted.[y]]
        for x, y in common equal written.Length wanted.Length @ [ written.Length, wanted.Length ] do
            // between two that stayed: pair what is alike in order, the rest went or came
            let mutable o = i
            // as many on both sides: each took the place of the one across (a figure in a cell shares no word with the one it replaces)
            let oneForOne = x - i = y - j
            for n in j .. y - 1 do
                let text = texts.[wanted.[n]]
                let mutable partner = -1
                let mutable k = o
                while partner < 0 && k < x do
                    if oneForOne || alike before.[written.[k]] text >= 0.3 then partner <- k
                    k <- k + 1
                if partner >= 0 then
                    for gone in o .. partner - 1 do made.Deleted.Add written.[gone] |> ignore
                    made.Changed.[written.[partner]] <- (after.[wanted.[n]], changes before.[written.[partner]] text)
                    o <- partner + 1
                else add (if o > 0 then written.[o - 1] else -1) after.[wanted.[n]]
            for gone in o .. x - 1 do made.Deleted.Add written.[gone] |> ignore
            i <- x + 1
            j <- y + 1
        made

    /// A paragraph that is new in a file: its style from what it is, or that of its neighbour.
    let private inserted (track: Track) (relate: string -> string) (styles: Set<string>) (neighbour: XmlNode list) (p: Paragraph) : XmlNode =
        let styled =
            match p.Role.Kind with
            | Kind.Heading -> ValueSome("Heading" + string (Element.int "level" 1 p.Role))
            | Kind.Code -> ValueSome "Code"
            | _ -> ValueNone
        let properties =
            match styled with
            | ValueSome style -> if styles.Contains style then [ leaf "w:pStyle" style ] else []
            | ValueNone ->
                // not a second heading: a text after a heading is plain
                neighbour |> List.filter (fun n -> not (Xml.name n = "w:pStyle" && (defaultArg (Xml.attribute "w:val" n) "").StartsWith "Heading") && Xml.name n <> "w:rPr" && Xml.name n <> "w:sectPr")
        let runs =
            p.Shown
            |> List.collect (fun (text, piece) ->
                if text = "" then [] else linked relate (Element.str "link" piece) [ track.Inserted(dress [] piece, text) ])
        el "w:p" [] (el "w:pPr" [] properties :: runs)

    /// Walk the body: paragraphs in the order of the file, those of tables and content controls among them.  What is new stands in the body itself, after the whole of a table it follows.
    let private rewrite (track: Track) (relate: string -> string) (styles: Set<string>) (made: Plan) (body: XmlNode) : XmlNode =
        let mutable index = 0
        let looks = Dictionary<int, XmlNode list>()
        let waiting (at: int) =
            match made.After.TryGetValue at with
            | true, list ->
                let neighbour = match looks.TryGetValue at with | true, l -> l | _ -> []
                [ for p in list -> inserted track relate styles neighbour p, Comes ]
            | _ -> []
        let rec walk (node: XmlNode) : XmlNode * Fate =
            match node with
            | XmlNode.Element("w:p", _, _) ->
                let here = index
                index <- index + 1
                looks.[here] <- propertiesOf node
                match made.Changed.TryGetValue here with
                | true, (wanted, edits) -> revisedRuns track (fresh track relate wanted) edits node, Stays
                | _ when made.Deleted.Contains here ->
                    revisedRuns track (fun _ _ _ -> []) [ { At = 0; Removed = (textOf node).Length; From = 0; Length = 0 } ] node, Goes
                | _ -> node, Stays
            | XmlNode.Element(name, attributes, children) -> el name attributes (seal track (List.map walk children)), Stays
            | text -> text, Stays
        match body with
        | XmlNode.Element(name, attributes, children) ->
            // the section of the last pages stays at the end
            let section, rest = children |> List.partition (fun n -> Xml.name n = "w:sectPr")
            let first = waiting -1
            let walked =
                rest
                |> List.collect (fun child ->
                    let from = index
                    let now = walk child
                    now :: List.collect waiting [ from .. index - 1 ])
            el name attributes (seal track (first @ walked) @ section)
        | text -> text

    let private unpack (file: byte[]) : Result<(string * byte[]) list, string> =
        Zip.entries file
        |> Result.bind (fun entries ->
            entries
            |> Results.traverse (fun entry -> Zip.read Limit file entry |> Result.map (fun bytes -> entry.Name, bytes)))

    let private xmlOf (parts: (string * byte[]) list) (name: string) : Result<XmlNode, string> =
        match parts |> List.tryFind (fun (n, _) -> n = name) with
        | Some(_, bytes) -> Xml.parse (Encoding.UTF8.GetString bytes)
        | None -> Error("the file has no " + name)

    let private RelationsPart = "word/_rels/document.xml.rels"

    /// The relations of the main part, to which a revision adds the addresses of its new links.
    type private Relations(existing: XmlNode list) =
        let added = ResizeArray<XmlNode>()
        let used = HashSet<string>(existing |> List.choose (Xml.attribute "Id"))
        member _.Added = List.ofSeq added
        member _.Link(address: string) : string =
            let same (r: XmlNode) = Xml.attribute "Target" r = Some address && Xml.attribute "Type" r = Some(Relationship + "hyperlink")
            match Seq.append existing added |> Seq.tryFind same |> Option.bind (Xml.attribute "Id") with
            | Some id -> id
            | None ->
                let mutable n = 1
                while used.Contains("rId" + string n) do n <- n + 1
                let id = "rId" + string n
                used.Add id |> ignore
                added.Add(relation id "hyperlink" address true)
                id

    let private paragraphNodes (body: XmlNode) =
        let rec walk (node: XmlNode) =
            match Xml.name node with
            | "w:p" -> [ node ]
            | _ -> List.collect walk (Xml.children node)
        walk body

    /// The file with its text brought to that of `revised` as tracked changes, told word by word.  A text that reads as before gives the file back as it was.
    let revise (by: Reviser) (original: byte[]) (revised: Element) : Result<byte[], string> =
        unpack original
        |> Result.bind (fun parts ->
            xmlOf parts "word/document.xml"
            |> Result.bind (fun document ->
                match Xml.child "w:body" document with
                | None -> Error "the document has no body"
                | Some body ->
                    let before = paragraphNodes body |> List.map textOf |> Array.ofList
                    let made = plan before (Array.ofList (paragraphs ValueNone revised))
                    if made.Changed.Values |> Seq.forall (snd >> List.isEmpty) && made.Deleted.Count = 0 && made.After.Count = 0 then Ok original
                    else
                        let styles =
                            match xmlOf parts "word/styles.xml" with
                            | Ok root -> Xml.descendants "w:style" root |> List.choose (Xml.attribute "w:styleId") |> Set.ofList
                            | Error _ -> Set.empty
                        let relations =
                            match xmlOf parts RelationsPart with
                            | Ok root -> root
                            | Error _ -> el "Relationships" [ "xmlns", Ns + "package/2006/relationships" ] []
                        let links = Relations(Xml.children relations)
                        let written = rewrite (Track by) links.Link styles made body
                        let document =
                            match document with
                            | XmlNode.Element(name, attributes, children) ->
                                // a link names its relation in the namespace of relations, which a plain file may not declare
                                let declared =
                                    if links.Added.IsEmpty || attributes |> List.exists (fun (n, _) -> n = "xmlns:r") then attributes
                                    else attributes @ [ "xmlns:r", Ns + "officeDocument/2006/relationships" ]
                                el name declared [ for c in children -> if Xml.name c = "w:body" then written else c ]
                            | text -> text
                        let changed =
                            [ "word/document.xml", document
                              match relations with
                              | XmlNode.Element(name, attributes, children) when not links.Added.IsEmpty -> RelationsPart, el name attributes (children @ links.Added)
                              | _ -> () ]
                            |> List.map (fun (name, root) -> name, Encoding.UTF8.GetBytes(Xml.write root))
                        let bytesOf = Map.ofList changed
                        (parts |> List.map (fun (name, bytes) -> name, (match bytesOf.TryFind name with Some now -> now | None -> bytes)))
                        @ (changed |> List.filter (fun (name, _) -> parts |> List.forall (fun (n, _) -> n <> name)))
                        |> Zip.write
                        |> Ok))

    // ── Writing ─────────────────────────────────────────────────────────────────

    let private Word' = "application/vnd.openxmlformats-officedocument.wordprocessingml."

    let private namespaces =
        [ "xmlns:w", Ns + "wordprocessingml/2006/main"
          "xmlns:r", Ns + "officeDocument/2006/relationships"
          "xmlns:wp", Ns + "drawingml/2006/wordprocessingDrawing"
          "xmlns:a", Ns + "drawingml/2006/main"
          "xmlns:pic", Ns + "drawingml/2006/picture" ]

    let private half (points: float) = string (int (points * 2.0))

    let private hex (color: int) =
        String [| for shift in [ 20; 16; 12; 8; 4; 0 ] -> "0123456789ABCDEF".[(color >>> shift) &&& 15] |]

    let private styles =
        let style (id: string) (name: string) (paragraph: XmlNode list) (text: XmlNode list) =
            el "w:style" [ "w:type", "paragraph"; "w:styleId", id ]
                ([ leaf "w:name" name ] @ (if id = "Normal" then [] else [ leaf "w:basedOn" "Normal"; leaf "w:next" "Normal" ])
                 @ [ mark "w:qFormat"; el "w:pPr" [] paragraph; el "w:rPr" [] text ])
        let spacing (before: int) (after: int) = el "w:spacing" [ "w:before", string before; "w:after", string after ] []
        let fonts (name: string) = el "w:rFonts" [ "w:ascii", name; "w:hAnsi", name; "w:cs", name ] []
        let heading (level: int) (points: float) =
            style ("Heading" + string level) ("heading " + string level) [ mark "w:keepNext"; spacing 240 120; leaf "w:outlineLvl" (string (level - 1)) ]
                [ mark "w:b"; leaf "w:sz" (half points) ]
        el "w:styles" namespaces
            [ style "Normal" "Normal" [ spacing 0 120 ] [ fonts "Calibri"; leaf "w:sz" (half 11.0) ]
              heading 1 18.0
              heading 2 15.0
              heading 3 13.0
              heading 4 12.0
              heading 5 11.0
              heading 6 11.0
              style "Quote" "Quote" [ el "w:ind" [ "w:left", "567" ] [] ] [ leaf "w:color" "666666" ]
              style "Code" "Code" [ spacing 0 0; el "w:shd" [ "w:val", "clear"; "w:fill", "F2F2F4" ] [] ] [ fonts "Courier New"; leaf "w:sz" (half 9.5) ] ]

    let private numbering (lists: int list) =
        let level (bullet: bool) (i: int) =
            el "w:lvl" [ "w:ilvl", string i ]
                [ leaf "w:start" "1"
                  leaf "w:numFmt" (if bullet then "bullet" else "decimal")
                  leaf "w:lvlText" (if bullet then "•" else "%" + string (i + 1) + ".")
                  el "w:pPr" [] [ el "w:ind" [ "w:left", string (720 * (i + 1)); "w:hanging", "360" ] [] ] ]
        let abstracted (id: int) = el "w:abstractNum" [ "w:abstractNumId", string id ] [ for i in 0 .. 8 -> level (id = 0) i ]
        // every numbered list counts from its own start
        let counted (i: int) (start: int) =
            el "w:num" [ "w:numId", string (i + 2) ]
                [ leaf "w:abstractNumId" "1"; el "w:lvlOverride" [ "w:ilvl", "0" ] [ leaf "w:startOverride" (string start) ] ]
        el "w:numbering" namespaces
            ([ abstracted 0; abstracted 1; el "w:num" [ "w:numId", "1" ] [ leaf "w:abstractNumId" "0" ] ] @ List.mapi counted lists)

    /// What a document brings into the package beside its text: the addresses it links to and the pictures it shows.
    type private Parts(pictures: string -> byte[] voption) =
        let relations = ResizeArray<string * string * string * bool>()
        let media = ResizeArray<string * byte[]>()
        let lists = ResizeArray<int>()
        let mutable drawings = 0
        let mutable bookmarks = 0

        member _.Bookmark() : int =
            bookmarks <- bookmarks + 1
            bookmarks

        member _.Relate(kind: string, target: string, external: bool) : string =
            match relations |> Seq.tryFind (fun (_, k, t, _) -> k = kind && t = target) with
            | Some(id, _, _, _) -> id
            | None ->
                let id = "rId" + string (relations.Count + 3)
                relations.Add((id, kind, target, external))
                id

        /// The number of a list of its own that counts from `start`.
        member _.Counted(start: int) : int =
            lists.Add start
            lists.Count + 1

        /// A picture as a drawing in a line; none when its bytes are not there.
        member this.Drawing(src: string, alt: string) : XmlNode voption =
            match pictures src with
            | ValueNone -> ValueNone
            | ValueSome bytes ->
                match PdfImage.read bytes with
                | ValueNone -> ValueNone
                | ValueSome image ->
                    drawings <- drawings + 1
                    let name = "image" + string drawings + (if bytes.[0] = 0xFFuy then ".jpeg" else ".png")
                    media.Add(("word/media/" + name, bytes))
                    let id = this.Relate("image", "media/" + name, false)
                    // a pixel is 9525 units of a drawing; a picture is no wider than the text of the page
                    let wide = min 5731200.0 (float image.Width * 9525.0)
                    let size = [ "cx", string (int64 wide); "cy", string (int64 (wide * float image.Height / float image.Width)) ]
                    let number = string drawings
                    ValueSome(
                        el "w:drawing" []
                            [ el "wp:inline" []
                                [ el "wp:extent" size []
                                  el "wp:docPr" [ "id", number; "name", name; "descr", alt ] []
                                  el "a:graphic" []
                                    [ el "a:graphicData" [ "uri", Ns + "drawingml/2006/picture" ]
                                        [ el "pic:pic" []
                                            [ el "pic:nvPicPr" [] [ el "pic:cNvPr" [ "id", number; "name", name ] []; el "pic:cNvPicPr" [] [] ]
                                              el "pic:blipFill" [] [ el "a:blip" [ "r:embed", id ] []; el "a:stretch" [] [ el "a:fillRect" [] [] ] ]
                                              el "pic:spPr" []
                                                [ el "a:xfrm" [] [ el "a:off" [ "x", "0"; "y", "0" ] []; el "a:ext" size [] ]
                                                  el "a:prstGeom" [ "prst", "rect" ] [ el "a:avLst" [] [] ] ] ] ] ] ] ])

        member _.Lists = List.ofSeq lists
        member _.Media = List.ofSeq media
        member _.Relations = List.ofSeq relations

    let private runsOf (parts: Parts) (bold: bool) (kids: Element list) : XmlNode list =
        kids
        |> List.collect (fun e ->
            let properties = dress (if bold then [ mark "w:b" ] else []) e
            let made =
                match e.Kind with
                | Kind.Break -> [ run properties [ (if Element.flag "hard" e then mark "w:br" else textNode "w:t" " ") ] ]
                | Kind.Image ->
                    match parts.Drawing(Element.str "src" e, Element.plainText e) with
                    | ValueSome drawing -> [ run [] [ drawing ] ]
                    | ValueNone -> [ run properties (content "w:t" (Element.plainText e)) ]
                | _ -> [ run properties (content "w:t" (Element.plainText e)) ]
            linked (fun address -> parts.Relate("hyperlink", address, true)) (Element.str "link" e) made)

    let private paragraph (properties: XmlNode list) (runs: XmlNode list) =
        el "w:p" [] ((if properties.IsEmpty then [] else [ el "w:pPr" [] properties ]) @ runs)

    let private aligned (e: Element) =
        match Element.str "align" e with
        | "end" -> [ leaf "w:jc" "right" ]
        | "middle" -> [ leaf "w:jc" "center" ]
        | _ -> []

    let private border (side: string) = el ("w:" + side) [ "w:val", "single"; "w:sz", "4"; "w:color", "BBBBBB" ] []

    let private lined (side: string) = el "w:pBdr" [] [ border side ]

    /// The elements of a block as the blocks of a body.  `quoted` styles what a quote holds.
    let rec private blocks (parts: Parts) (names: Map<string, string>) (quoted: bool) (node: Element) : XmlNode list =
        let own = if quoted then [ leaf "w:pStyle" "Quote" ] else []
        let breaks = if Element.flag "newPage" node then [ mark "w:pageBreakBefore" ] else []
        match node.Kind with
        | Kind.Heading ->
            let level = max 1 (min 6 (Element.int "level" 1 node))
            let title = Element.plainText node
            let runs = runsOf parts false node.Kids
            // a bookmark under the name a link calls it by
            let runs =
                match Map.tryFind title names with
                | Some name ->
                    let id = string (parts.Bookmark())
                    el "w:bookmarkStart" [ "w:id", id; "w:name", name ] [] :: runs @ [ el "w:bookmarkEnd" [ "w:id", id ] [] ]
                | None -> runs
            [ paragraph ([ leaf "w:pStyle" ("Heading" + string level) ] @ breaks @ aligned node) runs ]
        | Kind.Paragraph -> [ paragraph (own @ breaks @ aligned node) (runsOf parts false node.Kids) ]
        | Kind.Code -> [ for line in (Element.plainText node).Split('\n') -> paragraph [ leaf "w:pStyle" "Code" ] [ run [] (content "w:t" line) ] ]
        | Kind.FrontMatter -> []
        | Kind.Quote -> List.collect (blocks parts names true) node.Kids
        | Kind.List when Element.str "set" node = "fields" ->
            [ for item in node.Kids do
                  let text = Element.plainText item
                  let at = text.IndexOf ": "
                  yield
                      paragraph [ el "w:tabs" [] [ el "w:tab" [ "w:val", "left"; "w:pos", "2268" ] [] ]; el "w:spacing" [ "w:after", "40" ] [] ]
                          (if at < 0 then [ run [] (content "w:t" text) ]
                           else [ run [ mark "w:b" ] (content "w:t" (text.Substring(0, at))); run [] (content "w:t" ("\t" + text.Substring(at + 2))) ]) ]
        | Kind.List -> list parts names 0 node
        | Kind.Table -> [ table parts node; paragraph [] [] ]
        // columns are the cells of one row, a box with an outline is a table of one cell; what follows a table is a paragraph
        | Kind.Columns when not node.Kids.IsEmpty ->
            let shares = [ for kid in node.Kids -> match Element.prop "width" kid with Num n when n > 0.0 -> n | _ -> 1.0 ]
            [ grid shares [] [ for kid in node.Kids -> [], blocks parts names quoted kid ]; paragraph [] [] ]
        | Kind.Box when Element.str "shape" node <> "none" ->
            let color (name: string) = match Element.color name node with ValueSome c -> ValueSome(hex c) | ValueNone -> ValueNone
            let fill = color "fill"
            let stroke = match color "stroke" with ValueSome c -> ValueSome c | ValueNone -> (if fill.IsSome then ValueNone else ValueSome "BBBBBB")
            let sides =
                match stroke with
                | ValueSome c -> [ for side in [ "top"; "left"; "bottom"; "right" ] -> el ("w:" + side) [ "w:val", "single"; "w:sz", "8"; "w:color", c ] [] ]
                | ValueNone -> []
            let shade = match fill with ValueSome c -> [ el "w:shd" [ "w:val", "clear"; "w:fill", c ] [] ] | ValueNone -> []
            [ grid [ 1.0 ] sides [ shade, List.collect (blocks parts names quoted) node.Kids ]; paragraph [] [] ]
        | Kind.Diagram -> List.collect (blocks parts names quoted) (DiagramElement.flat node)
        | Kind.Rule when Element.str "set" node = "space" -> [ paragraph [] [] ]
        | Kind.Rule when Element.str "set" node = "sign" ->
            [ paragraph [ el "w:spacing" [ "w:before", "600"; "w:after", "0" ] []; el "w:ind" [ "w:right", "5400" ] []; lined "top" ] (runsOf parts false node.Kids) ]
        | Kind.Rule -> [ paragraph [ lined "bottom" ] [] ]
        | Kind.Image -> [ paragraph own (runsOf parts false [ node ]) ]
        | _ -> List.collect (blocks parts names quoted) node.Kids

    and private list (parts: Parts) (names: Map<string, string>) (depth: int) (node: Element) : XmlNode list =
        let number =
            match Element.prop "start" node with
            | Num start -> parts.Counted(int start)
            | _ -> 1
        [ for item in node.Kids do
              let box = match Element.prop "task" item with Bool on -> [ run [] (content "w:t" (if on then "☒ " else "☐ ")) ] | _ -> []
              let numbered = [ el "w:numPr" [] [ leaf "w:ilvl" (string depth); leaf "w:numId" (string number) ] ]
              let mutable first = true
              for kid in item.Kids do
                  match kid.Kind with
                  | Kind.List -> yield! list parts names (depth + 1) kid
                  | Kind.Paragraph when first ->
                      first <- false
                      yield paragraph numbered (box @ runsOf parts false kid.Kids)
                  | _ -> yield! blocks parts names false kid
              if item.Kids.IsEmpty then yield paragraph numbered box ]

    /// A table that lays out rather than tabulates: one row, its columns in these shares, with these borders around.  A cell ends with a paragraph.
    and private grid (shares: float list) (borders: XmlNode list) (cells: (XmlNode list * XmlNode list) list) : XmlNode =
        let total = List.sum shares
        let cell (i: int) (properties: XmlNode list, content: XmlNode list) =
            let closed =
                match List.tryLast content with
                | Some last when Xml.name last = "w:p" -> content
                | _ -> content @ [ paragraph [] [] ]
            el "w:tc" [] (el "w:tcPr" [] (el "w:tcW" [ "w:w", string (int (5000.0 * shares.[i] / total)); "w:type", "pct" ] [] :: properties) :: closed)
        el "w:tbl" []
            [ el "w:tblPr" [] [ el "w:tblW" [ "w:w", "5000"; "w:type", "pct" ] []; el "w:tblBorders" [] borders ]
              el "w:tblGrid" [] [ for share in shares -> el "w:gridCol" [ "w:w", string (int (9026.0 * share / total)) ] [] ]
              el "w:tr" [] (List.mapi cell cells) ]

    and private table (parts: Parts) (node: Element) : XmlNode =
        let columns = match node.Kids with head :: _ -> head.Kids.Length | [] -> 0
        let shares =
            [ for cell in (match node.Kids with head :: _ -> head.Kids | [] -> []) -> match Element.prop "width" cell with Num n when n > 0.0 -> n | _ -> 1.0 ]
        let total = List.sum shares
        let row (i: int) (r: Element) =
            el "w:tr" []
                ((if i = 0 then [ el "w:trPr" [] [ mark "w:tblHeader" ] ] else [])
                 @ [ for c in r.Kids -> el "w:tc" [] [ paragraph (el "w:spacing" [ "w:after", "0" ] [] :: aligned c) (runsOf parts (i = 0) c.Kids) ] ])
        el "w:tbl" []
            (el "w:tblPr" []
                [ el "w:tblW" [ "w:w", "5000"; "w:type", "pct" ] []
                  el "w:tblBorders" [] [ for side in [ "top"; "bottom"; "insideH" ] -> border side ] ]
             :: el "w:tblGrid" [] [ for i in 0 .. columns - 1 -> el "w:gridCol" [ "w:w", string (int (9026.0 * shares.[i] / total)) ] [] ]
             :: List.mapi row node.Kids)

    /// A new Word file of a document: headings, lists, tables, links, pictures and the looks of text.  `pictures` gives the bytes of a picture's address (`PdfWrite.inlined` for those the
    /// document carries).
    let write (title: string) (pictures: string -> byte[] voption) (document: Element) : byte[] =
        let parts = Parts pictures
        let names = Names.placed document |> List.map (fun (name, _, e) -> Element.plainText e, name) |> Map.ofList
        let body =
            el "w:body" []
                ((match document.Kind with Kind.Doc -> List.collect (blocks parts names false) document.Kids | _ -> blocks parts names false document)
                 @ [ el "w:sectPr" []
                        [ el "w:pgSz" [ "w:w", "11906"; "w:h", "16838" ] []
                          el "w:pgMar" [ "w:top", "1440"; "w:right", "1440"; "w:bottom", "1440"; "w:left", "1440" ] [] ] ])
        let relationships (list: (string * string * string * bool) list) =
            el "Relationships" [ "xmlns", Ns + "package/2006/relationships" ]
                [ for id, kind, target, external in list -> relation id kind target external ]
        let types =
            let part (name: string) (kind: string) = el "Override" [ "PartName", name; "ContentType", kind ] []
            let extension (name: string) (kind: string) = el "Default" [ "Extension", name; "ContentType", kind ] []
            el "Types" [ "xmlns", Ns + "package/2006/content-types" ]
                [ extension "rels" "application/vnd.openxmlformats-package.relationships+xml"
                  extension "xml" "application/xml"
                  extension "png" "image/png"
                  extension "jpeg" "image/jpeg"
                  part "/word/document.xml" (Word' + "document.main+xml")
                  part "/word/styles.xml" (Word' + "styles+xml")
                  part "/word/numbering.xml" (Word' + "numbering+xml")
                  part "/docProps/core.xml" "application/vnd.openxmlformats-package.core-properties+xml" ]
        let properties =
            el "cp:coreProperties" [ "xmlns:cp", Ns + "package/2006/metadata/core-properties"; "xmlns:dc", "http://purl.org/dc/elements/1.1/" ]
                [ el "dc:title" [] [ XmlNode.Text title ] ]
        let xml (name: string) (root: XmlNode) = name, Encoding.UTF8.GetBytes(Xml.write root)
        let main = el "w:document" namespaces [ body ]
        [ xml "[Content_Types].xml" types
          xml "_rels/.rels" (relationships [ "rId1", "officeDocument", "word/document.xml", false; "rId2", Ns + "package/2006/relationships/metadata/core-properties", "docProps/core.xml", false ])
          xml "docProps/core.xml" properties
          xml "word/document.xml" main
          xml "word/styles.xml" styles
          xml "word/numbering.xml" (numbering parts.Lists)
          xml "word/_rels/document.xml.rels"
              (relationships ([ "rId1", "styles", "styles.xml", false; "rId2", "numbering", "numbering.xml", false ] @ parts.Relations)) ]
        @ parts.Media
        |> Zip.write
