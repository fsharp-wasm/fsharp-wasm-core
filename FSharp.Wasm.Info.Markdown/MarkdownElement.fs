/// Markdown as elements of the information graph, and elements written as Markdown: whatever can be read into elements can be written as Markdown.
///
/// All text is in `text` leaves (of a paragraph, a cell, a code block, the front matter), so that one walk finds it and a place in it is a leaf and an offset.  A line end inside a block is a
/// `break`, which has the marks around it like any run.
module FSharp.Wasm.Info.MarkdownElement

open System
open System.Text
open FSharp.Wasm.Graph
open FSharp.Wasm.Info
open FSharp.Wasm.Markdown

let private flag (name: string) (on: bool) = name, (if on then Bool true else Nil)
let private word (name: string) (s: string) = name, (if s = "" then Nil else Text s)

// ---- reading ----

let private run (r: Run) (isBreak: bool) : Element =
    let marks =
        [ flag "bold" r.Style.Bold; flag "italic" r.Style.Italic; flag "code" r.Style.Code; flag "strike" r.Style.Strike; word "link" r.Style.Link ]
    (if r.Style.Image <> "" then
        let description = if r.Text = "" then [] else [ Element.text r.Text |> Element.at r.Line r.Col ]
        Element.node Kind.Image (("src", Text r.Style.Image) :: marks) description
     elif isBreak then Element.leaf Kind.Break (flag "hard" (r.Text = "\n") :: marks)
     else Element.leaf Kind.Text (("text", Text r.Text) :: marks))
    |> Element.at r.Line r.Col

/// The reader of Markdown gives a line end as a run of its own: a hard one is "\n", a soft one is a space whose next run stands on a later line.
let rec private inlines (runs: Run list) : Element list =
    match runs with
    | [] -> []
    | r :: rest ->
        let isBreak =
            r.Text = "\n"
            || (r.Text = " " && (match rest with next :: _ -> next.Line > r.Line | [] -> false))
        run r isBreak :: inlines rest

/// The lines of a code block or of the front matter, from the source line of the first; no leaf when there are no lines.
let private verbatim (lines: string list) (firstLine: int) : Element list =
    if lines.IsEmpty then []
    else [ Element.text (String.concat "\n" lines) |> Element.at firstLine 0 ]

let private alignment (a: Align) =
    match a with
    | Align.Start -> Nil
    | Align.Middle -> Text "middle"
    | Align.End -> Text "end"

/// What a box says of itself, in the order it is written.
let private BoxWords = [ "name"; "fill"; "stroke"; "line"; "pad"; "width"; "height" ]

let private number (s: string) =
    s <> "" && s <> "." && s |> Seq.forall (fun c -> Char.IsDigit c || c = '.') && (s |> Seq.filter ((=) '.') |> Seq.length) <= 1

/// `::: embed of=document#name as=view`, with nothing in it.  A name may have spaces, so `of` runs to ` as=` or the end of the line.
let private embed (info: string) : Element =
    let rest = info.Substring(info.IndexOf "of=" + 3).Trim()
    let cut = rest.LastIndexOf " as="
    let named, view = if cut < 0 then rest, "" else rest.Substring(0, cut).Trim(), rest.Substring(cut + 4).Trim()
    Element.node Kind.Embed [ word "of" named; word "as" view ] []

/// `::: columns`, `::: box ellipse fill=#eef width=2`, `::: diagram right`; a name of its own is a group without an outline that keeps it.
let private divided (info: string) (kids: Element list) : Element =
    let prop (word: string) =
        match word.IndexOf '=' with
        | -1 -> "shape", Text word
        | at ->
            let value = word.Substring(at + 1)
            word.Substring(0, at), (if number value then Num(float value) else Text value)
    let kind (name: string) (words: string list) (own: (string * Atom) list) =
        let props = own @ List.map prop words |> List.distinctBy fst
        Element.node (if name = "columns" then Kind.Columns else Kind.Box) props kids
    match info.Split([| ' ' |], StringSplitOptions.RemoveEmptyEntries) |> List.ofArray with
    | "diagram" :: words -> Element.node Kind.Diagram [ word "direction" (if List.contains "right" words then "right" else "") ] kids
    | ("columns" | "box" as name) :: words -> kind name words []
    | name :: words -> kind name words [ "class", Text name; "shape", Text "none" ]
    | [] -> Element.node Kind.Box [ "shape", Text "none" ] kids

/// `a -> b: words`, a link of a diagram from the box named `a` to the one named `b`; none for any other line.
let private link (text: string) (line: int) (col: int) : Element voption =
    let name (s: string) = s <> "" && s |> Seq.forall (fun c -> Char.IsLetterOrDigit c || c = '-' || c = '_')
    match text.IndexOf "->" with
    | -1 -> ValueNone
    | at ->
        let rest = text.Substring(at + 2)
        let colon = rest.IndexOf ':'
        let source = text.Substring(0, at).Trim()
        let target = (if colon < 0 then rest else rest.Substring(0, colon)).Trim()
        let label = if colon < 0 then "" else rest.Substring(colon + 1).Trim()
        if not (name source && name target) then ValueNone
        else
            let words = if label = "" then [] else [ Element.text label |> Element.at line (col + text.LastIndexOf label) ]
            Element.node Kind.Edge [ "from", Text("#" + source); "to", Text("#" + target) ] words |> Element.at line col |> ValueSome

/// The links of a paragraph each of whose lines is one.
let private links (runs: Run list) : Element list voption =
    let lines =
        List.foldBack (fun (e: Element) (lines: Element list list) ->
            match lines with
            | _ when e.Kind = Kind.Break -> [] :: lines
            | line :: rest -> (e :: line) :: rest
            | [] -> [ [ e ] ]) (inlines runs) [ [] ]
    let read =
        lines
        |> List.map (function
            | (first: Element) :: _ as line ->
                let at = match first.Origin with ValueSome o -> struct (o.Line, o.Col) | ValueNone -> struct (0, 0)
                let struct (row, col) = at
                link (line |> List.map Element.plainText |> String.concat "") row col
            | [] -> ValueNone)
    if read |> List.forall (fun l -> l.IsSome) then ValueSome [ for l in read -> l.Value ] else ValueNone

/// The first line of a div as it is written for an element.
let private divWords (e: Element) : string =
    if e.Kind = Kind.Diagram then (if Element.str "direction" e = "right" then "diagram right" else "diagram") else
    let named = Element.str "class" e
    let shape = Element.str "shape" e
    let first = if e.Kind = Kind.Columns then "columns" elif named <> "" then named else "box"
    [ yield first
      if shape <> "" && not (named <> "" && shape = "none") then yield shape
      for key in BoxWords do
          if Element.prop key e <> Nil then yield key + "=" + Element.str key e ]
    |> String.concat " "

let rec private block (n: Node) : Element =
    let element =
        match n.Block with
        | Heading(level, text) -> Element.node Kind.Heading [ "level", Num(float level) ] (inlines text)
        | Paragraph text -> Element.node Kind.Paragraph [] (inlines text)
        | Code(language, lines, firstLine) -> Element.node Kind.Code [ word "language" language ] (verbatim lines firstLine)
        | Quote nodes -> Element.node Kind.Quote [] (List.map block nodes)
        | List(start, items) ->
            let item (i: Item) =
                Element.node Kind.Item [ "task", (match i.Task with Some on -> Bool on | None -> Nil) ] (List.map block i.Children) |> Element.at i.Line 0
            Element.node Kind.List [ "start", (match start with Some s -> Num(float s) | None -> Nil) ] (List.map item items)
        | Table(align, header, rows) ->
            let row (cells: Run list list) =
                Element.node Kind.Row []
                    (cells |> List.mapi (fun i c ->
                        let a = match List.tryItem i align with Some a -> alignment a | None -> Nil
                        Element.node Kind.Cell [ "align", a ] (inlines c)))
            Element.node Kind.Table [] (List.map row (header :: rows))
        | Rule -> Element.leaf Kind.Rule []
        | FrontMatter lines -> Element.node Kind.FrontMatter [] (verbatim lines (n.First + 1))
        | Div(info, nodes) when info = "diagram" || info.StartsWith "diagram " ->
            let read (node: Node) =
                match node.Block with
                | Paragraph runs -> (match links runs with ValueSome found -> found | ValueNone -> [ block node ])
                | _ -> [ block node ]
            divided info (List.collect read nodes)
        // a fence of that name with something in it is a group, so that no text is lost
        | Div(info, []) when info.StartsWith "embed of=" -> embed info
        | Div(info, nodes) -> divided info (List.map block nodes)
    Element.over n.First n.Last element

/// The elements of a parsed document.
let ofNodes (nodes: Node list) : Element = Element.node Kind.Doc [] (List.map block nodes)

/// The document that a Markdown text is.
let read (text: string) : Element = ofNodes (Parser.parse text)

/// `ofNodes` for a text that is edited: a block that stands on the same lines, which read the same, keeps the element made for it, so that a key stroke makes the one block it was typed in.
type Reader() =
    let mutable source : string[] = [||]
    let mutable made : (Node * Element)[] = [||]

    let same (lines: string[]) (a: Node) (b: Node) =
        let mutable equal = a.First = b.First && a.Last = b.Last && b.Last < lines.Length && b.Last < source.Length
        let mutable i = b.First
        while equal && i <= b.Last do
            equal <- lines.[i] = source.[i]
            i <- i + 1
        equal

    /// The elements of `nodes`, parsed from `lines`.
    member _.Read(lines: string[], nodes: Node list) : Element =
        let next =
            nodes
            |> List.mapi (fun i node ->
                if i < made.Length && same lines (fst made.[i]) node then made.[i]
                else node, block node)
            |> Array.ofList
        source <- lines
        made <- next
        Element.node Kind.Doc [] [ for _, element in next -> element ]

// ---- writing ----

/// The marks around a run, the outermost first.
let private marks (e: Element) : string list =
    [ if Element.str "link" e <> "" then yield "[" + Element.str "link" e
      if Element.flag "strike" e then yield "~~"
      if Element.flag "bold" e then yield "**"
      if Element.flag "italic" e then yield "*" ]

let private closer (mark: string) = if mark.StartsWith "[" then "](" + mark.Substring 1 + ")" else mark

let private longestTicks (s: string) : int =
    let mutable best = 0
    let mutable n = 0
    for c in s do
        n <- if c = '`' then n + 1 else 0
        best <- max best n
    best

let private codeSpan (inTable: bool) (text: string) : string =
    let ticks = String('`', longestTicks text + 1)
    let pad = if text.StartsWith "`" || text.EndsWith "`" then " " else ""
    ticks + pad + (if inTable then text.Replace("|", "\\|") else text) + pad + ticks

/// A code span is one, whatever it was cut into (a place of a template stands in it as a leaf of its own).
let rec private wholeCode (kids: Element list) : Element list =
    let isCode (e: Element) = (e.Kind = Kind.Text || e.Kind = Kind.Field) && Element.flag "code" e
    match kids with
    | a :: b :: rest when isCode a && isCode b && marks a = marks b ->
        wholeCode (Element.node Kind.Text [ "text", Text(Element.plainText a + Element.plainText b); "code", Bool true; "bold", Element.prop "bold" a; "italic", Element.prop "italic" a
                                            "strike", Element.prop "strike" a; "link", Element.prop "link" a ] [] :: rest)
    | a :: rest -> a :: wholeCode rest
    | [] -> []

/// The text of a block: marks stay open over the runs that share them, so that `**a *b* c**` comes out as it went in.
let private line (inTable: bool) (kids: Element list) : string =
    let out = StringBuilder()
    let mutable openMarks : string list = []
    let switchTo (wanted: string list) =
        let rec shared (a: string list) (b: string list) =
            match a, b with
            | x :: a, y :: b when x = y -> x :: shared a b
            | _ -> []
        let keep = shared openMarks wanted
        for m in List.rev (List.skip keep.Length openMarks) do out.Append(closer m) |> ignore
        for m in List.skip keep.Length wanted do out.Append(if m.StartsWith "[" then "[" else m) |> ignore
        openMarks <- wanted
    for e in wholeCode kids do
        switchTo (marks e)
        match e.Kind with
        | Kind.Break ->
            out.Append(if Element.flag "hard" e then "\\\n" else "\n") |> ignore
        // a place of a template is written as it was, not escaped
        | Kind.Field -> out.Append(if Element.flag "code" e then codeSpan inTable (Element.plainText e) else Element.plainText e) |> ignore
        | Kind.Image ->
            out.Append("![").Append(Escape.text inTable (Element.plainText e)).Append("](").Append(Element.str "src" e).Append(")") |> ignore
        | _ ->
            let text = Element.str "text" e
            out.Append(if Element.flag "code" e then codeSpan inTable text else Escape.text inTable text) |> ignore
    switchTo []
    out.ToString()

/// Lines that would be read as the start of a block of their own get a backslash.
let private guarded (text: string) : string =
    text.Split('\n')
    |> Array.map (fun l ->
        match Escape.blockStart l with
        | ValueSome at -> l.Substring(0, at) + "\\" + l.Substring at
        | ValueNone -> if l.StartsWith "=" then "\\" + l else l)
    |> String.concat "\n"

let private indent (by: int) (text: string) : string =
    text.Split('\n') |> Array.map (fun l -> if l = "" then "" else String(' ', by) + l) |> String.concat "\n"

let rec private blockText (marker: string) (e: Element) : string =
    match e.Kind with
    | Kind.Heading -> String('#', Element.int "level" 1 e) + " " + line false e.Kids
    | Kind.Paragraph -> guarded (line false e.Kids)
    | Kind.Code ->
        let text = Element.plainText e
        let fence = String('`', max 3 (longestTicks text + 1))
        fence + Element.str "language" e + "\n" + text + (if e.Kids.IsEmpty then "" else "\n") + fence
    | Kind.Quote ->
        (blocks e.Kids).Split('\n') |> Array.map (fun l -> if l = "" then ">" else "> " + l) |> String.concat "\n"
    | Kind.List ->
        let first = Element.int "start" -1 e
        e.Kids
        |> List.mapi (fun i item ->
            let bullet = if first < 0 then marker + " " else string (first + i) + ". "
            let task = match Element.prop "task" item with Bool true -> "[x] " | Bool false -> "[ ] " | _ -> ""
            let body =
                item.Kids
                |> List.mapi (fun k kid -> (if k = 0 then "" elif kid.Kind = Kind.List then "\n" else "\n\n") + blockText "-" kid)
                |> String.concat ""
            bullet + task + (indent bullet.Length body).TrimStart(' '))
        |> String.concat "\n"
    | Kind.Table ->
        match e.Kids with
        | [] -> ""
        | header :: rows ->
            let row (r: Element) = "| " + String.concat " | " (r.Kids |> List.map (fun c -> line true c.Kids)) + " |"
            let rule (c: Element) =
                match Element.str "align" c with
                | "middle" -> ":---:"
                | "end" -> "---:"
                | _ -> "---"
            String.concat "\n" (row header :: ("| " + String.concat " | " (List.map rule header.Kids) + " |") :: List.map row rows)
    | Kind.Rule -> "***"
    | Kind.Columns
    | Kind.Box -> "::: " + divWords e + "\n" + blocks e.Kids + "\n:::"
    | Kind.Embed ->
        let view = Element.str "as" e
        "::: embed of=" + Element.str "of" e + (if view = "" then "" else " as=" + view) + "\n:::"
    // the boxes, then the links, a line each
    | Kind.Diagram ->
        let edges, boxes = e.Kids |> List.partition (fun k -> k.Kind = Kind.Edge)
        let parts = [ if not boxes.IsEmpty then yield blocks boxes
                      if not edges.IsEmpty then yield edges |> List.map (blockText "-") |> String.concat "\n" ]
        "::: " + divWords e + "\n" + String.concat "\n\n" parts + "\n:::"
    | Kind.Edge ->
        let label = Element.plainText e
        (Element.str "from" e).TrimStart('#') + " -> " + (Element.str "to" e).TrimStart('#') + (if label = "" then "" else ": " + Escape.text false label)
    | Kind.FrontMatter -> "---\n" + Element.plainText e + "\n---"
    | Kind.Doc -> blocks e.Kids
    | _ -> guarded (line false [ e ])

/// Blocks with a blank line between them.  A list right after a list takes the other bullet, or both would be read as one.
and private blocks (kids: Element list) : string =
    kids
    |> List.fold (fun (done': string list, marker: string) kid ->
        let next = if kid.Kind = Kind.List && marker = "-" then "*" else "-"
        let used = if marker = "" then "-" else next
        blockText (if kid.Kind = Kind.List then used else "-") kid :: done', (if kid.Kind = Kind.List then used else "")) ([], "")
    |> fst
    |> List.rev
    |> String.concat "\n\n"

/// The elements as Markdown; `read` of it is the same content.
let write (e: Element) : string = blockText "-" e
