/// Markdown as elements of the information graph, and elements written as Markdown: whatever can be read into elements can be written as Markdown.
module FSharp.Wasm.Documents.MarkdownElement

open System
open System.Text
open FSharp.Wasm.Graph
open FSharp.Wasm.Info
open FSharp.Wasm.Markdown

let private flag (name: string) (on: bool) = name, (if on then Bool true else Nil)
let private word (name: string) (s: string) = name, (if s = "" then Nil else Text s)

// ---- reading ----

let private run (r: Run) : Element =
    Element.leaf Kind.Text
        [ "text", Text r.Text; flag "bold" r.Style.Bold; flag "italic" r.Style.Italic; flag "code" r.Style.Code; flag "strike" r.Style.Strike; word "link" r.Style.Link ]
    |> Element.at r.Line r.Col

/// The reader of Markdown gives a line end as a run of its own: a hard one is "\n", a soft one is a space whose next run stands on a later line.
let rec private inlines (runs: Run list) : Element list =
    match runs with
    | [] -> []
    | r :: rest when r.Text = "\n" -> (Element.leaf Kind.Break [ flag "hard" true ] |> Element.at r.Line r.Col) :: inlines rest
    | r :: ((next :: _) as rest) when r.Text = " " && next.Line > r.Line -> (Element.leaf Kind.Break [] |> Element.at r.Line r.Col) :: inlines rest
    | r :: rest -> run r :: inlines rest

let private alignment (a: Align) =
    match a with
    | Align.Start -> Nil
    | Align.Middle -> Text "middle"
    | Align.End -> Text "end"

let rec private block (n: Node) : Element =
    let element =
        match n.Block with
        | Heading(level, text) -> Element.node Kind.Heading [ "level", Num(float level) ] (inlines text)
        | Paragraph text -> Element.node Kind.Paragraph [] (inlines text)
        | Code(language, lines, _) -> Element.leaf Kind.Code [ word "language" language; "text", Text(String.concat "\n" lines) ]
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
        | FrontMatter lines -> Element.leaf Kind.FrontMatter [ "text", Text(String.concat "\n" lines) ]
    Element.at n.First 0 element

/// The document that a Markdown text is.
let read (text: string) : Element = Element.node Kind.Doc [] (Parser.parse text |> List.map block)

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
    for e in kids do
        match e.Kind with
        | Kind.Break ->
            out.Append(if Element.flag "hard" e then "\\\n" else "\n") |> ignore
        | _ ->
            switchTo (marks e)
            let text = Element.str "text" e
            out.Append(if Element.flag "code" e then codeSpan inTable text else Markdown.escape inTable text) |> ignore
    switchTo []
    out.ToString()

/// Lines that would be read as the start of a block of their own get a backslash.
let private guarded (text: string) : string =
    text.Split('\n')
    |> Array.map (fun l ->
        match Markdown.blockStart l with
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
        let text = Element.str "text" e
        let fence = String('`', max 3 (longestTicks text + 1))
        fence + Element.str "language" e + "\n" + text + (if text = "" then "" else "\n") + fence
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
    | Kind.FrontMatter -> "---\n" + Element.str "text" e + "\n---"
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
