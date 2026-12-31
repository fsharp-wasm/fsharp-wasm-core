/// The blocks of a document.  A line is read with the columns it has lost to the containers around it (`>` of a quote, the indent of a list item), so that the positions stay those of the source.
module FSharp.Wasm.Markdown.Parser

open System

/// A line of the source inside containers: its number, how many characters the containers took from its start, and the rest.
type private Line = { No: int; Col: int; Text: string }

let private indentOf (s: string) : int =
    let mutable i = 0
    while i < s.Length && s.[i] = ' ' do i <- i + 1
    i

let private blank (l: Line) = indentOf l.Text = l.Text.Length
/// Without the first `n` characters.
let private drop (n: int) (l: Line) = let n = min n l.Text.Length in { l with Col = l.Col + n; Text = l.Text.Substring n }
let private trimmed (l: Line) = drop (indentOf l.Text) l

/// `#…# title #…`: the level and where the title starts and how long it is.
let private heading (s: string) : (int * int * int) option =
    let mutable n = 0
    while n < s.Length && s.[n] = '#' do n <- n + 1
    if n = 0 || n > 6 || (n < s.Length && s.[n] <> ' ') then None
    else
        let a = n + indentOf (s.Substring n)
        let mutable b = s.TrimEnd().Length
        let mutable c = b
        while c > a && s.[c - 1] = '#' do c <- c - 1
        if c < b && (c = a || s.[c - 1] = ' ') then b <- c
        Some(n, a, max 0 (s.Substring(0, b).TrimEnd().Length - a))

/// Three or more of one of `-`, `*`, `_` with nothing but spaces around them.  Asked of every line, so it stops at the first character that says no.
let private rule (s: string) : bool =
    let mutable mark = ' '
    let mutable count = 0
    let mutable other = false
    let mutable i = 0
    while not other && i < s.Length do
        let c = s.[i]
        if c <> ' ' then
            if count = 0 && (c = '-' || c = '*' || c = '_') then mark <- c
            if c = mark then count <- count + 1
            else other <- true
        i <- i + 1
    not other && count >= 3

/// An opening fence: its character, its length and the language.
let private fence (s: string) : (char * int * string) option =
    if s.Length < 3 || (s.[0] <> '`' && s.[0] <> '~') then None
    else
        let c = s.[0]
        let mutable n = 0
        while n < s.Length && s.[n] = c do n <- n + 1
        let info = s.Substring(n).Trim()
        if n < 3 || (c = '`' && info.Contains "`") then None
        else
            let cut = info.IndexOf ' '
            Some(c, n, (if cut < 0 then info else info.Substring(0, cut)))

let private closes (c: char) (n: int) (s: string) =
    let t = s.Trim()
    t.Length >= n && t |> Seq.forall (fun x -> x = c)

/// A list marker at the start of `s`: the width of the marker and the spaces after it, and for a numbered one its number.
let private marker (s: string) : (int * int option) option =
    let after (w: int) (number: int option) =
        if w >= s.Length then Some(w + 1, number)
        elif s.[w] <> ' ' then None
        else
            let spaces = indentOf (s.Substring w)
            // more than four spaces begin an indented code block inside the item
            Some(w + (if spaces > 4 || w + spaces >= s.Length then 1 else spaces), number)
    if s.Length = 0 then None
    elif s.[0] = '-' || s.[0] = '*' || s.[0] = '+' then (if rule s then None else after 1 None)
    else
        let mutable d = 0
        let mutable value = 0
        while d < s.Length && d < 9 && s.[d] >= '0' && s.[d] <= '9' do
            value <- value * 10 + (int s.[d] - int '0')
            d <- d + 1
        if d > 0 && d < s.Length && (s.[d] = '.' || s.[d] = ')') then after (d + 1) (Some value) else None

/// The cells of a table row, each with its column in the line: split at the bars that are not escaped and not inside code.
let private cells (l: Line) : (int * string) list =
    let s = l.Text
    let out = ResizeArray<int * string>()
    let mutable start = 0
    let mutable inCode = false
    let add (stop: int) =
        let raw = s.Substring(start, stop - start)
        out.Add((l.Col + start + indentOf raw, raw.Trim()))
    for i in 0 .. s.Length - 1 do
        if s.[i] = '`' then inCode <- not inCode
        elif s.[i] = '|' && not inCode && (i = 0 || s.[i - 1] <> '\\') then
            add i
            start <- i + 1
    add s.Length
    let all = List.ofSeq out
    let trimmedLine = s.Trim()
    let all = if trimmedLine.StartsWith "|" && not all.IsEmpty then all.Tail else all
    if trimmedLine.EndsWith "|" && not all.IsEmpty then List.take (all.Length - 1) all else all

/// The alignments of a delimiter row (`|:--|--:|`), or none when the line is not one.
let private delimiter (l: Line) : Align list option =
    if not (l.Text.Contains "-") then None
    else
        let parts = cells l |> List.map snd
        let valid (p: string) =
            p.Length > 0
            && p |> Seq.forall (fun c -> c = '-' || c = ':')
            && p.Contains "-"
        if parts.IsEmpty || not (parts |> List.forall valid) || not (l.Text.Contains "|") then None
        else
            Some(
                parts
                |> List.map (fun p ->
                    match p.StartsWith ":", p.EndsWith ":" with
                    | true, true -> Middle
                    | false, true -> End
                    | _ -> Start))

/// The words after three colons or more: `::: name words` opens a div, `:::` alone closes one.
let private divMark (s: string) : string voption =
    if s.StartsWith ":::" then ValueSome(s.TrimStart(':').Trim()) else ValueNone

/// The line that closes the div opened at `start`, and its words; none for a line that opens nothing.  Divs within it count, what stands in a code fence does not.
let private div (lines: Line[]) (start: int) : (string * int) voption =
    match divMark (trimmed lines.[start]).Text with
    | ValueSome info when info <> "" ->
        let mutable depth = 1
        let mutable code : (char * int) voption = ValueNone
        let mutable found = ValueNone
        let mutable i = start + 1
        while found.IsNone && i < lines.Length do
            let t = (trimmed lines.[i]).Text
            match code with
            | ValueSome(c, len) -> if closes c len t then code <- ValueNone
            | ValueNone ->
                match fence t with
                | Some(c, len, _) -> code <- ValueSome(c, len)
                | None ->
                    match divMark t with
                    | ValueSome "" when indentOf lines.[i].Text < 4 ->
                        depth <- depth - 1
                        if depth = 0 then found <- ValueSome(info, i)
                    | ValueSome words when words <> "" && indentOf lines.[i].Text < 4 -> depth <- depth + 1
                    | _ -> ()
            i <- i + 1
        found
    | _ -> ValueNone

/// Whether a line starts a block of its own, so that it ends the paragraph before it.
let private interrupts (l: Line) =
    let t = (trimmed l).Text
    indentOf l.Text < 4
    && ((heading t).IsSome || (fence t).IsSome || rule t || t.StartsWith ">" || (match divMark t with ValueSome words -> words <> "" | ValueNone -> false)
        || (match marker t with
            // an empty item and a list that does not start at 1 do not interrupt a paragraph
            | Some(w, number) -> w < t.Length && (number = None || number = Some 1)
            | None -> false))

let private runs (pieces: (int * int * string) list) : Run list = Inline.parse (Inline.source pieces)

let rec private blocks (lines: Line[]) : Node list =
    let out = ResizeArray<Node>()
    let n = lines.Length
    let mutable i = 0
    let add (block: Block) (a: int) (b: int) = out.Add { Block = block; First = lines.[a].No; Last = lines.[b].No }
    while i < n do
        let l = lines.[i]
        let ind = indentOf l.Text
        let t = trimmed l
        if blank l then i <- i + 1
        elif ind >= 4 then
            let a = i
            let mutable b = i
            while i < n && (blank lines.[i] || indentOf lines.[i].Text >= 4) do
                if not (blank lines.[i]) then b <- i
                i <- i + 1
            i <- b + 1
            add (Code("", [ for k in a .. b -> (drop 4 lines.[k]).Text ], l.No)) a b
        else
            match fence t.Text with
            | Some(c, len, language) ->
                let a = i
                let body = ResizeArray<string>()
                i <- i + 1
                while i < n && not (closes c len lines.[i].Text && indentOf lines.[i].Text < 4) do
                    body.Add((drop (min ind (indentOf lines.[i].Text)) lines.[i]).Text)
                    i <- i + 1
                let b = min i (n - 1)
                i <- i + 1
                add (Code(language, List.ofSeq body, l.No + 1)) a b
            | None ->
                match heading t.Text with
                | Some(level, at, len) ->
                    add (Heading(level, runs [ (t.No, t.Col + at, t.Text.Substring(at, len)) ])) i i
                    i <- i + 1
                | None ->
                    if rule t.Text then
                        add Rule i i
                        i <- i + 1
                    elif (div lines i).IsSome then
                        let struct (info, stop) = (let info, stop = (div lines i).Value in struct (info, stop))
                        add (Div(info, blocks (Array.sub lines (i + 1) (stop - i - 1)))) i stop
                        i <- stop + 1
                    elif t.Text.StartsWith ">" then
                        let a = i
                        let inner = ResizeArray<Line>()
                        let mutable go = true
                        let mutable lazyOk = false
                        while go && i < n do
                            let q = trimmed lines.[i]
                            if indentOf lines.[i].Text < 4 && q.Text.StartsWith ">" then
                                let r = drop 1 q
                                let r = if r.Text.StartsWith " " then drop 1 r else r
                                inner.Add r
                                lazyOk <- not (blank r)
                                i <- i + 1
                            elif lazyOk && not (blank lines.[i]) && not (interrupts lines.[i]) then
                                inner.Add lines.[i]
                                i <- i + 1
                            else go <- false
                        add (Quote(blocks (inner.ToArray()))) a (i - 1)
                    else
                        match marker t.Text with
                        | Some(_, number) -> i <- list lines i number out
                        | None ->
                            match (if i + 1 < n && l.Text.Contains "|" then delimiter (trimmed lines.[i + 1]) else None) with
                            | Some align when (cells t).Length = align.Length ->
                                let a = i
                                let row (x: Line) =
                                    let cs = cells x
                                    [ for k in 0 .. align.Length - 1 ->
                                        match List.tryItem k cs with
                                        | Some(col, s) -> runs [ (x.No, col, s) ]
                                        | None -> [] ]
                                let header = row t
                                i <- i + 2
                                let body = ResizeArray<Run list list>()
                                while i < n && not (blank lines.[i]) && lines.[i].Text.Contains "|" do
                                    body.Add(row (trimmed lines.[i]))
                                    i <- i + 1
                                add (Table(align, header, List.ofSeq body)) a (i - 1)
                            | _ ->
                                let a = i
                                let pieces = ResizeArray<int * int * string>()
                                let mutable level = 0
                                pieces.Add((t.No, t.Col, t.Text))
                                i <- i + 1
                                let mutable go = true
                                while go && i < n do
                                    let x = trimmed lines.[i]
                                    let under = x.Text.TrimEnd()
                                    if blank lines.[i] then go <- false
                                    elif indentOf lines.[i].Text < 4 && under.Length > 0 && (under.[0] = '=' || under.[0] = '-') && under |> Seq.forall (fun c -> c = under.[0]) then
                                        level <- if under.[0] = '=' then 1 else 2
                                        i <- i + 1
                                        go <- false
                                    elif interrupts lines.[i] then go <- false
                                    else
                                        pieces.Add((x.No, x.Col, x.Text))
                                        i <- i + 1
                                // the spaces at the end of the last line are no hard break
                                let count = pieces.Count
                                let (no, col, s) = pieces.[count - 1]
                                pieces.[count - 1] <- (no, col, s.TrimEnd())
                                let text = runs (List.ofSeq pieces)
                                add (if level > 0 then Heading(level, text) else Paragraph text) a (i - 1)
    List.ofSeq out

/// A list: the items whose markers are of the same kind, each with the lines that are indented to its content, and the lazy lines of its paragraph.  The answer is the line after the list.
and private list (lines: Line[]) (start: int) (number: int option) (out: ResizeArray<Node>) : int =
    let n = lines.Length
    let ordered = number.IsSome
    let items = ResizeArray<Item>()
    let mutable i = start
    let mutable last = start
    let mutable go = true
    while go && i < n do
        let l = lines.[i]
        let ind = indentOf l.Text
        let t = trimmed l
        match (if ind < 4 then marker t.Text else None) with
        | Some(width, num) when num.IsSome = ordered ->
            let content = ind + width
            let first = drop width t
            let task, first =
                let s = first.Text
                if s.StartsWith "[ ] " || s = "[ ]" then Some false, drop 4 first
                elif s.StartsWith "[x] " || s.StartsWith "[X] " || s = "[x]" then Some true, drop 4 first
                else None, first
            let inner = ResizeArray<Line>()
            inner.Add first
            i <- i + 1
            last <- i - 1
            let mutable within = true
            while within && i < n do
                let x = lines.[i]
                if blank x then
                    inner.Add(drop content x)
                    i <- i + 1
                elif indentOf x.Text >= content then
                    inner.Add(drop content x)
                    last <- i
                    i <- i + 1
                // a lazy line: the paragraph goes on without its indent
                elif not (blank lines.[i - 1]) && not (interrupts x) && (marker (trimmed x).Text).IsNone then
                    inner.Add(trimmed x)
                    last <- i
                    i <- i + 1
                else within <- false
            items.Add { Task = task; Line = l.No; Children = blocks (inner.ToArray()) }
        | _ -> go <- false
    out.Add { Block = List(number, List.ofSeq items); First = lines.[start].No; Last = lines.[last].No }
    i

/// A tab is as wide as the next multiple of four in the indent of a line.
let private expand (s: string) : string =
    let mutable i = 0
    let mutable width = 0
    while i < s.Length && (s.[i] = ' ' || s.[i] = '\t') do
        width <- if s.[i] = '\t' then width + 4 - width % 4 else width + 1
        i <- i + 1
    if i = width then s else String(' ', width) + s.Substring i

/// The blocks of a document given as its lines.  A `---` block at the very top is kept apart, as front matter.
let parseLines (source: string[]) : Node list =
    let lines = source |> Array.mapi (fun i s -> { No = i; Col = 0; Text = expand s })
    let front =
        if lines.Length > 1 && lines.[0].Text.TrimEnd() = "---" then
            lines |> Array.tryFindIndex (fun l -> l.No > 0 && l.Text.TrimEnd() = "---")
        else None
    match front with
    | Some e ->
        { Block = FrontMatter [ for k in 1 .. e - 1 -> source.[k] ]; First = 0; Last = e }
        :: blocks (Array.sub lines (e + 1) (lines.Length - e - 1))
    | None -> blocks lines

let parse (text: string) : Node list = parseLines (text.Replace("\r\n", "\n").Split('\n'))
