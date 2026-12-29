/// The text of a block: emphasis, code, links, images, autolinks, escapes and line breaks, as a flat list of styled runs with their source positions.
module FSharp.Wasm.Markdown.Inline

open System
open System.Text

/// The text of a block with the place of each of its characters in the source: the lines of a paragraph joined by '\n'.
type Source =
    { Text: string
      Lines: int[]
      Cols: int[] }

/// The source of pieces (line, column of the first character, text), one piece per source line.
let source (pieces: (int * int * string) list) : Source =
    let text = String.concat "\n" (pieces |> List.map (fun (_, _, s) -> s))
    let lines : int[] = Array.zeroCreate text.Length
    let cols : int[] = Array.zeroCreate text.Length
    let mutable at = 0
    for line, col, s in pieces do
        // the line end belongs to the line it ends, one column behind its last character
        for i in 0 .. s.Length do
            if at < text.Length then
                lines.[at] <- line
                cols.[at] <- col + i
                at <- at + 1
    { Text = text; Lines = lines; Cols = cols }

/// Collects runs: characters of one style that follow each other in the source become one run.
type private Sink(src: Source) =
    let runs = ResizeArray<Run>()
    let buffer = StringBuilder()
    let mutable style = Style.plain
    let mutable line = 0
    let mutable col = 0

    member _.Flush() =
        if buffer.Length > 0 then
            runs.Add { Text = buffer.ToString(); Style = style; Line = line; Col = col }
            buffer.Clear() |> ignore

    /// The characters of the source text from `from` up to `upTo`, which stand on one line.
    member this.Put(from: int, upTo: int, s: Style) =
        let l = src.Lines.[from]
        let k = src.Cols.[from]
        if buffer.Length > 0 && (s <> style || l <> line || k <> col + buffer.Length) then this.Flush()
        if buffer.Length = 0 then
            style <- s
            line <- l
            col <- k
        buffer.Append(src.Text.Substring(from, upTo - from)) |> ignore

    /// A line end is a run of its own: a soft one (" ") or a hard one ("\n").  It stands behind the last character of its line, so it joins no other run.
    member this.Break(text: string, at: int, s: Style) =
        this.Flush()
        runs.Add { Text = text; Style = s; Line = src.Lines.[at]; Col = src.Cols.[at] }

    /// A picture is one run, whatever its description holds (it may hold nothing); `at` is where the description begins.
    member this.Image(description: string, at: int, s: Style) =
        this.Flush()
        runs.Add { Text = description; Style = s; Line = src.Lines.[at]; Col = src.Cols.[at] }

    member this.Runs() : Run list =
        this.Flush()
        List.ofSeq runs

let private isSpace (c: char) = c = ' ' || c = '\t' || c = '\n'
let private isWord (c: char) = Char.IsLetterOrDigit c

let private isPunct (c: char) = not (isSpace c) && not (isWord c)

/// How often `c` stands at `i` and after it.
let private count (t: string) (i: int) (stop: int) (c: char) : int =
    let mutable n = 0
    while i + n < stop && t.[i + n] = c do n <- n + 1
    n

/// The index of the run of exactly `n` backticks after `i`, or -1: where a code span ends.
let private codeEnd (t: string) (i: int) (stop: int) (n: int) : int =
    let mutable k = i
    let mutable found = -1
    while found < 0 && k < stop do
        if t.[k] = '`' then
            let m = count t k stop '`'
            if m = n then found <- k
            k <- k + m
        else k <- k + 1
    found

/// The closing delimiter `mark` for one that opened before `i`: not after a space, for `_` not inside a word, and not inside a code span.  -1 when there is none.
let private closing (t: string) (i: int) (stop: int) (mark: string) : int =
    let c = mark.[0]
    let mutable k = i
    let mutable found = -1
    while found < 0 && k < stop do
        if t.[k] = '\\' then k <- k + 2
        elif t.[k] = '`' then
            let n = count t k stop '`'
            let e = codeEnd t (k + n) stop n
            k <- if e < 0 then k + n else e + n
        elif t.[k] = c then
            let n = count t k stop c
            let after = k + n
            let ok = n >= mark.Length && k > i && not (isSpace t.[k - 1]) && (c <> '_' || after >= stop || not (isWord t.[after]))
            // of a longer run the last characters close: `**a *b***`
            if ok && (mark.Length > 1 || n <> 2) then found <- after - mark.Length
            k <- after
        else k <- k + 1
    found

/// The index of the bracket that closes the one before `i`, with nesting; -1 when there is none.
let private bracketEnd (t: string) (i: int) (stop: int) (openC: char) (closeC: char) : int =
    let mutable depth = 1
    let mutable k = i
    let mutable found = -1
    while found < 0 && k < stop do
        if t.[k] = '\\' then k <- k + 1
        elif t.[k] = openC then depth <- depth + 1
        elif t.[k] = closeC then
            depth <- depth - 1
            if depth = 0 then found <- k
        k <- k + 1
    found

/// The address of `(address "title")`.
let private address (s: string) : string =
    let s = s.Trim()
    let cut = s.IndexOf(' ')
    let a = if cut < 0 then s else s.Substring(0, cut)
    if a.StartsWith "<" && a.EndsWith ">" then a.Substring(1, a.Length - 2) else a

let private startsUrl (t: string) (i: int) (stop: int) =
    let at (p: string) =
        let mutable k = 0
        while k < p.Length && i + k < stop && t.[i + k] = p.[k] do k <- k + 1
        k = p.Length && i + k < stop
    (i = 0 || not (isWord t.[i - 1])) && (at "http://" || at "https://")

/// Whether something of its own may start at `i`; what stands between two such places is taken at once.
let private special (t: string) (i: int) (stop: int) (linked: bool) : bool =
    match t.[i] with
    | '\\' | '\n' | '`' | '*' | '_' | '~' | '[' | '!' | '<' -> true
    | 'h' -> not linked && startsUrl t i stop
    | _ -> false

/// The text of runs without their styles.
let plain (runs: Run list) : string =
    let sb = StringBuilder()
    for r in runs do sb.Append(r.Text) |> ignore
    sb.ToString()

let rec private walk (src: Source) (sink: Sink) (style: Style) (from: int) (stop: int) : unit =
    let t = src.Text
    let mutable i = from
    let literal (n: int) =
        sink.Put(i, i + n, style)
        i <- i + n
    while i < stop do
        let c = t.[i]
        match c with
        | '\\' when i + 1 < stop && t.[i + 1] = '\n' ->
            sink.Break("\n", i, style)
            i <- i + 2
        | '\\' when i + 1 < stop && isPunct t.[i + 1] ->
            sink.Put(i + 1, i + 2, style)
            i <- i + 2
        | '\n' ->
            // two spaces before the end of a line are a hard break, one line end otherwise is a space
            let hard = i >= from + 2 && t.[i - 1] = ' ' && t.[i - 2] = ' '
            sink.Break((if hard then "\n" else " "), i, style)
            i <- i + 1
        | '`' ->
            let n = count t i stop '`'
            let e = codeEnd t (i + n) stop n
            if e < 0 then literal n
            else
                let pad = e - (i + n) > 2 && t.[i + n] = ' ' && t.[e - 1] = ' '
                let a = if pad then i + n + 1 else i + n
                let b = if pad then e - 1 else e
                for k in a .. b - 1 do
                    if t.[k] = '\n' then sink.Break(" ", k, { style with Code = true })
                    else sink.Put(k, k + 1, { style with Code = true })
                i <- e + n
        | '*' | '_' | '~' ->
            let n = count t i stop c
            let inWord = c = '_' && i > from && isWord t.[i - 1]
            let opens = i + n < stop && not (isSpace t.[i + n]) && not inWord && (c <> '~' || n = 2)
            let size = if c = '~' then 2 else min n 3
            let close = if opens then closing t (i + size) stop (String(c, size)) else -1
            if close < 0 then literal (if c = '~' then n else 1)
            else
                let inner =
                    if c = '~' then { style with Strike = true }
                    elif size = 3 then { style with Bold = true; Italic = true }
                    elif size = 2 then { style with Bold = true }
                    else { style with Italic = true }
                walk src sink inner (i + size) close
                i <- close + size
        | '[' | '!' when c = '[' || (i + 1 < stop && t.[i + 1] = '[') ->
            let image = c = '!'
            let openAt = if image then i + 1 else i
            let e = bracketEnd t (openAt + 1) stop '[' ']'
            let target = if e >= 0 && e + 1 < stop && t.[e + 1] = '(' then bracketEnd t (e + 2) stop '(' ')' else -1
            if target < 0 then literal 1
            else
                let url = address (t.Substring(e + 2, target - e - 2))
                if image then
                    let description = Sink(src)
                    walk src description Style.plain (openAt + 1) e
                    sink.Image(plain (description.Runs()), openAt + 1, { style with Image = url })
                else walk src sink { style with Link = url } (openAt + 1) e
                i <- target + 1
        | '<' ->
            let e = t.IndexOf('>', i + 1)
            let body = if e > 0 && e < stop then t.Substring(i + 1, e - i - 1) else ""
            if body <> "" && not (body.Contains " ") && not (body.Contains "\n") && (body.StartsWith "http://" || body.StartsWith "https://" || body.StartsWith "mailto:") then
                sink.Put(i + 1, e, { style with Link = body })
                i <- e + 1
            else literal 1
        | 'h' when style.Link = "" && startsUrl t i stop ->
            let mutable e = i
            while e < stop && not (isSpace t.[e]) && t.[e] <> '<' do e <- e + 1
            while e > i && ".,:;!?)".IndexOf(t.[e - 1]) >= 0 do e <- e - 1
            sink.Put(i, e, { style with Link = t.Substring(i, e - i) })
            i <- e
        | _ ->
            let mutable e = i + 1
            while e < stop && not (special t e stop (style.Link <> "")) do e <- e + 1
            literal (e - i)

/// The styled runs of a source.
let parse (src: Source) : Run list =
    let sink = Sink(src)
    walk src sink Style.plain 0 src.Text.Length
    sink.Runs()
