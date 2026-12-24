/// A PDF read as Markdown.  A PDF says where glyphs stand, not what they are: lines are found by their baselines, paragraphs by the space between lines, headings by the size of the type,
/// lists by their marks.  Its annotations (highlighted, struck out, noted) come along as comments on the passages under them.  A scanned page is a picture and holds no text.
namespace FSharp.Wasm.Documents

open System
open System.Collections.Generic
open System.Text
open FSharp.Wasm.Data
open FSharp.Wasm.Edit

type private Matrix = { A: float; B: float; C: float; D: float; E: float; F: float }

/// A character where the page shows it.
type private Glyph =
    { Text: string
      X0: float
      X1: float
      Y: float
      Size: float
      Page: int
      Format: Format }

/// A small thing drawn on the page: the bullet of a list, where a producer draws it instead of writing it.
[<Struct>]
type private Dot = { X: float; Y: float; Page: int }

type private Line =
    { Glyphs: ResizeArray<Glyph>
      /// where its first glyph stands among all
      First: int }

type private Annotation =
    { Id: int
      Reply: int option
      Page: int
      Kind: string
      /// left, bottom, right, top of each piece
      Boxes: (float * float * float * float) list
      Note: Note
      State: string }

module private Geometry =
    let identity = { A = 1.0; B = 0.0; C = 0.0; D = 1.0; E = 0.0; F = 0.0 }
    let translate (x: float) (y: float) = { identity with E = x; F = y }
    /// first `m`, then `n`
    let times (m: Matrix) (n: Matrix) =
        { A = m.A * n.A + m.B * n.C
          B = m.A * n.B + m.B * n.D
          C = m.C * n.A + m.D * n.C
          D = m.C * n.B + m.D * n.D
          E = m.E * n.A + m.F * n.C + n.E
          F = m.E * n.B + m.F * n.D + n.F }

type private State =
    { Ctm: Matrix
      Font: Font option
      Size: float
      CharSpace: float
      WordSpace: float
      Scale: float
      Leading: float
      Rise: float }

/// The content of the pages, run through: what is painted as text lands in `glyphs`.
type private Painter(objects: Objects, glyphs: ResizeArray<Glyph>, dots: ResizeArray<Dot>) =
    /// more than the longest book has
    let Most = 3000000
    let fonts = Dictionary<int, Font>()
    let mutable page = 0

    let number (v: Value) =
        match v with
        | Value.Number n -> n
        | _ -> 0.0

    member private _.FontOf(resources: Map<string, Value>, name: string) : Font option =
        let all = objects.Entries(objects.Get "Font" resources)
        match Map.tryFind name all with
        | Some(Value.Ref n) ->
            if not (fonts.ContainsKey n) then fonts.[n] <- Fonts.read objects (objects.Entries(Value.Ref n))
            Some fonts.[n]
        | Some direct -> Some(Fonts.read objects (objects.Entries direct))
        | None -> None

    member this.Page(number': int, content: byte[], resources: Map<string, Value>) =
        page <- number'
        let start = { Ctm = Geometry.identity; Font = None; Size = 1.0; CharSpace = 0.0; WordSpace = 0.0; Scale = 1.0; Leading = 0.0; Rise = 0.0 }
        this.Run(content, resources, start, 0)

    member private this.Run(content: byte[], resources: Map<string, Value>, initial: State, depth: int) =
        let lexer = Lexer(content, 0)
        let operands = ResizeArray<Value>()
        let saved = Stack<State>()
        let mutable state = initial
        let mutable tm = Geometry.identity
        let mutable tlm = Geometry.identity
        // the box around the path being built
        let mutable left = 1.0e9
        let mutable right = -1.0e9
        let mutable bottom = 1.0e9
        let mutable top = -1.0e9
        let operand (fromEnd: int) = if operands.Count > fromEnd then operands.[operands.Count - 1 - fromEnd] else Value.Null
        let num (fromEnd: int) = number (operand fromEnd)
        let matrix () = { A = num 5; B = num 4; C = num 3; D = num 2; E = num 1; F = num 0 }
        let move (x: float) (y: float) =
            tlm <- Geometry.times (Geometry.translate x y) tlm
            tm <- tlm
        let point (x: float) (y: float) =
            let m = state.Ctm
            let px = x * m.A + y * m.C + m.E
            let py = x * m.B + y * m.D + m.F
            left <- min left px
            right <- max right px
            bottom <- min bottom py
            top <- max top py
        let paint () =
            let width, height = right - left, top - bottom
            if width > 0.8 && height > 0.8 && width < 8.0 && height < 8.0 && width < 2.0 * height && height < 2.0 * width && dots.Count < 20000 then
                dots.Add { X = (left + right) / 2.0; Y = (bottom + top) / 2.0; Page = page }
        let forget () =
            left <- 1.0e9
            right <- -1.0e9
            bottom <- 1.0e9
            top <- -1.0e9
        let show (bytes: byte[]) =
            match state.Font with
            | None -> ()
            | Some font ->
                let format = { Bold = font.Bold; Italic = font.Italic; Strike = false; Code = font.Monospace }
                let mutable i = 0
                while i + font.Width <= bytes.Length && glyphs.Count < Most do
                    let mutable code = 0
                    for k in 0 .. font.Width - 1 do code <- code * 256 + int bytes.[i + k]
                    i <- i + font.Width
                    let advance = font.Advance code / 1000.0 * state.Size
                    let spacing = state.CharSpace + (if code = 32 && font.Width = 1 then state.WordSpace else 0.0)
                    let device = Geometry.times tm state.Ctm
                    let text = font.Text code
                    if text <> "" then
                        let x = device.E + state.Rise * device.C
                        let y = device.F + state.Rise * device.D
                        glyphs.Add
                            { Text = text
                              X0 = x
                              X1 = x + advance * state.Scale * device.A
                              Y = y
                              Size = abs state.Size * sqrt (device.C * device.C + device.D * device.D)
                              Page = page
                              Format = format }
                    tm <- Geometry.times (Geometry.translate ((advance + spacing) * state.Scale) 0.0) tm
        let showItem (v: Value) =
            match v with
            | Value.Text bytes -> show bytes
            | Value.Number n -> tm <- Geometry.times (Geometry.translate (-n / 1000.0 * state.Size * state.Scale) 0.0) tm
            | _ -> ()
        let mutable reading = true
        while reading do
            match lexer.Read 0 with
            | Value.Keyword "" -> reading <- false
            | Value.Keyword operator ->
                match operator with
                | "q" -> saved.Push state
                | "Q" -> if saved.Count > 0 then state <- saved.Pop()
                | "cm" -> state <- { state with Ctm = Geometry.times (matrix ()) state.Ctm }
                | "m"
                | "l" -> point (num 1) (num 0)
                | "c" ->
                    point (num 5) (num 4)
                    point (num 3) (num 2)
                    point (num 1) (num 0)
                | "v"
                | "y" ->
                    point (num 3) (num 2)
                    point (num 1) (num 0)
                | "re" ->
                    point (num 3) (num 2)
                    point (num 3 + num 1) (num 2 + num 0)
                | "f"
                | "F"
                | "f*"
                | "B"
                | "B*"
                | "b"
                | "b*"
                | "S"
                | "s" ->
                    paint ()
                    forget ()
                | "n" -> forget ()
                | "BT" ->
                    tm <- Geometry.identity
                    tlm <- Geometry.identity
                | "Tf" ->
                    match operand 1 with
                    | Value.Name name -> state <- { state with Font = this.FontOf(resources, name); Size = num 0 }
                    | _ -> ()
                | "Td" -> move (num 1) (num 0)
                | "TD" ->
                    state <- { state with Leading = -(num 0) }
                    move (num 1) (num 0)
                | "Tm" ->
                    tlm <- matrix ()
                    tm <- tlm
                | "T*" -> move 0.0 (-state.Leading)
                | "TL" -> state <- { state with Leading = num 0 }
                | "Tc" -> state <- { state with CharSpace = num 0 }
                | "Tw" -> state <- { state with WordSpace = num 0 }
                | "Tz" -> state <- { state with Scale = num 0 / 100.0 }
                | "Ts" -> state <- { state with Rise = num 0 }
                | "Tj" -> showItem (operand 0)
                | "'" ->
                    move 0.0 (-state.Leading)
                    showItem (operand 0)
                | "\"" ->
                    state <- { state with WordSpace = num 2; CharSpace = num 1 }
                    move 0.0 (-state.Leading)
                    showItem (operand 0)
                | "TJ" ->
                    match operand 0 with
                    | Value.Array items -> List.iter showItem items
                    | _ -> ()
                | "Do" ->
                    // a form is a page within the page
                    match operand 0 with
                    | Value.Name name when depth < 8 ->
                        match Map.tryFind name (objects.Entries(objects.Get "XObject" resources)) with
                        | Some form ->
                            let entries = objects.Entries form
                            match objects.Get "Subtype" entries with
                            | Value.Name "Form" ->
                                match objects.Data form with
                                | Ok inner ->
                                    let own =
                                        match objects.Items(objects.Get "Matrix" entries) |> List.map number with
                                        | [ a; b; c; d; e; f ] -> { A = a; B = b; C = c; D = d; E = e; F = f }
                                        | _ -> Geometry.identity
                                    let inside = objects.Entries(objects.Get "Resources" entries)
                                    this.Run(
                                        inner,
                                        (if inside.IsEmpty then resources else inside),
                                        { state with Ctm = Geometry.times own state.Ctm },
                                        depth + 1)
                                | Error _ -> ()
                            | _ -> ()
                        | None -> ()
                    | _ -> ()
                | "ID" ->
                    // an image in the middle of the content: its bytes are not operators
                    let mutable i = lexer.At + 1
                    while i + 2 < content.Length
                          && not (content.[i] = byte 'E' && content.[i + 1] = byte 'I' && Bytes.isSpace content.[i - 1] && Bytes.isSpace content.[i + 2]) do
                        i <- i + 1
                    lexer.Move(i + 2)
                | _ -> ()
                operands.Clear()
            | value -> if operands.Count < 64 then operands.Add value

module Pdf =

    /// a text string of a PDF: UTF-16 or UTF-8 with its mark, else its own encoding, which is Latin-1 for what people type
    let private textString (v: Value) : string =
        match v with
        | Value.Text bytes when bytes.Length >= 2 && bytes.[0] = 0xFEuy && bytes.[1] = 0xFFuy -> Fonts.utf16 bytes 2
        | Value.Text bytes when bytes.Length >= 3 && bytes.[0] = 0xEFuy && bytes.[1] = 0xBBuy && bytes.[2] = 0xBFuy -> Encoding.UTF8.GetString(bytes, 3, bytes.Length - 3)
        | Value.Text bytes ->
            let text = StringBuilder()
            for b in bytes do text.Append(char b) |> ignore
            text.ToString()
        | _ -> ""

    /// "D:20260301103000+01'00'"
    let private time (v: Value) : int64 =
        let s = textString v
        if s.Length < 10 || not (s.StartsWith "D:") then 0L
        else
            let d = s.Substring(2).Replace("'", "")
            let part (at: int) (length: int) (otherwise: string) = if d.Length >= at + length then d.Substring(at, length) else otherwise
            let zone =
                let rest = if d.Length > 14 then d.Substring 14 else ""
                if rest.Length >= 5 && (rest.[0] = '+' || rest.[0] = '-') then rest.Substring(0, 3) + ":" + rest.Substring(3, 2) else "Z"
            let iso = part 0 4 "0000" + "-" + part 4 2 "01" + "-" + part 6 2 "01" + "T" + part 8 2 "00" + ":" + part 10 2 "00" + ":" + part 12 2 "00" + zone
            match Dates.parse iso with
            | ValueSome ms -> ms
            | ValueNone -> 0L

    /// LibreOffice writes "Name, date, " where the name belongs.
    let private authorOf (title: string) =
        let comma = title.IndexOf ", "
        if comma > 0 && comma + 2 < title.Length && Char.IsDigit title.[comma + 2] then title.Substring(0, comma) else title

    /// The pages in order, each with the resources it has or inherits.
    let private pages (objects: Objects) (root: Map<string, Value>) : (Map<string, Value> * Map<string, Value>) list =
        let found = ResizeArray<Map<string, Value> * Map<string, Value>>()
        let seen = HashSet<int>()
        let rec walk (node: Value) (inherited: Map<string, Value>) (depth: int) =
            let again =
                match node with
                | Value.Ref n -> not (seen.Add n)
                | _ -> false
            if not again && depth < 64 && found.Count < 20000 then
                let entries = objects.Entries node
                let resources =
                    let own = objects.Entries(objects.Get "Resources" entries)
                    if own.IsEmpty then inherited else own
                match objects.Get "Kids" entries with
                | Value.Array kids -> for kid in kids do walk kid resources (depth + 1)
                | _ -> if not entries.IsEmpty then found.Add((entries, resources))
        walk (match Map.tryFind "Pages" root with Some v -> v | None -> Value.Null) Map.empty 0
        List.ofSeq found

    let private content (objects: Objects) (page: Map<string, Value>) : byte[] =
        let parts =
            match Map.tryFind "Contents" page with
            | Some v ->
                match objects.Resolve v with
                | Value.Array items -> items
                | _ -> [ v ]
            | None -> []
        let all = ResizeArray<byte>()
        for part in parts do
            match objects.Data part with
            | Ok bytes ->
                all.AddRange bytes
                all.Add 10uy
            | Error _ -> ()
        all.ToArray()

    let private markup = [ "Highlight"; "Underline"; "Squiggly"; "StrikeOut"; "Caret"; "Text"; "FreeText" ]

    let private annotations (objects: Objects) (page: int) (entries: Map<string, Value>) : Annotation list =
        let numbers (v: Value) =
            objects.Items v |> List.map (fun n -> match objects.Resolve n with Value.Number x -> x | _ -> 0.0)
        let rec boxes (points: float list) =
            match points with
            | x1 :: y1 :: x2 :: y2 :: x3 :: y3 :: x4 :: y4 :: rest ->
                let left, right = min (min x1 x2) (min x3 x4), max (max x1 x2) (max x3 x4)
                let bottom, top = min (min y1 y2) (min y3 y4), max (max y1 y2) (max y3 y4)
                (left, bottom, right, top) :: boxes rest
            | _ -> []
        [ for item in objects.Items(objects.Get "Annots" entries) do
              let a = objects.Entries item
              let kind =
                  match objects.Get "Subtype" a with
                  | Value.Name n -> n
                  | _ -> ""
              if List.contains kind markup then
                  let quads = boxes (numbers (objects.Get "QuadPoints" a))
                  let rect =
                      match numbers (objects.Get "Rect" a) with
                      | [ x1; y1; x2; y2 ] -> [ min x1 x2, min y1 y2, max x1 x2, max y1 y2 ]
                      | _ -> []
                  yield
                      { Id = (match item with Value.Ref n -> n | _ -> -1)
                        Reply = (match Map.tryFind "IRT" a with Some(Value.Ref n) -> Some n | _ -> None)
                        Page = page
                        Kind = kind
                        Boxes = if quads.IsEmpty then rect else quads
                        Note =
                          { Author = authorOf (textString (objects.Get "T" a))
                            Body = (textString (objects.Get "Contents" a)).Replace("\r\n", "\n").Replace('\r', '\n').Trim()
                            Created = time (match objects.Get "CreationDate" a with Value.Null -> objects.Get "M" a | d -> d) }
                        State = textString (objects.Get "State" a) } ]

    // ---- from glyphs to lines ------------------------------------------------------------------

    /// Glyphs in the order they were painted, a new line where the baseline moves or the pen goes back: the order of painting is the reading order of the columns of a page.
    let private lines (glyphs: ResizeArray<Glyph>) : ResizeArray<Line> =
        let found = ResizeArray<Line>()
        for i in 0 .. glyphs.Count - 1 do
            let g = glyphs.[i]
            let continues =
                found.Count > 0
                && (let line = found.[found.Count - 1]
                    let last = line.Glyphs.[line.Glyphs.Count - 1]
                    g.Page = last.Page && abs (g.Y - last.Y) <= 0.5 * max g.Size last.Size && g.X0 >= last.X0 - 0.5 * g.Size)
            if continues then found.[found.Count - 1].Glyphs.Add g
            else found.Add { Glyphs = ResizeArray [ g ]; First = i }
        found

    /// the size most of the characters of some glyphs have, in half points
    let private sizeOf (glyphs: Glyph seq) : int =
        let counts = Dictionary<int, int>()
        for g in glyphs do
            if g.Text.Trim() <> "" then
                let half = int (g.Size * 2.0 + 0.5)
                counts.[half] <- (if counts.ContainsKey half then counts.[half] else 0) + 1
        counts |> Seq.fold (fun (best, most) pair -> if pair.Value > most then pair.Key, pair.Value else best, most) (0, 0) |> fst

    let private blank (line: Line) = line.Glyphs |> Seq.forall (fun g -> g.Text.Trim() = "")

    let private plainText (line: Line) =
        let text = StringBuilder()
        for g in line.Glyphs do text.Append(g.Text) |> ignore
        text.ToString().Trim()

    let private isBullet (c: char) =
        "•◦▪‣·∙●○■□–➢✓".IndexOf(c) >= 0 || (c >= '\uE000' && c <= '\uF8FF')

    /// How many glyphs the mark of a list item takes at the start of a line, and what stands for it in Markdown.
    let private marker (dots: Dictionary<int, ResizeArray<Dot>>) (line: Line) : (int * string) option =
        let text i = if i < line.Glyphs.Count then line.Glyphs.[i].Text else ""
        let gap i =
            i < line.Glyphs.Count
            && (text i).Trim() <> ""
            && line.Glyphs.[i].X0 - line.Glyphs.[i - 1].X1 > 0.17 * line.Glyphs.[i].Size
        let spaced i = i < line.Glyphs.Count && ((text i).Trim() = "" || gap i)
        let mutable first = 0
        while first < line.Glyphs.Count && (text first).Trim() = "" do first <- first + 1
        let skipSpaces (i: int) =
            let mutable k = i
            while k < line.Glyphs.Count && (text k).Trim() = "" do k <- k + 1
            k
        let drawn () =
            let g = line.Glyphs.[first]
            dots.ContainsKey g.Page
            && dots.[g.Page] |> Seq.exists (fun d -> d.X < g.X0 - 0.15 * g.Size && d.X > g.X0 - 3.0 * g.Size && d.Y > g.Y && d.Y < g.Y + 0.9 * g.Size)
        if first >= line.Glyphs.Count then None
        elif drawn () then Some(0, "- ")
        elif (text first).Length = 1 && isBullet (text first).[0] && spaced (first + 1) then Some(skipSpaces (first + 1), "- ")
        else
            let mutable k = first
            let mutable number = ""
            while k < line.Glyphs.Count && number.Length < 3 && (text k).Length = 1 && Char.IsDigit (text k).[0] do
                number <- number + text k
                k <- k + 1
            if number <> "" && (text k = "." || text k = ")") && spaced (k + 1) then Some(skipSpaces (k + 1), number + ". ")
            else None

    type private Paragraph =
        { Lines: ResizeArray<Line>
          Heading: int
          Code: bool
          Marker: (int * string) option }

    /// The usual distance of the baselines within a paragraph, per size.
    let private leading (all: ResizeArray<Line>) : Dictionary<int, float> =
        let gaps = Dictionary<int, Dictionary<int, int>>()
        for i in 1 .. all.Count - 1 do
            let a, b = all.[i - 1].Glyphs.[0], all.[i].Glyphs.[0]
            let size = sizeOf all.[i].Glyphs
            let gap = a.Y - b.Y
            if a.Page = b.Page && size = sizeOf all.[i - 1].Glyphs && gap > 0.0 && gap < 3.0 * b.Size then
                if not (gaps.ContainsKey size) then gaps.[size] <- Dictionary<int, int>()
                let tenth = int (gap * 2.0 + 0.5)
                gaps.[size].[tenth] <- (if gaps.[size].ContainsKey tenth then gaps.[size].[tenth] else 0) + 1
        let usual = Dictionary<int, float>()
        for pair in gaps do
            // the smallest of the frequent distances: paragraphs are further apart than their lines
            let most = pair.Value.Values |> Seq.max
            let smallest = pair.Value |> Seq.filter (fun g -> g.Value * 3 >= most) |> Seq.map (fun g -> g.Key) |> Seq.min
            // one wide distance seen once or twice says nothing about how lines follow each other
            if most >= 3 || float smallest <= 1.6 * float pair.Key then usual.[pair.Key] <- float smallest / 2.0
        usual

    let private isCode (line: Line) = line.Glyphs |> Seq.forall (fun g -> g.Format.Code || g.Text.Trim() = "")

    let private ink (line: Line) =
        let mutable first = 0
        let mutable last = line.Glyphs.Count - 1
        while first < last && line.Glyphs.[first].Text.Trim() = "" do first <- first + 1
        while last > first && line.Glyphs.[last].Text.Trim() = "" do last <- last - 1
        first, last

    let private firstWordWidth (line: Line) =
        let first, last = ink line
        let mutable i = first
        while i < last
              && line.Glyphs.[i + 1].Text.Trim() <> ""
              && line.Glyphs.[i + 1].X0 - line.Glyphs.[i].X1 <= 0.17 * line.Glyphs.[i].Size do
            i <- i + 1
        line.Glyphs.[i].X1 - line.Glyphs.[first].X0

    /// Where the column of a line ends on the right: the furthest any line reaches that starts about where it does.
    let private columns (all: ResizeArray<Line>) : Line -> float =
        let reach = Dictionary<int, float>()
        let key (line: Line) = line.Glyphs.[0].Page * 4096 + int (line.Glyphs.[0].X0 / 12.0)
        for line in all do
            let k, x = key line, line.Glyphs.[snd (ink line)].X1
            if not (reach.ContainsKey k) || reach.[k] < x then reach.[k] <- x
        fun line ->
            let k = key line
            let mutable edge = 0.0
            for near in k - 2 .. k + 2 do
                if reach.ContainsKey near then edge <- max edge reach.[near]
            edge

    let private dividesWord (before: Line) (after: Line) =
        let here, next = plainText before, plainText after
        here.Length > 1 && (here.[here.Length - 1] = '-' || here.[here.Length - 1] = '\u00AD')
        && Char.IsLetter here.[here.Length - 2] && next <> "" && Char.IsLower next.[0]

    let private paragraphs (dots: Dictionary<int, ResizeArray<Dot>>) (all: ResizeArray<Line>) : ResizeArray<Paragraph> =
        let body = sizeOf (seq { for line in all do yield! line.Glyphs })
        let headings =
            [ for line in all do
                  let size = sizeOf line.Glyphs
                  if float size >= float body * 1.15 && (plainText line).Length <= 160 then yield size ]
            |> List.distinct
            |> List.sortDescending
        let usual = leading all
        let edge = columns all
        let found = ResizeArray<Paragraph>()
        for line in all do
            let size = sizeOf line.Glyphs
            let heading =
                match List.tryFindIndex ((=) size) headings with
                | Some i when (plainText line).Length <= 160 -> min 6 (i + 1)
                | _ -> 0
            let code = heading = 0 && isCode line
            let mark = if heading > 0 || code then None else marker dots line
            // a line that left room for the next word was ended on purpose.  A column beside wider text leaves that room too, so something else has to say so as well
            let ended (last: Line) =
                let a, b = last.Glyphs.[fst (ink last)], line.Glyphs.[fst (ink line)]
                let z = last.Glyphs.[snd (ink last)]
                let room = edge last
                not (dividesWord last line)
                && not (Char.IsLower (plainText line).[0])
                && z.X1 + firstWordWidth line + 0.8 * a.Size < room
                && (".!?:".IndexOf(z.Text.[z.Text.Length - 1]) >= 0
                    || abs (a.X0 - b.X0) > 2.0
                    || z.Format <> b.Format
                    || z.X1 - a.X0 < 0.35 * (room - a.X0))
            // over a column or a page break: a sentence that goes on
            let goesOn (last: Line) =
                let before, after = plainText last, plainText line
                before <> "" && after <> "" && ".!?:".IndexOf(before.[before.Length - 1]) < 0 && Char.IsLower after.[0]
            let joins =
                found.Count > 0 && mark.IsNone
                && (let previous = found.[found.Count - 1]
                    let last = previous.Lines.[previous.Lines.Count - 1]
                    let a, b = last.Glyphs.[0], line.Glyphs.[0]
                    let gap = a.Y - b.Y
                    let limit = if usual.ContainsKey size then usual.[size] * 1.25 else 1.5 * b.Size
                    if code || previous.Code then code && previous.Code
                    elif previous.Heading <> heading || sizeOf last.Glyphs <> size then false
                    elif a.Page = b.Page && gap > 0.0 then gap <= limit && (heading > 0 || not (ended last))
                    else goesOn last)
            if joins then found.[found.Count - 1].Lines.Add line
            else found.Add { Lines = ResizeArray [ line ]; Heading = heading; Code = code; Marker = mark }
        found

    // ---- from paragraphs to Markdown ------------------------------------------------------------

    /// The pieces of a paragraph: its glyphs with the spaces the page left between them, the lines joined, words that were divided put together, and the marks of the comments.
    let private pieces (paragraph: Paragraph) (marks: Dictionary<int, ResizeArray<string * bool>>) : Piece list =
        let out = ResizeArray<Piece>()
        let text = StringBuilder()
        let mutable format = Inline.plain
        let flush () =
            if text.Length > 0 then
                out.Add(Piece.Run(text.ToString(), format))
                text.Clear() |> ignore
        let put (t: string) (f: Format) =
            if f <> format && t.Trim() <> "" then
                flush ()
                format <- f
            text.Append(t) |> ignore
        let endsWithSpace () = text.Length > 0 && text.[text.Length - 1] = ' '
        let mark (index: int) (start: bool) =
            if marks.ContainsKey index then
                for id, isStart in marks.[index] do
                    if isStart = start then
                        flush ()
                        out.Add(Piece.Mark(id, start))
        // the line before ends in the middle of a word
        let mutable divided = false
        for n in 0 .. paragraph.Lines.Count - 1 do
            let line = paragraph.Lines.[n]
            let skip =
                match paragraph.Marker with
                | Some(count, _) when n = 0 -> count
                | _ -> 0
            if n > 0 && not divided && not (endsWithSpace ()) then put " " format
            divided <- n + 1 < paragraph.Lines.Count && dividesWord line paragraph.Lines.[n + 1]
            let last = snd (ink line)
            for i in skip .. last do
                let g = line.Glyphs.[i]
                if i > skip then
                    let previous = line.Glyphs.[i - 1]
                    if g.X0 - previous.X1 > 0.17 * g.Size && g.Text <> " " && not (endsWithSpace ()) then put " " format
                mark (line.First + i) true
                if not (divided && i = last) && not (g.Text = " " && endsWithSpace ()) then
                    put g.Text (if paragraph.Heading > 0 then { g.Format with Bold = false } else g.Format)
                mark (line.First + i) false
        flush ()
        List.ofSeq out

    /// Lines of code as they stand: the indentation and the spaces are where the glyphs are.
    let private listing (paragraph: Paragraph) (marks: Dictionary<int, ResizeArray<string * bool>>) : string list * Spot list =
        let margin = paragraph.Lines |> Seq.map (fun line -> line.Glyphs.[0].X0) |> Seq.min
        let spots = ResizeArray<Spot>()
        let written =
            [ for n in 0 .. paragraph.Lines.Count - 1 do
                  let line = paragraph.Lines.[n]
                  let text = StringBuilder()
                  let mutable pen = margin
                  for i in 0 .. line.Glyphs.Count - 1 do
                      let g = line.Glyphs.[i]
                      let width = g.X1 - g.X0
                      if width > 0.0 then
                          for _ in 1 .. min 200 (int ((g.X0 - pen) / width + 0.5)) do text.Append(' ') |> ignore
                      let note (start: bool) =
                          if marks.ContainsKey(line.First + i) then
                              for id, isStart in marks.[line.First + i] do
                                  if isStart = start then spots.Add { Id = id; Start = start; Line = n + 1; Col = text.Length }
                      note true
                      text.Append(g.Text) |> ignore
                      note false
                      pen <- g.X1
                  yield text.ToString().TrimEnd() ]
        "```" :: written @ [ "```" ], List.ofSeq spots

    /// The annotations as places among the glyphs: the first and the last one each covers.
    let private covered (glyphs: ResizeArray<Glyph>) (all: ResizeArray<Line>) (a: Annotation) : (int * int) option =
        let inside (g: Glyph) =
            let x, y = (g.X0 + g.X1) / 2.0, g.Y + g.Size * 0.3
            a.Boxes |> List.exists (fun (left, bottom, right, top) -> x >= left - 1.0 && x <= right + 1.0 && y >= bottom && y <= top)
        let exact =
            match a.Kind with
            | "Text"
            | "FreeText"
            | "Caret" -> None
            | _ ->
                let mutable first = -1
                let mutable last = -1
                for i in 0 .. glyphs.Count - 1 do
                    if glyphs.[i].Page = a.Page && inside glyphs.[i] then
                        if first < 0 then first <- i
                        last <- i
                if first < 0 then None else Some(first, last)
        exact
        |> Option.orElseWith (fun () ->
            // a note beside the text stands on the line next to it
            match a.Boxes with
            | (left, _, _, top) :: _ ->
                let mutable best : Line voption = ValueNone
                let mutable distance = 1.0e9
                for line in all do
                    let g = line.Glyphs.[0]
                    if g.Page = a.Page && not (blank line) then
                        let right = line.Glyphs.[line.Glyphs.Count - 1].X1
                        let across = if left < g.X0 then g.X0 - left elif left > right then left - right else 0.0
                        let d = abs (g.Y + g.Size * 0.5 - top) * 4.0 + across
                        if d < distance then
                            distance <- d
                            best <- ValueSome line
                match best with
                | ValueSome line -> Some(line.First, line.First + line.Glyphs.Count - 1)
                | ValueNone -> None
            | [] -> None)

    let private wish (kind: string) =
        match kind with
        | "StrikeOut" -> Wish.Remove
        | "Caret" -> Wish.Add
        | _ -> Wish.Change

    let private write (glyphs: ResizeArray<Glyph>) (dots: ResizeArray<Dot>) (found: Annotation list) : Document =
        let all = lines glyphs
        let visible = ResizeArray<Line>()
        for line in all do
            if not (blank line) then visible.Add line
        // replies and states hang on the annotation they answer; a comment is one that answers none
        let byId = found |> List.fold (fun m a -> Map.add a.Id a m) Map.empty
        let rec head (depth: int) (a: Annotation) =
            match a.Reply |> Option.bind (fun id -> Map.tryFind id byId) with
            | Some parent when depth < 64 -> head (depth + 1) parent
            | _ -> a
        let threads =
            found
            |> List.filter (fun a -> a.Reply.IsNone)
            |> List.choose (fun a ->
                let answers = found |> List.filter (fun r -> r.Reply.IsSome && (head 0 r).Id = a.Id)
                let body =
                    match a.Note.Body, a.Kind with
                    | "", "StrikeOut" -> "Remove this."
                    | text, _ -> text
                // a highlight without a word says nothing to whoever revises
                if body = "" then None
                else Some({ a with Note = { a.Note with Body = body } }, answers))
        let marks = Dictionary<int, ResizeArray<string * bool>>()
        let note (index: int) (id: string) (start: bool) =
            if not (marks.ContainsKey index) then marks.[index] <- ResizeArray()
            marks.[index].Add((id, start))
        threads
        |> List.iteri (fun i (a, _) ->
            match covered glyphs all a with
            | Some(first, last) ->
                note first (string i) true
                note last (string i) false
            | None -> ())
        let sheet = Sheet()
        let perPage = Dictionary<int, ResizeArray<Dot>>()
        for d in dots do
            if not (perPage.ContainsKey d.Page) then perPage.[d.Page] <- ResizeArray()
            perPage.[d.Page].Add d
        let parts = paragraphs perPage visible
        // where the items of the levels above start, and how wide their marks are: what is under an item is indented by that
        let mutable levels : (float * int) list = []
        for k in 0 .. parts.Count - 1 do
            let part = parts.[k]
            let written, spots =
                if part.Code then listing part marks else Inline.write false (pieces part marks)
            let item (p: Paragraph) = p.Marker.IsSome
            if k > 0 && not (item part && item parts.[k - 1]) then sheet.Add ""
            if part.Heading > 0 then
                levels <- []
                sheet.Put(String('#', part.Heading) + " ", "", written, spots)
            else
                match part.Marker with
                | Some(_, prefix) ->
                    // an item further to the right is one level further in
                    let x = part.Lines.[0].Glyphs.[0].X0
                    let above = levels |> List.filter (fun (left, _) -> left < x - 2.0)
                    let indent = String(' ', above |> List.sumBy snd)
                    levels <- above @ [ x, prefix.Length ]
                    sheet.Put(indent + prefix, indent + String(' ', prefix.Length), written, spots)
                | None ->
                    levels <- []
                    let written, spots = if part.Code then written, spots else Inline.protect (written, spots)
                    sheet.Put("", "", written, spots)
        let remarks =
            threads
            |> List.mapi (fun i (a, answers) ->
                let from, to' =
                    match sheet.Place(string i) with
                    | Some found -> found
                    | None -> Pos.zero, Pos.zero
                { Wish = wish a.Kind
                  Note = a.Note
                  Replies = [ for r in answers do if r.State = "" && r.Note.Body <> "" then yield r.Note ]
                  Done = answers |> List.exists (fun r -> r.State = "Completed" || r.State = "Accepted") || a.State = "Completed" || a.State = "Accepted"
                  From = from
                  To = to' })
        { Lines = sheet.Lines; Remarks = remarks }

    /// Read a PDF file.
    let read (data: byte[]) : Result<Document, string> =
        if data.Length < 8 || not (Bytes.at data (max 0 (Bytes.find data 0 "%PDF-")) "%PDF-") then Error "not a PDF file"
        else
            let objects = Objects data
            let trailers = objects.Open()
            if trailers |> List.exists (fun t -> t.ContainsKey "Encrypt") then Error "the PDF is encrypted, which is not read"
            else
                let root =
                    trailers
                    |> List.tryPick (fun t -> Map.tryFind "Root" t)
                    |> Option.map objects.Entries
                    |> Option.filter (fun r -> not r.IsEmpty)
                    |> Option.orElseWith (fun () ->
                        objects.All
                        |> Seq.tryPick (fun v ->
                            let entries = objects.Entries v
                            match Map.tryFind "Type" entries with
                            | Some(Value.Name "Catalog") -> Some entries
                            | _ -> None))
                match root with
                | None -> Error "the PDF has no pages that can be found"
                | Some root ->
                    let glyphs = ResizeArray<Glyph>()
                    let dots = ResizeArray<Dot>()
                    let painter = Painter(objects, glyphs, dots)
                    let notes = ResizeArray<Annotation>()
                    pages objects root
                    |> List.iteri (fun i (page, resources) ->
                        painter.Page(i, content objects page, resources)
                        notes.AddRange(annotations objects i page))
                    if glyphs.Count = 0 then Error "the PDF holds no text that can be read (a scanned page is a picture and needs text recognition)"
                    else Ok(write glyphs dots (List.ofSeq notes))
