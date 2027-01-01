/// One layout for screen and paper: a document set at a width into boxes (runs of text that know their place in the source, fills, and objects left to whoever knows their kind), and those cut into
/// pages.  What a layout cannot know itself, the widths of text and the sizes of objects, is handed in by the `Host`.  Lengths are whatever unit the host measures in: pixels on a screen, points on
/// paper.
module FSharp.Wasm.Info.Flow

open System
open System.Collections.Generic
open FSharp.Wasm.Edit
open FSharp.Wasm.Graph

[<Struct>]
type Face = { Bold: bool; Italic: bool; Mono: bool }

[<Struct>]
type Rect = { X: float; Y: float; W: float; H: float }

/// What a box is for; who draws it says which colour that is.
[<RequireQualifiedAccess>]
type Ink =
    | Body
    | Muted
    | Strong
    | Link
    | Code
    /// Behind a code block or the front matter.
    | Panel
    /// The bar of a quote.
    | Bar
    /// A rule, the line under a heading or a row of a table.
    | Line
    /// A colour of a drawing's own, `0xRRGGBB`.
    | Rgb of int

[<Struct>]
type Point = { X: float; Y: float }

/// A step of the outline of a shape.
type Segment =
    | MoveTo of Point
    | LineTo of Point
    | CurveTo of first: Point * second: Point * upTo: Point
    | Close

/// The form of a box: a writer that has it draws it with its own means (a scene, SVG), one that draws paths takes `outline`.
[<RequireQualifiedAccess>]
type Form =
    | Rectangle of radius: float
    | Ellipse
    | Diamond

/// The path around a form in `r`.
let outline (form: Form) (r: Rect) : Segment[] =
    let at (x: float) (y: float) = { X = r.X + r.W * x; Y = r.Y + r.H * y }
    match form with
    | Form.Ellipse ->
        // a quarter of it as one cubic: how far its handles stand, in halves of a side
        let k = 0.5 * 0.5523
        [| MoveTo(at 1.0 0.5)
           CurveTo(at 1.0 (0.5 + k), at (0.5 + k) 1.0, at 0.5 1.0)
           CurveTo(at (0.5 - k) 1.0, at 0.0 (0.5 + k), at 0.0 0.5)
           CurveTo(at 0.0 (0.5 - k), at (0.5 - k) 0.0, at 0.5 0.0)
           CurveTo(at (0.5 + k) 0.0, at 1.0 (0.5 - k), at 1.0 0.5)
           Close |]
    | Form.Diamond -> [| MoveTo(at 0.5 0.0); LineTo(at 1.0 0.5); LineTo(at 0.5 1.0); LineTo(at 0.0 0.5); Close |]
    | Form.Rectangle c when c > 0.0 ->
        let k = c * 0.4477
        let x0, y0, x1, y1 = r.X, r.Y, r.X + r.W, r.Y + r.H
        let p (x: float) (y: float) = { X = x; Y = y }
        [| MoveTo(p (x0 + c) y0)
           LineTo(p (x1 - c) y0)
           CurveTo(p (x1 - k) y0, p x1 (y0 + k), p x1 (y0 + c))
           LineTo(p x1 (y1 - c))
           CurveTo(p x1 (y1 - k), p (x1 - k) y1, p (x1 - c) y1)
           LineTo(p (x0 + c) y1)
           CurveTo(p (x0 + k) y1, p x0 (y1 - k), p x0 (y1 - c))
           LineTo(p x0 (y0 + c))
           CurveTo(p x0 (y0 + k), p (x0 + k) y0, p (x0 + c) y0)
           Close |]
    | Form.Rectangle _ -> [| MoveTo(at 0.0 0.0); LineTo(at 1.0 0.0); LineTo(at 1.0 1.0); LineTo(at 0.0 1.0); Close |]

/// The way of a link as a path writer draws it: the line up to where the head starts, and the head, a triangle whose tip is the last point.
let arrow (length: float) (points: Point[]) : Point[] * Point[] =
    let tip = points.[points.Length - 1]
    let back = points.[points.Length - 2]
    let dx, dy = tip.X - back.X, tip.Y - back.Y
    let far = sqrt (dx * dx + dy * dy)
    if far <= 0.0 then points, [||]
    else
        let long = min length (far * 0.8)
        let ux, uy = dx / far, dy / far
        let bx, by, half = tip.X - ux * long, tip.Y - uy * long, long * 0.45
        let line = Array.copy points
        line.[line.Length - 1] <- { X = bx; Y = by }
        line, [| tip; { X = bx - uy * half; Y = by + ux * half }; { X = bx + uy * half; Y = by - ux * half } |]

/// Where the boxes of a diagram stand and how its links run, from (0, 0): the top left of each box, for each link the points of its way (none: it is not drawn), and the size of the whole.
type Arrangement = { At: Point[]; Ways: Point[][]; Width: float; Height: float }

/// A layout of a graph: whether it runs from left to right, the sizes of the boxes, the links as pairs of their places.
type Arrange = bool -> struct (float * float)[] -> struct (int * int)[] -> Arrangement voption

[<Struct>]
type Paint = { Fill: Ink voption; Stroke: Ink voption; Width: float }

/// Where a box comes from: the element by its path from the block, and for text the unit of its own text it starts at, and the place of that in the source (`Line` -1: it has none).
[<Struct>]
type Source = { At: Path; Offset: int; Line: int; Col: int }

/// Text of one face on a row.
type Run =
    { X: float
      Y: float
      H: float
      /// How far it is turned: radians clockwise about its start on the baseline (`X`, `Y + H / 2 + 0.35 Size`); 0 is level, which all text of a layout is.  A drawing turns the title of an axis.
      Angle: float
      Text: string
      Face: Face
      Size: float
      Ink: Ink
      Strike: bool
      /// Where it leads, "" for text that is no link.
      Link: string
      From: Source }

type Box =
    | Run of Run
    | Fill of Rect * Ink
    /// A picture, a task box (a list `item` with `task`): drawn by whoever knows the element's kind.
    | Object of Rect * element: Element * from: Source
    /// An outline, filled, stroked or both: what a drawing is made of beside runs and fills.
    | Shape of Segment[] * Paint
    /// The outline of a box.
    | Figure of Form * Rect * Paint
    /// A line through these points with a head at the last: how a link of a diagram runs.
    | Arrow of Point[] * Ink

/// What a layout is handed: `Advances face size text` is the distance of each unit of the text from its start (one longer than the text), `Size` the natural size of an object that is there,
/// `Draw` the boxes of an object (a chart) at a width and a height, from its own top left corner, where whoever lays out can draw it; otherwise it stays an `Object`.
type Host =
    { Advances: Face -> float -> string -> float[]
      Size: Element -> struct (float * float) voption
      Draw: Element -> float -> float -> Box[] voption
      /// A layout of a graph, from whoever has one; without it a diagram is set one box under the other.
      Arrange: Arrange }

let private points (segment: Segment) =
    match segment with
    | MoveTo p
    | LineTo p -> [ p ]
    | CurveTo(a, b, c) -> [ a; b; c ]
    | Close -> []

/// The top and the bottom of a box (of a shape: of its points, the handles of its curves among them).
let bounds (box: Box) : struct (float * float) =
    match box with
    | Box.Run r -> struct (r.Y, r.Y + r.H)
    | Fill(r, _)
    | Figure(_, r, _)
    | Object(r, _, _) -> struct (r.Y, r.Y + r.H)
    | Shape(segments, _) ->
        let ys = [ for s in segments do for p in points s -> p.Y ]
        if ys.IsEmpty then struct (0.0, 0.0) else struct (List.min ys, List.max ys)
    | Arrow(way, _) ->
        let ys = way |> Array.map (fun (p: Point) -> p.Y)
        if ys.Length = 0 then struct (0.0, 0.0) else struct (Array.min ys, Array.max ys)

// every point of a box through `point`, every length times `k`
let private mapped (point: Point -> Point) (k: float) (box: Box) : Box =
    let rect (r: Rect) =
        let at = point { X = r.X; Y = r.Y }
        { X = at.X; Y = at.Y; W = r.W * k; H = r.H * k }
    match box with
    | Box.Run r ->
        let at = point { X = r.X; Y = r.Y }
        Box.Run { r with X = at.X; Y = at.Y; H = r.H * k; Size = r.Size * k }
    | Fill(r, ink) -> Fill(rect r, ink)
    | Object(r, e, from) -> Object(rect r, e, from)
    | Figure(form, r, paint) ->
        let form = match form with Form.Rectangle corner -> Form.Rectangle(corner * k) | other -> other
        Figure(form, rect r, { paint with Width = paint.Width * k })
    | Shape(segments, paint) ->
        let moved =
            segments
            |> Array.map (function
                | MoveTo p -> MoveTo(point p)
                | LineTo p -> LineTo(point p)
                | CurveTo(a, b, c) -> CurveTo(point a, point b, point c)
                | Close -> Close)
        Shape(moved, { paint with Width = paint.Width * k })
    | Arrow(way, ink) -> Arrow(Array.map point way, ink)

/// The box moved.
let move (dx: float) (dy: float) (box: Box) : Box = mapped (fun p -> { X = p.X + dx; Y = p.Y + dy }) 1.0 box

/// A block as set, from its own top: what it draws, where it may be cut across pages, what stands again after a cut (the head of a table), and whether it stays with what follows.
type Block =
    { Boxes: Box[]
      Height: float
      Cuts: float[]
      Head: Box[]
      HeadHeight: float
      Keep: bool
      NewPage: bool
      /// A `page`: nothing else goes on the sheet it is on.
      Sheet: bool }

/// The space between two blocks at a size of text.
let gap (size: float) : float = size * 0.7

// a length that no eye sees: the slack of a comparison of sums
[<Literal>]
let private tie = 0.001

// the products are whole numbers where they are meant to be, whatever the width of the arithmetic
let private whole (v: float) = Math.Floor(v + tie)

/// The height of a row of text of a size.
let rowHeight (size: float) : float = whole (size * 1.6)

/// Text of one look as it is broken into rows.
type private Piece =
    { Text: string
      Face: Face
      Strike: bool
      Code: bool
      Link: string
      /// A picture element, its text is then the description.
      Picture: Element voption
      From: Source }

let private placeOf (e: Element) : struct (int * int) =
    match e.Origin with
    | ValueSome o -> struct (o.Line, o.Col)
    | ValueNone -> struct (-1, 0)

let private child (at: Path) (i: int) : Path = at @ [ i ]

/// What stands in a paragraph, a heading or a cell; a soft line end is a space, a hard one "\n".
let private pieces (at: Path) (kids: Element list) : Piece list =
    kids
    |> List.mapi (fun i e ->
        let struct (line, col) = placeOf e
        let picture = if e.Kind = Kind.Image then ValueSome e else ValueNone
        let words =
            if e.Kind = Kind.Break then (if Element.flag "hard" e then "\n" else " ")
            elif e.Kind = Kind.Image || e.Kind = Kind.Field then Element.plainText e
            else Element.str "text" e
        { Text = words
          Picture = picture
          Face = { Bold = Element.flag "bold" e; Italic = Element.flag "italic" e; Mono = Element.flag "code" e }
          Code = Element.flag "code" e
          Strike = Element.flag "strike" e
          Link = Element.str "link" e
          From = { At = child at i; Offset = 0; Line = line; Col = col } })

/// The pieces of "Label: value" at its first ": ", the value empty where there is none.
let private splitLabel (runs: Piece list) : Piece list * Piece list =
    let rec split (before: Piece list) (rest: Piece list) =
        match rest with
        | [] -> List.rev before, []
        | piece :: after ->
            match piece.Text.IndexOf ": " with
            | -1 -> split (piece :: before) after
            | at ->
                let from = piece.From
                let value = { piece with Text = piece.Text.Substring(at + 2); From = { from with Offset = from.Offset + at + 2; Col = from.Col + at + 2 } }
                List.rev ({ piece with Text = piece.Text.Substring(0, at) } :: before), value :: after
    split [] runs

/// The state of setting one block.
type private Setter(host: Host, size: float, centred: bool) =
    let boxes = ResizeArray<Box>()
    let cuts = ResizeArray<float>()
    // the head of the table that the block is, which stands again after a cut
    let head = ResizeArray<Box>()
    // the run that words of the same look go on with, by its place in `boxes`
    let mutable last = -1
    let mutable cutting = true

    let cut (y: float) = if cutting then cuts.Add y

    let text (run: Run) =
        last <- boxes.Count
        boxes.Add(Box.Run run)

    let width (face: Face) (px: float) (s: string) = (host.Advances face px s).[s.Length]

    /// How large an object is set in a row of `w`; none while it is not there.
    let sizeOf (e: Element) (w: float) : struct (float * float) voption =
        match host.Size e with
        | ValueSome(struct (nw, nh)) when nw > 0.0 && nh > 0.0 ->
            let pw = min nw w
            ValueSome(struct (pw, nh * pw / nw))
        | _ -> ValueNone

    /// Move what was set from box `from` on so that each of its rows stands at the end or in the middle of `w`.
    member private _.Align(from: int, align: string, x: float, w: float) =
        let share = match align with "end" -> 1.0 | "middle" -> 0.5 | _ -> 0.0
        if share > 0.0 then
            let reach = Dictionary<float, float>()
            let reaches (y: float) (right: float) =
                match reach.TryGetValue y with
                | true, most when most >= right -> ()
                | _ -> reach.[y] <- right
            for i in from .. boxes.Count - 1 do
                match boxes.[i] with
                | Box.Run r -> reaches r.Y (r.X + width r.Face r.Size (r.Text.TrimEnd()))
                | Object(r, _, _) -> reaches r.Y (r.X + r.W)
                | Fill _
                | Figure _
                | Arrow _
                | Shape _ -> ()
            let shift (y: float) = max 0.0 (x + w - reach.[y]) * share
            for i in from .. boxes.Count - 1 do
                match boxes.[i] with
                | Box.Run r -> boxes.[i] <- Box.Run { r with X = r.X + shift r.Y }
                | Object(r, e, source) -> boxes.[i] <- Object({ r with X = r.X + shift r.Y }, e, source)
                | Fill _
                | Figure _
                | Arrow _
                | Shape _ -> ()
            last <- -1

    /// Words of one block of a document, aligned as it asks.
    member private this.Aligned(node: Element, runs: Piece list, x: float, y: float, w: float, px: float, bold: bool, ink: Ink) : float =
        let from = boxes.Count
        let bottom = this.Words(runs, x, y, w, px, bold, false, ink)
        this.Align(from, Element.str "align" node, x, w)
        bottom

    /// A list of "Label: value" items as two columns.
    member private this.Fields(at: Path, items: Element list, x: float, y: float, w: float, ink: Ink) : float =
        let rows =
            items
            |> List.mapi (fun i item ->
                let runs =
                    item.Kids
                    |> List.mapi (fun k kid -> if kid.Kind = Kind.Paragraph then pieces (child (child at i) k) kid.Kids else [])
                    |> List.concat
                splitLabel runs)
        let widest = rows |> List.fold (fun most (label, _) -> max most (this.Natural(label, size, true))) 0.0
        let column = min (w * 0.4) (widest + size * 2.0)
        rows
        |> List.fold (fun top (label, value) ->
            let outer = cutting
            cutting <- false
            let a = this.Words(label, x, top, column - size, size, true, false, ink)
            let b = if value.IsEmpty then a else this.Words(value, x + column, top, w - column, size, false, false, ink)
            cutting <- outer
            let bottom = max a b
            cut bottom
            bottom + size * 0.25) y
        |> fun under -> if rows.IsEmpty then under else under - size * 0.25

    /// Words and spaces of the pieces from `(x0, y0)` within `w`; returns the y under the last row.
    member this.Words(runs: Piece list, x0: float, y0: float, w: float, px: float, bold: bool, mono: bool, ink: Ink) : float =
        let lh = rowHeight px
        let mutable x = x0
        let mutable y = y0
        // an object makes its row as high as it is
        let mutable rowH = lh
        // what fits exactly stays on its row, whatever the rounding of the host's widths
        let full = x0 + w + tie
        let newline () =
            cut (y + rowH)
            x <- x0
            y <- y + rowH
            rowH <- lh
        let words (piece: Piece) =
            let face = { Bold = bold || piece.Face.Bold; Italic = piece.Face.Italic; Mono = mono || piece.Face.Mono }
            let ink =
                if piece.Link <> "" then Ink.Link
                elif piece.Picture.IsSome then Ink.Muted
                elif piece.Code then Ink.Code
                elif piece.Face.Bold then Ink.Strong
                else ink
            let s = piece.Text
            let emit (from: int) (upTo: int) =
                let words = s.Substring(from, upTo - from)
                let col = piece.From.Col + from
                // the words of one run on one row are one piece of text
                let joined =
                    if last < 0 || last <> boxes.Count - 1 then false
                    else
                        match boxes.[last] with
                        | Box.Run r when r.Y = y && r.From.Line = piece.From.Line && r.Face = face && r.Size = px && r.Ink = ink && r.From.Col + r.Text.Length = col
                                         && r.Strike = piece.Strike && r.Link = piece.Link ->
                            boxes.[last] <- Box.Run { r with Text = r.Text + words }
                            true
                        | _ -> false
                if not joined then
                    text
                        { X = x; Y = y; H = lh; Angle = 0.0; Text = words; Face = face; Size = px; Ink = ink; Strike = piece.Strike; Link = piece.Link
                          From = { piece.From with Offset = from; Col = col } }
                x <- x + width face px words
            let mutable i = 0
            while i < s.Length do
                let space = s.[i] = ' '
                let mutable j = i + 1
                while j < s.Length && (s.[j] = ' ') = space do j <- j + 1
                let xs = host.Advances face px (s.Substring(i, j - i))
                let token = xs.[j - i]
                if space then
                    // the spaces that a wrap would put at the start of a row are dropped
                    if x > x0 || y = y0 then emit i j
                else
                    if x > x0 && x + token > full then newline ()
                    // a word that is wider than the row is cut, never inside a surrogate pair
                    let mutable a = i
                    while a < j do
                        let mutable b = a + 1
                        while b < j && (x + xs.[b + 1 - i] - xs.[a - i] <= full || Char.IsLowSurrogate s.[b]) do b <- b + 1
                        emit a b
                        a <- b
                        if a < j then newline ()
                i <- j
        for piece in runs do
            match piece.Picture with
            | ValueNone -> if piece.Text = "\n" then newline () else words piece
            | ValueSome picture ->
                match sizeOf picture w with
                | ValueSome(struct (pw, ph)) ->
                    if x > x0 && x + pw > full then newline ()
                    boxes.Add(Object({ X = x; Y = y; W = pw; H = ph }, picture, piece.From))
                    x <- x + pw
                    rowH <- max rowH ph
                | ValueNone ->
                    words (if piece.Text = "" then { piece with Text = "image"; From = { piece.From with Line = -1 } } else piece)
        cut (y + rowH)
        y + rowH

    /// Lines as they are, in the monospace face on a panel.
    member this.Pre(at: Path, leaves: Element list, source: int -> int voption, x: float, y: float, w: float, ink: Ink) : float =
        let lines, firstLine =
            match leaves with
            | [] -> [||], -1
            | leaf :: _ -> (Element.plainText (Element.node Kind.Doc [] leaves)).Split('\n'), (let struct (line, _) = placeOf leaf in line)
        let panel = boxes.Count
        boxes.Add(Fill({ X = x; Y = y; W = w; H = 0.0 }, Ink.Panel))
        let mutable top = y + 8.0
        let mutable line = firstLine
        let mutable offset = 0
        for s in lines do
            let col =
                match (if line >= 0 then source line else ValueNone) with
                | ValueSome length -> max 0 (length - s.Length)
                | ValueNone -> 0
            let piece =
                { Text = s; Face = { Bold = false; Italic = false; Mono = false }; Strike = false; Code = false; Link = ""; Picture = ValueNone
                  From = { At = child at 0; Offset = offset; Line = line; Col = col } }
            top <- this.Words([ piece ], x + 10.0, top, w - 20.0, size - 1.0, false, true, ink)
            offset <- offset + s.Length + 1
            if line >= 0 then line <- line + 1
        boxes.[panel] <- Fill({ X = x; Y = y; W = w; H = top + 8.0 - y }, Ink.Panel)
        top + 8.0

    member private _.Natural(runs: Piece list, px: float, bold: bool) : float =
        runs
        |> List.sumBy (fun r ->
            // in a table a picture asks for no more than a column of a reasonable width
            match (match r.Picture with ValueSome p -> sizeOf p 240.0 | ValueNone -> ValueNone) with
            | ValueSome(struct (pw, _)) -> pw
            | ValueNone -> width { Bold = bold || r.Face.Bold; Italic = r.Face.Italic; Mono = r.Face.Mono } px r.Text)

    /// The first row is the header; a cut is between rows, and the header stands again after it.
    member private this.Table(at: Path, all: Element list, x: float, y: float, w: float, ink: Ink) : float =
        match all |> List.mapi (fun r row -> row.Kids |> List.mapi (fun c cell -> pieces (child (child at r) c) cell.Kids)) with
        | [] -> y
        | [] :: _ -> y
        | header :: rows ->
            let columns = header.Length
            let natural : float[] = Array.create columns 24.0
            let measure (bold: bool) (row: Piece list list) =
                row |> List.iteri (fun i cell -> if i < columns then natural.[i] <- max natural.[i] (this.Natural(cell, size, bold) + 16.0))
            measure true header
            rows |> List.iter (measure false)
            let total = Array.sum natural
            let heads = all.Head.Kids |> Array.ofList
            // columns that say how wide they are share the row in those parts
            let parts = heads |> Array.map (fun c -> match Element.prop "width" c with Num n when n > 0.0 -> n | _ -> 0.0)
            let widths =
                if Array.exists (fun p -> p > 0.0) parts then
                    let parts = parts |> Array.map (fun p -> if p > 0.0 then p else 1.0)
                    let sum = Array.sum parts
                    parts |> Array.map (fun p -> w * p / sum)
                elif total <= w + tie then natural
                else natural |> Array.map (fun n -> max 40.0 (n * w / total))
            // a column is aligned as its head, or the first of its cells that says
            let aligns =
                Array.init columns (fun i ->
                    all
                    |> List.tryPick (fun row ->
                        match List.tryItem i row.Kids with
                        | Some cell when Element.str "align" cell <> "" -> Some(Element.str "align" cell)
                        | _ -> None)
                    |> Option.defaultValue "")
            let tableW = Array.sum widths
            let row (bold: bool) (cells: Piece list list) (top: float) : float =
                let mutable left = x
                let mutable bottom = top + rowHeight size + 8.0
                let outer = cutting
                cutting <- false
                cells |> List.iteri (fun i cell ->
                    if i < columns then
                        let first = boxes.Count
                        bottom <- max bottom (this.Words(cell, left + 8.0, top + 4.0, widths.[i] - 16.0, size, bold, false, ink) + 4.0)
                        this.Align(first, aligns.[i], left + 8.0, widths.[i] - 16.0)
                        left <- left + widths.[i])
                cutting <- outer
                boxes.Add(Fill({ X = x; Y = bottom; W = tableW; H = 1.0 }, Ink.Line))
                cut (bottom + 1.0)
                bottom
            let first = boxes.Count
            let under = row true header y
            if at.IsEmpty then
                for i in first .. boxes.Count - 1 do head.Add boxes.[i]
            rows |> List.fold (fun top cells -> row false cells top) under

    member this.Blocks(at: Path, list: Element list, source, x: float, y: float, w: float, ink: Ink) : float =
        let mutable top = y
        list
        |> List.iteri (fun i node ->
            if i > 0 then top <- top + gap size
            top <- this.Block(child at i, node, source, x, top, w, ink, (i = 0)))
        top

    /// Columns side by side, each in its share of the row; one under the other where they would be too narrow to read.  A row of columns is not cut.
    member private this.Columns(at: Path, kids: Element list, source, x: float, y: float, w: float, ink: Ink) : float =
        let space = size * 1.2
        let parts = kids |> List.map (fun k -> match Element.prop "width" k with Num n when n > 0.0 -> n | _ -> 1.0)
        let free = w - space * float (kids.Length - 1)
        let widths = parts |> List.map (fun p -> free * p / List.sum parts)
        if kids.IsEmpty then y
        elif List.min widths < size * 9.0 then this.Blocks(at, kids, source, x, y, w, ink)
        else
            let outer = cutting
            cutting <- false
            let _, bottom =
                List.zip kids widths
                |> List.indexed
                |> List.fold (fun (left: float, lowest: float) (i, (kid, width)) ->
                    // words of one column do not go on with those of the one before
                    last <- -1
                    left + width + space, max lowest (this.Block(child at i, kid, source, left, y, width, ink, true))) (x, y)
            last <- -1
            cutting <- outer
            cut bottom
            bottom

    /// Blocks in an outline.  What is within a shape that is not a rectangle stands in its middle, centred; a box with an outline is not cut.
    member private this.Boxed(at: Path, node: Element, source, x: float, y: float, w: float, ink: Ink) : float =
        let shape = Element.str "shape" node
        // the share of the width and the height of an outline that a rectangle within it has
        let within = match shape with "ellipse" -> Math.Sqrt 0.5 | "diamond" -> 0.5 | _ -> 1.0
        let framed = shape <> "none"
        let pad = Element.size "pad" (if framed then size else 0.0) node
        let wide = max size (w * within - 2.0 * pad)
        let frame = boxes.Count
        // its place is taken now, so that it is drawn under what it holds, whose height is not known yet
        if framed then boxes.Add(Figure(Form.Rectangle 0.0, { X = x; Y = y; W = w; H = 0.0 }, { Fill = ValueNone; Stroke = ValueNone; Width = 0.0 }))
        let from = boxes.Count
        let outer = cutting
        if framed then cutting <- false
        last <- -1
        let left = x + (w - wide) * 0.5
        let content = this.Blocks(at, node.Kids, source, left, y + pad, wide, ink) - (y + pad)
        if within < 1.0 || centred then this.Align(from, "middle", left, wide)
        let high = max (Element.size "height" 0.0 node) (content / within + 2.0 * pad)
        if framed then
            let down = (high - content) * 0.5 - pad
            for i in from .. boxes.Count - 1 do boxes.[i] <- move 0.0 down boxes.[i]
            let fill = Element.color "fill" node |> ValueOption.map Ink.Rgb
            let stroke =
                match Element.color "stroke" node with
                | ValueSome c -> ValueSome(Ink.Rgb c)
                | ValueNone -> if fill.IsSome then ValueNone else ValueSome Ink.Line
            let form =
                match shape with
                | "ellipse" -> Form.Ellipse
                | "diamond" -> Form.Diamond
                | "round" -> Form.Rectangle(min 8.0 (min w high * 0.5))
                | _ -> Form.Rectangle 0.0
            boxes.[frame] <- Figure(form, { X = x; Y = y; W = w; H = high }, { Fill = fill; Stroke = stroke; Width = Element.size "line" 1.0 node })
        last <- -1
        cutting <- outer
        cut (y + high)
        y + high

    /// Boxes with links between them.  Each box is set on its own, as wide as its words need; the host arranges them, and the whole is made smaller where it is wider than its place.
    member private this.Diagram(at: Path, node: Element, source, x: float, y: float, w: float, ink: Ink) : float =
        let nodes = DiagramElement.nodes node |> Array.ofList
        let links = DiagramElement.links node |> Array.ofList
        let widest = max (size * 6.0) (min w (size * 18.0))
        // one box at the origin: what it draws and how high it is; the source lines of its text stay, so a place in a diagram can be pointed at
        let set (path: Path) (kid: Element) (width: float) (px: float) =
            let setter = Setter(host, px, true)
            let height = setter.Block(path, kid, source, 0.0, 0.0, width, ink, true)
            setter.Boxes.ToArray(), height
        // how far the longest row of words reaches
        let longest (drawn: Box[]) =
            let rows = Dictionary<float, struct (float * float)>()
            for box in drawn do
                match box with
                | Box.Run r ->
                    let right = r.X + width r.Face r.Size (r.Text.TrimEnd())
                    match rows.TryGetValue r.Y with
                    | true, struct (a, b) -> rows.[r.Y] <- struct (min a r.X, max b right)
                    | _ -> rows.[r.Y] <- struct (r.X, right)
                | _ -> ()
            rows.Values |> Seq.fold (fun most (struct (a, b)) -> max most (b - a)) 0.0
        let fitted (i: int, kid: Element) =
            let path = child at i
            let wide =
                match Element.prop "width" kid with
                | Num n when n > 0.0 -> min w n
                // words alone say how wide their box is; what has columns or a table takes the room
                | _ when kid.Kids |> List.forall (fun k -> k.Kind = Kind.Paragraph || k.Kind = Kind.Heading) ->
                    let shape = Element.str "shape" kid
                    let within = match shape with "ellipse" -> Math.Sqrt 0.5 | "diamond" -> 0.5 | _ -> 1.0
                    let pad = Element.size "pad" (if kid.Kind = Kind.Box && shape <> "none" then size else 0.0) kid
                    max (size * 6.0) ((longest (fst (set path kid widest size)) + 1.0 + 2.0 * pad) / within) |> min w
                | _ -> widest
            let drawn, height = set path kid wide size
            drawn, struct (wide, height)
        let parts = Array.map fitted nodes
        let sizes = Array.map snd parts
        match host.Arrange (Element.str "direction" node = "right") sizes [| for l in links -> struct (l.From, l.To) |] with
        | ValueNone -> this.Blocks(at, DiagramElement.flat node, source, x, y, w, ink)
        | ValueSome plan ->
            let k = if plan.Width > w then w / plan.Width else 1.0
            let left = x + (w - plan.Width * k) * 0.5
            let place (p: Point) = { X = left + p.X * k; Y = y + p.Y * k }
            let put (dx: float) (dy: float) (box: Box) = boxes.Add(mapped (fun p -> place { X = p.X + dx; Y = p.Y + dy }) k box)
            // links first: boxes are over them
            for way in plan.Ways do
                if way.Length > 1 then boxes.Add(Arrow(Array.map place way, Ink.Muted))
            parts |> Array.iteri (fun i (drawn, _) -> for box in drawn do put plan.At.[i].X plan.At.[i].Y box)
            links
            |> Array.iteri (fun i link ->
                let way = plan.Ways.[i]
                if way.Length > 1 && not link.Edge.Kids.IsEmpty then
                    // the words of a link stand halfway along it, on a ground of their own
                    let drawn, height = set (child at link.At) (Element.node Kind.Paragraph [] link.Edge.Kids) widest (size - 1.5)
                    let long = longest drawn
                    let middle =
                        if way.Length % 2 = 1 then way.[way.Length / 2]
                        else
                            let a, b = way.[way.Length / 2 - 1], way.[way.Length / 2]
                            { X = (a.X + b.X) * 0.5; Y = (a.Y + b.Y) * 0.5 }
                    let dx, dy = middle.X - long * 0.5, middle.Y - height * 0.5
                    put dx dy (Fill({ X = -3.0; Y = 0.0; W = long + 6.0; H = height }, Ink.Panel))
                    for box in drawn do put dx dy box)
            last <- -1
            let bottom = y + plan.Height * k
            cut bottom
            bottom

    /// An object that is a block of its own, a chart: drawn where the host can, otherwise left as an object of the size the host says, or of a chart's shape.
    member private _.Drawn(at: Path, node: Element, x: float, y: float, w: float) : float =
        let struct (pw, ph) = sizeOf node w |> ValueOption.defaultValue (struct (w, min (w * 0.5625) (size * 22.0)))
        let struct (line, col) = placeOf node
        let from = { At = at; Offset = 0; Line = line; Col = col }
        match host.Draw node pw ph with
        | ValueSome drawing ->
            // what a drawing writes is found as the object's, and is no text of the source
            for box in drawing do
                boxes.Add(
                    match move x y box with
                    | Box.Run r -> Box.Run { r with From = { from with Line = -1 } }
                    | other -> other)
        | ValueNone -> boxes.Add(Object({ X = x; Y = y; W = pw; H = ph }, node, from))
        last <- -1
        cut (y + ph)
        y + ph

    member this.Block(at: Path, node: Element, source: int -> int voption, x: float, y: float, w: float, ink: Ink, first: bool) : float =
        match node.Kind with
        | Kind.Heading ->
            let level = Element.int "level" 1 node
            let px = whole (size * [| 1.9; 1.55; 1.3; 1.15; 1.0; 0.95 |].[max 0 (min 5 (level - 1))])
            let top = if first then y else y + size * 0.6
            let bottom = this.Aligned(node, pieces at node.Kids, x, top, w, px, true, Ink.Strong)
            if level <= 2 then
                boxes.Add(Fill({ X = x; Y = bottom + 2.0; W = w; H = 1.0 }, Ink.Line))
                bottom + 3.0
            else bottom
        | Kind.Paragraph -> this.Aligned(node, pieces at node.Kids, x, y, w, size, false, ink)
        | Kind.Code -> this.Pre(at, node.Kids, source, x, y, w, Ink.Code)
        | Kind.FrontMatter -> this.Pre(at, node.Kids, source, x, y, w, Ink.Muted)
        | Kind.Quote ->
            let bottom = this.Blocks(at, node.Kids, source, x + 16.0, y, w - 16.0, Ink.Muted)
            boxes.Add(Fill({ X = x + 2.0; Y = y; W = 4.0; H = bottom - y }, Ink.Bar))
            // a run does not go on across the bar that now stands between
            last <- -1
            bottom
        | Kind.List when Element.str "set" node = "fields" -> this.Fields(at, node.Kids, x, y, w, ink)
        | Kind.List ->
            let start = Element.prop "start" node
            let mutable top = y
            node.Kids |> List.iteri (fun i item ->
                if i > 0 then top <- top + size * 0.2
                let lh = rowHeight size
                let struct (line, col) = placeOf item
                let from = { At = child at i; Offset = 0; Line = line; Col = col }
                match Element.prop "task" item with
                | Bool _ -> boxes.Add(Object({ X = x + 4.0; Y = top + (lh - 14.0) * 0.5; W = 14.0; H = 14.0 }, item, from))
                | _ ->
                    let marker = match start with Num n -> string (int n + i) + "." | _ -> "•"
                    boxes.Add(
                        Box.Run
                            { X = x + 4.0; Y = top; H = lh; Angle = 0.0; Text = marker; Face = { Bold = false; Italic = false; Mono = false }; Size = size; Ink = Ink.Muted; Strike = false; Link = ""
                              From = { from with Line = -1; Col = 0 } })
                top <- if item.Kids.IsEmpty then top + lh else this.Blocks(child at i, item.Kids, source, x + 28.0, top, w - 28.0, ink))
            top
        | Kind.Table -> this.Table(at, node.Kids, x, y, w, ink)
        | Kind.Columns -> this.Columns(at, node.Kids, source, x, y, w, ink)
        | Kind.Box -> this.Boxed(at, node, source, x, y, w, ink)
        | Kind.Chart -> this.Drawn(at, node, x, y, w)
        | Kind.Diagram -> this.Diagram(at, node, source, x, y, w, ink)
        | Kind.Frame ->
            let number (name: string) (fallback: float) = match Element.prop name node with Num n -> n | _ -> fallback
            let left, top = number "x" 0.0, number "y" 0.0
            // what is placed does not go on with the text of what was set before it
            last <- -1
            let bottom = this.Blocks(at, node.Kids, source, x + left, y + top, number "w" (w - left), ink)
            max bottom (y + top + number "h" 0.0)
        | Kind.Page ->
            // what is on a page stands where it says, over each other, and a page is not cut
            let outer = cutting
            cutting <- false
            let bottom =
                node.Kids
                |> List.indexed
                |> List.fold (fun lowest (i, kid) -> max lowest (this.Block(child at i, kid, source, x, y, w, ink, true))) y
            cutting <- outer
            cut bottom
            bottom
        | Kind.Rule when Element.str "set" node = "space" ->
            let bottom = y + size * 1.3
            cut bottom
            bottom
        // a line to sign, with whose it is below
        | Kind.Rule when Element.str "set" node = "sign" ->
            let line = y + rowHeight size * 1.5
            let length = min w (size * 20.0)
            boxes.Add(Fill({ X = x; Y = line; W = length; H = 1.0 }, Ink.Strong))
            last <- -1
            if node.Kids.IsEmpty then
                cut (line + 1.0)
                line + 1.0
            else this.Words(pieces at node.Kids, x, line + 3.0, length, size - 1.5, false, false, Ink.Muted)
        | Kind.Rule ->
            boxes.Add(Fill({ X = x; Y = y + 6.0; W = w; H = 2.0 }, Ink.Line))
            cut (y + 14.0)
            y + 14.0
        | Kind.Text
        | Kind.Break
        | Kind.Image
        | Kind.Field -> this.Words(pieces at [ node ], x, y, w, size, false, false, ink)
        // a kind of an application's own: what it holds
        | _ -> this.Blocks(at, node.Kids, source, x, y, w, ink)

    member _.Boxes: ResizeArray<Box> = boxes
    member _.Cuts = cuts
    member _.Head = head

/// Set one block of a document at a width and a size of text.  `first` is the block at the top, which has no space above a heading; `source` is the length of a line of the text the document was
/// read from, where there is one.
let block (host: Host) (size: float) (source: int -> int voption) (width: float) (first: bool) (node: Element) : Block =
    let setter = Setter(host, size, false)
    let height = setter.Block([], node, source, 0.0, 0.0, width, Ink.Body, first)
    let head = setter.Head
    let cuts = setter.Cuts |> Seq.distinct |> Seq.sort |> Array.ofSeq
    let headTop, headHeight =
        if head.Count = 0 then 0.0, 0.0
        else
            // text keeps the room around it that a row of a table gives it
            let around (box: Box) = match box with Box.Run _ -> 4.0 | _ -> 0.0
            let top = head |> Seq.map (fun b -> let struct (t, _) = bounds b in t - around b) |> Seq.min
            let bottom = head |> Seq.map (fun b -> let struct (_, u) = bounds b in u + around b) |> Seq.max
            top, bottom - top
    { Boxes = setter.Boxes.ToArray()
      Height = height
      Cuts = cuts
      Head = [| for b in head -> move 0.0 -headTop b |]
      HeadHeight = headHeight
      Keep = node.Kind = Kind.Heading
      NewPage = Element.flag "newPage" node || node.Kind = Kind.Page
      Sheet = node.Kind = Kind.Page }

/// The paper a document is cut into: the size of a page, the margin around it, the size of its text, and what stands at the head and the foot of each page; their `field`s `page` and `pages`
/// say which page of how many it is.
type Setting =
    { Width: float
      Height: float
      Margin: float
      Size: float
      Header: Element voption
      Footer: Element voption }

module Setting =
    /// A4 in points.
    let a4 = { Width = 595.0; Height = 842.0; Margin = 56.0; Size = 10.5; Header = ValueNone; Footer = ValueNone }

    /// "2 / 5" at the end of the foot of each page.
    let numbered (setting: Setting) : Setting =
        let field (key: string) = Element.node Kind.Field [ "key", Text key ] [ Element.text ("{{" + key + "}}") ]
        { setting with Footer = ValueSome(Element.node Kind.Paragraph [ "align", Text "end" ] [ field "page"; Element.text " / "; field "pages" ]) }

type Page = { Width: float; Height: float; Boxes: Box[] }

/// The blocks of a document.
let private blocksOf (document: Element) = if document.Kind = Kind.Doc then document.Kids else [ document ]

/// Cut set blocks into pages whose text stands between `top` and `bottom`: between rows, a heading not alone at the foot, a table with its head again, and a new page where a block asks for one.
let private cutPages (setting: Setting) (top: float) (bottom: float) (blocks: Block list) : Page[] =
    let pages = ResizeArray<Page>()
    let boxes = ResizeArray<Box>()
    let mutable y = top
    // a `page` stands on the sheet: what follows takes the next
    let mutable taken = false
    let turn () =
        taken <- false
        pages.Add { Width = setting.Width; Height = setting.Height; Boxes = boxes.ToArray() }
        boxes.Clear()
        y <- top
    /// What of a block lies between `from` and `upTo` of it, at the place the page is at.
    let place (block: Block) (from: float) (upTo: float) =
        let shift = y - from
        // from its start a block has also what a drawing puts a little above its top
        let low = if from = 0.0 then Double.MinValue else from
        for box in block.Boxes do
            match box with
            // a fill that spans a cut (a panel, a bar) goes on over it
            | Fill(r, ink) ->
                let a = max r.Y low
                let z = min (r.Y + r.H) upTo
                if z > a then boxes.Add(Fill({ X = r.X + setting.Margin; Y = a + shift; W = r.W; H = z - a }, ink))
            | _ ->
                let struct (start, _) = bounds box
                if start >= low && start < upTo then boxes.Add(move setting.Margin shift box)
    // what a block needs of a page to begin on it: its first row, a table also the one under its head
    let firstCut (block: Block) =
        if block.Cuts.Length = 0 then block.Height
        else block.Cuts.[if block.Head.Length > 0 && block.Cuts.Length > 1 then 1 else 0]
    let rec lay (list: Block list) =
        match list with
        | [] -> ()
        | block :: rest ->
            if (block.NewPage || taken) && boxes.Count > 0 then turn ()
            if y > top then y <- y + gap setting.Size
            // a heading needs room for itself and the first row of what follows
            let needed =
                match rest with
                | next :: _ when block.Keep -> block.Height + gap setting.Size + firstCut next
                | _ -> firstCut block
            if y > top && y + needed > bottom then turn ()
            let mutable from = 0.0
            while block.Height - from > bottom - y do
                let room = from + (bottom - y)
                let fits = block.Cuts |> Array.filter (fun c -> c > from && c <= room)
                if fits.Length > 0 then
                    let upTo = fits.[fits.Length - 1]
                    place block from upTo
                    turn ()
                    from <- upTo
                elif y > top + block.HeadHeight then turn ()
                else
                    // higher than a page: cut where the page ends
                    place block from room
                    turn ()
                    from <- room
                if y = top && from > 0.0 && block.Head.Length > 0 then
                    for box in block.Head do boxes.Add(move setting.Margin top box)
                    y <- top + block.HeadHeight
            place block from Double.MaxValue
            y <- y + (block.Height - from)
            taken <- block.Sheet
            lay rest
    lay blocks
    if boxes.Count > 0 || pages.Count = 0 then turn ()
    pages.ToArray()

/// The box of the `i`th block of a document: its path from the document.
let private under (i: int) (box: Box) : Box =
    match box with
    | Box.Run r -> Box.Run { r with From = { r.From with At = i :: r.From.At } }
    | Object(r, e, from) -> Object(r, e, { from with At = i :: from.At })
    | other -> other

/// Blocks one under the other from `(x, y)`, for what stands on every page.
let private stacked (setting: Setting) (x: float) (y: float) (blocks: Block list) : Box[] =
    blocks
    |> List.mapFold (fun top (made: Block) -> Array.map (move x top) made.Boxes, top + made.Height + gap setting.Size) y
    |> fst
    |> Array.concat

let private heightOf (setting: Setting) (blocks: Block list) =
    (blocks |> List.sumBy (fun b -> b.Height)) + gap setting.Size * float (max 0 (blocks.Length - 1))

/// A document as pages; the path of a box is from the document (a box of the head or the foot has no path).
let pages (setting: Setting) (host: Host) (document: Element) : Page[] =
    let width = setting.Width - 2.0 * setting.Margin
    let set (nodes: Element list) = nodes |> List.mapi (fun i node -> block host setting.Size (fun _ -> ValueNone) width (i = 0) node)
    /// The head or the foot as it reads on a page.
    let band (element: Element voption) (page: int) (total: int) : Block list =
        match element with
        | ValueNone -> []
        | ValueSome e ->
            let merge =
                { Field = (function "page" -> Some(string page) | "pages" -> Some(string total) | _ -> None)
                  Table = fun _ -> None }
            set (blocksOf (Template.fill merge e))
    let body =
        set (blocksOf document)
        |> List.mapi (fun i made ->
            if document.Kind <> Kind.Doc then made
            else { made with Boxes = Array.map (under i) made.Boxes; Head = Array.map (under i) made.Head })
    // room for the head and the foot as they read on a late page
    let head = heightOf setting (band setting.Header 99 99)
    let foot = heightOf setting (band setting.Footer 99 99)
    let space = gap setting.Size * 2.0
    let top = if head > 0.0 then max setting.Margin (setting.Margin * 0.5 + head + space) else setting.Margin
    let bottom =
        let edge = setting.Height - setting.Margin
        if foot > 0.0 then min edge (setting.Height - setting.Margin * 0.5 - foot - space) else edge
    let sheets = cutPages setting top bottom body
    if setting.Header.IsNone && setting.Footer.IsNone then sheets
    else
        sheets
        |> Array.mapi (fun i sheet ->
            let above = stacked setting setting.Margin (top - space - head) (band setting.Header (i + 1) sheets.Length)
            let below = stacked setting setting.Margin (bottom + space) (band setting.Footer (i + 1) sheets.Length)
            { sheet with Boxes = Array.concat [ above; sheet.Boxes; below ] })

let private sourced (page: Page) = page.Boxes |> Array.choose (function Box.Run r when r.From.Line >= 0 -> Some r | _ -> None)

/// The place in the source that a point of a page is nearest to, for a caret on the page itself: the row at `y` first, then along it the unit whose edge is closest to `x`.
let hit (host: Host) (page: Page) (x: float) (y: float) : Source voption =
    let off (low: float) (size: float) (v: float) = max 0.0 (max (low - v) (v - low - size))
    match sourced page with
    | [||] -> ValueNone
    | runs ->
        let run = runs |> Array.minBy (fun r -> struct (off r.Y r.H y, off r.X (host.Advances r.Face r.Size r.Text).[r.Text.Length] x))
        let xs = host.Advances run.Face run.Size run.Text
        // never inside a surrogate pair
        let at =
            seq { for i in 0 .. run.Text.Length do if i = run.Text.Length || not (Char.IsLowSurrogate run.Text.[i]) then yield i }
            |> Seq.minBy (fun i -> abs (run.X + xs.[i] - x))
        ValueSome { run.From with Offset = run.From.Offset + at; Col = run.From.Col + at }

/// Where the caret stands for a place in the source: the page, and a rectangle without width; none for a place that shows no text (a marker of Markdown, a line left out).
let caret (host: Host) (pages: Page[]) (line: int) (col: int) : (int * Rect) voption =
    pages
    |> Array.indexed
    |> Array.tryPick (fun (i, page) ->
        sourced page
        |> Array.tryFind (fun r -> r.From.Line = line && col >= r.From.Col && col <= r.From.Col + r.Text.Length)
        |> Option.map (fun r -> i, { X = r.X + (host.Advances r.Face r.Size r.Text).[col - r.From.Col]; Y = r.Y; W = 0.0; H = r.H }))
    |> function
        | Some found -> ValueSome found
        | None -> ValueNone
