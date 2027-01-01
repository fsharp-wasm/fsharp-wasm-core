/// Plain A4 documents as PDF: headings, paragraphs, labelled values and tables, set in Helvetica (which every reader has, so nothing is embedded), wrapped to the page and carried over to the
/// next one.  For what an application hands to a person on paper: a report, a statement, a list.  Characters outside Windows-1252 come out as "?".
namespace FSharp.Wasm.Documents

open System.Text
open FSharp.Wasm.Data
open FSharp.Wasm.Info

[<RequireQualifiedAccess>]
type PdfItem =
    | Heading of string
    | Paragraph of string
    | Fields of (string * string) list
    /// header and relative width of each column, a figure column set to the right; the rows
    | Table of columns: (string * float * bool) list * rows: string list list
    | Space

module PdfWrite =

    let private pageWidth = 595.0
    let private pageHeight = 842.0
    let private margin = 56.0
    let private text = pageWidth - 2.0 * margin

    // advance widths of Helvetica for the characters 32 to 126, in thousandths of the size
    let private widths =
        [| 278; 278; 355; 556; 556; 889; 667; 191; 333; 333; 389; 584; 278; 333; 278; 278; 556; 556; 556; 556; 556; 556; 556; 556; 556; 556; 278; 278; 584; 584; 584; 556
           1015; 667; 667; 722; 722; 667; 611; 778; 722; 278; 500; 667; 556; 833; 722; 778; 667; 778; 722; 667; 611; 722; 667; 944; 667; 667; 611; 278; 278; 278; 469; 556
           333; 556; 556; 500; 556; 556; 278; 556; 556; 222; 222; 500; 222; 833; 556; 556; 556; 556; 333; 500; 278; 556; 500; 722; 500; 500; 500; 334; 260; 334; 584 |]

    let private code (c: char) : int =
        let n = int c
        if n >= 32 && n <= 126 then n
        elif n >= 160 && n <= 255 then n
        else
            match n with
            | 0x20AC -> 0x80
            | 0x2026 -> 0x85
            | 0x2018 -> 0x91
            | 0x2019 -> 0x92
            | 0x201C -> 0x93
            | 0x201D -> 0x94
            | 0x2022 -> 0x95
            | 0x2013 -> 0x96
            | 0x2014 -> 0x97
            | _ -> int '?'

    /// The width of a text at a size (bold runs a little wider than what is measured here).
    let private width (size: float) (s: string) : float =
        let mutable sum = 0
        for c in s do
            let n = code c
            sum <- sum + (if n <= 126 then widths.[n - 32] else 556)
        float sum * size / 1000.0

    /// Lines of at most `limit` points: broken at spaces, a word longer than a line where it has to.
    let private wrap (size: float) (limit: float) (s: string) : string list =
        let lines = ResizeArray<string>()
        for paragraph in s.Split('\n') do
            let mutable line = ""
            for word in paragraph.Split(' ') do
                let joined = if line = "" then word else line + " " + word
                if width size joined <= limit then line <- joined
                else
                    if line <> "" then lines.Add line
                    let mutable rest = word
                    while rest.Length > 1 && width size rest > limit do
                        let mutable take = rest.Length - 1
                        while take > 1 && width size (rest.Substring(0, take)) > limit do take <- take - 1
                        lines.Add(rest.Substring(0, take))
                        rest <- rest.Substring take
                    line <- rest
            lines.Add line
        List.ofSeq lines

    /// `v` with decimal places, whatever the culture of the host; `unit` is ten to their number.
    let private decimals (unit: int) (v: float) : string =
        let whole = int (System.Math.Round(v * float unit))
        let a = abs whole
        (if whole < 0 then "-" else "") + string (a / unit) + "." + (string (unit + a % unit)).Substring 1

    let private number (v: float) : string = decimals 100 v

    /// A string of a content stream: parentheses and backslashes escaped, everything beyond ASCII as three octal digits.
    let private literal (s: string) : string =
        let out = StringBuilder("(")
        for c in s do
            let n = code c
            if n = 40 || n = 41 || n = 92 then out.Append('\\').Append(char n) |> ignore
            elif n < 127 then out.Append(char n) |> ignore
            else out.Append('\\').Append(char (48 + (n >>> 6))).Append(char (48 + ((n >>> 3) &&& 7))).Append(char (48 + (n &&& 7))) |> ignore
        out.Append(')').ToString()

    /// The content of the pages: what is drawn goes down the page and on to the next.
    type private Flow() =
        let pages = ResizeArray<StringBuilder>()
        let mutable y = 0.0

        member this.Break() =
            pages.Add(StringBuilder())
            y <- pageHeight - margin

        /// Room for `height` points, on a new page if need be; true when one was begun.
        member this.Room(height: float) : bool =
            if pages.Count = 0 || y - height < margin then
                this.Break()
                true
            else false

        member _.Down(height: float) = y <- y - height

        member _.Text(x: float, size: float, bold: bool, s: string) =
            if s <> "" then
                pages.[pages.Count - 1].Append("BT /" + (if bold then "B" else "R") + " " + number size + " Tf " + number x + " " + number (y - size) + " Td " + literal s + " Tj ET\n") |> ignore

        member _.Rule(grey: float) =
            pages.[pages.Count - 1].Append(number grey + " G 0.5 w " + number margin + " " + number y + " m " + number (pageWidth - margin) + " " + number y + " l S 0 G\n") |> ignore

        member _.Pages = pages |> Seq.map (fun p -> p.ToString()) |> List.ofSeq

    let private lines (flow: Flow) (x: float) (size: float) (bold: bool) (limit: float) (s: string) =
        for line in wrap size limit s do
            flow.Room(size * 1.4) |> ignore
            flow.Text(x, size, bold, line)
            flow.Down(size * 1.4)

    let private table (flow: Flow) (columns: (string * float * bool) list) (rows: string list list) =
        let size = 9.5
        let total = columns |> List.sumBy (fun (_, share, _) -> share)
        let placed =
            columns
            |> List.fold (fun (acc, x) (title, share, right) ->
                let w = text * share / total
                (title, x, w, right) :: acc, x + w) ([], margin)
            |> fst
            |> List.rev
        let row (bold: bool) (cells: string list) =
            let wrapped = List.mapi (fun i (_, _, w, _) -> wrap size (w - 6.0) (List.tryItem i cells |> Option.defaultValue "")) placed
            let height = float (wrapped |> List.fold (fun most c -> max most c.Length) 1) * size * 1.35 + 5.0
            let turned = flow.Room height
            turned, height, wrapped, bold
        let draw (height: float) (wrapped: string list list) (bold: bool) =
            flow.Down 2.0
            wrapped
            |> List.iteri (fun i cell ->
                let (_, x, w, right) = placed.[i]
                cell |> List.iteri (fun k line ->
                    flow.Down(float k * size * 1.35)
                    flow.Text((if right then x + w - 6.0 - width size line else x), size, bold, line)
                    flow.Down(float -k * size * 1.35)))
            flow.Down(height - 2.0)
        let header () =
            let _, height, wrapped, bold = row true [ for title, _, _, _ in placed -> title ]
            draw height wrapped bold
            flow.Rule 0.3
        header ()
        for cells in rows do
            let turned, height, wrapped, bold = row false cells
            // the header stands again at the top of each page
            if turned then header ()
            draw height wrapped bold
            flow.Rule 0.85

    let private item (flow: Flow) (it: PdfItem) =
        match it with
        | PdfItem.Heading s ->
            // not alone at the foot of a page
            flow.Room 60.0 |> ignore
            lines flow margin 14.0 true text s
            flow.Down 4.0
        | PdfItem.Paragraph s ->
            lines flow margin 10.5 false text s
            flow.Down 6.0
        | PdfItem.Fields pairs ->
            for label, value in pairs do
                for i, line in List.indexed (wrap 10.5 (text - 160.0) value) do
                    flow.Room 14.7 |> ignore
                    if i = 0 then flow.Text(margin, 10.5, true, label)
                    flow.Text(margin + 160.0, 10.5, false, line)
                    flow.Down 14.7
            flow.Down 6.0
        | PdfItem.Table(columns, rows) ->
            table flow columns rows
            flow.Down 12.0
        | PdfItem.Space -> flow.Down 14.0

    /// The file of the objects, numbered from 1 as they are listed; the catalog is the first.
    let private file (info: int) (objects: string list) : byte[] =
        // everything written is ASCII, so a character is a byte and the offsets are lengths
        let out = StringBuilder("%PDF-1.4\n")
        let offsets = ResizeArray<int>()
        objects |> List.iteri (fun i body ->
            offsets.Add out.Length
            out.Append(string (i + 1) + " 0 obj\n" + body + "\nendobj\n") |> ignore)
        let table = out.Length
        out.Append("xref\n0 " + string (objects.Length + 1) + "\n0000000000 65535 f \n") |> ignore
        for offset in offsets do
            let digits = string offset
            out.Append(System.String('0', 10 - digits.Length) + digits + " 00000 n \n") |> ignore
        out.Append("trailer\n<< /Size " + string (objects.Length + 1) + " /Root 1 0 R /Info " + string info + " 0 R >>\nstartxref\n" + string table + "\n%%EOF\n") |> ignore
        let written = out.ToString()
        let bytes : byte[] = Array.zeroCreate written.Length
        for i in 0 .. written.Length - 1 do
            bytes.[i] <- byte written.[i]
        bytes

    let private font (name: string) = "<< /Type /Font /Subtype /Type1 /BaseFont /" + name + " /Encoding /WinAnsiEncoding >>"

    let private page (resources: string) (content: int) (more: string) =
        "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 595 842] /Resources << /Font << " + resources + " >> >> /Contents " + string content + " 0 R" + more + " >>"

    let private stream (content: string) = "<< /Length " + string content.Length + " >>\nstream\n" + content + "endstream"

    let private tree (first: int) (count: int) =
        "<< /Type /Pages /Count " + string count + " /Kids [" + String.concat " " [ for i in 0 .. count - 1 -> string (first + 2 * i) + " 0 R" ] + "] >>"

    /// Each list of items begins on a page of its own.
    let write (title: string) (documents: PdfItem list list) : byte[] =
        let flow = Flow()
        for items in documents do
            flow.Break()
            for it in items do item flow it
        if documents.IsEmpty then flow.Break()
        let pages = flow.Pages
        let first = 6
        [ "<< /Type /Catalog /Pages 2 0 R >>"
          tree first pages.Length
          font "Helvetica"
          font "Helvetica-Bold"
          "<< /Title " + literal title + " >>" ]
        @ [ for i, content in List.indexed pages do
                yield page "/R 3 0 R /B 4 0 R" (first + 2 * i + 1) ""
                yield stream content ]
        |> file 5

    // ── Documents set by `Flow` ─────────────────────────────────────────────────

    // advance widths of Helvetica-Bold for the characters 32 to 126
    let private boldWidths =
        [| 278; 333; 474; 556; 556; 889; 722; 238; 333; 333; 389; 584; 278; 333; 278; 278; 556; 556; 556; 556; 556; 556; 556; 556; 556; 556; 333; 333; 584; 584; 584; 611
           975; 722; 722; 722; 722; 667; 611; 778; 722; 278; 556; 722; 611; 833; 722; 778; 667; 778; 722; 667; 611; 722; 667; 944; 667; 667; 611; 333; 278; 333; 584; 556
           333; 556; 611; 556; 611; 556; 333; 611; 611; 278; 278; 556; 278; 889; 611; 611; 611; 611; 389; 556; 333; 611; 556; 778; 556; 556; 500; 389; 280; 389; 584 |]

    // the standard fonts by (mono, bold, italic): their names in the content streams and their own
    let private faces =
        [ "R", "Helvetica"; "B", "Helvetica-Bold"; "I", "Helvetica-Oblique"; "BI", "Helvetica-BoldOblique"
          "M", "Courier"; "MB", "Courier-Bold"; "MI", "Courier-Oblique"; "MBI", "Courier-BoldOblique" ]

    let private faceName (f: Flow.Face) = fst (List.item ((if f.Mono then 4 else 0) + (if f.Bold then 1 else 0) + (if f.Italic then 2 else 0)) faces)

    let private advance (face: Flow.Face) (c: char) : int =
        if face.Mono then 600
        else
            match code c with
            | n when n <= 126 -> (if face.Bold then boldWidths else widths).[n - 32]
            | 0x95 -> 350
            | 0x85
            | 0x97 -> 1000
            | 0x91
            | 0x92 -> if face.Bold then 278 else 222
            | 0x93
            | 0x94 -> if face.Bold then 500 else 333
            | _ -> 556

    /// The widths a PDF is set with: the distance of each unit of the text from its start (one longer than the text), in points.  What draws a chart for `renderDrawn` places its labels by them.
    let advances (face: Flow.Face) (size: float) (s: string) : float[] =
        let xs : float[] = Array.zeroCreate (s.Length + 1)
        for i in 0 .. s.Length - 1 do
            xs.[i + 1] <- xs.[i] + float (advance face s.[i]) * size / 1000.0
        xs

    /// The bytes of a `data:` address: the pictures that a document brings with it.
    let inlined (src: string) : byte[] voption =
        let comma = src.IndexOf ','
        if src.StartsWith "data:" && comma > 0 && src.Substring(0, comma).EndsWith ";base64" then
            match Base64.decode (src.Substring(comma + 1)) with
            | Some bytes -> ValueSome bytes
            | None -> ValueNone
        else ValueNone

    let private colour (ink: Flow.Ink) =
        match ink with
        | Flow.Ink.Muted -> "0.40 0.40 0.42"
        | Flow.Ink.Link -> "0.04 0.33 0.70"
        | Flow.Ink.Code -> "0.22 0.22 0.26"
        | Flow.Ink.Panel -> "0.95 0.95 0.96"
        | Flow.Ink.Bar -> "0.76 0.76 0.80"
        | Flow.Ink.Line -> "0.82 0.82 0.85"
        | Flow.Ink.Rgb c ->
            let part (shift: int) = number (float ((c >>> shift) &&& 255) / 255.0)
            part 16 + " " + part 8 + " " + part 0
        | _ -> "0 0 0"

    /// A link that leads out of the document.
    let private external (link: string) =
        link.StartsWith "https://" || link.StartsWith "http://" || link.StartsWith "mailto:"

    /// What a page draws and the links it has; `target` says where a `#name` leads.
    let private drawn (target: string -> string option) (picture: string -> int voption) (sheet: Flow.Page) : string * string list =
        let out = StringBuilder()
        let links = ResizeArray<string>()
        let up (y: float) = number (sheet.Height - y)
        let fill (ink: Flow.Ink) (x: float) (y: float) (w: float) (h: float) =
            out.Append(colour ink + " rg " + number x + " " + up (y + h) + " " + number w + " " + number h + " re f\n") |> ignore
        let at (p: Flow.Point) = number p.X + " " + up p.Y
        let shape (segments: Flow.Segment[]) (paint: Flow.Paint) =
            paint.Fill |> ValueOption.iter (fun ink -> out.Append(colour ink + " rg\n") |> ignore)
            paint.Stroke |> ValueOption.iter (fun ink -> out.Append(colour ink + " RG " + number paint.Width + " w\n") |> ignore)
            for segment in segments do
                out.Append(
                    match segment with
                    | Flow.MoveTo p -> at p + " m\n"
                    | Flow.LineTo p -> at p + " l\n"
                    | Flow.CurveTo(a, b, c) -> at a + " " + at b + " " + at c + " c\n"
                    | Flow.Close -> "h\n")
                |> ignore
            out.Append(
                match paint.Fill, paint.Stroke with
                | ValueSome _, ValueSome _ -> "B\n"
                | ValueSome _, _ -> "f\n"
                | _, ValueSome _ -> "S\n"
                | _ -> "n\n")
            |> ignore
        let baseline (r: Flow.Run) = r.Y + r.H * 0.5 + r.Size * 0.35
        let show (r: Flow.Run) (place: string) =
            out.Append(colour r.Ink + " rg BT /" + faceName r.Face + " " + number r.Size + " Tf " + place + " " + literal r.Text + " Tj ET\n") |> ignore
        for box in sheet.Boxes do
            match box with
            | Flow.Shape(segments, paint) -> shape segments paint
            | Flow.Figure(form, r, paint) -> shape (Flow.outline form r) paint
            | Flow.Arrow(way, ink) ->
                let line, head = Flow.arrow 8.0 way
                shape [| yield Flow.MoveTo line.[0]; for p in Array.skip 1 line -> Flow.LineTo p |] { Fill = ValueNone; Stroke = ValueSome ink; Width = 1.0 }
                if head.Length = 3 then
                    shape [| Flow.MoveTo head.[0]; Flow.LineTo head.[1]; Flow.LineTo head.[2]; Flow.Close |] { Fill = ValueSome ink; Stroke = ValueNone; Width = 0.0 }
            | Flow.Fill(r, ink) -> fill ink r.X r.Y r.W r.H
            // a turned text is the label of a drawing: neither underlined nor a link
            | Flow.Box.Run r when r.Angle <> 0.0 ->
                let fine = decimals 10000
                let c, s = fine (cos r.Angle), sin r.Angle
                show r (c + " " + fine -s + " " + fine s + " " + c + " " + number r.X + " " + up (baseline r) + " Tm")
            | Flow.Box.Run r ->
                let baseline = baseline r
                let wide = (advances r.Face r.Size r.Text).[r.Text.Length]
                show r (number r.X + " " + up baseline + " Td")
                if r.Link <> "" then fill r.Ink r.X (baseline + 1.5) wide 0.5
                if r.Strike then fill r.Ink r.X (baseline - r.Size * 0.3) wide 0.5
                if r.Link <> "" then
                    let action =
                        if external r.Link then Some("/A << /S /URI /URI " + literal r.Link + " >>")
                        else target r.Link |> Option.map (fun at -> "/Dest " + at)
                    action
                    |> Option.iter (fun action ->
                        links.Add("<< /Type /Annot /Subtype /Link /Rect [" + number r.X + " " + up (r.Y + r.H) + " " + number (r.X + wide) + " " + up r.Y + "] /Border [0 0 0] " + action + " >>"))
            | Flow.Object(r, e, _) when e.Kind = Kind.Item ->
                let side = r.H * 0.7
                let x, y = r.X, r.Y + (r.H - side) * 0.5
                out.Append("0.45 G 0.8 w " + number x + " " + up (y + side) + " " + number side + " " + number side + " re S\n") |> ignore
                if Element.flag "task" e then
                    out.Append(
                        "1.2 w " + number (x + side * 0.2) + " " + up (y + side * 0.55) + " m " + number (x + side * 0.42) + " " + up (y + side * 0.76) + " l "
                        + number (x + side * 0.82) + " " + up (y + side * 0.26) + " l S\n")
                    |> ignore
            | Flow.Object(r, e, _) ->
                match picture (Element.str "src" e) with
                | ValueSome i ->
                    out.Append("q " + number r.W + " 0 0 " + number r.H + " " + number r.X + " " + up (r.Y + r.H) + " cm /Im" + string i + " Do Q\n") |> ignore
                // what nobody drew says what it is
                | ValueNone ->
                    let says = match Element.str "alt" e with "" -> Element.str "title" e | alt -> alt
                    if says <> "" then
                        out.Append(colour Flow.Ink.Muted + " rg BT /" + faceName { Bold = false; Italic = true; Mono = false } + " 10.00 Tf " + number r.X + " " + up (r.Y + 12.0) + " Td " + literal says + " Tj ET\n")
                        |> ignore
        out.ToString(), List.ofSeq links

    /// A heading in the list of bookmarks, with those below it.
    type private Mark = { Title: string; At: string; Below: Mark list }

    let rec private nest (headings: (int * string * string) list) : Mark list =
        match headings with
        | [] -> []
        | (level, title, at) :: rest ->
            let below = rest |> List.takeWhile (fun (deeper, _, _) -> deeper > level)
            { Title = title; At = at; Below = nest below } :: nest (List.skip below.Length rest)

    let rec private count (marks: Mark list) : int = marks |> List.sumBy (fun m -> 1 + count m.Below)

    /// The objects of the bookmarks under `parent`, the first of them numbered `first`.
    let rec private outline (parent: int) (first: int) (marks: Mark list) : string list =
        // each mark is followed by those below it
        let numbers = marks |> List.mapFold (fun next m -> next, next + 1 + count m.Below) first |> fst
        let ref' (n: int) = string n + " 0 R"
        marks
        |> List.mapi (fun i m ->
            let self = numbers.[i]
            let links =
                (if i > 0 then " /Prev " + ref' numbers.[i - 1] else "")
                + (if i + 1 < marks.Length then " /Next " + ref' numbers.[i + 1] else "")
                + (if m.Below.IsEmpty then ""
                   else
                       let lastBelow = self + 1 + count (List.take (m.Below.Length - 1) m.Below)
                       " /First " + ref' (self + 1) + " /Last " + ref' lastBelow + " /Count " + string (count m.Below))
            ("<< /Title " + literal m.Title + " /Parent " + ref' parent + " /Dest " + m.At + links + " >>") :: outline self (self + 1) m.Below)
        |> List.concat

    /// The pictures of a document that can be put into a file, by their address.
    let private taken (pictures: string -> byte[] voption) (roots: Element list) : (string * PdfImage) list =
        roots
        |> List.fold (fun found root ->
            Element.fold (fun (found: (string * PdfImage) list) e ->
                let src = if e.Kind = Kind.Image then Element.str "src" e else ""
                if src = "" || List.exists (fun (known, _) -> known = src) found then found
                else
                    match pictures src with
                    | ValueSome bytes ->
                        match PdfImage.read bytes with
                        | ValueSome image -> (src, image) :: found
                        | ValueNone -> found
                    | ValueNone -> found) found root) []
        |> List.rev

    /// `render` with a hand for what the layout cannot draw itself (a chart): `draw element width height` gives its boxes from its own top left corner, lengths in points.
    let renderArranged (arrange: Flow.Arrange) (draw: Element -> float -> float -> Flow.Box[] voption) (title: string) (setting: Flow.Setting) (pictures: string -> byte[] voption) (document: Element) : byte[] =
        let images = taken pictures (document :: ([ setting.Header; setting.Footer ] |> List.choose ValueOption.toOption))
        let indexed = images |> List.mapi (fun i (src, _) -> src, i) |> Map.ofList
        let picture (src: string) = match Map.tryFind src indexed with Some i -> ValueSome i | None -> ValueNone
        // a pixel of a picture is 1/96 of an inch, a point 1/72
        let host : Flow.Host =
            { Advances = advances
              Size =
                fun e ->
                    match picture (Element.str "src" e) with
                    | ValueSome i ->
                        let image = snd images.[i]
                        ValueSome(struct (float image.Width * 0.75, float image.Height * 0.75))
                    | ValueNone -> ValueNone
              Draw = draw
              Arrange = arrange }
        let sheets = Flow.pages setting host document
        // after the catalog, the page tree, the fonts and the title: two objects for each page, then the bookmarks, then the pictures
        let info = 3 + faces.Length
        let first = info + 1
        let named = Names.placed document
        let place (path: int list) =
            let isIn (at: int list) = at.Length >= path.Length && List.take path.Length at = path
            sheets
            |> Array.indexed
            |> Array.tryPick (fun (i, sheet) ->
                sheet.Boxes
                |> Array.tryPick (fun box ->
                    match box with
                    | Flow.Box.Run r when isIn r.From.At -> Some("[" + string (first + 2 * i) + " 0 R /XYZ 0 " + number (sheet.Height - r.Y + 8.0) + " 0]")
                    | _ -> None))
        let targets = named |> List.choose (fun (name, path, e) -> place path |> Option.map (fun at -> name, (e, at))) |> Map.ofList
        let target (link: string) =
            if link.StartsWith "#" then targets |> Map.tryFind (link.Substring 1) |> Option.map snd else None
        let marks =
            named
            |> List.choose (fun (name, _, e) ->
                match Map.tryFind name targets with
                | Some(_, at) when e.Kind = Kind.Heading -> Some(Element.int "level" 1 e, Element.plainText e, at)
                | _ -> None)
            |> nest
        let root = first + 2 * sheets.Length
        let bookmarks =
            if marks.IsEmpty then []
            else
                let lastTop = root + 1 + count (List.take (marks.Length - 1) marks)
                ("<< /Type /Outlines /First " + string (root + 1) + " 0 R /Last " + string lastTop + " 0 R /Count " + string (count marks) + " >>") :: outline root (root + 1) marks
        // the number of each picture's object; one with coverage takes two
        let numbers, pictureObjects =
            images
            |> List.mapFold (fun next (_, image) ->
                let made = PdfImage.objects next image
                (next, made), next + made.Length) (root + bookmarks.Length)
            |> fst
            |> List.unzip
        let resources =
            "/Font << " + (faces |> List.mapi (fun i (name, _) -> "/" + name + " " + string (3 + i) + " 0 R") |> String.concat " ") + " >>"
            + (if numbers.IsEmpty then ""
               else " /XObject << " + (numbers |> List.mapi (fun i n -> "/Im" + string i + " " + string n + " 0 R") |> String.concat " ") + " >>")
        let catalog =
            "<< /Type /Catalog /Pages 2 0 R" + (if marks.IsEmpty then "" else " /Outlines " + string root + " 0 R /PageMode /UseOutlines") + " >>"
        let pageObjects =
            [ for i, sheet in Array.indexed sheets do
                  let content, links = drawn target picture sheet
                  let annotations = if links.IsEmpty then "" else " /Annots [" + String.concat " " links + "]"
                  yield
                      "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 " + number sheet.Width + " " + number sheet.Height + "] /Resources << " + resources + " >> /Contents "
                      + string (first + 2 * i + 1) + " 0 R" + annotations + " >>"
                  yield stream content ]
        [ catalog; tree first sheets.Length ]
        @ [ for _, name in faces -> font name ]
        @ [ "<< /Title " + literal title + " >>" ]
        @ pageObjects
        @ bookmarks
        @ List.concat pictureObjects
        |> file info

    /// `renderArranged` for a writer that arranges no diagram: a diagram is set one box under the other, its links as lines of text.
    let renderDrawn (draw: Element -> float -> float -> Flow.Box[] voption) (title: string) (setting: Flow.Setting) (pictures: string -> byte[] voption) (document: Element) : byte[] =
        renderArranged (fun _ _ _ -> ValueNone) draw title setting pictures document

    /// A document as a PDF: set by `Flow`, as a preview sets it, on pages of the setting's size; its headings are bookmarks, its links to headings and to the web are live.  `pictures` gives the
    /// bytes of a picture's address (`inlined` for the ones the document carries); a picture that is not given, or is of a form a PDF does not take, shows its description.
    let render (title: string) (setting: Flow.Setting) (pictures: string -> byte[] voption) (document: Element) : byte[] =
        renderDrawn (fun _ _ _ -> ValueNone) title setting pictures document
