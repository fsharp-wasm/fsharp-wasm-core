/// Plain A4 documents as PDF: headings, paragraphs, labelled values and tables, set in Helvetica (which every reader has, so nothing is embedded), wrapped to the page and carried over to the
/// next one.  For what an application hands to a person on paper: a report, a statement, a list.  Characters outside Windows-1252 come out as "?".
namespace FSharp.Wasm.Documents

open System.Text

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

    let private number (v: float) : string =
        let hundredths = int (System.Math.Round(v * 100.0))
        let a = abs hundredths
        (if hundredths < 0 then "-" else "") + string (a / 100) + "." + (if a % 100 < 10 then "0" else "") + string (a % 100)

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

    /// Each list of items begins on a page of its own.
    let write (title: string) (documents: PdfItem list list) : byte[] =
        let flow = Flow()
        for items in documents do
            flow.Break()
            for it in items do item flow it
        if documents.IsEmpty then flow.Break()
        let pages = flow.Pages
        let first = 6
        let objects =
            [ "<< /Type /Catalog /Pages 2 0 R >>"
              "<< /Type /Pages /Count " + string pages.Length + " /Kids [" + String.concat " " [ for i in 0 .. pages.Length - 1 -> string (first + 2 * i) + " 0 R" ] + "] >>"
              "<< /Type /Font /Subtype /Type1 /BaseFont /Helvetica /Encoding /WinAnsiEncoding >>"
              "<< /Type /Font /Subtype /Type1 /BaseFont /Helvetica-Bold /Encoding /WinAnsiEncoding >>"
              "<< /Title " + literal title + " >>" ]
            @ [ for i, content in List.indexed pages do
                    yield "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 595 842] /Resources << /Font << /R 3 0 R /B 4 0 R >> >> /Contents " + string (first + 2 * i + 1) + " 0 R >>"
                    yield "<< /Length " + string content.Length + " >>\nstream\n" + content + "endstream" ]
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
        out.Append("trailer\n<< /Size " + string (objects.Length + 1) + " /Root 1 0 R /Info 5 0 R >>\nstartxref\n" + string table + "\n%%EOF\n") |> ignore
        let bytes : byte[] = Array.zeroCreate out.Length
        let written = out.ToString()
        for i in 0 .. written.Length - 1 do
            bytes.[i] <- byte written.[i]
        bytes
