/// A Word document read as Markdown: headings, paragraphs with their emphasis and links, lists, tables, code and quotes, footnotes, and the comments with the passages they stand on.  What Markdown
/// cannot say (colours, fonts, page layout, the pictures themselves) is left out; deleted text of tracked changes is left out, inserted text is kept.
namespace FSharp.Wasm.Docx

open FSharp.Wasm.Data
open FSharp.Wasm.Edit

/// What a person or a program wrote beside the text.
type Note = { Author: string; Body: string; Created: int64 }

/// A comment of the document: the passage it stands on (`From` before or at `To`), the replies to it, and whether it was marked as done.
type Remark =
    { Note: Note
      Replies: Note list
      Done: bool
      From: Pos
      To: Pos }

type Document = { Lines: string[]; Remarks: Remark list }

[<RequireQualifiedAccess>]
type private Block =
    | Paragraph of prefix: string * indent: string * lines: string list * spots: Spot list
    | Item of prefix: string * indent: string * lines: string list * spots: Spot list
    | Code of line: string * spots: Spot list
    | Table of rows: (string * Spot list) list

/// What the walk through the body keeps.
type private Reading(styles: Map<string, Style>, numbering: Map<string, Level>, links: Map<string, string * string>) =
    let blocks = ResizeArray<Block>()
    let mutable counters : Map<string, int> = Map.empty
    let mutable restarted : Set<string> = Set.empty
    /// widths of the list markers above the current level
    let mutable widths : int list = []
    /// marks that stand between paragraphs wait for the next one
    let mutable waiting : Piece list = []
    let mutable notes : string list = []

    member _.Blocks = blocks
    member _.Footnotes = List.rev notes

    member _.Between(piece: Piece) =
        match piece with
        | Piece.Mark(id, false) when blocks.Count > 0 ->
            // an end after a paragraph is the end of that paragraph
            let at (lines: string list) = { Id = id; Start = false; Line = lines.Length - 1; Col = (List.last lines).Length }
            let last = blocks.Count - 1
            blocks.[last] <-
                match blocks.[last] with
                | Block.Paragraph(p, i, lines, spots) -> Block.Paragraph(p, i, lines, spots @ [ at lines ])
                | Block.Item(p, i, lines, spots) -> Block.Item(p, i, lines, spots @ [ at lines ])
                | Block.Code(line, spots) -> Block.Code(line, spots @ [ at [ line ] ])
                | Block.Table rows ->
                    let row, spots = List.last rows
                    Block.Table(List.take (rows.Length - 1) rows @ [ row, spots @ [ at [ row ] ] ])
        | _ -> waiting <- waiting @ [ piece ]

    member private this.Run(run: XmlNode) : Piece list * XmlNode list =
        let properties = Xml.child "w:rPr" run
        if Word.on "w:vanish" properties then [], []
        else
            let styled (ask: Style -> 'a option) = properties |> Option.bind (Word.childValue "w:rStyle") |> Option.bind (Word.inherited styles 0 ask)
            let font = properties |> Option.bind (Xml.child "w:rFonts") |> Option.bind (Xml.attribute "w:ascii")
            let format =
                { Bold = Word.on "w:b" properties
                  Italic = Word.on "w:i" properties
                  Strike = Word.on "w:strike" properties || Word.on "w:dstrike" properties
                  Code =
                    font |> Option.exists Word.monospace
                    || styled (fun s -> if s.Monospace || s.Name.Contains "verbatim" || s.Name.Contains "code" then Some true else None) = Some true }
            let pieces = ResizeArray<Piece>()
            let boxes = ResizeArray<XmlNode>()
            let text (t: string) = pieces.Add(Piece.Run(t, format))
            for node in Xml.children run do
                match Xml.name node with
                | "w:t" -> text ((Xml.text node).Replace("\n", " ").Replace("\t", " "))
                | "w:tab" -> text " "
                | "w:br" ->
                    match Xml.attribute "w:type" node with
                    | None
                    | Some "textWrapping" -> pieces.Add Piece.Break
                    | _ -> ()
                | "w:cr" -> pieces.Add Piece.Break
                | "w:noBreakHyphen" -> text "-"
                | "w:commentReference" -> Xml.attribute "w:id" node |> Option.iter (fun id -> pieces.Add(Piece.Mark("@" + id, true)))
                | "w:footnoteReference" ->
                    Xml.attribute "w:id" node
                    |> Option.iter (fun id ->
                        notes <- id :: notes
                        pieces.Add(Piece.Raw("[^" + string notes.Length + "]")))
                | "w:drawing"
                | "w:pict"
                | "w:object"
                | "mc:AlternateContent" ->
                    let shown =
                        if Xml.name node = "mc:AlternateContent" then Xml.child "mc:Choice" node |> Option.defaultValue node
                        else node
                    boxes.AddRange(Xml.descendants "w:txbxContent" shown)
                    match Xml.descendants "a:blip" shown |> List.tryHead |> Option.bind (Xml.attribute "r:embed") with
                    | Some id ->
                        let description =
                            Xml.descendants "wp:docPr" shown
                            |> List.tryHead
                            |> Option.bind (fun d -> Xml.attribute "descr" d |> Option.orElse (Xml.attribute "name" d))
                            |> Option.defaultValue "image"
                        let target = Map.tryFind id links |> Option.map snd |> Option.defaultValue "image"
                        pieces.Add(Piece.Raw("![" + description.Replace("[", "(").Replace("]", ")").Replace("\n", " ") + "](" + target.Replace(" ", "%20") + ")"))
                    | None -> ()
                | _ -> ()
            List.ofSeq pieces, List.ofSeq boxes

    /// The pieces of a paragraph, and the text boxes anchored in it.
    member private this.Content(node: XmlNode) : Piece list * XmlNode list =
        let pieces = ResizeArray<Piece>()
        let boxes = ResizeArray<XmlNode>()
        let rec walk (node: XmlNode) =
            for c in Xml.children node do
                match Xml.name c with
                | "w:r" ->
                    let found, inside = this.Run c
                    pieces.AddRange found
                    boxes.AddRange inside
                | "w:hyperlink" ->
                    match Xml.attribute "r:id" c |> Option.bind (fun id -> Map.tryFind id links) with
                    | Some(_, url) ->
                        pieces.Add Piece.LinkStart
                        walk c
                        pieces.Add(Piece.LinkEnd url)
                    | None -> walk c
                | "w:commentRangeStart" -> Xml.attribute "w:id" c |> Option.iter (fun id -> pieces.Add(Piece.Mark(id, true)))
                | "w:commentRangeEnd" -> Xml.attribute "w:id" c |> Option.iter (fun id -> pieces.Add(Piece.Mark(id, false)))
                | "w:ins"
                | "w:moveTo"
                | "w:smartTag"
                | "w:customXml"
                | "w:sdt"
                | "w:sdtContent"
                | "w:fldSimple"
                | "w:dir"
                | "w:bdo" -> walk c
                | _ -> ()
        walk node
        List.ofSeq pieces, List.ofSeq boxes

    member private this.Paragraph(node: XmlNode) : unit =
        let properties = Xml.child "w:pPr" node
        let styleId = properties |> Option.bind (Word.childValue "w:pStyle") |> Option.defaultValue ""
        let styled ask = Word.inherited styles 0 ask styleId
        let styleName = Map.tryFind styleId styles |> Option.map (fun s -> s.Name) |> Option.defaultValue ""
        let content, boxes = this.Content node
        let pieces = waiting @ content
        waiting <- []
        let shown = pieces |> List.exists (fun p -> match p with Piece.Run(t, _) -> t.Trim() <> "" | Piece.Raw _ -> true | _ -> false)
        let allCode =
            shown && pieces |> List.forall (fun p -> match p with Piece.Run(t, f) -> f.Code || t.Trim() = "" | Piece.Raw _ -> false | _ -> true)
        let codeStyle =
            styleName.Contains "code" || styleName.Contains "preformatted" || styled (fun s -> if s.Monospace then Some true else None) = Some true
        let level =
            properties |> Option.bind (Word.childValue "w:outlineLvl") |> Word.number |> Option.filter (fun n -> n < 6) |> Option.map (fun n -> n + 1)
            |> Option.orElse (styled (fun s -> s.Level))
        let numbered =
            let direct = properties |> Option.bind (Xml.child "w:numPr")
            let fromStyle = styled (fun s -> s.Numbering)
            let id = direct |> Option.bind (Word.childValue "w:numId") |> Option.orElse (fromStyle |> Option.map fst)
            let depth =
                direct |> Option.bind (Word.childValue "w:ilvl") |> Word.number
                |> Option.orElse (fromStyle |> Option.bind snd)
                |> Option.defaultValue 0
            match id with
            | Some "0"
            | None -> None
            | Some id -> Some(id, min depth 8)
        if codeStyle || allCode then
            // code is written as it is: no marks of emphasis, no escapes
            let text = System.Text.StringBuilder()
            let spots = ResizeArray<Spot>()
            let mutable line = 0
            let lines = ResizeArray<string>()
            for piece in pieces do
                match piece with
                | Piece.Run(t, _) -> text.Append(t) |> ignore
                | Piece.Raw r -> text.Append(r) |> ignore
                | Piece.Break ->
                    lines.Add(text.ToString())
                    text.Clear() |> ignore
                    line <- line + 1
                | Piece.Mark(id, start) -> spots.Add { Id = id; Start = start; Line = line; Col = text.Length }
                | _ -> ()
            lines.Add(text.ToString())
            for i in 0 .. lines.Count - 1 do
                blocks.Add(Block.Code(lines.[i], [ for s in spots do if s.Line = i then yield { s with Line = 0 } ]))
        else
            let written, spots = Inline.write false pieces
            if not shown then
                // an empty paragraph is no block; what marked it waits for the next one
                waiting <- pieces |> List.filter (fun p -> match p with Piece.Mark _ -> true | _ -> false)
            else
                match level, numbered with
                | Some n, _ ->
                    // a heading is one line
                    let prefix = System.String('#', n) + " "
                    let joined, moved = Inline.write true pieces
                    blocks.Add(Block.Paragraph(prefix, "", joined, moved))
                    widths <- []
                | None, Some(id, depth) ->
                    let key = id + "/" + string depth
                    let level = Map.tryFind key numbering |> Option.defaultValue { Bulleted = true; Start = 1; List = id; Restart = None }
                    let counter = level.List + "/" + string depth
                    let count =
                        match level.Restart, Map.tryFind counter counters with
                        | Some first, _ when not (restarted.Contains key) -> first
                        | _, Some c -> c + 1
                        | _, None -> level.Start
                    restarted <- restarted.Add key
                    // an item ends the numbering of the levels below it
                    counters <- [ depth + 1 .. 8 ] |> List.fold (fun m d -> Map.remove (level.List + "/" + string d) m) (Map.add counter count counters)
                    let marker = if level.Bulleted then "- " else string count + ". "
                    // "List Bullet 2" indents by its style alone, in a list of its own
                    let shown = if styleName.StartsWith "list " then max depth ((Word.number (Some(styleName.Substring(styleName.Length - 1))) |> Option.defaultValue 1) - 1) else depth
                    let above = widths |> List.truncate shown
                    let indent = System.String(' ', List.sum above)
                    widths <- above @ [ marker.Length ]
                    blocks.Add(Block.Item(indent + marker, indent + System.String(' ', marker.Length), written, spots))
                | None, None ->
                    let quoted = styleName.Contains "quote" || styleName = "block text"
                    let prefix = if quoted then "> " else ""
                    // what Markdown would read as a block of its own is escaped
                    let written, spots =
                        match written with
                        | head :: rest ->
                            match Inline.blockStart head with
                            | ValueSome at ->
                                (head.Substring(0, at) + "\\" + head.Substring at) :: rest,
                                spots |> List.map (fun s -> if s.Line = 0 && s.Col > at then { s with Col = s.Col + 1 } else s)
                            | ValueNone -> written, spots
                        | [] -> written, spots
                    blocks.Add(Block.Paragraph(prefix, prefix, written, spots))
                    widths <- []
        for box in boxes do this.Body box

    member private this.Cell(cell: XmlNode) : string * Spot list =
        let pieces =
            Xml.descendants "w:p" cell
            |> List.mapi (fun i p -> (if i > 0 then [ Piece.Run(" ", Inline.plain) ] else []) @ fst (this.Content p))
            |> List.concat
        let written, spots = Inline.write true pieces
        List.head written, spots

    member private this.Table(table: XmlNode) : unit =
        let rows =
            Xml.elements "w:tr" table
            |> List.map (fun row ->
                Xml.elements "w:tc" row
                |> List.collect (fun cell ->
                    let span = Xml.child "w:tcPr" cell |> Option.bind (Word.childValue "w:gridSpan") |> Word.number |> Option.defaultValue 1
                    // a cell over several columns stands in the first of them
                    this.Cell cell :: List.replicate (max 0 (span - 1)) ("", [])))
        let columns = rows |> List.fold (fun n r -> max n r.Length) 0
        if columns > 0 then
            let line (cells: (string * Spot list) list) =
                let cells = cells @ List.replicate (columns - cells.Length) ("", [])
                let text = System.Text.StringBuilder("|")
                let spots = ResizeArray<Spot>()
                for cell, marks in cells do
                    text.Append(' ') |> ignore
                    for s in marks do spots.Add { s with Line = 0; Col = text.Length + s.Col }
                    text.Append(cell).Append(" |") |> ignore
                text.ToString(), List.ofSeq spots
            let ruler = "|" + String.replicate columns " --- |"
            blocks.Add(
                match rows |> List.map line with
                | head :: rest -> Block.Table(head :: (ruler, []) :: rest)
                | [] -> Block.Table [])
            widths <- []

    member this.Body(node: XmlNode) : unit =
        for c in Xml.children node do
            match Xml.name c with
            | "w:p" -> this.Paragraph c
            | "w:tbl" -> this.Table c
            | "w:sdt"
            | "w:sdtContent"
            | "w:customXml"
            | "w:ins"
            | "w:moveTo" -> this.Body c
            | "w:commentRangeStart" -> Xml.attribute "w:id" c |> Option.iter (fun id -> this.Between(Piece.Mark(id, true)))
            | "w:commentRangeEnd" -> Xml.attribute "w:id" c |> Option.iter (fun id -> this.Between(Piece.Mark(id, false)))
            | _ -> ()

module Docx =

    /// The paragraphs of a note or of a comment as one text.
    let private body (node: XmlNode) =
        Xml.descendants "w:p" node
        |> List.map (fun p -> Xml.descendants "w:t" p |> List.map Xml.text |> String.concat "")
        |> String.concat "\n"
        |> fun t -> t.Trim()

    /// The lines of the blocks, and where every mark came to stand.
    let private assemble (blocks: ResizeArray<Block>) =
        let lines = ResizeArray<string>()
        let starts = System.Collections.Generic.Dictionary<string, Pos>()
        let ends = System.Collections.Generic.Dictionary<string, Pos>()
        let mark (line: int) (shift: int) (s: Spot) =
            let at = { Line = line + s.Line; Col = shift + s.Col }
            if s.Start then
                if not (starts.ContainsKey s.Id) then starts.[s.Id] <- at
            else ends.[s.Id] <- at
        let prefixed (prefix: string) (indent: string) (text: string list) (spots: Spot list) =
            let first = lines.Count
            for s in spots do mark first (if s.Line = 0 then prefix.Length else indent.Length) s
            text |> List.iteri (fun i t -> lines.Add((if i = 0 then prefix else indent) + t))
        for i in 0 .. blocks.Count - 1 do
            let previous = if i > 0 then Some blocks.[i - 1] else None
            let joins =
                match previous, blocks.[i] with
                | Some(Block.Item _), Block.Item _
                | Some(Block.Code _), Block.Code _ -> true
                | _ -> false
            let code (b: Block option) =
                match b with
                | Some(Block.Code _) -> true
                | _ -> false
            if code previous && not (code (Some blocks.[i])) then lines.Add "```"
            if i > 0 && not joins then lines.Add ""
            match blocks.[i] with
            | Block.Paragraph(prefix, indent, text, spots)
            | Block.Item(prefix, indent, text, spots) -> prefixed prefix indent text spots
            | Block.Code(line, spots) ->
                if not (code previous) then lines.Add "```"
                prefixed "" "" [ line ] spots
            | Block.Table rows ->
                for row, spots in rows do prefixed "" "" [ row ] spots
        if blocks.Count > 0 then
            match blocks.[blocks.Count - 1] with
            | Block.Code _ -> lines.Add "```"
            | _ -> ()
        lines, starts, ends

    let private note (comment: XmlNode) =
        { Author = Xml.attribute "w:author" comment |> Option.defaultValue ""
          Body = body comment
          Created =
            match Xml.attribute "w:date" comment with
            | Some d ->
                match Dates.parse d with
                | ValueSome ms -> ms
                | ValueNone -> 0L
            | None -> 0L }

    /// The comments as threads: `extended` says which are replies and which are done, by the paragraph ids of their last paragraphs.
    let private remarks (comments: XmlNode option) (extended: XmlNode option) (place: string -> (Pos * Pos) option) : Remark list =
        match comments with
        | None -> []
        | Some root ->
            let all =
                Xml.elements "w:comment" root
                |> List.map (fun c ->
                    let paragraph = Xml.descendants "w:p" c |> List.tryLast |> Option.bind (Xml.attribute "w14:paraId") |> Option.defaultValue ""
                    Xml.attribute "w:id" c |> Option.defaultValue "", paragraph, note c)
            let facts =
                match extended with
                | Some r ->
                    Xml.elements "w15:commentEx" r
                    |> List.fold (fun map e ->
                        let get name = Xml.attribute name e |> Option.defaultValue ""
                        Map.add (get "w15:paraId") (get "w15:paraIdParent", (get "w15:done" = "1")) map) Map.empty
                | None -> Map.empty
            let parent paragraph = Map.tryFind paragraph facts |> Option.map fst |> Option.defaultValue ""
            let rec top (depth: int) (paragraph: string) =
                if parent paragraph = "" || depth > 64 then paragraph else top (depth + 1) (parent paragraph)
            all
            |> List.filter (fun (_, paragraph, _) -> parent paragraph = "")
            |> List.map (fun (id, paragraph, head) ->
                let from, to' =
                    match place id with
                    | Some found -> found
                    | None -> { Line = 0; Col = 0 }, { Line = 0; Col = 0 }
                { Note = head
                  Replies = [ for _, p, reply in all do if parent p <> "" && top 0 p = paragraph then yield reply ]
                  Done = Map.tryFind paragraph facts |> Option.map snd |> Option.defaultValue false
                  From = from
                  To = to' })

    /// Read a DOCX file.
    let read (data: byte[]) : Result<Document, string> =
        match Zip.entries data with
        | Error e -> Error e
        | Ok entries ->
            let part = Word.part data entries
            // the package says where its document is; the usual place when it does not
            let main =
                match part "_rels/.rels" with
                | Ok r ->
                    Word.relationships r
                    |> Map.toList
                    |> List.tryPick (fun (_, (kind, target)) -> if kind.EndsWith "/officeDocument" then Some(Word.resolve "" target) else None)
                | Error _ -> None
                |> Option.defaultValue "word/document.xml"
            let slash = main.LastIndexOf('/')
            let folder = if slash < 0 then "" else main.Substring(0, slash + 1)
            let relations = part (folder + "_rels/" + main.Substring(slash + 1) + ".rels")
            match part main, relations with
            | Error e, _
            | _, Error e -> Error e
            | Ok None, _ -> Error "not a Word document"
            | Ok(Some document), Ok relations ->
                let links = Word.relationships relations
                /// a part the document names by the kind of its relationship
                let named (kind: string) =
                    links
                    |> Map.toList
                    |> List.tryPick (fun (_, (k, target)) -> if k.EndsWith("/" + kind) then Some(Word.resolve folder target) else None)
                    |> fun path ->
                        match path with
                        | Some p -> part p
                        | None -> Ok None
                match named "styles", named "numbering", named "comments", named "commentsExtended", named "footnotes" with
                | Ok styles, Ok numbering, Ok comments, Ok extended, Ok footnotes ->
                    match Xml.child "w:body" document with
                    | None -> Error "not a Word document: it has no body"
                    | Some content ->
                        let reading = Reading(Word.styles styles, Word.numbering numbering, links)
                        reading.Body content
                        let lines, starts, ends = assemble reading.Blocks
                        let definitions =
                            match footnotes with
                            | Some root -> Xml.elements "w:footnote" root
                            | None -> []
                        reading.Footnotes
                        |> List.iteri (fun i id ->
                            match definitions |> List.tryFind (fun f -> Xml.attribute "w:id" f = Some id) with
                            | Some f ->
                                lines.Add ""
                                lines.Add("[^" + string (i + 1) + "]: " + (body f).Replace("\n", " "))
                            | None -> ())
                        if lines.Count = 0 then lines.Add ""
                        let place (id: string) =
                            let found (d: System.Collections.Generic.Dictionary<string, Pos>) (key: string) =
                                if d.ContainsKey key then Some d.[key] else None
                            match found starts id, found ends id with
                            | Some a, Some b -> Some(Pos.lower a b, Pos.higher a b)
                            | Some a, None
                            | None, Some a -> Some(a, a)
                            // only a reference: the comment stands on the place of it
                            | None, None -> found starts ("@" + id) |> Option.map (fun a -> a, a)
                        Ok { Lines = lines.ToArray(); Remarks = remarks comments extended place }
                | Error e, _, _, _, _
                | _, Error e, _, _, _
                | _, _, Error e, _, _
                | _, _, _, Error e, _
                | _, _, _, _, Error e -> Error e
