/// A printed document as text its owner can change: Markdown with merge fields.  `{{name}}` is replaced by a value wherever it stands; a paragraph that is only `{{table:name}}` becomes that
/// table.  A line of the template is a line on paper.  A list whose items are all "Label: value" is set as labelled values.  A block whose fields all come out empty is left out, so that one
/// template serves the learner with a second guardian and the one without.
namespace FSharp.Wasm.Documents

open System.Text
open FSharp.Wasm.Markdown

/// What a template is filled from: a value by its name, and a table by its name; None for a name there is none of.
type Merge =
    { Field: string -> string option
      Table: string -> ((string * float * bool) list * string list list) option }

[<RequireQualifiedAccess>]
module PdfTemplate =

    let private tablePrefix = "table:"

    /// The text with its fields filled in, whether it had any, and whether any of them had something to say.  A name the merge does not know stays as it is written, to be seen.
    let private fill (merge: Merge) (text: string) : string * bool * bool =
        let out = StringBuilder()
        let mutable asked = false
        let mutable told = false
        let mutable at = 0
        while at < text.Length do
            let opening = text.IndexOf("{{", at)
            let closing = if opening < 0 then -1 else text.IndexOf("}}", opening + 2)
            if closing < 0 then
                out.Append(text.Substring at) |> ignore
                at <- text.Length
            else
                out.Append(text.Substring(at, opening - at)) |> ignore
                asked <- true
                match merge.Field(text.Substring(opening + 2, closing - opening - 2).Trim()) with
                | Some value ->
                    told <- told || value <> ""
                    out.Append value |> ignore
                | None ->
                    told <- true
                    out.Append(text.Substring(opening, closing + 2 - opening)) |> ignore
                at <- closing + 2
        out.ToString(), asked, told

    /// The names between braces, in the order they are written.
    let names (template: string) : string list =
        let found = System.Collections.Generic.List<string>()
        let mutable opening = template.IndexOf "{{"
        while opening >= 0 do
            let closing = template.IndexOf("}}", opening + 2)
            if closing < 0 then opening <- -1
            else
                let name = template.Substring(opening + 2, closing - opening - 2).Trim()
                if not (found.Contains name) then found.Add name
                opening <- template.IndexOf("{{", closing + 2)
        List.ofSeq found

    /// The names a template asks for that the merge has nothing for: a mistyped field, shown to whoever writes the template.
    let unknown (merge: Merge) (template: string) : string list =
        names template
        |> List.filter (fun name ->
            if name.StartsWith tablePrefix then (merge.Table(name.Substring tablePrefix.Length)).IsNone
            else (merge.Field name).IsNone)

    /// The text of runs, a line where the source has one.
    let private plain (runs: Run list) : string =
        let out = StringBuilder()
        let mutable line = -1
        for run in runs do
            if line >= 0 && run.Line <> line then
                // the space the parser joins two lines with is not wanted at the break
                while out.Length > 0 && out.[out.Length - 1] = ' ' do out.Length <- out.Length - 1
                out.Append('\n') |> ignore
            line <- run.Line
            out.Append(run.Text) |> ignore
        out.ToString().Trim()

    /// The filled text, unless it is empty or asked for fields that are all empty.
    let private said (merge: Merge) (text: string) : string option =
        let filled, asked, told = fill merge text
        if filled.Trim() = "" || (asked && not told) then None else Some filled

    let private tableOf (merge: Merge) (text: string) =
        if text.StartsWith "{{" && text.EndsWith "}}" then
            let name = text.Substring(2, text.Length - 4).Trim()
            if name.StartsWith tablePrefix then merge.Table(name.Substring tablePrefix.Length) else None
        else None

    /// "Label: value" of a list item, when it is written so.
    let private labelled (text: string) : (string * string) option =
        match text.IndexOf ": " with
        | at when at > 0 && at < 40 -> Some(text.Substring(0, at), text.Substring(at + 2))
        | _ -> if text.EndsWith ":" && text.Length < 40 then Some(text.Substring(0, text.Length - 1), "") else None

    let rec private block (merge: Merge) (node: Node) : PdfItem list =
        match node.Block with
        | Block.Heading(_, runs) -> said merge (plain runs) |> Option.map PdfItem.Heading |> Option.toList
        | Block.Paragraph runs ->
            let text = plain runs
            match tableOf merge text with
            | Some(columns, rows) -> if rows.IsEmpty then [] else [ PdfItem.Table(columns, rows) ]
            | None -> said merge text |> Option.map PdfItem.Paragraph |> Option.toList
        | Block.List(start, items) ->
            let texts =
                items
                |> List.map (fun item ->
                    item.Children
                    |> List.choose (fun child -> match child.Block with Block.Paragraph runs -> Some(plain runs) | _ -> None)
                    |> String.concat "\n")
            let pairs = texts |> List.map labelled
            if not texts.IsEmpty && pairs |> List.forall Option.isSome then
                let fields = pairs |> List.choose id |> List.choose (fun (label, value) -> said merge value |> Option.map (fun v -> label, v))
                if fields.IsEmpty then [] else [ PdfItem.Fields fields ]
            else
                let mark (i: int) = match start with Some n -> string (n + i) + ". " | None -> "• "
                texts |> List.choose (said merge) |> List.mapi (fun i text -> PdfItem.Paragraph(mark i + text))
        | Block.Table(align, header, rows) ->
            let filled (cells: Run list list) = cells |> List.map (fun cell -> let text, _, _ = fill merge (plain cell) in text)
            let columns =
                filled header |> List.mapi (fun i title -> title, 1.0, (List.tryItem i align = Some Align.End))
            [ PdfItem.Table(columns, rows |> List.map filled) ]
        | Block.Rule -> [ PdfItem.Space ]
        | Block.Quote nodes -> nodes |> List.collect (block merge)
        | Block.Code(_, lines, _) -> lines |> List.choose (said merge) |> List.map PdfItem.Paragraph
        | _ -> []

    /// The items of the pages: what `PdfWrite.write` sets.
    let render (merge: Merge) (template: string) : PdfItem list =
        Parser.parse template |> List.collect (block merge)
