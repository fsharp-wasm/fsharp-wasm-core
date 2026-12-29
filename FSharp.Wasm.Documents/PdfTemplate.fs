/// A printed document as text its owner can change: Markdown with merge fields, filled by `Template` and set on pages by `PdfWrite`.  A line of the template is a line on paper.  A list whose items
/// are all "Label: value" is set as labelled values.
namespace FSharp.Wasm.Documents

open System.Text
open FSharp.Wasm.Info

/// What a template is filled from: a value by its name, and a table by its name; None for a name there is none of.
type Merge = FSharp.Wasm.Info.Merge

[<RequireQualifiedAccess>]
module PdfTemplate =

    let private parse (template: string) : Element = MarkdownElement.read template |> Template.fields

    /// The names a template asks for, in the order they are written.
    let names (template: string) : string list = Template.names (parse template)

    /// The names a template asks for that the merge has nothing for: a mistyped field, shown to whoever writes the template.
    let unknown (merge: Merge) (template: string) : string list = Template.unknown merge (parse template)

    /// The text of a block as lines of paper: a line end of the source ends one, a hard break leaves an empty line after it.
    let private lines (e: Element) : string =
        let out = StringBuilder()
        let rec add (e: Element) =
            match e.Kind with
            | Kind.Text -> out.Append(Element.str "text" e) |> ignore
            | Kind.Break ->
                if Element.flag "hard" e then out.Append("\n\n") |> ignore
                else
                    // the space the reader joins two lines with is not wanted at the break
                    while out.Length > 0 && out.[out.Length - 1] = ' ' do out.Length <- out.Length - 1
                    out.Append('\n') |> ignore
            | _ -> List.iter add e.Kids
        add e
        out.ToString()

    let private itemLines (item: Element) : string =
        item.Kids |> List.choose (fun k -> if k.Kind = Kind.Paragraph then Some(lines k) else None) |> String.concat "\n"

    /// "Label: value" of an item of a list that is set as labelled values; None without a value to set.
    let private labelled (item: Element) : (string * string) option =
        let text = itemLines item
        match text.IndexOf ": " with
        | at when at > 0 && text.Substring(at + 2).Trim() <> "" -> Some(text.Substring(0, at), text.Substring(at + 2))
        | _ -> None

    let private row (e: Element) : string list = e.Kids |> List.map lines

    /// The items of the pages for a filled template.
    let rec private items (e: Element) : PdfItem list =
        match e.Kind with
        | Kind.Doc
        | Kind.Quote -> List.collect items e.Kids
        | Kind.Heading -> [ PdfItem.Heading(lines e) ]
        | Kind.Paragraph -> [ PdfItem.Paragraph(lines e) ]
        | Kind.List when Element.str "set" e = "fields" ->
            match List.choose labelled e.Kids with
            | [] -> []
            | fields -> [ PdfItem.Fields fields ]
        | Kind.List ->
            let start = Element.int "start" -1 e
            e.Kids
            |> List.mapi (fun i item -> PdfItem.Paragraph((if start < 0 then "• " else string (start + i) + ". ") + itemLines item))
        | Kind.Table ->
            match e.Kids with
            | [] -> []
            | header :: rows ->
                let column (cell: Element) =
                    let width = match Element.prop "width" cell with FSharp.Wasm.Graph.Num w -> w | _ -> 1.0
                    lines cell, width, Element.str "align" cell = "end"
                [ PdfItem.Table(List.map column header.Kids, List.map row rows) ]
        | Kind.Rule -> [ PdfItem.Space ]
        | Kind.Code -> [ for line in (Element.plainText e).Split('\n') -> PdfItem.Paragraph line ]
        | _ -> []

    /// The items of the pages: what `PdfWrite.write` sets.
    let render (merge: Merge) (template: string) : PdfItem list =
        parse template |> Template.fill merge |> items
