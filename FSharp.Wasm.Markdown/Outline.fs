/// The headings of a document: its table of contents, and the section a line stands in.
module FSharp.Wasm.Markdown.Outline

type Heading = { Level: int; Title: string; Line: int }

let rec headings (nodes: Node list) : Heading list =
    nodes
    |> List.collect (fun n ->
        match n.Block with
        | Heading(level, text) -> [ { Level = level; Title = Inline.plain text; Line = n.First } ]
        | Quote children
        | Div(_, children) -> headings children
        | List(_, items) -> items |> List.collect (fun i -> headings i.Children)
        | _ -> [])

/// The titles of the headings above `line`, the outermost first: "Goals" then "Metrics".
let path (all: Heading list) (line: int) : string list =
    all
    |> List.fold (fun (above: Heading list) h ->
        if h.Line > line then above
        else h :: (above |> List.filter (fun a -> a.Level < h.Level))) []
    |> List.rev
    |> List.map (fun h -> h.Title)
