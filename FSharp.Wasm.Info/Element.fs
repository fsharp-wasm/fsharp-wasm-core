namespace FSharp.Wasm.Info

open System.Text
open FSharp.Wasm.Graph

/// Where an element stands in the text it was read from: it starts at `Col` of line `Line` and ends on line `Last` (from 0).
[<Struct>]
type Origin = { Line: int; Col: int; Last: int }

/// A part of a document as a value, the same shape whatever it came from: what a reader of a format makes and a writer of one reads.  `Kind` is open (an application names its own); the kinds that
/// formats share are in `Kind`.  `Props` are by name and hold no `Nil`.  `Origin` says where it was read and is no part of what it is (see `Element.same`).
type Element =
    { Kind: string
      Props: (string * Atom) list
      Kids: Element list
      Origin: Origin voption }

/// The kinds that more than one format has.
[<RequireQualifiedAccess>]
module Kind =
    [<Literal>]
    let Doc = "doc"
    [<Literal>]
    let Heading = "heading"
    [<Literal>]
    let Paragraph = "para"
    [<Literal>]
    let Text = "text"
    [<Literal>]
    let Break = "break"
    /// A picture: `src` is where it is, its text is what it shows (read aloud, searched, and shown where it cannot be drawn).
    [<Literal>]
    let Image = "image"
    /// A place for a value in a template: `key` names it, `table` says that a table stands there; its text is how it is written (see `Template`).
    [<Literal>]
    let Field = "field"
    [<Literal>]
    let Code = "code"
    [<Literal>]
    let Quote = "quote"
    [<Literal>]
    let List = "list"
    [<Literal>]
    let Item = "item"
    [<Literal>]
    let Table = "table"
    [<Literal>]
    let Row = "row"
    [<Literal>]
    let Cell = "cell"
    [<Literal>]
    let Rule = "rule"
    [<Literal>]
    let FrontMatter = "front"
    /// Cells: a `table` below it, or a `Doc`'s map of them.
    [<Literal>]
    let Sheet = "sheet"
    /// A chart: `of` names its kind, its data is referred to (`x="#data!A2:A13"`), its parts are `series`, `axis` and `note` below it.
    [<Literal>]
    let Chart = "chart"
    [<Literal>]
    let Series = "series"
    [<Literal>]
    let Axis = "axis"
    [<Literal>]
    let Note = "note"
    /// A sheet of its own on which what is below stands where it says.
    [<Literal>]
    let Page = "page"
    /// Boxes and the links between them (see `DiagramElement`); `direction` "right" runs it from left to right, otherwise from the top down.
    [<Literal>]
    let Diagram = "diagram"
    /// A link of a diagram: `from` and `to` are `#name`s of its boxes.
    [<Literal>]
    let Edge = "edge"
    /// What is shown here by name: `of` says what, `as` which view of it (see `EmbedElement`).  Its kids are none until `EmbedElement.expand` fills them.
    [<Literal>]
    let Embed = "embed"
    /// What is placed, not flowed: `x`, `y`, `w`, `h` from where it stands.
    [<Literal>]
    let Frame = "frame"
    /// Its kids stand side by side, each a column; `width` of a kid is its share of the row.  Where the columns would be too narrow they stand one under the other.
    [<Literal>]
    let Columns = "columns"
    /// Blocks that belong together, in an outline of their own: `shape` is a rectangle, "round", "ellipse", "diamond" or "none" (no outline: only a group, as the rows of a column); `fill`,
    /// `stroke` (colours as `#rgb` or `#rrggbb`), `line` (its width), `pad`, `height`.  Boxes hold anything, columns and boxes among it.
    [<Literal>]
    let Box = "box"

module Element =

    let node (kind: string) (props: (string * Atom) list) (kids: Element list) : Element =
        { Kind = kind; Props = props |> List.filter (fun (_, v) -> v <> Nil) |> List.sortBy fst; Kids = kids; Origin = ValueNone }

    let leaf (kind: string) (props: (string * Atom) list) : Element = node kind props []

    let text (s: string) : Element = leaf Kind.Text [ "text", Text s ]

    let at (line: int) (col: int) (e: Element) : Element = { e with Origin = ValueSome { Line = line; Col = col; Last = line } }

    /// A block over the lines from `first` to `last`.
    let over (first: int) (last: int) (e: Element) : Element = { e with Origin = ValueSome { Line = first; Col = 0; Last = last } }

    let prop (name: string) (e: Element) : Atom =
        match e.Props |> List.tryFind (fun (n, _) -> n = name) with
        | Some(_, v) -> v
        | None -> Nil

    let str (name: string) (e: Element) : string = Atom.toText (prop name e)
    let flag (name: string) (e: Element) : bool = prop name e = Bool true
    /// A number of a property that is none below zero, `fallback` otherwise.
    let size (name: string) (fallback: float) (e: Element) : float = match prop name e with Num n when n >= 0.0 -> n | _ -> fallback
    /// `#rgb` or `#rrggbb` of a property as 0xRRGGBB; none for anything else.
    let color (name: string) (e: Element) : int voption =
        let s = str name e
        let digit (c: char) =
            if c >= '0' && c <= '9' then int c - int '0'
            elif c >= 'a' && c <= 'f' then int c - int 'a' + 10
            elif c >= 'A' && c <= 'F' then int c - int 'A' + 10
            else -1
        if (s.Length <> 4 && s.Length <> 7) || s.[0] <> '#' || s.Substring(1) |> Seq.exists (fun c -> digit c < 0) then ValueNone
        else
            let digits = if s.Length = 4 then [| for i in 1 .. 3 do yield! [ digit s.[i]; digit s.[i] ] |] else [| for i in 1 .. 6 -> digit s.[i] |]
            ValueSome(digits |> Array.fold (fun n d -> n * 16 + d) 0)
    let int (name: string) (fallback: int) (e: Element) : int = match prop name e with Num n -> int n | _ -> fallback

    /// The same content: kinds, properties and children, wherever they were read.
    let rec same (a: Element) (b: Element) : bool =
        let rec all (xs: Element list) (ys: Element list) =
            match xs, ys with
            | [], [] -> true
            | x :: xs, y :: ys -> same x y && all xs ys
            | _ -> false
        a.Kind = b.Kind && a.Props = b.Props && all a.Kids b.Kids

    /// Every element, a parent before its children.
    let rec fold (f: 's -> Element -> 's) (state: 's) (e: Element) : 's = e.Kids |> List.fold (fold f) (f state e)

    /// The text of all that is in it, as it is read.
    let plainText (e: Element) : string =
        let out = StringBuilder()
        fold (fun () x ->
                match x.Kind with
                | Kind.Text -> out.Append(str "text" x) |> ignore
                | Kind.Break -> out.Append(' ') |> ignore
                | _ -> ()) () e
        out.ToString()
