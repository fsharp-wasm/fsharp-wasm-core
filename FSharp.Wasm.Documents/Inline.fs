/// The inside of a paragraph, as a flat list of what stands in it, and that written as Markdown: formats opened and closed around the runs that share them, what Markdown would read as markup escaped,
/// and the places of the comments found again in what was written.
namespace FSharp.Wasm.Documents

open System.Collections.Generic
open System.Text
open FSharp.Wasm.Edit

module private Escape =
    let text = FSharp.Wasm.Markdown.Escape.text
    let blockStart = FSharp.Wasm.Markdown.Escape.blockStart

type internal Format =
    { Bold: bool
      Italic: bool
      Strike: bool
      Code: bool }

[<RequireQualifiedAccess>]
type internal Piece =
    | Run of string * Format
    | Break
    | LinkStart
    | LinkEnd of url: string
    /// an image or a footnote mark: written as it is
    | Raw of string
    /// the start or the end of what a comment stands on
    | Mark of id: string * start: bool

/// Where a mark came to stand: a line of the written text and a column in it.
type internal Spot = { Id: string; Start: bool; Line: int; Col: int }

module internal Inline =

    let plain = { Bold = false; Italic = false; Strike = false; Code = false }

    let private opening (f: Format) =
        (if f.Strike then "~~" else "") + (if f.Bold then "**" else "") + (if f.Italic then "*" else "") + (if f.Code then "`" else "")
    let private closing (f: Format) =
        (if f.Code then "`" else "") + (if f.Italic then "*" else "") + (if f.Bold then "**" else "") + (if f.Strike then "~~" else "")

    /// The pieces as lines of Markdown.
    let write (inTable: bool) (pieces: Piece list) : string list * Spot list =
        let lines = ResizeArray<string>()
        let line = StringBuilder()
        let spots = ResizeArray<Spot>()
        let mutable format = plain
        // spaces wait: they belong outside the closing mark of a format, and before the opening mark of the next
        let mutable spaces = ""
        let mutable starting : string list = []
        let close () =
            line.Append(closing format) |> ignore
            format <- plain
        let flush () =
            line.Append(spaces) |> ignore
            spaces <- ""
        /// what follows is text: the comments that start here start at it
        let place () =
            for id in List.rev starting do spots.Add { Id = id; Start = true; Line = lines.Count; Col = line.Length }
            starting <- []
        let change (next: Format) =
            if next <> format then
                close ()
                flush ()
                line.Append(opening next) |> ignore
                format <- next
            else flush ()
        let newLine () =
            close ()
            spaces <- ""
            lines.Add(line.ToString())
            line.Clear() |> ignore
        for piece in pieces do
            match piece with
            | Piece.Run(text, wanted) ->
                let inner = text.Trim()
                if inner = "" then spaces <- spaces + text
                else
                    let before = text.Substring(0, text.IndexOf(inner.[0]))
                    let after = text.Substring(before.Length + inner.Length)
                    spaces <- spaces + before
                    change wanted
                    place ()
                    line.Append(if wanted.Code then inner else Escape.text inTable inner) |> ignore
                    spaces <- after
            | Piece.Raw raw ->
                change plain
                place ()
                line.Append(raw) |> ignore
            | Piece.LinkStart ->
                change plain
                line.Append('[') |> ignore
            | Piece.LinkEnd url ->
                close ()
                line.Append("](").Append(url.Replace(" ", "%20").Replace("(", "%28").Replace(")", "%29")).Append(')') |> ignore
                flush ()
            | Piece.Break ->
                // a hard break of Markdown; a table cell has one line, so a space there
                if inTable then spaces <- spaces + " "
                else
                    close ()
                    line.Append('\\') |> ignore
                    newLine ()
            | Piece.Mark(id, true) -> starting <- id :: starting
            | Piece.Mark(id, false) -> spots.Add { Id = id; Start = false; Line = lines.Count; Col = line.Length }
        place ()
        newLine ()
        List.ofSeq lines, List.ofSeq spots

    /// A paragraph that Markdown would read as a block of its own gets its escape, and the marks behind it move along.
    let protect (written: string list, spots: Spot list) : string list * Spot list =
        match written with
        | head :: rest ->
            match Escape.blockStart head with
            | ValueSome at ->
                (head.Substring(0, at) + "\\" + head.Substring at) :: rest,
                spots |> List.map (fun s -> if s.Line = 0 && s.Col > at then { s with Col = s.Col + 1 } else s)
            | ValueNone -> written, spots
        | [] -> written, spots

/// The Markdown being put together, and where the places of the comments came to stand in it.
type internal Sheet() =
    let lines = ResizeArray<string>()
    let starts = Dictionary<string, Pos>()
    let ends = Dictionary<string, Pos>()

    member _.Count = lines.Count
    member _.Add(line: string) = lines.Add line

    /// The lines of a block, `prefix` before the first and `indent` before the others, with its marks.
    member _.Put(prefix: string, indent: string, text: string list, spots: Spot list) =
        let first = lines.Count
        for s in spots do
            let at = { Line = first + s.Line; Col = s.Col + (if s.Line = 0 then prefix.Length else indent.Length) }
            if s.Start then
                if not (starts.ContainsKey s.Id) then starts.[s.Id] <- at
            else ends.[s.Id] <- at
        text |> List.iteri (fun i t -> lines.Add((if i = 0 then prefix else indent) + t))

    /// The passage between the two marks of a comment, or its place when only one was found.
    member _.Place(id: string) : (Pos * Pos) option =
        match (if starts.ContainsKey id then Some starts.[id] else None), (if ends.ContainsKey id then Some ends.[id] else None) with
        | Some a, Some b -> Some(Pos.lower a b, Pos.higher a b)
        | Some a, None
        | None, Some a -> Some(a, a)
        | None, None -> None

    member _.Lines : string[] =
        if lines.Count = 0 then [| "" |] else lines.ToArray()
