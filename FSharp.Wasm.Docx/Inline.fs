/// The inside of a paragraph, as a flat list of what stands in it, and that written as Markdown: formats opened and closed around the runs that share them, what Markdown would read as markup escaped,
/// and the places of the comments found again in what was written.
namespace FSharp.Wasm.Docx

open System.Text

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

    let private alphanumeric (text: string) (at: int) = at >= 0 && at < text.Length && System.Char.IsLetterOrDigit text.[at]

    let private escape (inTable: bool) (text: string) =
        let out = StringBuilder()
        for i in 0 .. text.Length - 1 do
            let c = text.[i]
            let needs =
                c = '\\' || c = '`' || c = '*' || c = '[' || c = ']' || c = '<'
                // an underscore inside a word (snake_case) is no emphasis
                || (c = '_' && not (alphanumeric text (i - 1) && alphanumeric text (i + 1)))
                || (c = '~' && i + 1 < text.Length && text.[i + 1] = '~')
                || (c = '|' && inTable)
            if needs then out.Append('\\') |> ignore
            out.Append(c) |> ignore
        out.ToString()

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
                    line.Append(if wanted.Code then inner else escape inTable inner) |> ignore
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

    /// Is a line of text read as the start of a block of its own?  Then the column of the character that has to be escaped.
    let blockStart (text: string) : int voption =
        let followed (at: int) = at >= text.Length || text.[at] = ' '
        if text.Length = 0 then ValueNone
        elif text.[0] = '#' || text.[0] = '>' then ValueSome 0
        elif (text.[0] = '-' || text.[0] = '+') && (followed 1 || text.StartsWith "---") then ValueSome 0
        else
            let mutable digits = 0
            while digits < text.Length && text.[digits] >= '0' && text.[digits] <= '9' do digits <- digits + 1
            if digits > 0 && digits < text.Length && (text.[digits] = '.' || text.[digits] = ')') && followed (digits + 1) then ValueSome digits
            else ValueNone
