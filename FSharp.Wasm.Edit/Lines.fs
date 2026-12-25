/// A text of several lines being edited: positions, a splice (the one edit of text, which knows its inverse and where it moves a position), and a buffer with a caret and a selection.  The rules of one
/// line (words, characters, surrogate pairs) are `TextBuf`'s.  Pure: no pixels and no clipboard; what moves by the rows of a layout (Up, Down, a page) is the view's.
namespace FSharp.Wasm.Edit

open System
open System.Text

/// A place between the UTF-16 units of a line, both from 0.
type Pos = { Line: int; Col: int }

/// The text from `From` to `To` is replaced by `Text`, whose lines are separated by '\n'.
type Splice = { From: Pos; To: Pos; Text: string }

module Pos =
    let zero : Pos = { Line = 0; Col = 0 }
    let before (a: Pos) (b: Pos) : bool = a.Line < b.Line || (a.Line = b.Line && a.Col < b.Col)
    let lower (a: Pos) (b: Pos) : Pos = if before b a then b else a
    let higher (a: Pos) (b: Pos) : Pos = if before b a then a else b

module Splice =

    /// Where a text that is inserted at `from` ends.
    let endOf (from: Pos) (text: string) : Pos =
        let mutable line = from.Line
        let mutable col = from.Col
        for c in text do
            if c = '\n' then
                line <- line + 1
                col <- 0
            else col <- col + 1
        { Line = line; Col = col }

    /// Where an end of a marked passage is after the splice.  Text that is inserted at an edge stays outside the passage, text that replaces something of the passage is inside it: a start inside what
    /// was replaced goes to the start of the new text, an end to its end.  A caret or a place on its own is an end.
    let move (isStart: bool) (s: Splice) (p: Pos) : Pos =
        let newEnd = endOf s.From s.Text
        if Pos.before p s.From then p
        elif Pos.before s.To p then
            if p.Line = s.To.Line then { Line = newEnd.Line; Col = newEnd.Col + (p.Col - s.To.Col) }
            else { p with Line = p.Line + (newEnd.Line - s.To.Line) }
        elif s.From = s.To then (if isStart then newEnd else p)
        elif p = s.From then p
        elif p = s.To || not isStart then newEnd
        else s.From

module Lines =

    /// The lines of a text; CRLF is one line end, and there is always at least one line.
    let ofText (text: string) : string[] = text.Replace("\r\n", "\n").Replace("\r", "\n").Split('\n')

    let toText (lines: string[]) : string = String.Join("\n", lines)

    /// The nearest position of the text, never inside a surrogate pair.
    let clamp (lines: string[]) (p: Pos) : Pos =
        let line = max 0 (min (lines.Length - 1) p.Line)
        let s = lines.[line]
        let col = if p.Line < 0 then 0 elif p.Line >= lines.Length then s.Length else max 0 (min s.Length p.Col)
        { Line = line; Col = if col > 0 && col < s.Length && s.[col] >= '\uDC00' && s.[col] <= '\uDFFF' then col - 1 else col }

    let last (lines: string[]) : Pos = { Line = lines.Length - 1; Col = lines.[lines.Length - 1].Length }

    /// The text between two positions (in either order).
    let between (lines: string[]) (a: Pos) (b: Pos) : string =
        let a, b = clamp lines a, clamp lines b
        let lo, hi = Pos.lower a b, Pos.higher a b
        if lo.Line = hi.Line then lines.[lo.Line].Substring(lo.Col, hi.Col - lo.Col)
        else
            let sb = StringBuilder()
            sb.Append(lines.[lo.Line].Substring lo.Col) |> ignore
            for i in lo.Line + 1 .. hi.Line - 1 do sb.Append('\n').Append(lines.[i]) |> ignore
            sb.Append('\n').Append(lines.[hi.Line].Substring(0, hi.Col)) |> ignore
            sb.ToString()

    /// Do a splice: the new lines, and the splice that undoes it.  The lines that are not touched are the same strings.
    let apply (s: Splice) (lines: string[]) : string[] * Splice =
        let a, b = clamp lines s.From, clamp lines s.To
        let from, upTo = Pos.lower a b, Pos.higher a b
        let inserted = ofText s.Text
        let k = inserted.Length
        let head = lines.[from.Line].Substring(0, from.Col)
        let tail = lines.[upTo.Line].Substring upTo.Col
        let result : string[] = Array.zeroCreate (lines.Length - (upTo.Line - from.Line) + k - 1)
        Array.blit lines 0 result 0 from.Line
        for i in 0 .. k - 1 do
            result.[from.Line + i] <- (if i = 0 then head else "") + inserted.[i] + (if i = k - 1 then tail else "")
        Array.blit lines (upTo.Line + 1) result (from.Line + k) (lines.Length - upTo.Line - 1)
        result, { From = from; To = Splice.endOf from (toText inserted); Text = between lines from upTo }

    /// Every place a text stands, line ends included, in order.
    let find (needle: string) (lines: string[]) : Pos list =
        if needle = "" then []
        else
            let all = toText lines
            let out = ResizeArray<Pos>()
            let mutable line = 0
            let mutable lineStart = 0
            let mutable at = all.IndexOf(needle)
            let mutable scanned = 0
            while at >= 0 do
                while scanned < at do
                    if all.[scanned] = '\n' then
                        line <- line + 1
                        lineStart <- scanned + 1
                    scanned <- scanned + 1
                out.Add { Line = line; Col = at - lineStart }
                at <- if at + 1 < all.Length then all.IndexOf(needle, at + 1) else -1
            List.ofSeq out

/// The lines, where typing goes (`Caret`) and where the selection started (`Anchor`): equal when nothing is selected.
type Buffer = { Lines: string[]; Anchor: Pos; Caret: Pos }

/// What a key did to a buffer: moved the caret or the selection, or changed the text.
type Keyed =
    | Moved of Buffer
    | Changed of Buffer * Splice

module Buffer =

    let create (lines: string[]) : Buffer =
        { Lines = (if lines.Length = 0 then [| "" |] else lines); Anchor = Pos.zero; Caret = Pos.zero }

    let range (b: Buffer) : Pos * Pos = Pos.lower b.Anchor b.Caret, Pos.higher b.Anchor b.Caret
    let hasSelection (b: Buffer) : bool = b.Anchor <> b.Caret
    let selected (b: Buffer) : string = let a, z = range b in Lines.between b.Lines a z

    /// Put the caret at `p`: the selection stays from where it was when `extend`, else it is gone.
    let moveTo (p: Pos) (extend: bool) (b: Buffer) : Buffer =
        let c = Lines.clamp b.Lines p
        { b with Caret = c; Anchor = (if extend then b.Anchor else c) }

    let selectAll (b: Buffer) : Buffer = { b with Anchor = Pos.zero; Caret = Lines.last b.Lines }

    /// Do a splice and put the caret where the new text ends.
    let edit (s: Splice) (b: Buffer) : Keyed =
        let lines, undo = Lines.apply s b.Lines
        Changed({ Lines = lines; Anchor = undo.To; Caret = undo.To }, { s with From = undo.From; To = Splice.endOf undo.From undo.Text })

    /// Replace the selection (or insert at the caret).
    let replace (text: string) (b: Buffer) : Keyed =
        let from, upTo = range b
        edit { From = from; To = upTo; Text = text } b

    /// The position one character, word or line end away; at the end of a line a character or a word goes on in the next.
    let step (way: Way) (reach: Reach) (b: Buffer) : Pos =
        let p = b.Caret
        let s = b.Lines.[p.Line]
        match way with
        | Back when p.Col = 0 && reach <> Line -> if p.Line = 0 then p else { Line = p.Line - 1; Col = b.Lines.[p.Line - 1].Length }
        | Forward when p.Col >= s.Length && reach <> Line -> if p.Line = b.Lines.Length - 1 then p else { Line = p.Line + 1; Col = 0 }
        | _ -> { p with Col = (TextBuf.move way reach false { Text = s; Caret = p.Col; Anchor = p.Col }).Caret }

    let move (way: Way) (reach: Reach) (extend: bool) (b: Buffer) : Buffer =
        if not extend && hasSelection b && reach = Reach.Char then
            let a, z = range b
            moveTo (if way = Back then a else z) false b
        else moveTo (step way reach b) extend b

    let delete (way: Way) (reach: Reach) (b: Buffer) : Keyed =
        if hasSelection b then replace "" b
        else
            let p = step way reach b
            if p = b.Caret then Moved b
            else edit { From = Pos.lower p b.Caret; To = Pos.higher p b.Caret; Text = "" } b

    /// The marker a list line starts with (indent included), and the one the next line of the list gets.
    let private listPrefix (s: string) : (string * string) option =
        let mutable i = 0
        while i < s.Length && s.[i] = ' ' do i <- i + 1
        let indent = s.Substring(0, i)
        let rest = s.Substring i
        if rest.StartsWith "- [ ] " || rest.StartsWith "- [x] " then Some(indent + rest.Substring(0, 6), indent + "- [ ] ")
        elif rest.StartsWith "- " || rest.StartsWith "* " || rest.StartsWith "+ " || rest.StartsWith "> " then
            let m = indent + rest.Substring(0, 2)
            Some(m, m)
        else
            let mutable d = 0
            while d < rest.Length && d < 6 && Char.IsDigit rest.[d] do d <- d + 1
            if d > 0 && d + 1 < rest.Length && (rest.[d] = '.' || rest.[d] = ')') && rest.[d + 1] = ' ' then
                let number = int (rest.Substring(0, d))
                let tail = rest.Substring(d, 2)
                Some(indent + rest.Substring(0, d + 2), indent + string (number + 1) + tail)
            else None

    /// Enter: the new line keeps the indent, a list goes on with its next marker, and Enter on an empty item ends the list.
    let newline (b: Buffer) : Keyed =
        let from, _ = range b
        let line = b.Lines.[from.Line]
        match listPrefix line with
        | Some(marker, next) when not (hasSelection b) && from.Col >= marker.Length ->
            if line.Trim() = marker.Trim() then edit { From = { from with Col = 0 }; To = { from with Col = line.Length }; Text = "" } b
            else replace ("\n" + next) b
        | _ ->
            let mutable i = 0
            while i < from.Col && line.[i] = ' ' do i <- i + 1
            replace ("\n" + String(' ', i)) b

    /// Indent (or with `out`, outdent) the lines of the selection by two spaces.
    let indent (out: bool) (b: Buffer) : Keyed =
        let a, z = range b
        if not out && a.Line = z.Line then replace "  " b
        else
            let lastLine = if z.Col = 0 && z.Line > a.Line then z.Line - 1 else z.Line
            let shift (i: int) (s: string) =
                if not out then "  " + s
                elif s.StartsWith "  " then s.Substring 2
                elif s.StartsWith " " then s.Substring 1
                else s
            let block = [| for i in a.Line .. lastLine -> shift i b.Lines.[i] |]
            let delta (i: int) = block.[i - a.Line].Length - b.Lines.[i].Length
            let adjust (p: Pos) = if p.Line >= a.Line && p.Line <= lastLine then { p with Col = max 0 (p.Col + delta p.Line) } else p
            let splice = { From = { Line = a.Line; Col = 0 }; To = { Line = lastLine; Col = b.Lines.[lastLine].Length }; Text = String.Join("\n", block) }
            if Array.forall2 (=) block [| for i in a.Line .. lastLine -> b.Lines.[i] |] then Moved b
            else
                let lines, _ = Lines.apply splice b.Lines
                Changed({ Lines = lines; Anchor = adjust b.Anchor; Caret = adjust b.Caret }, splice)

    /// A key by the toolkit's name of it (`"Left"`, `"Ctrl+Backspace"`, `"Enter"`, `"Ctrl+A"`, a character), `shift` as held.  `None` for a key that is the view's (Up, Down, pages) or the
    /// application's (Escape, other chords).  Ctrl+C, X and V are the application's too: it has the clipboard.
    let key (shift: bool) (name: string) (b: Buffer) : Keyed option =
        let word = name.StartsWith "Ctrl+"
        let plain = if word then name.Replace("Ctrl+Shift+", "").Replace("Ctrl+", "") else name
        let extend = shift || name.StartsWith "Ctrl+Shift+"
        let reach = if word then Reach.Word else Reach.Char
        match plain with
        | "Left" -> Some(Moved(move Back reach extend b))
        | "Right" -> Some(Moved(move Forward reach extend b))
        | "Home" when word -> Some(Moved(moveTo Pos.zero extend b))
        | "End" when word -> Some(Moved(moveTo (Lines.last b.Lines) extend b))
        | "Home" -> Some(Moved(move Back Line extend b))
        | "End" -> Some(Moved(move Forward Line extend b))
        | "Backspace" -> Some(delete Back reach b)
        | "Delete" -> Some(delete Forward reach b)
        | "Enter" when not word -> Some(newline b)
        | "Tab" when not word -> Some(indent shift b)
        | "A" when word -> Some(Moved(selectAll b))
        | "Space" when not word -> Some(replace " " b)
        | k when not word && k.Length = 1 && not (Char.IsControl k.[0]) -> Some(replace k b)
        | _ -> None
