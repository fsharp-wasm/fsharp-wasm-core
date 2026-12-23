/// A line of text being edited: the text, a caret and the other end of a selection.  What a text field, a cell of a table or the name of an entry needs once it is more than a
/// string that grows at its end: the caret moves by character and by word, a selection extends and is replaced by what is typed, a word is deleted at once, and what is cut or
/// pasted goes through the one place that knows the rules.  Pure: no pixels and no clipboard (the text that is cut is returned; the text that is pasted is given), so a canvas
/// and a page share it, and it runs under .NET and as WebAssembly GC.
namespace FSharp.Wasm.Edit

/// `Caret` is where typing goes, `Anchor` where the selection started: equal when nothing is selected.  Both are positions between the UTF-16 units of `Text`, and always on
/// the boundary of a character (a surrogate pair is one character).
type TextBuf = { Text: string; Caret: int; Anchor: int }

/// How far a motion or a deletion goes.
type Reach =
    | Char
    | Word
    /// to the start or the end of the line
    | Line

type Way =
    | Back
    | Forward

/// What a chord of the host asks for: a copy and a cut put text on the clipboard (the host has the clipboard, not this library), a paste asks the host for its text, every other chord is a key
/// of `TextBuf.key`.
[<RequireQualifiedAccess>]
type Chord =
    | Copy
    | Cut
    | Paste
    | Press of string

module TextBuf =

    /// A chord of the host by its name (`"Ctrl+C"`, `"Ctrl+Left"`).  Shift is told apart by the host's own state of the modifiers (a key knows it as `shift`), so `Ctrl+Shift+Left` is `Ctrl+Left` here.
    let chord (name: string) : Chord =
        match name.Replace("Ctrl+Shift+", "Ctrl+") with
        | "Ctrl+C" -> Chord.Copy
        | "Ctrl+X" -> Chord.Cut
        | "Ctrl+V" -> Chord.Paste
        | other -> Chord.Press other

    let private isHigh (c: char) = c >= '\uD800' && c <= '\uDBFF'
    let private isLow (c: char) = c >= '\uDC00' && c <= '\uDFFF'

    /// the position after the character that starts at `i`
    let private after (s: string) (i: int) : int =
        if i >= s.Length then s.Length
        elif isHigh s.[i] && i + 1 < s.Length && isLow s.[i + 1] then i + 2
        else i + 1

    /// the position of the character that ends at `i`
    let private before (s: string) (i: int) : int =
        if i <= 0 then 0
        elif isLow s.[i - 1] && i >= 2 && isHigh s.[i - 2] then i - 2
        else i - 1

    /// 0 a space, 1 a letter or a digit (or an underscore), 2 anything else: a word is a run of one kind, and the motion over it takes the spaces next to it
    let private kind (c: char) : int =
        if c = ' ' || c = '\t' then 0
        elif System.Char.IsLetterOrDigit c || c = '_' then 1
        else 2

    /// the start of the word after `i`: the rest of the run the caret is in, then the spaces
    let private wordAfter (s: string) (i: int) : int =
        let mutable j = i
        if j < s.Length && kind s.[j] <> 0 then
            let k = kind s.[j]
            while j < s.Length && kind s.[j] = k do j <- j + 1
        while j < s.Length && kind s.[j] = 0 do j <- j + 1
        j

    /// the start of the word before `i`: the spaces before the caret, then the run before them
    let private wordBefore (s: string) (i: int) : int =
        let mutable j = i
        while j > 0 && kind s.[j - 1] = 0 do j <- j - 1
        if j > 0 then
            let k = kind s.[j - 1]
            while j > 0 && kind s.[j - 1] = k do j <- j - 1
        j

    let private clamp (s: string) (i: int) : int = max 0 (min s.Length i)

    /// A character boundary at or before `i`: a position inside a surrogate pair is moved back to the start of it.
    let private boundary (s: string) (i: int) : int =
        let i = clamp s i
        if i > 0 && i < s.Length && isLow s.[i] && isHigh s.[i - 1] then i - 1 else i

    /// The text, with the caret at its end and nothing selected: what opening a field to append to it does.
    let create (text: string) : TextBuf = { Text = text; Caret = text.Length; Anchor = text.Length }

    /// The text, all of it selected: what a name that has just been asked for is, so that the first character typed replaces it.
    let selectedAll (text: string) : TextBuf = { Text = text; Caret = text.Length; Anchor = 0 }

    let empty : TextBuf = create ""

    /// The selection as (start, end), start <= end.
    let range (b: TextBuf) : int * int = (min b.Caret b.Anchor, max b.Caret b.Anchor)
    let hasSelection (b: TextBuf) : bool = b.Caret <> b.Anchor
    let selected (b: TextBuf) : string = let lo, hi = range b in b.Text.Substring(lo, hi - lo)

    /// A text for one line: a line break (CRLF is one), a tab and the other control characters become a space each, so that what is pasted from several lines is one line.
    let line (s: string) : string = System.String(s.Replace("\r\n", "\n").ToCharArray() |> Array.map (fun c -> if c < ' ' || c = '\u007F' then ' ' else c))

    /// Put the caret at `i` (a click, a drag): the selection stays from where it was when `extend`, else it is gone.
    let moveTo (i: int) (extend: bool) (b: TextBuf) : TextBuf =
        let c = boundary b.Text i
        { b with Caret = c; Anchor = (if extend then b.Anchor else c) }

    let selectAll (b: TextBuf) : TextBuf = { b with Caret = b.Text.Length; Anchor = 0 }

    /// Move the caret.  Without `extend` a selection ends: a motion to the left or right goes to that end of it, a motion by word or to the line's end goes from the caret.
    let move (way: Way) (reach: Reach) (extend: bool) (b: TextBuf) : TextBuf =
        let lo, hi = range b
        if not extend && hasSelection b && reach = Char then
            let c = (match way with Back -> lo | Forward -> hi)
            { b with Caret = c; Anchor = c }
        else
            let c =
                match way, reach with
                | Back, Char -> before b.Text b.Caret
                | Forward, Char -> after b.Text b.Caret
                | Back, Word -> wordBefore b.Text b.Caret
                | Forward, Word -> wordAfter b.Text b.Caret
                | Back, Line -> 0
                | Forward, Line -> b.Text.Length
            moveTo c extend b

    /// Replace the selection by `s` (a character typed, a text pasted); the caret goes after it.
    let insert (s: string) (b: TextBuf) : TextBuf =
        let s = line s
        let lo, hi = range b
        let c = lo + s.Length
        { Text = b.Text.Substring(0, lo) + s + b.Text.Substring hi; Caret = c; Anchor = c }

    /// Take the selection away; with none, what the caret goes over: a character or a word, to the left (Backspace) or to the right (Delete).
    let delete (way: Way) (reach: Reach) (b: TextBuf) : TextBuf =
        if hasSelection b then insert "" b
        else
            let target = (move way reach true b).Caret
            insert "" { b with Anchor = target }

    /// What a cut gives: the selected text for the clipboard, and the buffer without it.
    let cut (b: TextBuf) : string * TextBuf = selected b, (if hasSelection b then insert "" b else b)

    /// A text that was typed goes in at the caret, replacing the selection: what the platform made of the keys (a character, an umlaut, `@` of AltGr).  A control character is not text and is
    /// dropped (what is pasted is another matter: `insert` makes its line breaks spaces).
    let typed (text: string) (b: TextBuf) : TextBuf =
        let clean = System.String(text.ToCharArray() |> Array.filter (fun c -> c >= ' ' && c <> '\u007F'))
        if clean = "" then b else insert clean b

    /// What the keys of the toolkit do to a line (the names are those of the host: `"Left"`, `"Backspace"`, `"Ctrl+A"`, `"Space"`, a character `"a"`).  `None` is a key that is not the line's:
    /// Enter, Escape, Tab, the up and down arrows, a chord that is not an editing one; the caller's.  Ctrl+X takes the selection away (the host has put it on the clipboard before it asks);
    /// Ctrl+C and Ctrl+V are the clipboard's: `selected` gives the text to copy, `insert` takes what is pasted.
    let key (shift: bool) (name: string) (b: TextBuf) : TextBuf option =
        let plain, chord = (if name.StartsWith "Ctrl+" then name.Substring 5, true else name, false)
        match plain with
        | "Left" -> Some (move Back (if chord then Word else Char) shift b)
        | "Right" -> Some (move Forward (if chord then Word else Char) shift b)
        | "Home" -> Some (move Back Line shift b)
        | "End" -> Some (move Forward Line shift b)
        | "Backspace" -> Some (delete Back (if chord then Word else Char) b)
        | "Delete" -> Some (delete Forward (if chord then Word else Char) b)
        | "A" when chord -> Some (selectAll b)
        | "X" when chord -> Some (snd (cut b))
        | "Space" when not chord -> Some (typed " " b)
        | k when not chord && k.Length = 1 -> Some (typed k b)
        | _ -> None

    /// `key` with the clipboard of the host: Ctrl+C gives the selection to `copy`, Ctrl+X gives it and takes it away, Ctrl+V asks the host to `paste` (what the clipboard held comes back later, as a
    /// text for `insert`: a clipboard is asynchronous).  The application that has a line of text and a clipboard is this and nothing else.
    let keyWith (copy: string -> unit) (paste: unit -> unit) (shift: bool) (name: string) (b: TextBuf) : TextBuf option =
        match name with
        | "Ctrl+C" -> (if hasSelection b then copy (selected b)); Some b
        | "Ctrl+X" ->
            let text, rest = cut b
            (if text <> "" then copy text)
            Some rest
        | "Ctrl+V" -> paste (); Some b
        | _ -> key shift name b
