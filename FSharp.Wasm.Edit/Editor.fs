/// A whole text editor without a widget: a `Buffer` with undo, commands as data and the keys of an editor.  A script, a test, a server or a model of language drives it with `Command`s;
/// a view draws `Buffer` and says how its rows lie (`Rows`).  What changed between two states is `Diff.splices`.
namespace FSharp.Wasm.Edit


/// What Up, Down and the pages need from who shows the text: where a position stands across, and the position `delta` rows away nearest to such a place.
type Rows = { X: Pos -> float32; Vertical: Pos * float32 * int -> Pos }

/// The edit that is still going on, which the next one of its kind joins into one step to undo.
type EditRun =
    | Idle
    | Typing
    | Deleting

type Editor =
    { Buffer: Buffer
      /// The states before each step, the latest first, and those that were undone.
      Past: Buffer list
      Future: Buffer list
      Run: EditRun
      /// The place across that Up and Down keep.
      Goal: float32 voption }

[<RequireQualifiedAccess>]
type Command =
    /// Text that the platform made of keys, or a paste: a single character joins the word being typed.
    | Type of string
    /// A key by the toolkit's name (`"Left"`, `"Ctrl+Z"`), with Shift as held.
    | Key of name: string * shift: bool
    | Place of at: Pos * extend: bool
    | Select of anchor: Pos * caret: Pos
    | Splice of Splice
    /// Select the next (or with `back`, the previous) place of a text, going round.
    | Find of needle: string * back: bool
    | ReplaceAll of needle: string * by: string
    /// Move the lines of the selection up (`Back`) or down.
    | MoveLines of Way
    | Duplicate
    /// Put marks around the selection (`**`), or take them away where they already are.
    | Wrap of before: string * after: string
    | Cut
    | Undo
    | Redo

module Editor =

    /// The most steps that are kept to undo.
    [<Literal>]
    let Limit = 500

    let ofBuffer (buffer: Buffer) : Editor = { Buffer = buffer; Past = []; Future = []; Run = Idle; Goal = ValueNone }
    let ofText (text: string) : Editor = ofBuffer (Buffer.create (Lines.ofText text))
    let text (e: Editor) : string = Lines.toText e.Buffer.Lines
    let selected (e: Editor) : string = Buffer.selected e.Buffer
    let canUndo (e: Editor) : bool = not e.Past.IsEmpty
    let canRedo (e: Editor) : bool = not e.Future.IsEmpty

    /// Rows that are the lines themselves, measured in units: what an editor without a view has.
    let lineRows (lines: string[]) : Rows =
        { X = fun p -> float32 p.Col
          Vertical = fun (p, goal, delta) -> Lines.clamp lines { Line = p.Line + delta; Col = int goal } }

    let private moved (b: Buffer) (e: Editor) : Editor = { e with Buffer = b; Run = Idle; Goal = ValueNone }

    let private changed (run: EditRun) (join: bool) (b: Buffer) (e: Editor) : Editor =
        let joins = join && run <> Idle && run = e.Run && not (Buffer.hasSelection e.Buffer)
        { Buffer = b; Past = (if joins then e.Past else List.truncate Limit (e.Buffer :: e.Past)); Future = []; Run = run; Goal = ValueNone }

    let private keyed (run: EditRun) (join: bool) (result: Keyed) (e: Editor) : Editor =
        match result with
        | Moved b -> moved b e
        | Changed(b, _) -> changed run join b e

    let private typed (s: string) (e: Editor) : Editor =
        if s = "" then e
        else keyed (if s.Length = 1 then Typing else Idle) (not (System.String.IsNullOrWhiteSpace s)) (Buffer.replace s e.Buffer) e

    let undo (e: Editor) : Editor =
        match e.Past with
        | [] -> e
        | b :: past -> { Buffer = b; Past = past; Future = e.Buffer :: e.Future; Run = Idle; Goal = ValueNone }

    let redo (e: Editor) : Editor =
        match e.Future with
        | [] -> e
        | b :: future -> { Buffer = b; Past = e.Buffer :: e.Past; Future = future; Run = Idle; Goal = ValueNone }

    /// What a cut gives: the selected text for the clipboard, and the editor without it.
    let cut (e: Editor) : string * Editor =
        selected e, (if Buffer.hasSelection e.Buffer then keyed Idle false (Buffer.replace "" e.Buffer) e else e)

    let private find (needle: string) (back: bool) (e: Editor) : Editor =
        let from, upTo = Buffer.range e.Buffer
        let all = Lines.find needle e.Buffer.Lines
        let next =
            if back then all |> List.filter (fun p -> Pos.before p from) |> List.tryLast |> Option.orElse (List.tryLast all)
            else all |> List.tryFind (fun p -> not (Pos.before p upTo)) |> Option.orElse (List.tryHead all)
        match next with
        | Some p -> moved { e.Buffer with Anchor = p; Caret = Splice.endOf p needle } e
        | None -> e

    let private replaceAll (needle: string) (by: string) (e: Editor) : Editor =
        // the places that do not overlap, the last first, so that each splice leaves those before it where they were
        let places =
            Lines.find needle e.Buffer.Lines
            |> List.fold (fun kept p ->
                match kept with
                | last :: _ when Pos.before p (Splice.endOf last needle) -> kept
                | _ -> p :: kept) []
        if places.IsEmpty then e
        else
            let lines =
                places |> List.fold (fun lines p -> fst (Lines.apply { From = p; To = Splice.endOf p needle; Text = by } lines)) e.Buffer.Lines
            changed Idle false (Buffer.moveTo e.Buffer.Caret false { e.Buffer with Lines = lines }) e

    /// The first and the last line the selection touches; a selection that ends before the first unit of a line does not touch it.
    let private block (b: Buffer) : int * int =
        let a, z = Buffer.range b
        a.Line, (if z.Col = 0 && z.Line > a.Line then z.Line - 1 else z.Line)

    /// Lines `first .. last` are replaced by `by`, and the selection goes down by `shift` lines.
    let private reline (first: int) (last: int) (by: string[]) (shift: int) (e: Editor) : Editor =
        let b = e.Buffer
        let lines = Array.concat [ Array.sub b.Lines 0 first; by; Array.sub b.Lines (last + 1) (b.Lines.Length - last - 1) ]
        let down (p: Pos) = Lines.clamp lines { p with Line = p.Line + shift }
        changed Idle false { Lines = lines; Anchor = down b.Anchor; Caret = down b.Caret } e

    let private moveLines (way: Way) (e: Editor) : Editor =
        let first, last = block e.Buffer
        let lines = e.Buffer.Lines
        let own = Array.sub lines first (last - first + 1)
        match way with
        | Back when first > 0 -> reline (first - 1) last (Array.append own [| lines.[first - 1] |]) -1 e
        | Forward when last < lines.Length - 1 -> reline first (last + 1) (Array.append [| lines.[last + 1] |] own) 1 e
        | _ -> e

    let private duplicate (e: Editor) : Editor =
        let first, last = block e.Buffer
        let own = Array.sub e.Buffer.Lines first (last - first + 1)
        reline first last (Array.append own own) own.Length e

    let private wrap (before: string) (after: string) (e: Editor) : Editor =
        let from, upTo = Buffer.range e.Buffer
        let head = e.Buffer.Lines.[from.Line].Substring(0, from.Col)
        let tail = e.Buffer.Lines.[upTo.Line].Substring upTo.Col
        let inner = selected e
        let there = head.EndsWith(before, System.StringComparison.Ordinal) && tail.StartsWith(after, System.StringComparison.Ordinal)
        let start = { from with Col = (if there then from.Col - before.Length else from.Col) }
        let upTo' = if there then { upTo with Col = upTo.Col + after.Length } else upTo
        let lines, _ = Lines.apply { From = start; To = upTo'; Text = (if there then inner else before + inner + after) } e.Buffer.Lines
        let anchor = if there then start else { from with Col = from.Col + before.Length }
        changed Idle false { Lines = lines; Anchor = anchor; Caret = Splice.endOf anchor inner } e

    let private vertical (rows: Rows) (delta: int) (shift: bool) (e: Editor) : Editor =
        let goal = match e.Goal with ValueSome g -> g | ValueNone -> rows.X e.Buffer.Caret
        { moved (Buffer.moveTo (rows.Vertical(e.Buffer.Caret, goal, delta)) shift e.Buffer) e with Goal = ValueSome goal }

    /// A key in an editor whose rows are `rows`, a page being `page` of them.  `None` is a key that is not the editor's (Escape, other chords, the clipboard).
    let key (rows: Rows) (page: int) (shift: bool) (name: string) (e: Editor) : Editor option =
        match name with
        | "Up" -> Some(vertical rows -1 shift e)
        | "Down" -> Some(vertical rows 1 shift e)
        | "PageUp" -> Some(vertical rows -page shift e)
        | "PageDown" -> Some(vertical rows page shift e)
        | "Ctrl+Z" when shift -> Some(redo e)
        | "Ctrl+Z" | "Undo" -> Some(undo e)
        | "Ctrl+Y" | "Redo" | "Ctrl+Shift+Z" -> Some(redo e)
        | "Ctrl+D" -> Some(duplicate e)
        | "Space" -> Some(typed " " e)
        | k when k.Length = 1 && not (System.Char.IsControl k.[0]) -> Some(typed k e)
        | _ ->
            let run = if name.EndsWith "Backspace" || name.EndsWith "Delete" then Deleting else Idle
            Buffer.key shift name e.Buffer |> Option.map (fun result -> keyed run true result e)

    /// Do a command.  Without a view Up and Down go by the lines of the text.
    let apply (e: Editor) (command: Command) : Editor =
        match command with
        | Command.Type s -> typed s e
        | Command.Key(name, shift) -> key (lineRows e.Buffer.Lines) 20 shift name e |> Option.defaultValue e
        | Command.Place(at, extend) -> moved (Buffer.moveTo at extend e.Buffer) e
        | Command.Select(anchor, caret) -> moved (Buffer.moveTo caret true (Buffer.moveTo anchor false e.Buffer)) e
        | Command.Splice s -> keyed Idle false (Buffer.edit s e.Buffer) e
        | Command.Find(needle, back) -> find needle back e
        | Command.ReplaceAll(needle, by) -> replaceAll needle by e
        | Command.MoveLines way -> moveLines way e
        | Command.Duplicate -> duplicate e
        | Command.Wrap(before, after) -> wrap before after e
        | Command.Cut -> snd (cut e)
        | Command.Undo -> undo e
        | Command.Redo -> redo e

    let run (commands: Command list) (e: Editor) : Editor = List.fold apply e commands
