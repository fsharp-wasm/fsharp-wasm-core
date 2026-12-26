/// The review for a model of language and back: the comments as instructions and the text with its passages marked; and its answer as splices, with a check of what was asked against what
/// was done.
namespace FSharp.Wasm.Review

open System
open System.Text
open FSharp.Wasm.Edit
open FSharp.Wasm.Markdown

module Export =

    let label (c: Comment) : string = "C" + string c.Number

    let private pending (s: Snapshot) = s.Comments |> List.filter (fun c -> c.Status = Open)

    /// A fence that nothing in the text can close.
    let private fence (text: string) : string =
        let mutable longest = 2
        let mutable run = 0
        for c in text do
            run <- if c = '~' then run + 1 else 0
            longest <- max longest run
        String('~', longest + 1)

    let private span (r: Passage) : string =
        let a, b = r.From.Line + 1, (if r.To.Col = 0 && r.To.Line > r.From.Line then r.To.Line else r.To.Line + 1)
        if a = b then "line " + string a else "lines " + string a + "–" + string b

    let private entry (sb: StringBuilder) (lines: string[]) (headings: Outline.Heading list) (c: Comment) =
        let add (s: string) = sb.Append(s).Append('\n') |> ignore
        let place =
            match c.Passage with
            | None -> "whole document"
            | Some r ->
                match Outline.path headings r.From.Line with
                | [] -> span r
                | path -> span r + " · § " + String.Join(" › ", path)
        add ("## " + label c + " · " + (Kind.name c.Kind).ToUpperInvariant() + " · " + place)
        add ""
        match c.Passage with
        | Some r ->
            let passage = Lines.between lines r.From r.To
            if passage = "" then add ("At the marker ⟦" + label c + "⟧.")
            else
                let f = fence passage
                add "Passage:"
                add f
                add passage
                add f
            add ""
        | None -> ()
        add ("Instruction: " + c.Body)
        if not c.Replies.IsEmpty then
            add ""
            add "Discussion:"
            for p in c.Replies do add ("- " + Author.name p.Author + ": " + p.Body)
        add ""

    /// The open comments as instructions.
    let instructions (s: Snapshot) : string =
        let sb = StringBuilder()
        let add (t: string) = sb.Append(t).Append('\n') |> ignore
        let headings = Sections.headings s.Lines
        add ("# Review of " + s.Name)
        add ""
        add "Revise the document by the comments below. Rules:"
        add ""
        add "1. Change only what a comment asks for, at the passage it quotes. Keep every other character as it is."
        add "2. CHANGE rewrites the passage, REMOVE deletes it, ADD inserts new text at it."
        add "3. KEEP: the passage must stay verbatim, whatever other comments say."
        add "4. QUESTION: answer it; do not edit the text for it."
        add "5. Answer with the complete revised document between <document> and </document>, without the ⟦…⟧ markers,"
        add "   followed by <answers> with one line per comment (`C3: what you did, or your answer`) and </answers>."
        add ""
        for c in pending s do entry sb s.Lines headings c
        sb.ToString()

    /// The text with ⟦C1⟧…⟦/C1⟧ around the passages of the open comments.
    let annotated (s: Snapshot) : string =
        // (line, column, closing before opening, outer before inner): the order the markers are written in
        let marks =
            [ for c in pending s do
                match c.Passage with
                | Some r ->
                    let start = "⟦" + label c + "⟧"
                    let finish = "⟦/" + label c + "⟧"
                    if r.From = r.To then yield (r.From.Line, r.From.Col, 1, 0, 0), start + finish
                    else
                        yield (r.From.Line, r.From.Col, 1, -r.To.Line, -r.To.Col), start
                        yield (r.To.Line, r.To.Col, 0, -r.From.Line, -r.From.Col), finish
                | None -> () ]
            |> List.sortBy fst
        let lines =
            s.Lines
            |> Array.mapi (fun i line ->
                match marks |> List.filter (fun ((l, _, _, _, _), _) -> l = i) with
                | [] -> line
                | here ->
                    let sb = StringBuilder()
                    let mutable at = 0
                    for (_, col, _, _, _), mark in here do
                        sb.Append(line.Substring(at, col - at)).Append(mark) |> ignore
                        at <- col
                    sb.Append(line.Substring at).ToString())
        Lines.toText lines

    /// Instructions and the marked text in one: what is given to the model.
    let bundle (s: Snapshot) : string =
        instructions s + "# Document\n\n<document>\n" + annotated s + "\n</document>\n"

/// What became of a comment in a revision.
type Outcome =
    | Applied
    | Answered
    | Untouched
    /// a passage that was to be kept is not there any more
    | Violated

type Verdict = { Id: int; Number: int; Outcome: Outcome }

/// A revision that came back: the splices (in the order to do them), the answers to comments by id, a verdict per open comment, and the splices that no comment asked for.
type Response =
    { Splices: Splice list
      Answers: (int * string) list
      Verdicts: Verdict list
      Unrequested: Splice list }

module Response =

    /// The text between the first `<tag>` and the last `</tag>`, and everything else.
    let private cut (tag: string) (text: string) : (string * string) option =
        let opening = "<" + tag + ">"
        let closing = "</" + tag + ">"
        let a = text.IndexOf opening
        let b = text.LastIndexOf closing
        if a < 0 || b < a + opening.Length then None
        else Some(text.Substring(a + opening.Length, b - a - opening.Length), text.Substring(0, a) + "\n" + text.Substring(b + closing.Length))

    /// One line break after the opening tag and before the closing one belongs to the tags.
    let private unframed (s: string) : string =
        let s = if s.StartsWith "\n" then s.Substring 1 else s
        if s.EndsWith "\n" then s.Substring(0, s.Length - 1) else s

    /// The lines `C3: …`, each with the lines that go on with it.
    let private answerLines (text: string) : (int * string) list =
        let parse (line: string) =
            let t = line.TrimStart([| ' '; '-'; '*'; '#' |])
            let mutable i = 1
            while i < t.Length && Char.IsDigit t.[i] do i <- i + 1
            if t.Length > 2 && t.[0] = 'C' && i > 1 && i < t.Length && (t.[i] = ':' || t.[i] = '*') then
                Some(int (t.Substring(1, i - 1)), t.Substring(i).TrimStart([| ':'; '*'; ' ' |]))
            else None
        Lines.ofText text
        |> Array.fold (fun (acc: (int * string) list) line ->
            match parse line, acc with
            | Some answer, _ -> answer :: acc
            | None, (n, body) :: rest when line.Trim() <> "" -> (n, body + "\n" + line.Trim()) :: rest
            | None, _ -> acc) []
        |> List.rev

    let private unmarked (comments: Comment list) (text: string) : string =
        comments
        |> List.fold (fun (t: string) c -> t.Replace("⟦" + Export.label c + "⟧", "").Replace("⟦/" + Export.label c + "⟧", "")) text

    /// The passage with the word before it and the word after it, in their lines: a new date takes a new preposition with it, a removed sentence its space.
    let private around (lines: string[]) (r: Passage) : Passage =
        let a, z = Lines.clamp lines r.From, Lines.clamp lines r.To
        let first, last = lines.[a.Line], lines.[z.Line]
        let mutable i = a.Col
        while i > 0 && Char.IsWhiteSpace first.[i - 1] do i <- i - 1
        while i > 0 && not (Char.IsWhiteSpace first.[i - 1]) do i <- i - 1
        let mutable j = z.Col
        while j < last.Length && Char.IsWhiteSpace last.[j] do j <- j + 1
        while j < last.Length && not (Char.IsWhiteSpace last.[j]) do j <- j + 1
        { From = { a with Col = i }; To = { z with Col = j } }

    /// Whether a splice (in the coordinates of the text before) is work on the passage of a comment.
    let private serves (lines: string[]) (c: Comment) (s: Splice) : bool =
        match c.Passage with
        | None -> true
        | Some r when c.Kind = Kind.Add -> s.From.Line <= r.To.Line + 1 && s.To.Line >= r.From.Line
        | Some r ->
            let r = around lines r
            if s.From = s.To || r.From = r.To then not (Pos.before s.To r.From) && not (Pos.before r.To s.From)
            else Pos.before s.From r.To && Pos.before r.From s.To

    let read (s: Snapshot) (answer: string) : Result<Response, string> =
        match cut "document" (answer.Replace("\r\n", "\n")) with
        | None -> Error "no <document>…</document> in the answer"
        | Some(body, rest) ->
            let revised = Lines.ofText (unmarked s.Comments (unframed body))
            // the last line break of the file stays as it was
            let ends = s.Lines.Length > 1 && s.Lines.[s.Lines.Length - 1] = ""
            let mutable length = revised.Length
            while length > 1 && revised.[length - 1] = "" do length <- length - 1
            let revised = Array.sub revised 0 length
            let revised = if ends then Array.append revised [| "" |] else revised
            let splices = Diff.splices s.Lines revised
            let pending = s.Comments |> List.filter (fun c -> c.Status = Open)
            let answers =
                match cut "answers" rest with
                | Some(text, _) ->
                    answerLines text
                    |> List.choose (fun (n, body) -> pending |> List.tryFind (fun c -> c.Number = n) |> Option.map (fun c -> c.Id, body))
                | None -> []
            let editing = pending |> List.filter (fun c -> c.Kind = Kind.Change || c.Kind = Kind.Remove || c.Kind = Kind.Add)
            let verdict (c: Comment) =
                let answered = answers |> List.exists (fun (id, _) -> id = c.Id)
                let replied = if answered then Answered else Untouched
                let outcome =
                    match c.Kind with
                    | Kind.Keep ->
                        let passage =
                            match c.Passage with
                            | Some r -> Lines.between s.Lines r.From r.To
                            | None -> Lines.toText s.Lines
                        let kept = if c.Passage.IsNone then splices.IsEmpty else passage = "" || not (Lines.find passage revised).IsEmpty
                        if kept then Untouched else Violated
                    | Kind.Question -> replied
                    | _ -> if splices |> List.exists (serves s.Lines c) then Applied else replied
                { Id = c.Id; Number = c.Number; Outcome = outcome }
            Ok
                { Splices = splices
                  Answers = answers
                  Verdicts = List.map verdict pending
                  Unrequested = splices |> List.filter (fun sp -> not (editing |> List.exists (fun c -> serves s.Lines c sp))) }

    /// What an answer asks for is done: all of it, or (`requestedOnly`) only what a comment asked for.  The answers become replies, what was applied is marked done; one step to undo.
    let apply (review: Review) (requestedOnly: bool) (now: int64) (r: Response) : unit =
        let splices = if requestedOnly then r.Splices |> List.filter (fun s -> not (List.contains s r.Unrequested)) else r.Splices
        let resolved = r.Verdicts |> List.choose (fun v -> if v.Outcome = Applied then Some v.Id else None)
        review.Revise(splices, r.Answers, resolved, Ai, now)
