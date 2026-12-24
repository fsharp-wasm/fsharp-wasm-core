/// What a review is, as values: a text and the comments on passages of it.  A comment is an instruction for whoever revises the text, a person or a model of language.
namespace FSharp.Wasm.Review

open FSharp.Wasm.Edit

/// What a comment asks for.  `Keep` says that the passage must stay as it is.
[<RequireQualifiedAccess>]
type Kind =
    | Change
    | Remove
    | Add
    | Question
    | Keep

type Status =
    | Open
    | Done
    | Dismissed

type Author =
    | You
    | Ai

/// A passage, `From` before or at `To` (equal for a comment on a place).
type Passage = { From: Pos; To: Pos }

type Reply = { Author: Author; Body: string; Created: int64 }

/// `Range` is `None` for a comment on the whole text.  `Quote` is the passage as it was when it was commented, `Before` and `After` what stood around it: how the passage is found again when the
/// text was changed out of sight.  `Number` is the name of the comment (C1, C2 …) and is not used twice.  `Created` is in milliseconds since 1970.
type Comment =
    { Id: int
      Number: int
      Kind: Kind
      Status: Status
      Author: Author
      Body: string
      Created: int64
      Passage: Passage option
      Quote: string
      Before: string
      After: string
      Replies: Reply list }

/// The text and its comments at one moment.
type Snapshot = { Name: string; Lines: string[]; Comments: Comment list }

/// How a comment stands on its passage.
type Anchor =
    /// on the whole text
    | Whole
    | Exact
    /// the passage was changed since it was commented
    | Edited
    /// the passage is gone
    | Lost

module Kind =
    let all = [ Kind.Change; Kind.Remove; Kind.Add; Kind.Question; Kind.Keep ]
    let name (k: Kind) : string =
        match k with
        | Kind.Change -> "change"
        | Kind.Remove -> "remove"
        | Kind.Add -> "add"
        | Kind.Question -> "question"
        | Kind.Keep -> "keep"
    let parse (s: string) : Kind = all |> List.tryFind (fun k -> name k = s) |> Option.defaultValue Kind.Change

module Status =
    let name (s: Status) : string =
        match s with
        | Open -> "open"
        | Done -> "done"
        | Dismissed -> "dismissed"
    let parse (s: string) : Status =
        match s with
        | "done" -> Done
        | "dismissed" -> Dismissed
        | _ -> Open

module Author =
    let name (a: Author) : string = match a with You -> "you" | Ai -> "ai"
    let parse (s: string) : Author = if s = "ai" then Ai else You

module Anchor =
    /// How much of the text around a passage is kept with it.
    [<Literal>]
    let private Context = 40

    let private back (lines: string[]) (p: Pos) (n: int) : Pos =
        let mutable line = p.Line
        let mutable col = p.Col
        let mutable left = n
        while left > col && line > 0 do
            left <- left - col - 1
            line <- line - 1
            col <- lines.[line].Length
        { Line = line; Col = max 0 (col - left) }

    let private forward (lines: string[]) (p: Pos) (n: int) : Pos =
        let mutable line = p.Line
        let mutable col = p.Col
        let mutable left = n
        while left > lines.[line].Length - col && line < lines.Length - 1 do
            left <- left - (lines.[line].Length - col) - 1
            line <- line + 1
            col <- 0
        { Line = line; Col = min lines.[line].Length (col + left) }

    /// A range of the text: inside it, and `From` first.
    let normal (lines: string[]) (r: Passage) : Passage =
        let a, b = Lines.clamp lines r.From, Lines.clamp lines r.To
        { From = Pos.lower a b; To = Pos.higher a b }

    /// The passage of a range, and what stands before and after it.
    let capture (lines: string[]) (r: Passage) : string * string * string =
        let r = normal lines r
        Lines.between lines r.From r.To,
        Lines.between lines (back lines r.From Context) r.From,
        Lines.between lines r.To (forward lines r.To Context)

    let state (lines: string[]) (c: Comment) : Anchor =
        match c.Passage with
        | None -> Whole
        | Some r ->
            let text = Lines.between lines r.From r.To
            if text = c.Quote then Exact
            elif text = "" then Lost
            else Edited

    let private common (a: string) (b: string) (fromEnd: bool) : int =
        let n = min a.Length b.Length
        let mutable i = 0
        while i < n && (if fromEnd then a.[a.Length - 1 - i] = b.[b.Length - 1 - i] else a.[i] = b.[i]) do i <- i + 1
        i

    /// Where the passage of a comment stands in the text now: of the places its quote occurs, the one whose surroundings agree best, and of equals the nearest line.
    let find (lines: string[]) (c: Comment) : Passage option =
        let near = match c.Passage with Some r -> r.From.Line | None -> 0
        let score (at: Pos) =
            let range = { From = at; To = Splice.endOf at c.Quote }
            let _, before, after = capture lines range
            (common before c.Before true + common after c.After false, -(abs (at.Line - near))), range
        match Lines.find c.Quote lines |> List.map score with
        | [] -> None
        | scored -> Some(scored |> List.maxBy fst |> snd)
