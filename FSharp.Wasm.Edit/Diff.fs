/// What changed between two texts: the hunks of a shortest edit script (Myers, 1986), and the splices that make the one text from the other, as small as the characters that differ.  What an
/// edit that came from outside (a file, a model of language) is turned into, so that it is applied, followed by marks and undone like one that was typed.
namespace FSharp.Wasm.Edit

/// `OldCount` items at `OldStart` became the `NewCount` items at `NewStart`.
type Hunk = { OldStart: int; OldCount: int; NewStart: int; NewCount: int }

module Diff =

    /// The most edits the search goes to; two texts that differ more are one hunk (the search costs the square of the edits).
    [<Literal>]
    let private Limit = 3000

    /// The hunks between `a[aFrom .. aTo)` and `b[bFrom .. bTo)`, which differ at both ends.
    let private script (a: 'T[]) (b: 'T[]) (aFrom: int) (aTo: int) (bFrom: int) (bTo: int) : Hunk list =
        let n = aTo - aFrom
        let m = bTo - bFrom
        let whole = [ { OldStart = aFrom; OldCount = n; NewStart = bFrom; NewCount = m } ]
        if n = 0 || m = 0 then whole
        else
            let max' = min (n + m) Limit
            let off = max' + 1
            let v : int[] = Array.zeroCreate (2 * max' + 3)
            // the frontier before each round, for the way back: the diagonals -d .. d
            let trace = ResizeArray<int[]>()
            let mutable found = -1
            let mutable d = 0
            while found < 0 && d <= max' do
                trace.Add(Array.sub v (off - d) (2 * d + 1))
                let mutable k = -d
                while found < 0 && k <= d do
                    let mutable x = if k = -d || (k <> d && v.[off + k - 1] < v.[off + k + 1]) then v.[off + k + 1] else v.[off + k - 1] + 1
                    let mutable y = x - k
                    while x < n && y < m && a.[aFrom + x] = b.[bFrom + y] do
                        x <- x + 1
                        y <- y + 1
                    v.[off + k] <- x
                    if x >= n && y >= m then found <- d
                    k <- k + 2
                d <- d + 1
            if found < 0 then whole
            else
                // walk back: one deletion or insertion per round, adjacent ones make one hunk
                let mutable hunks : Hunk list = []
                let mutable x = n
                let mutable y = m
                let mutable d = found
                while d > 0 do
                    let prev = trace.[d]
                    let k = x - y
                    let at (k: int) = prev.[k + d]
                    let down = k = -d || (k <> d && at (k - 1) < at (k + 1))
                    let pk = if down then k + 1 else k - 1
                    let px = at pk
                    let py = px - pk
                    let ox = aFrom + px
                    let oy = bFrom + py
                    let step = if down then { OldStart = ox; OldCount = 0; NewStart = oy; NewCount = 1 } else { OldStart = ox; OldCount = 1; NewStart = oy; NewCount = 0 }
                    hunks <-
                        match hunks with
                        | h :: rest when step.OldStart + step.OldCount = h.OldStart && step.NewStart + step.NewCount = h.NewStart ->
                            { OldStart = step.OldStart; OldCount = step.OldCount + h.OldCount; NewStart = step.NewStart; NewCount = step.NewCount + h.NewCount } :: rest
                        | _ -> step :: hunks
                    x <- px
                    y <- py
                    d <- d - 1
                hunks

    /// The hunks that differ, in order.
    let hunks (a: 'T[]) (b: 'T[]) : Hunk list =
        let mutable head = 0
        while head < a.Length && head < b.Length && a.[head] = b.[head] do head <- head + 1
        let mutable tail = 0
        while tail < a.Length - head && tail < b.Length - head && a.[a.Length - 1 - tail] = b.[b.Length - 1 - tail] do tail <- tail + 1
        if head = a.Length && head = b.Length then []
        else script a b head (a.Length - tail) head (b.Length - tail)

    let private isLow (c: char) = c >= '\uDC00' && c <= '\uDFFF'

    /// The splice of `before` (that starts at `from`) into `after`, without what they share at their start and their end.
    let private trimmed (from: Pos) (before: string) (after: string) : Splice option =
        if before = after then None
        else
            let mutable head = 0
            while head < before.Length && head < after.Length && before.[head] = after.[head] do head <- head + 1
            if head > 0 && head < before.Length && isLow before.[head] then head <- head - 1
            let mutable tail = 0
            while tail < before.Length - head && tail < after.Length - head && before.[before.Length - 1 - tail] = after.[after.Length - 1 - tail] do tail <- tail + 1
            if tail > 0 && isLow before.[before.Length - tail] then tail <- tail - 1
            let start = Splice.endOf from (before.Substring(0, head))
            Some
                { From = start
                  To = Splice.endOf start (before.Substring(head, before.Length - head - tail))
                  Text = after.Substring(head, after.Length - head - tail) }

    /// The splices that turn the lines `a` into the lines `b`, the last first: each applies to the text as the ones before it left it.
    let splices (a: string[]) (b: string[]) : Splice list =
        let text (lines: string[]) (start: int) (count: int) = System.String.Join("\n", Array.sub lines start count)
        let lineEnd (i: int) = { Line = i; Col = a.[i].Length }
        hunks a b
        |> List.rev
        |> List.collect (fun h ->
            let os, oc, ns, nc = h.OldStart, h.OldCount, h.NewStart, h.NewCount
            if oc = nc then
                // as many lines as before: line by line, so that a mark on an unchanged part of a line stays where it is
                [ for i in oc - 1 .. -1 .. 0 do
                    match trimmed { Line = os + i; Col = 0 } a.[os + i] b.[ns + i] with
                    | Some s -> yield s
                    | None -> () ]
            elif oc > 0 && nc > 0 then
                Option.toList (trimmed { Line = os; Col = 0 } (text a os oc) (text b ns nc))
            elif nc > 0 then
                if os < a.Length then
                    let p = { Line = os; Col = 0 }
                    [ { From = p; To = p; Text = text b ns nc + "\n" } ]
                else
                    let p = lineEnd (a.Length - 1)
                    [ { From = p; To = p; Text = "\n" + text b ns nc } ]
            elif os + oc < a.Length then [ { From = { Line = os; Col = 0 }; To = { Line = os + oc; Col = 0 }; Text = "" } ]
            elif os > 0 then [ { From = lineEnd (os - 1); To = lineEnd (os + oc - 1); Text = "" } ]
            else [ { From = Pos.zero; To = lineEnd (os + oc - 1); Text = "" } ])
