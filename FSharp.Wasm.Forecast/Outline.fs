namespace FSharp.Wasm.Forecast

open System.Text

/// The rows of a model changed as an outline: a row and what hangs below it are added, moved and removed together, and a name that changes is changed in every formula that
/// reads it.  Each function gives a new model (the one it was given is kept, so a step can be taken back); whether it still calculates is asked of a forecast of it.
module Outline =
    /// The names of rows in a formula mapped: not the names of functions, and nothing in a text or a number.
    let mapNames (map: string -> string) (formula: string) : string =
        let n = formula.Length
        let sb = StringBuilder()
        let mutable i = 0
        while i < n do
            let ch = formula.[i]
            let mutable j = i + 1
            if Chars.isLetter ch then
                while j < n && Chars.isIdent formula.[j] do j <- j + 1
                let word = formula.Substring(i, j - i)
                let mutable p = j
                while p < n && formula.[p] = ' ' do p <- p + 1
                sb.Append(if p < n && formula.[p] = '(' then word else map word) |> ignore
            else
                if Chars.isDigit ch then
                    while j < n && (Chars.isIdent formula.[j] || formula.[j] = '.') do j <- j + 1
                elif ch = '"' then
                    while j < n && formula.[j] <> '"' do j <- j + 1
                    if j < n then j <- j + 1
                sb.Append(formula.Substring(i, j - i)) |> ignore
            i <- j
        sb.ToString()

    let private same (a: string) (b: string) : bool = a.ToLowerInvariant() = b.ToLowerInvariant()

    /// Past the last row that hangs below row `i`.
    let blockEnd (rows: Row[]) (i: int) : int =
        let mutable j = i + 1
        while j < rows.Length && rows.[j].Level > rows.[i].Level do j <- j + 1
        j

    /// Whether the formula or the opening of a row reads a name.
    let reads (code: string) (row: Row) : bool =
        let mutable found = false
        let look (word: string) =
            if same word code then found <- true
            word
        mapNames look row.Formula |> ignore
        mapNames look row.Opening |> ignore
        found

    /// The rows outside the block of row `i` that read a row of it: what stands in the way of removing it.
    let readers (m: Model) (i: int) : Row[] =
        let stop = blockEnd m.Rows i
        [| for k in 0 .. m.Rows.Length - 1 do
             if (k < i || k >= stop) && Array.exists (fun j -> reads m.Rows.[j].Code m.Rows.[k]) [| i .. stop - 1 |] then m.Rows.[k] |]

    /// The code of row `i` changed, in every formula, opening and scenario that names it.
    let rename (i: int) (code: string) (m: Model) : Model =
        let old = m.Rows.[i].Code
        let renamed (name: string) = if same name old then code else name
        { m with
            Rows = m.Rows |> Array.mapi (fun k r -> { r with Code = (if k = i then code else r.Code); Formula = mapNames renamed r.Formula; Opening = mapNames renamed r.Opening })
            Scenarios = m.Scenarios |> Array.map (fun s -> { s with Overrides = s.Overrides |> Array.map (fun (c, series) -> renamed c, series) })
            Actuals = m.Actuals |> Array.map (fun a -> { a with Code = renamed a.Code }) }

    /// A name no row has: the one asked for, else with a number.
    let freeCode (m: Model) (wanted: string) : string =
        let taken (code: string) = m.Rows |> Array.exists (fun r -> same r.Code code)
        let mutable code = wanted
        let mutable n = 2
        while taken code do
            code <- wanted + string n
            n <- n + 1
        code

    let private splice (rows: Row[]) (from: int) (until: int) (put: Row[]) : Row[] =
        Array.append (Array.append (Array.sub rows 0 from) put) (Array.sub rows until (rows.Length - until))

    /// A row put in at an index.
    let insert (at: int) (row: Row) (m: Model) : Model = { m with Rows = splice m.Rows at at [| row |] }

    /// Row `i` and what hangs below it taken out, with what the scenarios said of them.
    let remove (i: int) (m: Model) : Model =
        let stop = blockEnd m.Rows i
        let gone (code: string) = Array.exists (fun j -> same m.Rows.[j].Code code) [| i .. stop - 1 |]
        { m with
            Rows = splice m.Rows i stop [||]
            Scenarios = m.Scenarios |> Array.map (fun s -> { s with Overrides = s.Overrides |> Array.filter (fun (c, _) -> not (gone c)) })
            Actuals = m.Actuals |> Array.filter (fun a -> not (gone a.Code)) }

    /// The block of row `i` one level deeper (`1`) or higher (`-1`), where the outline allows it: deeper only under a row above it that is as deep or deeper, higher not above the top.
    let indent (delta: int) (i: int) (m: Model) : Model =
        let level = m.Rows.[i].Level
        let allowed = if delta > 0 then i > 0 && m.Rows.[i - 1].Level >= level else level > 0
        if not allowed then m
        else
            let stop = blockEnd m.Rows i
            { m with Rows = m.Rows |> Array.mapi (fun k r -> if k >= i && k < stop then { r with Level = r.Level + delta } else r) }

    /// The block of row `i` swapped with the sibling above it (`up`) or below it; the model as it is when there is none.
    let move (up: bool) (i: int) (m: Model) : Model =
        let level = m.Rows.[i].Level
        let stop = blockEnd m.Rows i
        let mutable above = i - 1
        while above >= 0 && m.Rows.[above].Level > level do above <- above - 1
        let swap (a: int) (b: int) (c: int) = { m with Rows = splice m.Rows a c (Array.append (Array.sub m.Rows b (c - b)) (Array.sub m.Rows a (b - a))) }
        if up then (if above >= 0 && m.Rows.[above].Level = level then swap above i stop else m)
        elif stop < m.Rows.Length && m.Rows.[stop].Level = level then swap i stop (blockEnd m.Rows stop)
        else m
