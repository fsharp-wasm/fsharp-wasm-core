namespace FSharp.Wasm.Forecast

open System.Collections.Generic
open System.Text
open FSharp.Wasm.Formula
open FSharp.Wasm.Frame

/// The columns of a model: what it was before the first month, then the months, then the quarters and then the years that fold them.
type Span =
    | Opening
    | Month
    | Quarter
    | Year

type Col =
    { Span: Span
      /// Within its span, from 0
      Ordinal: int
      /// The first and the last month it covers (months count from 1; the opening column is 0 and 0)
      First: int
      Last: int
      Label: string
      /// What a view remembers a collapsed column by
      Key: string }

type Layout = { Cols: Col[]; Months: int; Quarters: int; Years: int }

module Calendar =
    let monthNames : string[] = [| "Jan"; "Feb"; "Mar"; "Apr"; "May"; "Jun"; "Jul"; "Aug"; "Sep"; "Oct"; "Nov"; "Dec" |]

    let isLeap (year: int) : bool = (year % 4 = 0 && year % 100 <> 0) || year % 400 = 0

    let daysIn (year: int) (month: int) : int =
        match month with
        | 2 -> if isLeap year then 29 else 28
        | 4 | 6 | 9 | 11 -> 30
        | _ -> 31

    /// The calendar year and month (1 to 12) of the month of a model (the first is 1).
    let at (startYear: int) (startMonth: int) (m: int) : int * int =
        let i = (startMonth - 1) + (m - 1)
        startYear + i / 12, i % 12 + 1

module Layout =
    let make (m: Model) : Layout =
        let n = m.Months
        let q = (n + 2) / 3
        let y = (n + 11) / 12
        let ym (month: int) = Calendar.at m.StartYear m.StartMonth month
        let name (month: int) = let (_, mo) = ym month in Calendar.monthNames.[mo - 1]
        let year (month: int) = fst (ym month)
        let span (first: int) (last: int) = name first + "–" + name last + " " + string (year last)
        let cols = ResizeArray<Col>()
        cols.Add { Span = Opening; Ordinal = 0; First = 0; Last = 0; Label = "Opening"; Key = "O" }
        for i in 1 .. n do
            cols.Add { Span = Month; Ordinal = i - 1; First = i; Last = i; Label = name i + " " + string (year i); Key = "M" + string i }
        for k in 0 .. q - 1 do
            let first = 3 * k + 1
            let last = min n (3 * k + 3)
            let label = if m.StartMonth % 3 = 1 && last - first = 2 then "Q" + string ((snd (ym first) - 1) / 3 + 1) + " " + string (year first) else span first last
            cols.Add { Span = Quarter; Ordinal = k; First = first; Last = last; Label = label; Key = "Q" + string k }
        for k in 0 .. y - 1 do
            let first = 12 * k + 1
            let last = min n (12 * k + 12)
            let label = if m.StartMonth = 1 && last - first = 11 then string (year first) else name first + " " + string (year first) + "–" + name last + " " + string (year last)
            cols.Add { Span = Year; Ordinal = k; First = first; Last = last; Label = label; Key = "Y" + string k }
        { Cols = cols.ToArray(); Months = n; Quarters = q; Years = y }

    let monthCol (month: int) : int = month
    let quarterCol (l: Layout) (k: int) : int = 1 + l.Months + k
    let yearCol (l: Layout) (k: int) : int = 1 + l.Months + l.Quarters + k

    /// The columns in the order a table shows them: the opening column, then each year with its quarters and months where they are open (`isOpen` is asked by `Col.Key`); what a
    /// column folds comes before it, so that a total stands at the end of what it adds.
    let visible (l: Layout) (isOpen: string -> bool) : int[] =
        let shown = ResizeArray<int>()
        shown.Add 0
        for y in 0 .. l.Years - 1 do
            let yc = yearCol l y
            if isOpen l.Cols.[yc].Key then
                for q in 4 * y .. min (l.Quarters - 1) (4 * y + 3) do
                    let qc = quarterCol l q
                    if isOpen l.Cols.[qc].Key then
                        for mo in 3 * q + 1 .. min l.Months (3 * q + 3) do shown.Add(monthCol mo)
                    shown.Add qc
            shown.Add yc
        shown.ToArray()

module Compile =
    open Chars

    let private refText (col: int) (row: int) : string = CellRef.toString (CellRef.create col row)

    /// The column an offset reaches from a column (`Cash[-1]`: the month before; before the first month it is the opening column).  None: outside the time the model covers.
    let private shifted (l: Layout) (col: int) (k: int) : int option =
        let c = l.Cols.[col]
        match c.Span with
        | Opening -> if k = 0 then Some col else None
        | Month ->
            let o = c.Ordinal + k
            if o = -1 then Some 0 elif o >= 0 && o < l.Months then Some(Layout.monthCol (o + 1)) else None
        | Quarter ->
            let o = c.Ordinal + k
            if o >= 0 && o < l.Quarters then Some(Layout.quarterCol l o) else None
        | Year ->
            let o = c.Ordinal + k
            if o >= 0 && o < l.Years then Some(Layout.yearCol l o) else None

    let private builtin (m: Model) (c: Col) (name: string) : string option =
        match name with
        | "month" -> Some(string c.Last)
        | "year" -> Some(string (if c.Last = 0 then m.StartYear else fst (Calendar.at m.StartYear m.StartMonth c.Last)))
        | "days" ->
            if c.Last = 0 then Some "30"
            else
                let mutable d = 0
                for mo in c.First .. c.Last do
                    let (y, mm) = Calendar.at m.StartYear m.StartMonth mo
                    d <- d + Calendar.daysIn y mm
                Some(string d)
        | _ -> None

    /// What a formula of a row means in a column: the rows by name are replaced by the cells that hold them (`Units * Price` in March: `D5*D6`), an offset in brackets moves in time
    /// (`Cash[-1]`), and `Month`, `Days` and `Year` are the numbers of the column.  A name nobody knows is left as it is, and is #NAME? where it stands.  Before the first month
    /// or after the last there is nothing: such a reference is 0.
    let formula (m: Model) (l: Layout) (codes: Dictionary<string, int>) (col: int) (text: string) : string =
        let c = l.Cols.[col]
        let sb = StringBuilder()
        let n = text.Length
        let mutable i = 0
        while i < n do
            let ch = text.[i]
            if isLetter ch then
                let mutable j = i
                while j < n && isIdent text.[j] do j <- j + 1
                let word = text.Substring(i, j - i)
                let mutable p = j
                while p < n && text.[p] = ' ' do p <- p + 1
                if p < n && text.[p] = '(' then
                    sb.Append word |> ignore
                    i <- j
                else
                    // an offset in brackets, straight after the name
                    let mutable k = 0
                    let mutable after = j
                    if j < n && text.[j] = '[' then
                        let mutable e = j + 1
                        while e < n && text.[e] <> ']' do e <- e + 1
                        if e < n then
                            let inner = text.Substring(j + 1, e - j - 1).Trim()
                            let negative = inner.StartsWith "-"
                            let digits = if inner.StartsWith "-" || inner.StartsWith "+" then inner.Substring 1 else inner
                            let mutable v = 0
                            let mutable good = digits.Length > 0
                            for d in digits do
                                if isDigit d then v <- v * 10 + (int d - int '0') else good <- false
                            if good then
                                k <- (if negative then -v else v)
                                after <- e + 1
                    let lower = word.ToLowerInvariant()
                    match codes.TryGetValue lower with
                    | true, row ->
                        match shifted l col k with
                        | Some target -> sb.Append(refText target row) |> ignore
                        | None -> sb.Append '0' |> ignore
                    | _ ->
                        match builtin m c lower with
                        | Some v -> sb.Append v |> ignore
                        | None -> sb.Append word |> ignore
                    i <- after
            elif isDigit ch || ch = '.' then
                let mutable j = i
                while j < n && (isIdent text.[j] || text.[j] = '.') do j <- j + 1
                sb.Append(text.Substring(i, j - i)) |> ignore
                i <- j
            elif ch = '"' then
                let mutable j = i + 1
                let mutable closed = false
                while j < n && not closed do
                    if text.[j] = '"' && j + 1 < n && text.[j + 1] = '"' then j <- j + 2
                    elif text.[j] = '"' then
                        closed <- true
                        j <- j + 1
                    else j <- j + 1
                sb.Append(text.Substring(i, j - i)) |> ignore
                i <- j
            else
                sb.Append ch |> ignore
                i <- i + 1
        sb.ToString()

module Validate =
    let private functions = [| "sum"; "average"; "min"; "max"; "count"; "product"; "abs"; "int"; "sqrt"; "round"; "mod"; "power"; "if"; "iferror"; "and"; "or"; "not"; "concat" |]

    /// What is wrong with a code, or "" when it is fine.
    let code (code: string) : string =
        if code = "" then "A row needs a name."
        elif not ((code.[0] >= 'A' && code.[0] <= 'Z') || (code.[0] >= 'a' && code.[0] <= 'z')) then "A name starts with a letter."
        elif code |> Seq.exists (fun c -> not ((c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') || c = '_')) then "A name has letters, digits and underscores only."
        elif (CellRef.tryParse code).IsSome then "A name must not look like a cell (" + code + ")."
        elif Array.contains (code.ToLowerInvariant()) [| "month"; "days"; "year" |] then code + " is the number of the column."
        elif Array.contains (code.ToLowerInvariant()) functions then code + " is a function."
        else ""

    /// What is wrong with a model: names that are bad or used twice, a tree that jumps a level, a formula that does not parse.  Empty: nothing.
    let model (m: Model) : string[] =
        let problems = ResizeArray<string>()
        let seen = HashSet<string>()
        for i in 0 .. m.Rows.Length - 1 do
            let r = m.Rows.[i]
            let bad = code r.Code
            if bad <> "" then problems.Add(r.Label + ": " + bad)
            elif not (seen.Add(r.Code.ToLowerInvariant())) then problems.Add(r.Label + ": the name " + r.Code + " is used twice.")
            let prev = if i = 0 then -1 else m.Rows.[i - 1].Level
            if r.Level < 0 || r.Level > prev + 1 then problems.Add(r.Label + ": it is more than one level below the row above.")
        if m.Months < 1 || m.Months > 240 then problems.Add "A model covers 1 to 240 months."
        if m.StartMonth < 1 || m.StartMonth > 12 then problems.Add "The first month is 1 to 12."
        if m.Scenarios.Length = 0 then problems.Add "A model has a base scenario."
        problems.ToArray()

/// A model made into a book: the cells are the rows by the columns, and what a change reaches is calculated again and once.  The book is one mutable thing: `useScenario`, `editRow` and
/// `setDriver` change it in place and return the forecast that reads it, so the forecast they were given must not be read again.  What is kept to go back is the `Model` (a value): `create` makes
/// a book of it.
[<ReferenceEquality>]
type Forecast =
    { Model: Model
      Scenario: int
      Layout: Layout
      Book: Book
      Codes: Dictionary<string, int> }

type Problem = { Row: int; Col: int; Text: string }

module Forecast =
    let private numberText (v: float) : string = Value.numberText v

    let private codesOf (m: Model) : Dictionary<string, int> =
        let d = Dictionary<string, int>()
        for i in 0 .. m.Rows.Length - 1 do d.[m.Rows.[i].Code.ToLowerInvariant()] <- i
        d

    /// The rows with the drivers of a scenario put in.
    let private driversOf (m: Model) (scenario: int) : Row[] =
        if scenario <= 0 || scenario >= m.Scenarios.Length then m.Rows
        else
            let o = m.Scenarios.[scenario].Overrides
            m.Rows |> Array.map (fun r ->
                if r.Kind = Driver then
                    match o |> Array.tryFind (fun (c, _) -> c.ToLowerInvariant() = r.Code.ToLowerInvariant()) with
                    | Some(_, s) -> { r with Series = s }
                    | None -> r
                else r)

    let private sum (first: int) (last: int) (row: int) (name: string) : string =
        "=" + name + "(" + CellRef.toString (CellRef.create first row) + ":" + CellRef.toString (CellRef.create last row) + ")"

    /// The children of a row: the rows one level below it, up to the next row that is not below it.
    let private childrenOf (rows: Row[]) (r: int) : int[] =
        let kids = ResizeArray<int>()
        let mutable j = r + 1
        while j < rows.Length && rows.[j].Level > rows.[r].Level do
            if rows.[j].Level = rows.[r].Level + 1 then kids.Add j
            j <- j + 1
        kids.ToArray()

    /// The actual of a row in a month of the model (the first is 1).
    let private actualAt (m: Model) (row: Row) (month: int) : float option =
        if m.Actuals.Length = 0 || row.Kind = Header || row.Kind = Total then None
        else
            let year, calendar = Calendar.at m.StartYear m.StartMonth month
            let code = row.Code.ToLowerInvariant()
            m.Actuals
            |> Array.tryFind (fun a -> a.Year = year && a.Month = calendar && a.Code.ToLowerInvariant() = code)
            |> Option.map (fun a -> a.Value)

    /// What the cell of a row in a column holds, as it would be typed.
    let private cellText (m: Model) (rows: Row[]) (l: Layout) (codes: Dictionary<string, int>) (r: int) (col: int) : string =
        let row = rows.[r]
        let c = l.Cols.[col]
        let compiled (text: string) = "=" + Compile.formula m l codes col text
        match row.Kind with
        | Header -> ""
        | Total ->
            let kids = childrenOf rows r
            if kids.Length = 0 then "=0"
            else "=" + String.concat "+" (kids |> Array.map (fun k -> CellRef.toString (CellRef.create col k)))
        | Driver | Calc ->
            match c.Span with
            | Opening ->
                if row.Opening.StartsWith "=" then compiled (row.Opening.Substring 1)
                elif row.Opening <> "" then row.Opening
                elif row.Kind = Driver then numberText (Series.at row.Series 1)
                else ""
            | Month ->
                match actualAt m row c.First with
                | Some v -> numberText v
                | None -> if row.Kind = Driver then numberText (Series.at row.Series c.First) else compiled row.Formula
            | Quarter | Year ->
                match row.Fold with
                | Flow -> sum c.First c.Last r "SUM"
                | Balance -> "=" + CellRef.toString (CellRef.create c.Last r)
                | Rate -> sum c.First c.Last r "AVERAGE"
                | Result -> if row.Kind = Driver then "=" + CellRef.toString (CellRef.create c.Last r) else compiled row.Formula

    let private fill (f: Forecast) (rows: Row[]) (r: int) : unit =
        for col in 0 .. f.Layout.Cols.Length - 1 do
            f.Book.Set(col, r, cellText f.Model rows f.Layout f.Codes r col) |> ignore

    /// The model as a book, for one of its scenarios (0 is the base).
    let create (m: Model) (scenario: int) : Forecast =
        let l = Layout.make m
        let f = { Model = m; Scenario = scenario; Layout = l; Book = Book(); Codes = codesOf m }
        let rows = driversOf m scenario
        for r in 0 .. rows.Length - 1 do fill f rows r
        f

    let value (f: Forecast) (row: int) (col: int) : Value = f.Book.Get(col, row)

    /// The actual that a cell shows; None for a planned cell, and for a quarter or a year.
    let actual (f: Forecast) (row: int) (col: int) : float option =
        let c = f.Layout.Cols.[col]
        if c.Span = Month then actualAt f.Model f.Model.Rows.[row] c.First else None

    /// The number in a cell, 0 where there is none (a header, an empty cell, an error: ask `value` for those).
    let number (f: Forecast) (row: int) (col: int) : float =
        match value f row col with
        | Number x -> x
        | _ -> 0.0

    /// The same model with another scenario: only the drivers are written again, and what depends on them is calculated again.
    let useScenario (f: Forecast) (scenario: int) : Forecast =
        let rows = driversOf f.Model scenario
        for r in 0 .. rows.Length - 1 do
            if rows.[r].Kind = Driver then fill f rows r
        { f with Scenario = scenario }

    /// A row replaced.  One whose name, level or kind is the same only has its own cells written again, and the engine calculates what reads them; any other change is a new book.
    let editRow (f: Forecast) (r: int) (row: Row) : Forecast =
        let old = f.Model.Rows.[r]
        let rows = Array.copy f.Model.Rows
        rows.[r] <- row
        let m = { f.Model with Rows = rows }
        if old.Code.ToLowerInvariant() <> row.Code.ToLowerInvariant() || old.Level <> row.Level || old.Kind <> row.Kind then create m f.Scenario
        else
            let g = { f with Model = m }
            fill g (driversOf m f.Scenario) r
            g

    /// A driver given a value that holds from a month on.  In a scenario other than the base the change is the scenario's own (its override, made from the row's numbers when it
    /// had none), so the base stays.
    let setDriver (f: Forecast) (r: int) (month: int) (v: float) : Forecast =
        let row = f.Model.Rows.[r]
        if f.Scenario <= 0 || f.Scenario >= f.Model.Scenarios.Length then editRow f r { row with Series = Series.from month v row.Series }
        else
            let scenario = f.Model.Scenarios.[f.Scenario]
            let same (c: string) = c.ToLowerInvariant() = row.Code.ToLowerInvariant()
            let own = match scenario.Overrides |> Array.tryFind (fun (c, _) -> same c) with Some(_, s) -> s | None -> row.Series
            let scenarios = Array.copy f.Model.Scenarios
            scenarios.[f.Scenario] <- { scenario with Overrides = Array.append (scenario.Overrides |> Array.filter (fun (c, _) -> not (same c))) [| row.Code, Series.from month v own |] }
            let g = { f with Model = { f.Model with Scenarios = scenarios } }
            fill g (driversOf g.Model g.Scenario) r
            g

    /// Rows added, removed or moved: a new book.
    let withRows (f: Forecast) (rows: Row[]) : Forecast = create { f.Model with Rows = rows } f.Scenario

    // ---- what a cell shows ------------------------------------------------------------------------------------------------------------------------------------------------------

    let private whole (x: float) : string =
        let n = int64 (floor (abs x + 0.5))
        (if x < 0.0 && n > 0L then "-" else "") + Format.count n

    let private decimals (x: float) (places: int) : string =
        let scale = if places = 1 then 10.0 else 100.0
        let n = int64 (floor (abs x * scale + 0.5))
        let w = n / int64 scale
        let frac = n % int64 scale
        (if x < 0.0 && n > 0L then "-" else "") + Format.count w + "." + (if places = 1 then string frac else (if frac < 10L then "0" else "") + string frac)

    /// A number as its row shows it: money in whole units, a percent with one decimal, days with one, a count whole where it is whole.
    let format (display: Display) (x: float) : string =
        match display with
        | Display.Money -> if abs x < 0.5 then "–" else whole x
        | Display.Count -> if abs (x - floor x) < 0.005 || abs (x - floor x - 1.0) < 0.005 then whole x else decimals x 1
        | Display.Percent -> decimals (x * 100.0) 1 + "%"
        | Display.Days -> decimals x 1
        | Display.Ratio -> decimals x 2

    let show (f: Forecast) (row: int) (col: int) : string =
        match value f row col with
        | Number x -> format f.Model.Rows.[row].Display x
        | Err k -> Value.errorText k
        | v -> Value.toText v

    // ---- what is wrong ---------------------------------------------------------------------------------------------------------------------------------------------------------

    /// Cells that are errors, and checks that do not come out as zero (a row whose name starts with `Check`: the balance sheet balances, the cash adds up).
    let problems (f: Forecast) : Problem[] =
        let found = ResizeArray<Problem>()
        for r in 0 .. f.Model.Rows.Length - 1 do
            let row = f.Model.Rows.[r]
            if row.Kind <> Header then
                let isCheck = row.Code.ToLowerInvariant().StartsWith "check"
                for col in 0 .. f.Layout.Cols.Length - 1 do
                    match value f r col with
                    | Err k -> found.Add { Row = r; Col = col; Text = row.Label + " in " + f.Layout.Cols.[col].Label + ": " + Value.errorText k }
                    | Number x when isCheck && abs x > 0.5 -> found.Add { Row = r; Col = col; Text = row.Label + " in " + f.Layout.Cols.[col].Label + " is off by " + whole x }
                    | _ -> ()
        found.ToArray()
