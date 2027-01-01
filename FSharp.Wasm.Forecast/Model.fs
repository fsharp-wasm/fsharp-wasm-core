namespace FSharp.Wasm.Forecast

/// The characters of a name in a formula, for the compiler of formulas and for the outline that renames rows.
module internal Chars =
    let isLetter (c: char) : bool = (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z') || c = '_'
    let isDigit (c: char) : bool = c >= '0' && c <= '9'
    let isIdent (c: char) : bool = isLetter c || isDigit c

/// How a number is shown.
type Display =
    | Money
    | Count
    | Percent
    | Days
    | Ratio

/// How a row folds from months into quarters and years: a flow adds up (revenue, units sold), a balance is what it is at the end (cash, headcount), a rate stays what it is on average
/// (a price), and a result is worked out again from the folded rows it reads (a margin, a total), because the average of margins is no margin.
type Fold =
    | Flow
    | Balance
    | Rate
    | Result

/// What a row is: a driver (typed numbers), a calc (a formula over other rows), a total (the sum of the rows one level below it) or a header (a name that holds rows).
type Kind =
    | Driver
    | Calc
    | Total
    | Header

/// The numbers of a driver: its value from the first month on, and from which month it becomes another (`Price 25, from month 7: 26`).
type Series = { Value: float; Changes: (int * float)[] }

type Row =
    { /// What formulas call it: letters, digits and underscores, starting with a letter, and not a cell (`A1`).
      Code: string
      Label: string
      /// Where it hangs in the tree: 0 is a section; a row belongs to the nearest row above it that is one level less.
      Level: int
      Kind: Kind
      Fold: Fold
      Display: Display
      /// A calc's formula, with the rows by name and their other months in brackets: `Units * Price`, `Cash[-1] + NetCashFlow`.  Empty for the other kinds.
      Formula: string
      /// A driver's numbers.
      Series: Series
      /// What the row was before the first month: a number, or a formula (`=Assets - Liabilities`); empty is zero, and for a driver its value.
      Opening: string
      /// A line of help for the person who reads the row.
      Note: string }

/// A scenario changes drivers by code and nothing else.  The first scenario of a model is the base and changes nothing.
type Scenario = { Name: string; Overrides: (string * Series)[] }

/// A number that is known because its month is over: it stands in that month in place of the driver or the formula of its row.
type Actual =
    { Code: string
      /// The calendar year and month (1 to 12)
      Year: int
      Month: int
      Value: float }

type Model =
    { Name: string
      StartYear: int
      /// 1 to 12
      StartMonth: int
      Months: int
      Rows: Row[]
      Scenarios: Scenario[]
      Actuals: Actual[] }

module Series =
    let constant (v: float) : Series = { Value = v; Changes = [||] }

    /// The value in a month (the first month is 1): the last change that has begun, else the first value.
    let at (s: Series) (month: int) : float =
        let mutable best = 0
        let mutable v = s.Value
        for (from, x) in s.Changes do
            if from <= month && from >= best then
                best <- from
                v <- x
        v

    /// The series with a value that holds from a month on (month 1 is the first value; a change that begins in the same month is replaced).
    let from (month: int) (v: float) (s: Series) : Series =
        if month <= 1 then { s with Value = v; Changes = s.Changes |> Array.filter (fun (m, _) -> m > 1) }
        else { s with Changes = Array.append (s.Changes |> Array.filter (fun (m, _) -> m <> month)) [| (month, v) |] |> Array.sortBy fst }

module Row =
    let private blank (code: string) (label: string) (level: int) (kind: Kind) (fold: Fold) (display: Display) : Row =
        { Code = code; Label = label; Level = level; Kind = kind; Fold = fold; Display = display; Formula = ""; Series = Series.constant 0.0; Opening = ""; Note = "" }

    let header (code: string) (label: string) (level: int) : Row = blank code label level Header Result Money
    let total (code: string) (label: string) (level: int) (display: Display) : Row = blank code label level Total Result display
    let calc (code: string) (label: string) (level: int) (fold: Fold) (display: Display) (formula: string) : Row =
        { blank code label level Calc fold display with Formula = formula }
    let driver (code: string) (label: string) (level: int) (fold: Fold) (display: Display) (value: float) : Row =
        { blank code label level Driver fold display with Series = Series.constant value }

    let opening (text: string) (row: Row) : Row = { row with Opening = text }
    let changes (cs: (int * float)[]) (row: Row) : Row = { row with Series = { row.Series with Changes = cs } }
    let note (text: string) (row: Row) : Row = { row with Note = text }

    /// Whether another row hangs below this one.
    let hasChildren (rows: Row[]) (i: int) : bool = i + 1 < rows.Length && rows.[i + 1].Level > rows.[i].Level

    /// The rows that are not hidden by a collapsed row above them (`isCollapsed` is asked by code).
    let visible (rows: Row[]) (isCollapsed: string -> bool) : int[] =
        let shown = ResizeArray<int>()
        let mutable hideBelow = System.Int32.MaxValue
        for i in 0 .. rows.Length - 1 do
            let r = rows.[i]
            if r.Level <= hideBelow then
                hideBelow <- System.Int32.MaxValue
                shown.Add i
                if hasChildren rows i && isCollapsed r.Code then hideBelow <- r.Level
        shown.ToArray()
