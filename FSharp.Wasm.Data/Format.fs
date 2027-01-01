namespace FSharp.Wasm.Data

open System
open System.Text

/// How a text for people is made of a number (docs/number-format.md, graphics#28).  Two things differ between the places that write numbers: the separator of the thousands and what is said for a value that is
/// not a number; both are a style that the caller picks, so that the difference is visible and changed in one place.
type NumberStyle =
    { /// set between the thousands (`","` in a ledger, a thin space in a chart)
      Group: string
      /// what is written for NaN
      NotANumber: string }

/// Numbers as text.  No culture is asked: the same text in every host.  What every writer of the platform did is one rule here: half is rounded up (`floor(x·10ⁿ + 0.5)`), a negative that rounds to zero has no minus,
/// NaN is `NumberStyle.NotANumber`, infinity is `∞` and `-∞`, and a number too large for its digits to be exact (9·10¹⁵ of its last place) is written as `NotANumber`, never as another number.
module Format =

    /// A ledger: a comma between the thousands, a dash for what is not a number.
    let Ledger : NumberStyle = { Group = ","; NotANumber = "–" }

    /// A chart: a thin space between the thousands (it does not break a line and it is not read as a decimal comma), a dash for what is not a number.
    let Chart : NumberStyle = { Group = "\u2009"; NotANumber = "–" }

    /// Beyond this many units of the last place a double no longer holds every integer.
    [<Literal>]
    let private Exact = 9.0e15

    let private pow10 (n: int) : float =
        let mutable r = 1.0
        for _ in 1 .. n do r <- r * 10.0
        r

    let private isNaN (x: float) = x <> x
    let private isInfinite (x: float) = x - x <> 0.0 && not (isNaN x)
    let private finite (x: float) = x - x = 0.0

    /// The digits of a whole number (no sign) with `group` between the thousands.
    let groupDigits (group: string) (digits: string) : string =
        let sb = StringBuilder()
        for i in 0 .. digits.Length - 1 do
            if i > 0 && (digits.Length - i) % 3 = 0 then sb.Append group |> ignore
            sb.Append digits.[i] |> ignore
        sb.ToString()

    /// `v` with exactly `decimals` digits after the point (0 to 9), thousands set off by the style's separator when `grouped`.  `NotANumber` for NaN, `∞` and `-∞` for infinity.
    let private write (style: NumberStyle) (grouped: bool) (decimals: int) (v: float) : string =
        if isNaN v then style.NotANumber
        elif isInfinite v then (if v > 0.0 then "∞" else "-∞")
        else
            let d = max 0 (min 9 decimals)
            let scale = pow10 d
            let r = Math.Floor(abs v * scale + 0.5)
            if r >= Exact then style.NotANumber
            else
                let ip = Math.Floor(r / scale)
                let fp = int64 (r - ip * scale)
                let whole = string (int64 ip)
                let frac = if d = 0 then "" else (let s = string fp in "." + String.replicate (d - s.Length) "0" + s)
                (if v < 0.0 && r > 0.0 then "-" else "") + (if grouped then groupDigits style.Group whole else whole) + frac

    /// `v` with exactly `decimals` digits after the point, no separator.
    let fixedPointWith (style: NumberStyle) (decimals: int) (v: float) : string = write style false decimals v
    let fixedPoint (decimals: int) (v: float) : string = write Chart false decimals v

    /// `v` with `decimals` digits after the point and the thousands set off: `1,234.50`.
    let fixedGrouped (style: NumberStyle) (decimals: int) (v: float) : string = write style true decimals v

    /// An amount as a ledger shows it: thousands separated, two decimals, a minus only for what is not zero when rounded.
    let amountWith (style: NumberStyle) (x: float) : string = write style true 2 x
    let amount (x: float) : string = amountWith Ledger x

    /// An amount as it is typed into a field or copied into a spreadsheet: whole cents, no separator and no decimal that it does not need (`784049.36`, `-0.5`, `100`); nothing for what is not a finite number.
    let editable (x: float) : string =
        if not (finite x) then ""
        else
            let t = write Ledger false 2 x
            if t.Contains "." then t.TrimEnd('0').TrimEnd('.') else t

    /// A whole number of a count with the thousands set off (`1,000,000`).
    let countWith (style: NumberStyle) (n: int64) : string = (if n < 0L then "-" else "") + groupDigits style.Group (string (abs n))
    let count (n: int64) : string = countWith Ledger n

    /// A float as a whole number with the thousands set off: a chart's `10 000 000`.
    let groupedWith (style: NumberStyle) (v: float) : string = write style true 0 v

    /// Milliseconds with one decimal, rounded (`3.4`), for the time a step took.
    let millis (ms: float) : string = write Ledger false 1 ms

    /// How many digits a step needs after the point to tell its multiples apart (0.25 needs two).
    let decimalsFor (step: float) : int =
        if not (finite step) || step <= 0.0 then 0
        else
            let mutable d = 0
            let mutable s = step
            while d < 9 && abs (s - Math.Round s) > 1.0e-9 * max 1.0 s do
                s <- s * 10.0
                d <- d + 1
            d

    /// A share with `decimals` digits and a percent sign: the value is already a percent (12.5 is `12.5%`).
    let percent (decimals: int) (v: float) : string =
        let t = fixedPoint decimals v
        if t = Chart.NotANumber || t.EndsWith "∞" then t else t + "%"

    /// The units of the abbreviation, the largest first, and the plain number last.
    let private units = [| 1.0e9, "G"; 1.0e6, "M"; 1.0e3, "k"; 1.0, "" |]

    /// A number abbreviated by its own size: `950`, `12.4k`, `1M`, `1.5G`.  The unit is the largest that the number reaches, and the next one when rounding would make it `1000` of its own (999 999.5 is `1M`, not `1000k`);
    /// `decimals` says how many digits the scaled number has (a function of its size, so that a chart has its own rule); zeros at the end are left out.
    let short (decimals: float -> int) (v: float) : string =
        if not (finite v) then write Chart false 0 v
        else
            let trim (s: string) = if s.Contains "." then s.TrimEnd('0').TrimEnd('.') else s
            let a = abs v
            // the first unit (from the largest) that the number reaches; the plain one when it reaches none
            let mutable i = 0
            while i < units.Length - 1 && a < fst units.[i] do i <- i + 1
            let scaledIn (k: int) =
                let size = fst units.[k]
                let d = decimals (a / size)
                d, Math.Floor(a / size * pow10 d + 0.5) / pow10 d
            // rounding up to 1000 of this unit is 1 of the next larger one
            let (_, rounded) = scaledIn i
            let i = if i > 0 && rounded >= 1000.0 then i - 1 else i
            let (size, suffix) = units.[i]
            trim (write Chart false (fst (scaledIn i)) (v / size)) + suffix

    /// A tick of a sequence with this step, abbreviated by its own size: `0`, `500k`, `1.5M`.  The digits are those that tell the multiples of the step apart.
    let tick (step: float) (v: float) : string =
        if not (finite v) then write Chart false 0 v
        elif v = 0.0 then "0"
        else
            let a = abs v
            let size = if a >= 1.0e9 then 1.0e9 elif a >= 1.0e6 then 1.0e6 elif a >= 1.0e3 then 1.0e3 else 1.0
            let suffix = if size = 1.0e9 then "G" elif size = 1.0e6 then "M" elif size = 1.0e3 then "k" else ""
            write Chart false (decimalsFor (step / size)) (v / size) + suffix
