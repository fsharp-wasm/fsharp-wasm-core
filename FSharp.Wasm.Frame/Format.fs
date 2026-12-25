namespace FSharp.Wasm.Frame

open System.Text

module Format =

    /// The digits of a whole number with a comma between the thousands.
    let private grouped (sb: StringBuilder) (digits: string) : unit =
        for i in 0 .. digits.Length - 1 do
            if i > 0 && (digits.Length - i) % 3 = 0 then sb.Append ',' |> ignore
            sb.Append digits.[i] |> ignore

    /// An amount in whole cents: its sign (none for what rounds to zero), the whole units and the cents.
    let private inCents (x: float) : string * int64 * int =
        let cents = int64 (floor (abs x * 100.0 + 0.5))
        (if x < 0.0 && cents > 0L then "-" else ""), cents / 100L, int (cents % 100L)

    /// An amount as a ledger shows it: thousands separated by a comma, two decimals, a minus for a negative that is not zero when rounded; a dash for what is not a number (a
    /// division by zero).  No culture is asked: the same text in every host.
    let amount (x: float) : string =
        if x <> x then "–"
        else
            let sign, whole, frac = inCents x
            let sb = StringBuilder()
            sb.Append sign |> ignore
            grouped sb (string whole)
            sb.Append('.').Append(char (48 + frac / 10)).Append(char (48 + frac % 10)) |> ignore
            sb.ToString()

    /// An amount as it is typed into a field or copied into a spreadsheet: whole cents, no separator between the thousands and no decimal that it does not need (`784049.36`, `-0.5`, `100`);
    /// nothing for what is not a finite number.  A sum of amounts in cents is off in the last digits of its float: this is the text without that.
    let editable (x: float) : string =
        if x - x <> 0.0 then ""
        else
            let sign, whole, frac = inCents x
            let decimals =
                if frac = 0 then ""
                elif frac % 10 = 0 then "." + string (frac / 10)
                else (if frac < 10 then ".0" else ".") + string frac
            sign + string whole + decimals

    /// A count: the digits with a comma between the thousands (`1,000,000`).
    let count (n: int64) : string =
        let sb = StringBuilder()
        if n < 0L then sb.Append '-' |> ignore
        grouped sb (string (abs n))
        sb.ToString()

    /// Milliseconds with one decimal, rounded (`3.4`), for the time a step took.
    let millis (ms: float) : string =
        let tenths = int64 (floor (abs ms * 10.0 + 0.5))
        (if ms < 0.0 && tenths > 0L then "-" else "") + string (tenths / 10L) + "." + string (tenths % 10L)
