namespace FSharp.Wasm.Forecast

open System.Collections.Generic
open FSharp.Wasm.Data

/// The months that are over, against what was planned for them.
type Variance =
    { Row: int
      /// The month, as its column is headed
      Month: string
      Plan: float
      Actual: float }

module Actuals =
    let private key (a: Actual) = a.Code.ToLowerInvariant(), a.Year, a.Month

    /// What was known with what has come in: of two for the same row and month the later one holds.
    let merge (known: Actual[]) (incoming: Actual[]) : Actual[] =
        let at = Dictionary<string * int * int, int>()
        let out = ResizeArray<Actual>()
        for a in Array.append known incoming do
            match at.TryGetValue(key a) with
            | true, i -> out.[i] <- a
            | _ ->
                at.[key a] <- out.Count
                out.Add a
        out.ToArray()

    let private number (text: string) : float option =
        let t = text.Replace(" ", "").Replace(",", "")
        let share = t.EndsWith "%"
        Numbers.parseFloat (if share then t.Substring(0, t.Length - 1) else t)
        |> Option.filter Numbers.isFinite
        |> Option.map (fun v -> if share then v / 100.0 else v)

    /// A month written `2027-03`.
    let private month (text: string) : (int * int) option =
        match text.Trim().Split('-') with
        | [| y; m |] ->
            match Numbers.parseInt y, Numbers.parseInt m with
            | Some y, Some m when m >= 1 && m <= 12 -> Some(y, m)
            | _ -> None
        | _ -> None

    /// Actuals out of a CSV text with the columns row (its name in formulas), month (`2027-03`) and value; a heading line is let be.  Every line that is not one is said in
    /// words, and then nothing is taken.
    let ofCsv (m: Model) (text: string) : Result<Actual[], string[]> =
        match Csv.parse text with
        | Error why -> Error [| why |]
        | Ok records ->
            let rows = Dictionary<string, Row>()
            for r in m.Rows do rows.[r.Code.ToLowerInvariant()] <- r
            let taken = ResizeArray<Actual>()
            let wrong = ResizeArray<string>()
            for i in 0 .. records.Length - 1 do
                let line = records.[i] |> Array.map (fun cell -> cell.Trim())
                let at (why: string) = wrong.Add("Line " + string (i + 1) + ": " + why)
                if line.Length = 0 || (line.Length = 1 && line.[0] = "") then ()
                elif line.Length < 3 then at "a line has a row, a month and a value."
                elif i = 0 && (number line.[2]).IsNone then ()
                else
                    match rows.TryGetValue(line.[0].ToLowerInvariant()), month line.[1], number line.[2] with
                    | (false, _), _, _ -> at ("there is no row " + line.[0] + ".")
                    | (true, row), _, _ when row.Kind = Header || row.Kind = Total -> at (row.Code + " is made of other rows; give their actuals.")
                    | _, None, _ -> at (line.[1] + " is no month (write 2027-03).")
                    | _, _, None -> at (line.[2] + " is no number.")
                    | (true, row), Some(y, mo), Some v ->
                        let index = (y - m.StartYear) * 12 + mo - m.StartMonth + 1
                        if index < 1 || index > m.Months then at (line.[1] + " is outside the time of the forecast.")
                        else taken.Add { Code = row.Code; Year = y; Month = mo; Value = v }
            if wrong.Count > 0 then Error(wrong.ToArray())
            elif taken.Count = 0 then Error [| "The file has no actuals." |]
            else Ok(taken.ToArray())

    /// Every month that has an actual, in the order of the rows and of time: what `plan` holds there, and what `f` holds.
    let against (plan: Forecast) (f: Forecast) : Variance[] =
        [| for r in 0 .. f.Model.Rows.Length - 1 do
             match plan.Codes.TryGetValue(f.Model.Rows.[r].Code.ToLowerInvariant()) with
             | true, there ->
                 for month in 1 .. f.Layout.Months do
                     let col = Layout.monthCol month
                     if (Forecast.actual f r col).IsSome then
                         let label = f.Layout.Cols.[col].Label
                         match plan.Layout.Cols |> Array.tryFind (fun c -> c.Span = Span.Month && c.Label = label) with
                         | Some c ->
                             yield { Row = r; Month = label; Plan = Forecast.number plan there (Layout.monthCol c.First); Actual = Forecast.number f r col }
                         | None -> ()
             | _ -> () |]
