// The pay of one person for one month.  What a country asks of it is data: a set of rules with the month it holds from.  Amounts are whole minor units in int64 and rates are basis
// points (1/100 of a percent), so no float touches money; every contribution is rounded once, half to even.
namespace FSharp.Wasm.Payroll

open FSharp.Wasm.Data

/// What lies above `Above` is charged at `Rate`, up to where the next band starts.
type Band = { Above: int64; Rate: int }

type Charge =
    /// a rate of the base; of no more than `cap` of it, when there is a ceiling
    | Share of rate: int * cap: int64 option
    /// each part of the base at the rate of its band; the bands in ascending order of `Above`
    | Progressive of Band list

/// What a contribution is charged on.
[<RequireQualifiedAccess>]
type Base =
    | Gross
    | Basic

type Contribution =
    { Key: string
      Title: string
      On: Base
      /// taken from the pay
      Employee: Charge option
      /// paid on top of the pay
      Employer: Charge option }

type Rules =
    { /// the first month they hold, as year * 100 + month
      From: int
      Source: string
      /// announced and not yet law: what is computed with them has to say so
      Proposed: bool
      Contributions: Contribution list }

type Amount = { Title: string; Minor: int64 }

type Pay =
    { Basic: int64
      Allowances: Amount list
      /// taken from what is paid out: an advance, a loan
      Deductions: Amount list }

/// What one contribution comes to.
type Line = { Key: string; Title: string; Employee: int64; Employer: int64 }

type Slip =
    { Rules: Rules
      Pay: Pay
      Gross: int64
      Lines: Line list
      /// what is paid out; below zero when the deductions are more than is left
      Net: int64
      /// what the person costs the employer
      Cost: int64 }

module Payroll =
    let private total (amounts: Amount list) : int64 = amounts |> List.sumBy (fun a -> a.Minor)

    let private portion (rate: int) (minor: int64) : int64 = minor * int64 rate

    /// What a charge takes of `baseAmount`.  The bands are summed in basis points and rounded once.
    let charge (c: Charge) (baseAmount: int64) : int64 =
        let amount = max 0L baseAmount
        let points =
            match c with
            | Share(rate, cap) -> portion rate (match cap with Some top -> min amount top | None -> amount)
            | Progressive bands ->
                // from the highest band down: each ends where the one above it starts
                List.foldBack (fun (b: Band) (top: int64, sum: int64) -> b.Above, sum + portion b.Rate (max 0L (min amount top - b.Above))) bands (amount, 0L) |> snd
        (Money.scale Rounding.HalfEven 1L 10000L (Money.ofMinor Currency.zmw points)).Minor

    /// The rules that hold in `month` (year * 100 + month): the latest that have started.
    let rulesFor (month: int) (all: Rules list) : Rules option =
        all |> List.filter (fun r -> r.From <= month) |> List.sortByDescending (fun r -> r.From) |> List.tryHead

    /// The share of a month's amount for `days` of its `total` days: someone who starts or leaves within it.
    let prorate (days: int) (total: int) (minor: int64) : int64 =
        if days >= total then minor
        elif days <= 0 || total <= 0 then 0L
        else (Money.scale Rounding.HalfEven (int64 days) (int64 total) (Money.ofMinor Currency.zmw minor)).Minor

    let slip (rules: Rules) (pay: Pay) : Slip =
        let gross = pay.Basic + total pay.Allowances
        let lines =
            rules.Contributions
            |> List.map (fun c ->
                let baseAmount = match c.On with Base.Gross -> gross | Base.Basic -> pay.Basic
                let part = function Some ch -> charge ch baseAmount | None -> 0L
                { Key = c.Key; Title = c.Title; Employee = part c.Employee; Employer = part c.Employer })
        { Rules = rules
          Pay = pay
          Gross = gross
          Lines = lines
          Net = gross - List.sumBy (fun (l: Line) -> l.Employee) lines - total pay.Deductions
          Cost = gross + List.sumBy (fun (l: Line) -> l.Employer) lines }

    /// What is owed per contribution over many slips, in the order they first appear: what is remitted to whom.
    let remittances (slips: Slip list) : Line list =
        slips
        |> List.collect (fun s -> s.Lines)
        |> List.groupBy (fun l -> l.Key)
        |> List.map (fun (key, lines) ->
            { Key = key
              Title = (List.head lines).Title
              Employee = lines |> List.sumBy (fun l -> l.Employee)
              Employer = lines |> List.sumBy (fun l -> l.Employer) })
