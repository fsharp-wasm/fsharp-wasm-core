# One way to write a number (characterisation, 2027-01-01)

Issue: fsharp-wasm-graphics#28 (noted by the Plots session), on the consolidation list after the histories and the widget graph.  Steps 1 and 2 of `consolidation.md`; **nothing is changed by this page**.  Read from the `develop` checkouts of 2027-01-01; what is said of a behaviour was **read from the source, not run**: the characterisation tests of step 2 (below) are what make it a measurement.

## 1. What exists

Not four but **nine** places that turn a `float` or an amount into text, and three of them with their own thousands separator code.

| # | where | what it writes | thousands | decimals / rounding | NaN, ∞ | negative that rounds to zero | layer |
|---|---|---|---|---|---|---|---|
| 1 | `Frame.Format` (core): `amount`, `editable`, `count`, `millis` | a ledger amount `1,234.50`; the editable `784049.36`; a count `1,000,000`; ms `3.4` | `,` (private `grouped`) | 2 (cents, `floor(x·100+0.5)`), `editable` trims | `amount`: `–`; `editable`: empty | no minus | core, over `Data` |
| 2 | `Forecast.Engine.format` (core): by `Display` (Money, Count, Percent, Days, Ratio) | money in whole units, `–` under 0.5; a percent with one decimal; days 1; ratio 2; a count whole where it is whole | `,` through `Frame.Format.count` | `floor(x·10ⁿ+0.5)` | n/a (rows are numbers) | no minus | core, over `Frame` |
| 3 | `Data.Money.format`/`formatCode` (core) | `$1,234.50`, `-$3.00`, `¥1,200`, `1,234.50 USD` | `,` (its own private `grouped`) | **exact**: int64 minor units, no float; the digits of the currency (0, 2, 3) | n/a | n/a (an int) | core, no dependency |
| 4 | `Charts.Format` (graphics): `fixedPoint`, `decimalsFor`, `grouped`, `tick` | a fixed number of decimals; the decimals a step needs; `10 000 000` with a **thin space (U+2009)**; ticks `500k`, `1.0M`, `G` | **thin space** (own `grouped`) | `floor(|v|·10ᵈ+0.5)`, d clamped 0..9; `tick` picks d from the step | `"NaN"`, `∞`, `-∞` | no minus | graphics, **no** reference to core |
| 5 | `Plot.Fmt` (graphics): `value`, `percent` | `12`, `3.5`, `12 400`, `1.25M`, `1.5G`, trimmed zeros; a percent with one decimal | thin space (through 4) for ≥ 10⁴ | by magnitude: 3, 2, 1 or 0 decimals; `M`/`G` from 10⁶ | `–`, `∞`, `-∞` | no minus | graphics |
| 6 | `Figures.money` (accounting, `Forecast.Charts`) | an axis in `950`, `12.5k`, `3M` | none (abbreviates) | one decimal, `floor(x·10+0.5)` | none | no minus | application |
| 7 | `Ui.Num.fmt` (core, internal) | a number as **CSS** writes it: up to 4 decimals, no trailing zeros | none | `floor(|f|·10⁴+0.5)` | none | no minus | core `Ui`; a different job (CSS), not a duplicate for people |
| 8 | `Scada.Hmi.Draw.fmt` | `12.3` / `12` for a gauge | none | decimals 0, 1 or 2 only; **`Math.Round`** (banker's rounding on .NET, so `12.5` is `12`; every other row rounds half up) | none | no minus | application (over the runtime only) |
| 9 | `Teach.Finance.money` | converts an amount by a rate, then **calls** `Money.format` | `,` via 3 | exact | n/a | n/a | application; **not a copy**, it is a consumer of 3 |

And `Charts.Axis.format` (`YYYY-MM-DD HH:MM:SS`) is a date, not a number: out of scope (dates are `Data`'s `Dates`).

## 2. What is the same, and what differs

**The same in all of them** (so it is a rule, not a choice): no culture is asked, the same text in every host; a negative that rounds to zero has no minus; half is rounded up by `floor(x·10ⁿ + 0.5)`.  (Row 8 breaks the last one.)

**Three real differences** (each is a decision for the merge, not an accident to be smoothed over):

1. **The thousands separator**: `,` in 1–3, **thin space** in 4–5.  A chart draws `12 400`, a ledger writes `12,400`; a card on a page that shows both shows two conventions.
2. **Not-a-number**: `–` (1, 2, 5), `NaN` (4), empty (1 `editable`, 6 nothing).
3. **Magnitude**: `k`/`M`/`G` abbreviations exist three times with three thresholds: by **step** (4: `tick`), by **magnitude** with two to three decimals (5), by **magnitude** with one decimal (6).

**Where the code lives**: the three layers cannot see each other today: graphics (4, 5) references neither `Data` nor `Frame`; `Data.Money` has its own grouped digits because `Data` has no dependency; `Frame` needs `Data` for nothing here and has its own; `Forecast` reuses `Frame.Format.count`.  So each copy was made because the lower one was not reachable, not because the text differs.

**Tests** that pin them today: `Frame.Format` and `Forecast` in the core's `FrameTests`/`ForecastTests`, `Money` in `DataTests`; charts in `FSharp.Graphics.ChartsTests` and `PlotTests`; none compares two implementations.

## 3. Proposal (to be agreed before code)

**Place: `FSharp.Wasm.Data`** (`Numbers.fs` parses; a `Format.fs` beside it writes), the lowest layer that `Money`, `Frame`, `Forecast` and (as packages) graphics and the applications all reach; `Frame.Format` already sits one step above.  `Data` has no dependency and `Money` already lives there; the functions are text-only.  `Looked for: format number thousands currency percent` (find.mjs, 2027-01-01): `Frame.Format`, `Forecast.Engine.format`, `Data.Money`, `Charts.Format`, `Plot.Fmt`; no `Data.Format`.

```fsharp
type Style = { Group: string; NotANumber: string }      // Group "," (Ledger) or "\u2009" (Chart); NotANumber "–"
module Format =
    val fixedPoint : decimals:int -> float -> string                 // Charts.fixedPoint: the one rounding rule (half up, no minus for zero)
    val grouped    : Style -> float -> string                        // whole number with thousands
    val amount     : Style -> float -> string                        // Frame.amount (2 decimals)
    val editable   : float -> string                                 // Frame.editable
    val short      : decimals:(float -> int) -> float -> string      // the k / M / G abbreviation, once; Charts.tick, Plot.Fmt.value and Figures.money are three choices of `decimals`
    val percent    : decimals:int -> float -> string
    val money      : Money -> string                                 // Money.format, unchanged (exact)
```

- **Union, not a winner**: the new module has the rounding and trimming of 4, the amounts and counts of 1, the display table of 2 (which stays in `Forecast`, as a use of it), the exact path of 3 (kept: it never goes through a float), and the abbreviations of 4, 5 and 6 as one function with three parameterisations.
- **Two styles, named**: `Ledger` (`,`) and `Chart` (thin space), so the difference of 1. is chosen at the call, visible, and can be changed for a whole application in one place.  (Whether a chart should write `12,400` like the ledger is the maintainer's taste and the Plots session's; the page does not decide it.)
- **Old surface stays**: `Frame.Format.*`, `Charts.Format.*`, `Plot.Fmt.*` become forwarding definitions with the same names and signatures (`[<Obsolete>]`), as in `consolidation.md` 5.  Row 8's `Math.Round` becomes the half-up rule **on purpose and noted**: a gauge that showed `12` for `12.5` will show `13` (the only behaviour change of the whole merge, found by reading; the SCADA session is told).

## 4. Order, with the first consumers (commit trailer `Refs fsharp-wasm/fsharp-wasm-graphics#28`)

1. **Characterise (step 2 of consolidation.md)**: one test file that runs a grid of values (0, ±0.4, ±0.5, ±0.005, 999.95, 999 999.5, 1e9, 1e-4, NaN, ±∞, long integers) through every one of the nine rows and **prints the table of what differs** (linked test source, .NET and WasmGC).  This page's section 2 is then replaced by the measured table.
2. **`Data.Format`** with the union, the old tests of 1 to 5 moved along; `Frame.Format` forwards.  First consumer in the same commit: `Forecast.Engine.format` and `Frame`'s own callers (no change to any text).
3. **Graphics** takes `Data` as a package (a layer upward only reads downward: allowed) and `Charts.Format`/`Plot.Fmt` forward; first consumers as the issue names them: the charts and the **forecast grid** (`Figures.money` goes: the forecast charts call `Format.short`).  The chart tests pin the text before and after.
4. `Scada.Hmi.Draw.fmt` moves, with the rounding note above (SCADA's owner first).
5. Removal of the forwarding definitions after a release and the changelog (consolidation.md 7): the maintainer's go via the coordinator for any package that becomes empty.

## 5. Not merged

`Ui.Num.fmt` (CSS values: a machine format, not a text for people); `Charts.Axis.format` (dates); `Money`'s exact digit writer stays the only path for money (no float), the new `amount` is for values that are floats by nature (a forecast, a sum of cents that is off in the last digits).

## 6. Measured 2027-01-01

`fsharp-wasm-graphics/tests/FSharp.Graphics.FormatTests` (a console program: 22 values through 17 ways of writing them, then 17 claims of this page; .NET 10, against the local feed): **17 claims, 0 wrong** after the test corrected its own first draft (a claim about `-0.004` was wrong for `Forecast Percent` and `Plot.Fmt.value`, which show `-0.004` as `-0.4%` and `-0.004`: they keep three decimals or scale by 100; at `-0.0004` every one of them writes no minus).  So the three rules of section 2 are measured, and the table printed what the prediction did not have:

1. **Infinity is written as garbage by six of the nine** (NaN by five): `Frame.amount` and `Forecast` print the saturated integer (`92,233,720,368,547,758.07`, `9,223,372,036,854,775,807`); `Charts.grouped` the same in thin spaces; `Figures.money` `214748364.7M`; `Charts.tick` `∞G`; `Plot.Fmt.percent` `NaN%` and `∞%`.  Only `Frame.amount` (NaN: a dash), `Charts.fixedPoint` (`NaN`, `∞`) and `Plot.Fmt.value` (a dash, `∞`) say what it is.  `Forecast Money` writes NaN as `0` (a cast of NaN to an integer: **what it gives is the platform's**), `Scada.fmt` too.
2. **`Scada.fmt 1` overflows**: `Scada.fmt 1 1.0e9` is `214748364.7` (the value goes through `int`: anything above 2 147 483 647 / 10 is wrong, above 2 147 483 647 with `fmt 0`).  A defect of the SCADA gauge, found by the table; it is fixed by the merge (the union takes `Charts.fixedPoint`'s `floor` in floating point), and a test for it goes in with the SCADA move.
3. **The abbreviations disagree at the edge**: 999 999.5 is `1M` (`Figures.money`), `1 000 000` (`Plot.Fmt.value`: under 10⁶ it groups, and the rounded value is 10⁶) and `1000k` (`Charts.tick` with a step of 1000).  A million must be `1M` everywhere, or `1 000 000` everywhere; the merge decides it once.  `Figures.money` has no `G` (`1000M`), `Plot.Fmt.value` does.
4. `Forecast Percent` of a value that is already a percent is wrong by design (it takes a fraction: `12.5` is `1,250.0%`): its callers know; not a defect.
5. Rounding `12.5`: `13` in every formatter but `Scada.fmt 0` (`12`); as predicted.

The merge (section 3) therefore has a fourth item beyond the three differences: **one rule for a value that is not finite**, chosen by `Format` and not by whoever has a cast.
