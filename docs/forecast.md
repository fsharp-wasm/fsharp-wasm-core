# Forecast

`FSharp.Wasm.Forecast` is a driver model of a company over time: rows with names, formulas that read other rows by name, months that fold into quarters and years, scenarios, and checks.  It depends on `FSharp.Wasm.Formula` (the language and the engine that calculates only what a change reaches) and `FSharp.Wasm.Frame` (number formats); it runs under .NET and as WebAssembly GC and is tested both ways (`tests/FSharp.Wasm.Libs.Tests/ForecastTests.fs`).

```fsharp
let model = Templates.products "Shop" 2027 36           // 36 months from January 2027
let f = Forecast.create model 0                          // the base scenario
let revenue = f.Codes["revenue"]
Forecast.show f revenue (Layout.yearCol f.Layout 0)      // "1,254,300": the first year, as its row shows it
let g = Forecast.setDriver f f.Codes["price"] 7 27.0     // the price from month 7 on: what depends on it follows
```

## The model

A `Model` is a list of `Row`s in tree order (`Level` 0 is a section; a row hangs below the nearest row above it that is one level less), the months it covers, and its scenarios.  A row is one of four kinds:

| kind | what it is |
|---|---|
| `Driver` | numbers a person types: a value from the first month on, and the months from which it becomes another (`Price 25, from month 7: 26`) |
| `Calc` | a formula over other rows: `Units * Price`, `Cash[-1] + NetCashFlow` |
| `Total` | the sum of the rows one level below it |
| `Header` | a name that holds rows |

A formula is the language of `FSharp.Wasm.Formula` with the **rows by name** (not by cell) and an **offset in brackets** that moves in time: `Cash[-1]` is the month before (before the first month it is the *opening* column), `Revenue[1]` the next.  `Month`, `Days` and `Year` are the numbers of the column.  Before the first month or after the last there is nothing: such a reference is 0.  A name nobody knows is `#NAME?` where it stands, and a row that reads itself is `#CYCLE!`.

## The time axis

The columns are the opening column, the months, the quarters and the years that fold them (`Layout`).  How a row folds is its `Fold`: a **flow** adds up (revenue, units sold), a **balance** is what it is at the end (cash, headcount), a **rate** is its mean (a price), and a **result** is worked out again from the folded rows it reads, because the average of margins is no margin (a margin, a growth).  `Layout.visible` says which columns a table shows when years and quarters are collapsed; `Row.visible` which rows when sections are.

## Scenarios

A scenario changes drivers by code and nothing else; the first is the base.  `Forecast.useScenario` writes the drivers again and the engine calculates what depends on them; `setDriver` in a scenario other than the base writes that scenario's override, so the base stays.  **A forecast is one mutable book**: `useScenario`, `editRow` and `setDriver` change it and return it, so the value they were given must not be read again; what is kept to go back to is the `Model`.

## Checks and templates

`Forecast.problems` lists the cells that are errors and the rows whose name starts with `Check` that are not zero (the balance sheet balances: assets less liabilities and equity).  `Validate.model` says what is wrong with names and levels before a book is made.  `Templates.service` and `Templates.products` start a person with the drivers of a company that sells time or goods, the income statement, the balance sheet, the cash flow, key values and the check; the stock is valued at the cost of the month, and tax has no loss carried forward (both are said on the rows).

The first consumer is the forecast of `fsharp-wasm-accounting`.  A second one (the budget of a school, the stock plan of a warehouse) is what moves the template rows into data of the application.

## Changing the outline

`Outline` changes the rows of a model and gives a new one: `insert`, `remove`, `indent`, `move` (a row with what hangs below it), `rename` (the name in every formula, opening and scenario that
reads it), `readers` (what stands in the way of removing a row) and `freeCode`. Whether the result calculates is asked of a forecast of it.

`ModelJson.encode` and `decode` are what a forecast is kept as; a text that is not a sound model is refused with the reason.

## Actuals

`Model.Actuals` are numbers of months that are over, by row name and calendar month. An actual stands in its month in place of the driver or the formula; the months after it, the
quarters and the years read it (`Cash[-1]` in April is March's actual). Headers and totals have none of their own. `Actuals.ofCsv` reads `row,month,value` (`Rent,2027-03,3200`) and
says every line it cannot take, taking nothing then; `Actuals.merge` lets the later of two hold; `Actuals.against plan f` is each month with an actual beside what `plan` held there.
An actual for a balance that the rows around it do not bear out shows as a balance sheet that does not balance: the check is not switched off for it.
