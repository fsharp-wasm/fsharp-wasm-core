/// The tests of FSharp.Wasm.Forecast: the time axis and its folds, formulas by row name, the two templates (every statement, every scenario, every column: the balance sheet balances),
/// editing a row and a driver, and the checks.  Wasmecto, run under .NET and as WebAssembly GC.
module FSharp.Wasm.Libs.ForecastTests

open Wasmecto
open FSharp.Wasm.Formula
open FSharp.Wasm.Forecast

let private products () : Model = Templates.products "Test products" 2027 36
let private service () : Model = Templates.service "Test service" 2027 36

let private rowOf (f: Forecast) (code: string) : int = f.Codes.[code.ToLowerInvariant()]
let private at (f: Forecast) (code: string) (col: int) : float = Forecast.number f (rowOf f code) col
let private col (f: Forecast) (key: string) : int = f.Layout.Cols |> Array.findIndex (fun c -> c.Key = key)

/// a tiny model whose numbers can be checked by hand
let private tiny : Model =
    { Name = "tiny"; StartYear = 2027; StartMonth = 1; Months = 6; Actuals = [||]
      Scenarios = [| { Name = "Base"; Overrides = [||] }; { Name = "Dear"; Overrides = [| ("Price", { Value = 12.0; Changes = [||] }) |] } |]
      Rows =
        [| Row.driver "Units" "Units" 0 Flow Count 100.0 |> Row.changes [| (4, 200.0) |]
           Row.driver "Price" "Price" 0 Rate Money 10.0
           Row.calc "Revenue" "Revenue" 0 Flow Money "Units * Price"
           Row.calc "Growth" "Growth" 0 Result Percent "IFERROR(Revenue / Revenue[-1] - 1, 0)"
           Row.calc "Cash" "Cash" 0 Balance Money "Cash[-1] + Revenue" |> Row.opening "50" |] }

let axis =
    testList "Forecast.Layout" [
        testCase "36 months from January are 12 quarters and 3 years, with the names a person expects" <| fun () ->
            let l = Layout.make (products ())
            Expect.equal (l.Months, l.Quarters, l.Years) (36, 12, 3) "the counts"
            Expect.equal l.Cols.Length (1 + 36 + 12 + 3) "opening, months, quarters, years"
            Expect.equal l.Cols.[1].Label "Jan 2027" "the first month"
            Expect.equal l.Cols.[Layout.quarterCol l 0].Label "Q1 2027" "the first quarter"
            Expect.equal l.Cols.[Layout.quarterCol l 5].Label "Q2 2028" "the sixth quarter"
            Expect.equal l.Cols.[Layout.yearCol l 2].Label "2029" "the third year"
        testCase "a model that starts in another month names its quarters and years by the months they hold" <| fun () ->
            let m = { products () with StartMonth = 4; Months = 14 }
            let l = Layout.make m
            Expect.equal l.Cols.[Layout.quarterCol l 0].Label "Q2 2027" "April to June is the second quarter of the calendar"
            Expect.equal l.Cols.[Layout.yearCol l 0].Label "Apr 2027–Mar 2028" "a year that starts in April is named by its months"
            Expect.equal l.Cols.[Layout.yearCol l 1].Label "Apr 2028–May 2028" "and a short last year by what it holds"
            Expect.equal l.Years 2 "two years"
        testCase "the columns a table shows: what is folded comes before the fold, and a collapsed year is one column" <| fun () ->
            let l = Layout.make { products () with Months = 24 }
            Expect.equal (Layout.visible l (fun _ -> false)).Length (1 + 2) "opening and two years"
            let open1 k = (k = "Y0")
            let shown = Layout.visible l open1
            Expect.equal shown.Length (1 + 4 + 1 + 1) "opening, four quarters, the year, and the other year closed"
            Expect.equal l.Cols.[shown.[1]].Label "Q1 2027" "the quarters come first"
            Expect.equal l.Cols.[shown.[5]].Label "2027" "then the year that holds them"
            let all = Layout.visible l (fun _ -> true)
            Expect.equal all.Length (1 + 24 + 8 + 2) "everything open: every month, quarter and year"
        testCase "days of the months follow the calendar, leap years too" <| fun () ->
            Expect.equal (Calendar.daysIn 2028 2) 29 "2028 is a leap year"
            Expect.equal (Calendar.daysIn 2027 2) 28 "2027 is not"
            Expect.equal (Calendar.daysIn 2027 4) 30 "April"
            Expect.equal (Calendar.at 2027 11 4) (2028, 2) "the fourth month from November is February"
    ]

let formulas =
    testList "Forecast.Compile" [
        testCase "rows are replaced by the cells that hold them, and an offset moves in time" <| fun () ->
            let f = Forecast.create tiny 0
            let l = f.Layout
            let m3 = Layout.monthCol 3
            let c k = Compile.formula tiny l f.Codes m3 k
            Expect.equal (c "Units * Price") "D1 * D2" "Units is row 0, Price row 1: A is the opening column, March is D"
            Expect.equal (c "Cash[-1] + Revenue") "C5 + D3" "the month before is C"
            Expect.equal (c "units*PRICE") "D1*D2" "names are not case sensitive"
            Expect.equal (c "Revenue[-1] + Revenue[1]") "C3 + E3" "forward references too"
        testCase "before the first month there is the opening column, and beyond what the model covers there is nothing" <| fun () ->
            let f = Forecast.create tiny 0
            let first = Compile.formula tiny f.Layout f.Codes (Layout.monthCol 1) "Cash[-1]"
            Expect.equal first "A5" "the opening balance"
            Expect.equal (Compile.formula tiny f.Layout f.Codes (Layout.monthCol 1) "Revenue[-2]") "0" "two months before the start: nothing"
            Expect.equal (Compile.formula tiny f.Layout f.Codes (Layout.monthCol 6) "Revenue[1]") "0" "after the last month: nothing"
        testCase "Month, Days and Year are the numbers of the column; a name nobody knows is left as it is" <| fun () ->
            let f = Forecast.create tiny 0
            let feb = Layout.monthCol 2
            Expect.equal (Compile.formula tiny f.Layout f.Codes feb "Days + Month + Year") "28 + 2 + 2027" "February 2027"
            Expect.equal (Compile.formula tiny f.Layout f.Codes feb "Nobody * 2") "Nobody * 2" "a name that is no row"
            Expect.equal (Forecast.show f (rowOf f "Revenue") feb) "1,000" "and the cell that has it works"
        testCase "functions keep their names, numbers and text pass through" <| fun () ->
            let f = Forecast.create tiny 0
            let m1 = Layout.monthCol 1
            Expect.equal (Compile.formula tiny f.Layout f.Codes m1 "IF(Units > 1e2, MAX(Price, 5), 0.5)") "IF(B1 > 1e2, MAX(B2, 5), 0.5)" "calls, 1e2 and 0.5 stay"
    ]

let private codes (m: Model) = m.Rows |> Array.map (fun r -> r.Code)

let kept =
    testList "Forecast.ModelJson" [
        testCase "a model comes back as it was: both templates, and changes by month" <| fun () ->
            let changed = (Forecast.setDriver (Forecast.create (products ()) 1) 2 5 0.04).Model
            for m in [ products (); service (); tiny; changed ] do
                match ModelJson.decode (ModelJson.encode m) with
                | Ok back -> Expect.equal back m m.Name
                | Error why -> failwith why
        testCase "what is no forecast, or a broken one, is refused with the reason" <| fun () ->
            let refused (text: string) = match ModelJson.decode text with Ok _ -> false | Error why -> why <> ""
            Expect.isTrue (refused "") "nothing"
            Expect.isTrue (refused "{\"name\":\"x\"}") "another document"
            Expect.isTrue (refused ((ModelJson.encode tiny).Replace("\"calc\"", "\"magic\""))) "a kind nobody knows"
            Expect.isTrue (refused ((ModelJson.encode tiny).Replace("\"Price\"", "\"Units\""))) "a name twice"
    ]

let actuals =
    testList "Forecast.Actuals" [
        testCase "an actual stands in its month, and what follows reads it" <| fun () ->
            let plan = Forecast.create (service ()) 0
            let cash = plan.Codes.["cash"]
            let march = Layout.monthCol 3
            let m = { plan.Model with Actuals = [| { Code = "Cash"; Year = 2027; Month = 3; Value = 123456.0 } |] }
            let f = Forecast.create m 0
            Expect.equal (Forecast.number f cash march) 123456.0 "March is as it was"
            Expect.equal (Forecast.number f cash (Layout.monthCol 2)) (Forecast.number plan cash (Layout.monthCol 2)) "February is the plan"
            let moved = Forecast.number plan cash march
            Expect.isTrue (abs (Forecast.number f cash (Layout.monthCol 4) - (Forecast.number plan cash (Layout.monthCol 4) + 123456.0 - moved)) < 0.01) "April goes on from March"
            Expect.equal (Forecast.actual f cash march) (Some 123456.0) "marked"
            Expect.isTrue (Forecast.actual f cash (Layout.quarterCol f.Layout 0)).IsNone "a quarter is no actual"
            let v = (Actuals.against plan f).[0]
            Expect.equal (v.Month, v.Actual) ("Mar 2027", 123456.0) "against the plan"
        testCase "a CSV file is read by row and month; what is wrong is said, and then nothing is taken" <| fun () ->
            let m = service ()
            match Actuals.ofCsv m "row,month,value\nrent,2027-02,\"1,250\"\nTaxRate,2027-02,30%\n" with
            | Ok a ->
                Expect.equal a [| { Code = "Rent"; Year = 2027; Month = 2; Value = 1250.0 }; { Code = "TaxRate"; Year = 2027; Month = 2; Value = 0.3 } |] "read"
                Expect.equal (Actuals.merge a [| { a.[0] with Value = 1.0 } |]).[0].Value 1.0 "the later one holds"
            | Error why -> failwith why.[0]
            match Actuals.ofCsv m "Nobody,2027-01,1\nRent,March,1\nRent,2031-01,1\nRent,2027-01,abc" with
            | Error why -> Expect.equal why.Length 4 "a line each"
            | Ok _ -> failwith "taken"
        testCase "actuals follow a renamed row, leave with a removed one, and are kept" <| fun () ->
            let m = { service () with Actuals = [| { Code = "Rent"; Year = 2027; Month = 1; Value = 5.0 } |] }
            let at = m.Rows |> Array.findIndex (fun r -> r.Code = "Rent")
            Expect.equal (ModelJson.decode (ModelJson.encode m)) (Ok m) "kept"
            Expect.equal (Outline.rename at "Office" m).Actuals.[0].Code "Office" "renamed"
            Expect.equal (Outline.remove at m).Actuals.Length 0 "removed"
    ]

let outline =
    testList "Forecast.Outline" [
        testCase "names are mapped where they are names: not in a function, a text or a number" <| fun () ->
            let up (name: string) = name.ToUpperInvariant()
            Expect.equal (Outline.mapNames up "max(units, 1e3) * Price[-1] & \"units\"") "max(UNITS, 1e3) * PRICE[-1] & \"units\"" "only the rows"
        testCase "a renamed row is renamed where it is read, and in the scenarios" <| fun () ->
            let m = Outline.rename 1 "UnitPrice" tiny
            Expect.equal m.Rows.[2].Formula "Units * UnitPrice" "the formula"
            Expect.equal (fst m.Scenarios.[1].Overrides.[0]) "UnitPrice" "the override"
            Expect.equal (at (Forecast.create m 1) "Revenue" (Layout.monthCol 1)) 1200.0 "and it calculates as before"
        testCase "what reads a row stands in the way of removing it; a free name gets a number" <| fun () ->
            Expect.equal (Outline.readers tiny 0 |> Array.map (fun r -> r.Code)) [| "Revenue" |] "revenue reads the units"
            Expect.equal (Outline.readers tiny 3).Length 0 "nothing reads the growth"
            Expect.equal (codes (Outline.remove 3 tiny)) [| "Units"; "Price"; "Revenue"; "Cash" |] "gone"
            Expect.equal (Outline.freeCode tiny "Units") "Units2" "a number"
        testCase "a block moves, is indented and put back as a whole" <| fun () ->
            let m = tiny |> Outline.indent 1 1
            Expect.equal m.Rows.[1].Level 1 "price under units"
            Expect.equal (Outline.indent 1 0 tiny).Rows.[0].Level 0 "the first row has nothing to go under"
            Expect.equal (codes (Outline.move false 0 m)) [| "Revenue"; "Units"; "Price"; "Growth"; "Cash" |] "units and what hangs below it go down together"
            Expect.equal (codes (m |> Outline.move false 0 |> Outline.move true 1)) (codes tiny) "and back"
            Expect.equal (codes (Outline.move true 0 tiny)) (codes tiny) "nothing above the first"
    ]

let engine =
    testList "Forecast engine" [
        testCase "a driver changes from a month on, a calc follows, a balance carries over" <| fun () ->
            let f = Forecast.create tiny 0
            Expect.equal (at f "Revenue" (Layout.monthCol 3)) 1000.0 "100 units at 10"
            Expect.equal (at f "Revenue" (Layout.monthCol 4)) 2000.0 "from month 4 the units are 200"
            Expect.equal (at f "Cash" (Layout.monthCol 2)) 2050.0 "50 + 1000 + 1000"
            Expect.equal (at f "Cash" (Layout.monthCol 6)) 9050.0 "50 + 3*1000 + 3*2000"
        testCase "a quarter and a year fold by what the row is: a flow adds up, a balance is its last month, a rate is its mean, a result is worked out again" <| fun () ->
            let f = Forecast.create tiny 0
            let q1 = Layout.quarterCol f.Layout 0
            let q2 = Layout.quarterCol f.Layout 1
            Expect.equal (at f "Revenue" q1) 3000.0 "a flow: 3 x 1000"
            Expect.equal (at f "Revenue" q2) 6000.0 "3 x 2000"
            Expect.equal (at f "Cash" q1) 3050.0 "a balance: the end of March"
            Expect.equal (at f "Price" q1) 10.0 "a rate: its mean"
            Expect.equal (at f "Growth" q2) 1.0 "a result: 6000 over 3000 less 1, not the average of the months"
            Expect.equal (Forecast.show f (rowOf f "Growth") q2) "100.0%" "shown as a percent"
        testCase "the opening column holds what a row was before the first month: its value for a driver, its text for a calc" <| fun () ->
            let f = Forecast.create tiny 0
            Expect.equal (at f "Price" 0) 10.0 "a driver: the value it starts with"
            Expect.equal (at f "Cash" 0) 50.0 "a calc: what was typed"
        testCase "a scenario changes the drivers it names and only those; going back is exact" <| fun () ->
            let f = Forecast.create tiny 0
            let before = [| for m in 1 .. 6 -> at f "Revenue" (Layout.monthCol m) |]
            let dear = Forecast.useScenario f 1
            Expect.equal (at dear "Revenue" (Layout.monthCol 1)) 1200.0 "100 at 12"
            Expect.equal (at dear "Units" (Layout.monthCol 4)) 200.0 "units are not touched"
            let back = Forecast.useScenario dear 0
            Expect.equal [| for m in 1 .. 6 -> at back "Revenue" (Layout.monthCol m) |] before "the base again"
        testCase "setting a driver from a month on writes the change and what depends on it follows" <| fun () ->
            let f = Forecast.create tiny 0
            let g = Forecast.setDriver f (rowOf f "Price") 3 11.0
            Expect.equal (at g "Revenue" (Layout.monthCol 2)) 1000.0 "before the change"
            Expect.equal (at g "Revenue" (Layout.monthCol 3)) 1100.0 "from month 3"
            Expect.equal (at g "Revenue" (Layout.monthCol 6)) 2200.0 "and it stays"
            Expect.equal (Forecast.setDriver g (rowOf g "Price") 3 10.0 |> fun h -> at h "Revenue" (Layout.monthCol 3)) 1000.0 "put back"
        testCase "a driver set in a scenario is the scenario's own: the base keeps its numbers, and the scenario shows the change" <| fun () ->
            // Price is overridden by the scenario, Units is not
            let g = Forecast.setDriver (Forecast.create tiny 1) 1 3 20.0
            let g = Forecast.setDriver g (rowOf g "Units") 3 50.0
            Expect.equal (at g "Revenue" (Layout.monthCol 2)) 1200.0 "before the change: the scenario's price"
            Expect.equal (at g "Revenue" (Layout.monthCol 3)) 1000.0 "50 at 20"
            let back = Forecast.useScenario g 0
            Expect.equal (at back "Revenue" (Layout.monthCol 3)) 1000.0 "the base: 100 at 10"
            Expect.equal (at back "Units" (Layout.monthCol 3)) 100.0 "the base units"
        testCase "editing a row by hand comes out the same as building the model again" <| fun () ->
            let f = Forecast.create tiny 0
            let r = rowOf f "Revenue"
            let edited = Forecast.editRow f r { f.Model.Rows.[r] with Formula = "Units * Price * 1.1" }
            let fresh = Forecast.create edited.Model 0
            for m in 1 .. 6 do
                Expect.approxEqual (at edited "Cash" (Layout.monthCol m)) (at fresh "Cash" (Layout.monthCol m)) 1e-9 "the cash of every month"
            Expect.approxEqual (at edited "Revenue" (Layout.monthCol 1)) 1100.0 1e-9 "the edit is in"
        testCase "a row that reads itself is a #CYCLE!, and the problem names where" <| fun () ->
            let f = Forecast.create tiny 0
            let r = rowOf f "Revenue"
            let bad = Forecast.editRow f r { f.Model.Rows.[r] with Formula = "Revenue + 1" }
            Expect.equal (Forecast.show bad r (Layout.monthCol 2)) "#CYCLE!" "shown"
            Expect.isTrue ((Forecast.problems bad).Length > 0) "reported"
        testCase "a total is the sum of the rows one level below it, whatever is deeper" <| fun () ->
            let rows =
                [| Row.total "Costs" "Costs" 0 Money
                   Row.driver "Rent" "Rent" 1 Flow Money 100.0
                   Row.total "People" "People" 1 Money
                   Row.driver "Pay" "Pay" 2 Flow Money 30.0
                   Row.driver "Bonus" "Bonus" 2 Flow Money 5.0 |]
            let f = Forecast.create { tiny with Rows = rows } 0
            Expect.equal (at f "People" (Layout.monthCol 1)) 35.0 "people"
            Expect.equal (at f "Costs" (Layout.monthCol 1)) 135.0 "rent and people, and not pay and bonus twice"
            Expect.equal (at f "Costs" (Layout.yearCol f.Layout 0)) 810.0 "a year of six months"
        testCase "rows hide below a collapsed row, and come back at the next row of its level or above" <| fun () ->
            let rows = (products ()).Rows
            let all = Row.visible rows (fun _ -> false)
            Expect.equal all.Length rows.Length "nothing collapsed"
            let shown = Row.visible rows (fun c -> c = "Drivers")
            let hidden = rows.Length - shown.Length
            Expect.isTrue (hidden > 10) "the drivers are hidden"
            Expect.equal rows.[shown.[1]].Code "IncomeStatement" "the next section follows the collapsed one"
    ]

let private everyScenarioBalances (m: Model) : unit =
    for s in 0 .. m.Scenarios.Length - 1 do
        let f = Forecast.create m s
        let problems = Forecast.problems f
        Expect.equal (problems |> Array.map (fun p -> p.Text)) [||] ("scenario " + m.Scenarios.[s].Name + ": no errors, every check zero")

let templates =
    testList "Forecast.Templates" [
        testCase "both templates are valid models" <| fun () ->
            Expect.equal (Validate.model (products ())) [||] "products"
            Expect.equal (Validate.model (service ())) [||] "service"
        testCase "products and stock: no error anywhere, the balance sheet balances in every month, quarter and year, in every scenario" <| fun () ->
            everyScenarioBalances (products ())
        testCase "a service company: the same" <| fun () ->
            everyScenarioBalances (service ())
        testCase "the statements agree: the cash flow is the change of cash, and net income is revenue less what it cost" <| fun () ->
            let f = Forecast.create (products ()) 0
            for m in 1 .. 36 do
                let c = Layout.monthCol m
                let before = if m = 1 then at f "Cash" 0 else at f "Cash" (Layout.monthCol (m - 1))
                Expect.approxEqual (at f "Cash" c - before) (at f "NetCashFlow" c) 1e-6 ("month " + string m)
            let y1 = Layout.yearCol f.Layout 0
            Expect.approxEqual (at f "Revenue" y1) (Seq.sum [ for m in 1 .. 12 -> at f "Revenue" (Layout.monthCol m) ]) 1e-6 "the year adds the months"
            Expect.approxEqual (at f "NetIncome" y1) (at f "Revenue" y1 - at f "CostOfSales" y1 - at f "Opex" y1 - at f "Depreciation" y1 - at f "Interest" y1 - at f "Tax" y1) 1e-6 "net income of the year"
        testCase "stock follows the sales: units bought are what is sold plus the change of stock" <| fun () ->
            let f = Forecast.create (products ()) 0
            for m in 1 .. 36 do
                let c = Layout.monthCol m
                let prev = if m = 1 then 0 else Layout.monthCol (m - 1)
                Expect.approxEqual (at f "PurchaseUnits" c) (at f "UnitsSold" c + at f "StockUnits" c - at f "StockUnits" prev) 1e-6 ("month " + string m)
        testCase "scenarios move the numbers the way they say: strong demand earns more, slow customers hold cash back" <| fun () ->
            let f = Forecast.create (products ()) 0
            let y3 = Layout.yearCol f.Layout 2
            let baseRevenue, baseCash, baseOwed = at f "Revenue" y3, at f "Cash" y3, at f "Receivables" y3
            let strong = Forecast.useScenario f 1
            let strongRevenue = at strong "Revenue" y3
            let slow = Forecast.useScenario strong 2
            Expect.isTrue (strongRevenue > baseRevenue) "revenue up"
            Expect.isTrue (at slow "Cash" y3 < baseCash) "less cash"
            Expect.isTrue (at slow "Receivables" y3 > baseOwed) "owed by customers grows"
    ]

let checks =
    testList "Forecast.Validate" [
        testCase "names: letters first, no cells, no functions, no repeats" <| fun () ->
            Expect.equal (Validate.code "Units") "" "fine"
            Expect.equal (Validate.code "net_income2") "" "digits and underscores"
            Expect.isTrue ((Validate.code "A1").Length > 0) "a cell"
            Expect.isTrue ((Validate.code "2fast").Length > 0) "starts with a digit"
            Expect.isTrue ((Validate.code "sum").Length > 0) "a function"
            Expect.isTrue ((Validate.code "Days").Length > 0) "the number of the column"
            Expect.isTrue ((Validate.code "a b").Length > 0) "a space"
            Expect.isTrue ((Validate.code "").Length > 0) "empty"
            let twice = { tiny with Rows = Array.append tiny.Rows [| Row.calc "revenue" "Again" 0 Flow Money "1" |] }
            Expect.isTrue ((Validate.model twice).Length > 0) "a name used twice, in any case"
        testCase "a tree cannot jump a level" <| fun () ->
            let jump = { tiny with Rows = [| Row.header "A" "A" 0; Row.driver "B" "B" 2 Flow Money 1.0 |] }
            Expect.isTrue ((Validate.model jump).Length > 0) "level 2 under level 0"
        testCase "an off balance sheet is found by its check row" <| fun () ->
            let f = Forecast.create (products ()) 0
            let r = rowOf f "Cash"
            let broken = Forecast.editRow f r { f.Model.Rows.[r] with Formula = "Cash[-1] + NetCashFlow + 100" }
            let found = Forecast.problems broken
            Expect.isTrue (found.Length > 0) "the books do not balance any more"
            Expect.isTrue (found |> Array.exists (fun p -> p.Text.StartsWith "Check: assets") ) "and the check row says so"
    ]

let suites = [ actuals; kept; outline; axis; formulas; engine; templates; checks ]
