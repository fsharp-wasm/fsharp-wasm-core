/// The tests of FSharp.Wasm.Payroll.  Under .NET and as WebAssembly GC.
module FSharp.Wasm.Libs.PayrollTests

open Wasmecto
open FSharp.Wasm.Payroll

let private month (m: int) = (Payroll.rulesFor m Zambia.rules).Value
let private pay (basic: int64) = { Basic = basic; Allowances = []; Deductions = [] }
let private employee (key: string) (s: Slip) = (s.Lines |> List.find (fun l -> l.Key = key)).Employee
let private employer (key: string) (s: Slip) = (s.Lines |> List.find (fun l -> l.Key = key)).Employer

let suites =
    [ testList "Payroll" [
        testCase "each part of the pay is taxed at the rate of its band" <| fun () ->
            let tax (m: int) (gross: int64) = employee "paye" (Payroll.slip (month m) (pay gross))
            Expect.equal (tax 202612 510000L, tax 202612 510001L, tax 202612 510003L) (0L, 0L, 1L) "the threshold, and one rounding of what is above it"
            // 2,000 at 20 % + 2,100 at 30 % + 800 at 37 %
            Expect.equal (tax 202612 1000000L) 132600L "K10,000"
            Expect.equal (tax 202612 4000000L) 1242600L "K40,000 in 2026"
            Expect.equal (tax 202701 4000000L) 1250100L "the proposed band takes 2.5 points more of what is above K37,000"
        testCase "a ceiling holds, a basic contribution leaves the allowances out, the employer pays on top" <| fun () ->
            let s = Payroll.slip (month 202612) { Basic = 4000000L; Allowances = [ { Title = "Housing"; Minor = 1000000L } ]; Deductions = [ { Title = "Advance"; Minor = 50000L } ] }
            Expect.equal (s.Gross, employee "napsa" s, employer "napsa" s) (5000000L, 186180L, 186180L) "NAPSA stops at its ceiling"
            Expect.equal (employee "nhima" s, employer "sdl" s, employee "sdl" s) (40000L, 25000L, 0L) "NHIMA on basic, the levy on gross and the employer's alone"
            Expect.equal s.Net (s.Gross - employee "paye" s - 186180L - 40000L - 50000L) "net"
            Expect.equal s.Cost (s.Gross + 186180L + 40000L + 25000L) "cost"
        testCase "the rules are those of the month" <| fun () ->
            Expect.equal ((month 202612).Proposed, (month 202701).Proposed, (month 203001).From) (false, true, 202701) "latest that started"
            Expect.isNone (Payroll.rulesFor 202512 Zambia.rules) "none before the first"
        testCase "part of a month, and nothing below nothing" <| fun () ->
            Expect.equal (Payroll.prorate 31 31 100000L, Payroll.prorate 15 30 100001L, Payroll.prorate 0 30 5L, Payroll.prorate -3 30 5L) (100000L, 50000L, 0L, 0L) "prorate"
            Expect.equal ((Payroll.slip (month 202612) { pay 0L with Deductions = [ { Title = "Loan"; Minor = 100L } ] }).Net) -100L "a deduction without pay is owed"
        testCase "what is remitted is the sum per contribution" <| fun () ->
            let slips = [ 1000000L; 2000000L ] |> List.map (fun g -> Payroll.slip (month 202612) (pay g))
            let owed = Payroll.remittances slips
            Expect.equal (owed |> List.map (fun l -> l.Key)) [ "paye"; "napsa"; "nhima"; "sdl" ] "order"
            Expect.equal ((owed |> List.find (fun l -> l.Key = "napsa")).Employee) 150000L "sum"
            Expect.isEmpty (Payroll.remittances []) "nobody"
      ] ]
