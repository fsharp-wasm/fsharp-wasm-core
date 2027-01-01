/// The tests of FSharp.Wasm.Data.Format: the one way to write a number (docs/number-format.md, graphics#28): the rules that every writer of the platform had, the differences that are now a style, and the one rule for a value
/// that is not finite.  Written with Wasmecto, run under .NET and as WebAssembly GC.
module FSharp.Wasm.Libs.FormatTests

open Wasmecto
open FSharp.Wasm.Data

let private thin = "\u2009"

let rules =
    testList "Format" [
        testCase "a negative that rounds to zero has no minus, in every writer" <| fun () ->
            Expect.equal (Format.amount -0.0004) "0.00" "amount"
            Expect.equal (Format.editable -0.0004) "0" "editable"
            Expect.equal (Format.fixedPoint 0 -0.4) "0" "no decimals"
            Expect.equal (Format.fixedPoint 3 -0.0004) "0.000" "three decimals"
            Expect.equal (Format.millis -0.04) "0.0" "milliseconds"
        testCase "half is rounded up, away from nothing: 12.5 is 13, 13.5 is 14, -12.5 is -13" <| fun () ->
            Expect.equal (Format.fixedPoint 0 12.5) "13" "12.5"
            Expect.equal (Format.fixedPoint 0 13.5) "14" "13.5"
            Expect.equal (Format.fixedPoint 0 -12.5) "-13" "-12.5"
            Expect.equal (Format.amount 0.005) "0.01" "a cent"
        testCase "an amount is a ledger's: thousands, two decimals; the editable form has none of the separators" <| fun () ->
            Expect.equal (Format.amount 1234.5) "1,234.50" "thousands"
            Expect.equal (Format.amount -1234567.891) "-1,234,567.89" "negative"
            Expect.equal (Format.editable 784049.36) "784049.36" "editable"
            Expect.equal (Format.editable -0.5) "-0.5" "a decimal that is needed"
            Expect.equal (Format.editable 100.0) "100" "none that is not"
            Expect.equal (Format.count 1000000L) "1,000,000" "a count"
            Expect.equal (Format.count -1234L) "-1,234" "a negative count"
            Expect.equal (Format.millis 3.44) "3.4" "milliseconds"
        testCase "the separator of the thousands is the style's, and is the only difference between a ledger and a chart" <| fun () ->
            Expect.equal (Format.groupedWith Format.Chart 12400.0) ("12" + thin + "400") "a chart"
            Expect.equal (Format.groupedWith Format.Ledger 12400.0) "12,400" "a ledger"
            Expect.equal (Format.amountWith Format.Chart 1234.5) ("1" + thin + "234.50") "an amount in a chart"
            Expect.equal (Format.groupedWith Format.Chart -1234567.0) ("-1" + thin + "234" + thin + "567") "negative"
        testCase "a value that is not finite is one rule everywhere: a dash for NaN, an infinity sign for infinity, nothing in a field" <| fun () ->
            for w in [ Format.amount; Format.groupedWith Format.Ledger; Format.fixedPoint 2; Format.fixedPoint 0 ] do
                Expect.equal (w nan) "–" "NaN"
            Expect.equal (Format.amount infinity) "∞" "infinity"
            Expect.equal (Format.amount -infinity) "-∞" "minus infinity"
            Expect.equal (Format.fixedPoint 1 infinity) "∞" "fixed"
            Expect.equal (Format.editable nan) "" "a field"
            Expect.equal (Format.editable infinity) "" "a field"
            Expect.equal (Format.percent 1 nan) "–" "a percent has no sign after a dash"
            Expect.equal (Format.percent 1 infinity) "∞" "nor after infinity"
            Expect.equal (Format.short (fun _ -> 1) nan) "–" "abbreviated"
            Expect.equal (Format.tick 1.0 infinity) "∞" "a tick"
        testCase "a number too large to write its digits is not another number" <| fun () ->
            Expect.equal (Format.amount 1.0e20) "–" "larger than 9e15 cents"
            Expect.equal (Format.fixedPoint 0 1.0e15) "1000000000000000" "a quadrillion is exact"
        testCase "a value of 1e9 is written as it is (the SCADA gauge's Scada.fmt wrote 214748364.7)" <| fun () ->
            Expect.equal (Format.fixedPoint 1 1.0e9) "1000000000.0" "one decimal"
            Expect.equal (Format.fixedPoint 0 3.0e9) "3000000000" "above 2^31"
        testCase "a percent is written with its sign, of a value that is already a percent" <| fun () ->
            Expect.equal (Format.percent 1 12.5) "12.5%" "12.5"
            Expect.equal (Format.percent 1 -0.04) "0.0%" "no minus for zero"
        testCase "an abbreviation is chosen by what the number is after rounding: 999 999.5 is 1M, not 1000k" <| fun () ->
            let one = Format.short (fun _ -> 1)
            Expect.equal (one 950.0) "950" "plain"
            Expect.equal (one 12400.0) "12.4k" "thousands"
            Expect.equal (one 999999.5) "1M" "the edge of a million"
            Expect.equal (one 999950.0) "1M" "the edge, rounded up"
            Expect.equal (one 999949.0) "999.9k" "just below it"
            Expect.equal (one 1.0e9) "1G" "a billion"
            Expect.equal (one -1234567.891) "-1.2M" "negative"
            Expect.equal (one 999.96) "1k" "plain rounds up into thousands"
            Expect.equal (one 0.4) "0.4" "below one"
            Expect.equal (one 0.0) "0" "zero"
            Expect.equal (one 1.0e12) "1000G" "beyond the largest unit"
        testCase "a tick of a sequence is abbreviated with the digits that tell its multiples apart" <| fun () ->
            Expect.equal (Format.tick 500000.0 1500000.0) "1.5M" "1.5M"
            Expect.equal (Format.tick 500000.0 500000.0) "500k" "500k"
            Expect.equal (Format.tick 0.25 0.75) "0.75" "a fraction"
            Expect.equal (Format.tick 1.0 0.0) "0" "zero"
            Expect.equal (Format.decimalsFor 0.25) 2 "0.25 needs two"
            Expect.equal (Format.decimalsFor 5.0) 0 "5 needs none"
    ]

let suites = [ rules ]
