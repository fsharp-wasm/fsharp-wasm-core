/// The tests of the calendar on day numbers, base64, the ZIP writer and the workbook of FSharp.Wasm.Data.
module FSharp.Wasm.Libs.SheetTests

open System.Text
open Wasmecto
open FSharp.Wasm.Data

let private days =
    testList "Dates" [
        testCase "civil dates and day numbers are each other's inverse" <| fun () ->
            Expect.equal (Dates.days (1970, 1, 1)) 0 "the epoch"
            Expect.equal (Dates.days (2026, 12, 24)) 20811 "a day of 2026"
            Expect.equal (Dates.civil 20811) (2026, 12, 24) "and back"
            Expect.isTrue ([ -800000; -1; 0; 59; 60; 11016; 20811; 47540 ] |> List.forall (fun d -> Dates.days (Dates.civil d) = d)) "round trip"
        testCase "weekdays, months and leap years" <| fun () ->
            Expect.equal (Dates.weekday (Dates.days (2026, 12, 24))) 3 "a Thursday"
            Expect.equal (Dates.weekday (Dates.days (1969, 12, 28))) 6 "a Sunday before the epoch"
            Expect.equal (Dates.iso (Dates.addMonths 1 (Dates.days (2028, 1, 31)))) "2028-02-29" "held inside February of a leap year"
            Expect.equal (Dates.iso (Dates.addMonths -13 (Dates.days (2027, 1, 15)))) "2025-12-15" "back over a year"
            Expect.equal (Dates.daysInMonth (Dates.days (2100, 2, 1))) 28 "2100 is no leap year"
        testCase "text" <| fun () ->
            Expect.equal (Dates.tryParse "2027-01-11") (Some(Dates.days (2027, 1, 11))) "ISO"
            Expect.equal (Dates.tryParse " 11.01.2027 ") (Some(Dates.days (2027, 1, 11))) "day first"
            Expect.equal (Dates.tryParse "2027-02-30") None "no 30 February"
            Expect.equal (Dates.tryParse "2027-1") None "not a date"
            Expect.equal (Dates.long (Dates.days (2027, 1, 11))) "11 Jan 2027" "as read"
            Expect.equal (Dates.spreadsheetSerial (Dates.days (2026, 12, 24))) 46380 "the serial of a spreadsheet"
    ]

/// Every member of an archive, unpacked.
let private parts (archive: byte[]) : (string * byte[]) list =
    match Zip.entries archive with
    | Error e -> failwith e
    | Ok entries ->
        entries
        |> List.map (fun entry ->
            match Zip.read 1_000_000 archive entry with
            | Ok content -> entry.Name, content
            | Error e -> failwith e)

let private workbook =
    testList "Xlsx" [
        testCase "base64" <| fun () ->
            let of' (s: string) = Base64.encode (Encoding.UTF8.GetBytes s)
            Expect.equal (of' "") "" "nothing"
            Expect.equal (of' "f") "Zg==" "one byte"
            Expect.equal (of' "fo") "Zm8=" "two"
            Expect.equal (of' "foobar") "Zm9vYmFy" "six"
        testCase "column names, sheet names and escaping" <| fun () ->
            Expect.equal (Xlsx.columnName 0, Xlsx.columnName 25, Xlsx.columnName 26, Xlsx.columnName 701, Xlsx.columnName 702) ("A", "Z", "AA", "ZZ", "AAA") "letters"
            Expect.equal (Xlsx.sheetName "a/b:c*d") "a b c d" "forbidden characters"
            Expect.equal (Xlsx.sheetName (String.replicate 40 "x")).Length 31 "length"
            Expect.equal (Xml.escape "<a & \"b\">") "&lt;a &amp; &quot;b&quot;&gt;" "escaped"
            Expect.equal (Xml.escape "x' onclick='y") "x&#39; onclick=&#39;y" "a single-quoted attribute cannot be left"
            Expect.equal (Xml.escape "a\u0001b\tc\u007f") "ab\tc\u007f" "the controls XML forbids are left out, tab kept"
            Expect.equal (FSharp.Wasm.Ui.Html.escape "x' <&>\"\u0002") (Xml.escape "x' <&>\"\u0002") "Html.escape is the same function"
        testCase "what is written as a ZIP is read back, CRC checked" <| fun () ->
            Expect.equal (Zip.crc32 (Encoding.UTF8.GetBytes "123456789")) 0xCBF43926u "the check value"
            let members = [ "a.txt", Encoding.UTF8.GetBytes "alpha"; "dir/ü.bin", [| 0uy; 255uy |]; "empty", [||] ]
            Expect.equal (parts (Zip.write members)) members "names and contents"
        testCase "a workbook has a well-formed part for each sheet, the same every time" <| fun () ->
            let sheet name =
                { Name = name
                  Columns = [ "Id", 8; "Amount", 12 ]
                  Rows = [ [ XlsxCell.Text "<a>"; XlsxCell.Amount 1.5 ]; [ XlsxCell.Blank; XlsxCell.Formula("B2*2", 3.0) ]; [ XlsxCell.Date 20811; XlsxCell.Flag true ] ] }
            let bytes = Xlsx.write [ sheet "One"; sheet "One" ]
            Expect.equal (Xlsx.write [ sheet "One"; sheet "One" ]) bytes "deterministic"
            let written = parts bytes |> List.map (fun (name, content) -> name, Encoding.UTF8.GetString content)
            Expect.equal (written |> List.filter (fun (_, xml) -> match Xml.parse xml with | Ok _ -> false | Error _ -> true) |> List.map fst) [] "every part parses"
            let part name = written |> List.find (fun (n, _) -> n = name) |> snd
            Expect.stringContains (part "xl/workbook.xml") "name=\"One 2\"" "a name that is taken gets a number"
            let second = part "xl/worksheets/sheet2.xml"
            Expect.stringContains second "<f>B2*2</f><v>3</v>" "a formula with its value"
            Expect.stringContains second "&lt;a&gt;" "text escaped"
            Expect.stringContains second "<v>46380</v>" "a date as its serial"
    ]

let suites : Test list = [ days; workbook ]
