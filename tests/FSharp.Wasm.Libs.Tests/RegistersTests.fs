/// The tests of FSharp.Wasm.Registers.  Under .NET and as WebAssembly GC.
module FSharp.Wasm.Libs.RegistersTests

open Wasmecto
open FSharp.Wasm.Data
open FSharp.Wasm.Graph
open FSharp.Wasm.Icons
open FSharp.Wasm.Registers
open FSharp.Wasm.Registers.Columns

type private Sheet =
    | Classes
    | Pupils
    | Fees

let private register = Register.make ()

let private schema : Schema<Sheet, unit> =
    Schema.make Currency.zmw
        [ register Classes "classes" "Classes" "School" Lucide.bookOpen "CLS" 2 [ "name" ] [ need (line "name" "Class") ]
          |> Register.counting "enrolled" "Enrolled" Pupils "class" [ Is("status", [ "Enrolled" ]) ]
          register Pupils "pupils" "Pupils" "School" Lucide.graduationCap "STU" 4 [ "first"; "last" ]
            [ line "first" "First name"; line "last" "Last name"; link "class" "Class" Classes; choice "status" "Status" [ "Enrolled"; "Left" ]; date "born" "Born" |> more ]
          |> Register.yearly
          |> Register.separatedBy " "
          |> Register.summing "paid" "Paid" Fees "pupil" "amount" []
          register Fees "fees" "Fees" "Money" Lucide.wallet "" 0 [ "pupil"; "date" ]
            [ link "pupil" "Pupil" Pupils; date "date" "Date"; amount "amount" "Amount"; choice "way" "Way" [ "Cash"; "Bank" ] ] ]

let private record (id: int) (sheet: Sheet) (values: (string * Atom) list) : Rec<Sheet> = { Id = id; Sheet = sheet; Values = Map.ofList values }
let private day (y: int) (m: int) (d: int) = Num(float (Dates.days (y, m, d)))

let private index =
    Index.ofRecords schema
        [ record 1 Classes [ "code", Atom.Text "CLS-01"; "name", Atom.Text "Grade 1" ]
          record 2 Classes [ "code", Atom.Text "CLS-02"; "name", Atom.Text "Grade 2" ]
          record 3 Pupils [ "code", Atom.Text "STU-2027-0007"; "first", Atom.Text "Ada"; "last", Atom.Text "Mwale"; "class", Ref 1; "status", Atom.Text "Enrolled" ]
          record 4 Pupils [ "code", Atom.Text "STU-2027-0002"; "first", Atom.Text "Ben"; "class", Ref 1; "status", Atom.Text "Left" ]
          record 5 Fees [ "pupil", Ref 3; "date", day 2027 1 11; "amount", Num 125000.0; "way", Atom.Text "Cash" ]
          record 6 Fees [ "pupil", Ref 3; "date", day 2027 3 2; "amount", Num 5.0; "way", Atom.Text "Bank" ]
          record 7 Fees [ "pupil", Ref 4; "date", day 2026 3 2; "amount", Num 900.0; "way", Atom.Text "Cash" ] ]

let private at (id: int) = (Index.tryFind id index).Value
let private field (sheet: Sheet) (key: string) = (Schema.field sheet key schema).Value

let suites =
    [ testList "Registers" [
        testCase "a register has its code column first, a single list, and its columns in order" <| fun () ->
            let d = Schema.def Pupils schema
            Expect.equal [ for f in d.Fields -> f.Key, f.InTable ] [ "code", true; "first", true; "last", true; "class", true; "status", true; "born", false ] "columns"
            Expect.equal ((Schema.def Fees schema).Fields.Head.Key, (Schema.ofKey "fees" schema).Value.Sheet, (Schema.lists schema).Length) ("pupil", Fees, 3) "no code, by key, lists"
        testCase "a field can begin a section of the form, and is otherwise as it was" <| fun () ->
            let plain = line "phone" "Phone"
            let first = head "Reach" plain
            Expect.equal (plain.Heading, first.Heading, { first with Heading = "" } = plain) ("", "Reach", true) "the heading alone"
        testCase "a record is named by its fields, a link by the name of what it names, and numbered after the highest code" <| fun () ->
            Expect.equal (Index.name index (at 3), Index.name index (at 4), Index.name index (at 5)) ("Ada Mwale", "Ben", "Ada Mwale · 2027-01-11") "names"
            Expect.equal (Index.nextCode index Pupils 2027, Index.nextCode index Pupils 2028, Index.nextCode index Classes 2027) ("STU-2027-0008", "STU-2028-0001", "CLS-03") "codes"
            Expect.equal [ for r, f in Index.linking 3 index -> r.Id, f.Key ] [ 5, "pupil"; 6, "pupil" ] "who names Ada"
        testCase "a value is written as it is read, and what is none is refused with why" <| fun () ->
            let read sheet key text = Value.parse Currency.zmw (field sheet key) text
            Expect.equal (read Fees "amount" "1,250.50", read Fees "date" "2027-01-11", read Fees "way" "Bank") (Ok(Num 125050.0), Ok(day 2027 1 11), Ok(Atom.Text "Bank")) "values"
            Expect.equal (read Classes "name" " ", read Pupils "born" "", read Fees "way" "Cheque") (Error "Class is needed", Ok Nil, Error "Not one of the choices") "refused"
            Expect.equal (Value.edit index (field Fees "amount") (at 5), Value.edit index (field Fees "amount") (at 6), Value.edit index (field Fees "pupil") (at 5)) ("1250.00", "0.05", "Ada Mwale") "shown"
        testCase "a derived column counts or adds up the records that name one" <| fun () ->
            let classes, pupils = Schema.def Classes schema, Schema.def Pupils schema
            let enrolled = Calc.rollup index classes.Rollups.Head
            let paid = Calc.rollup index pupils.Rollups.Head
            Expect.equal (Map.tryFind 1 enrolled, Map.tryFind 2 enrolled) (Some 1.0, None) "who left is not counted"
            Expect.equal (Map.tryFind 3 paid, Map.tryFind 4 paid) (Some 125005.0, Some 900.0) "paid"
            Expect.equal (Calc.isAmount schema classes.Rollups.Head, Calc.isAmount schema pupils.Rollups.Head) (false, true) "money or a count"
        testCase "a pivot goes by choices, links, values and months, and keeps what has nothing" <| fun () ->
            let fees rows columns conditions = Calc.pivot index { Source = Fees; Rows = rows; Columns = columns; Sum = Some "amount"; When = conditions }
            let monthly = fees (By "way") (Monthly("date", 2027)) []
            Expect.equal (monthly.Rows, monthly.Columns.Length) ([ "Cash"; "Bank" ], 12) "sides"
            Expect.equal (monthly.Cells.[0].[0], monthly.Cells.[1].[2], Cross.rowTotals monthly) (125000.0, 5.0, [ 125000.0; 5.0 ]) "of 2027 only"
            let byPupil = fees (By "pupil") (By "way") [ IsNot("way", [ "Bank" ]) ]
            Expect.equal (byPupil.Rows, Cross.columnTotals byPupil) ([ "Ada Mwale"; "Ben" ], [ 125900.0; 0.0 ]) "by link"
            let counted = Calc.pivot index { Source = Pupils; Rows = By "status"; Columns = By "first"; Sum = None; When = [] }
            Expect.equal (counted.Columns, counted.Cells.[0], counted.Cells.[1]) ([ "Ada"; "Ben" ], [| 1.0; 0.0 |], [| 0.0; 1.0 |]) "by value"
            Expect.equal (fees (By "way") Whole []).Cells [| [| 125900.0 |]; [| 5.0 |] |] "one line across"
        testCase "a condition reads a number as it is written" <| fun () ->
            Expect.isTrue (Rec.holds [ Is("year", [ "2027" ]) ] (record 9 Fees [ "year", Num 2027.0 ])) "2027.0 is 2027"
      ] ]
