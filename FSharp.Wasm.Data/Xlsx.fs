namespace FSharp.Wasm.Data

open System.Text

/// A spreadsheet workbook (Office Open XML, `.xlsx`) written out: what Excel, LibreOffice and Google Sheets open.  Sheets of typed cells (text, numbers, amounts, dates, booleans, formulas
/// with the value they come out as), a bold header row that stays in place, a filter on it and column widths.  The container is `Zip.write`: no dependency, the same bytes in every host.
[<RequireQualifiedAccess>]
type XlsxCell =
    | Blank
    | Text of string
    | Number of float
    /// an amount with two decimals and thousands separators
    | Amount of float
    /// a day number (`Dates`)
    | Date of int
    | Flag of bool
    /// a formula without its `=`, and the number it comes out as (what a viewer that does not calculate shows)
    | Formula of expr: string * cached: float

type XlsxSheet =
    { Name: string
      /// the header of each column and its width in characters
      Columns: (string * int) list
      Rows: XlsxCell list list }

module Xlsx =

    /// `A`, `B`, … `Z`, `AA`: the name of a column, from 0.
    let rec columnName (i: int) : string =
        let letter = string (char (int 'A' + i % 26))
        if i < 26 then letter else columnName (i / 26 - 1) + letter

    /// A sheet name as a workbook takes it: at most 31 characters and none of `[ ] : * ? / \`.
    let sheetName (name: string) : string =
        let sb = StringBuilder()
        for c in name do
            if c = '[' || c = ']' || c = ':' || c = '*' || c = '?' || c = '/' || c = '\\' then sb.Append(' ') |> ignore
            else sb.Append(c) |> ignore
        let s = sb.ToString().Trim()
        let s = if s = "" then "Sheet" else s
        if s.Length > 31 then s.Substring(0, 31) else s

    // the cell formats, by index in `styles`
    [<Literal>]
    let private HeaderStyle = 1
    [<Literal>]
    let private AmountStyle = 2
    [<Literal>]
    let private DateStyle = 3

    let private declaration = "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>"
    let private mainNs = "http://schemas.openxmlformats.org/spreadsheetml/2006/main"
    let private relNs = "http://schemas.openxmlformats.org/officeDocument/2006/relationships"
    let private packageRelNs = "http://schemas.openxmlformats.org/package/2006/relationships"

    let private styles =
        declaration + "<styleSheet xmlns=\"" + mainNs + "\">"
        + "<numFmts count=\"2\"><numFmt numFmtId=\"164\" formatCode=\"#,##0.00\"/><numFmt numFmtId=\"165\" formatCode=\"yyyy-mm-dd\"/></numFmts>"
        + "<fonts count=\"2\"><font><sz val=\"11\"/><name val=\"Calibri\"/></font><font><b/><sz val=\"11\"/><color rgb=\"FFFFFFFF\"/><name val=\"Calibri\"/></font></fonts>"
        + "<fills count=\"3\"><fill><patternFill patternType=\"none\"/></fill><fill><patternFill patternType=\"gray125\"/></fill><fill><patternFill patternType=\"solid\"><fgColor rgb=\"FF1F2A44\"/></patternFill></fill></fills>"
        + "<borders count=\"1\"><border/></borders><cellStyleXfs count=\"1\"><xf/></cellStyleXfs>"
        + "<cellXfs count=\"4\"><xf/><xf fontId=\"1\" fillId=\"2\" applyFont=\"1\" applyFill=\"1\"/><xf numFmtId=\"164\" applyNumberFormat=\"1\"/><xf numFmtId=\"165\" applyNumberFormat=\"1\"/></cellXfs>"
        + "</styleSheet>"

    let private cellXml (ref: string) (cell: XlsxCell) : string =
        let textCell (style: int) (s: string) =
            "<c r=\"" + ref + "\" t=\"inlineStr\"" + (if style = 0 then "" else " s=\"" + string style + "\"") + "><is><t xml:space=\"preserve\">" + Xml.escape s + "</t></is></c>"
        let number (style: int) (v: string) =
            "<c r=\"" + ref + "\"" + (if style = 0 then "" else " s=\"" + string style + "\"") + "><v>" + v + "</v></c>"
        match cell with
        | XlsxCell.Blank -> ""
        | XlsxCell.Text "" -> ""
        | XlsxCell.Text s -> textCell 0 s
        | XlsxCell.Number n -> number 0 (string n)
        | XlsxCell.Amount n -> number AmountStyle (string n)
        | XlsxCell.Date d -> number DateStyle (string (Dates.spreadsheetSerial d))
        | XlsxCell.Flag b -> "<c r=\"" + ref + "\" t=\"b\"><v>" + (if b then "1" else "0") + "</v></c>"
        | XlsxCell.Formula(expr, cached) -> "<c r=\"" + ref + "\" s=\"" + string AmountStyle + "\"><f>" + Xml.escape expr + "</f><v>" + string cached + "</v></c>"

    let private sheetXml (sheet: XlsxSheet) : string =
        let sb = StringBuilder()
        let add (s: string) = sb.Append(s) |> ignore
        let columns = List.length sheet.Columns
        add (declaration + "<worksheet xmlns=\"" + mainNs + "\">")
        add "<sheetViews><sheetView workbookViewId=\"0\"><pane ySplit=\"1\" topLeftCell=\"A2\" activePane=\"bottomLeft\" state=\"frozen\"/></sheetView></sheetViews>"
        if columns > 0 then
            add "<cols>"
            sheet.Columns |> List.iteri (fun i (_, w) -> add ("<col min=\"" + string (i + 1) + "\" max=\"" + string (i + 1) + "\" width=\"" + string (max 6 w) + "\" customWidth=\"1\"/>"))
            add "</cols>"
        add "<sheetData><row r=\"1\">"
        sheet.Columns |> List.iteri (fun i (title, _) ->
            add ("<c r=\"" + columnName i + "1\" t=\"inlineStr\" s=\"" + string HeaderStyle + "\"><is><t>" + Xml.escape title + "</t></is></c>"))
        add "</row>"
        sheet.Rows |> List.iteri (fun r row ->
            let n = string (r + 2)
            add ("<row r=\"" + n + "\">")
            row |> List.iteri (fun i cell -> add (cellXml (columnName i + n) cell))
            add "</row>")
        add "</sheetData>"
        if columns > 0 then add ("<autoFilter ref=\"A1:" + columnName (columns - 1) + string (List.length sheet.Rows + 1) + "\"/>")
        add "</worksheet>"
        sb.ToString()

    /// The workbook as the bytes of an `.xlsx` file.  Sheet names are made valid; two that come out the same get a number.
    let write (sheets: XlsxSheet list) : byte[] =
        let names =
            sheets
            |> List.fold (fun (taken: string list) s ->
                let wanted = sheetName s.Name
                let rec free (k: int) =
                    let candidate = if k = 1 then wanted else sheetName (wanted.Substring(0, min wanted.Length 27) + " " + string k)
                    if List.contains candidate taken then free (k + 1) else candidate
                taken @ [ free 1 ]) []
        let count = List.length sheets
        let each (f: int -> string) = String.concat "" [ for i in 1 .. count -> f i ]
        let contentTypes =
            declaration + "<Types xmlns=\"http://schemas.openxmlformats.org/package/2006/content-types\">"
            + "<Default Extension=\"rels\" ContentType=\"application/vnd.openxmlformats-package.relationships+xml\"/><Default Extension=\"xml\" ContentType=\"application/xml\"/>"
            + "<Override PartName=\"/xl/workbook.xml\" ContentType=\"application/vnd.openxmlformats-officedocument.spreadsheetml.sheet.main+xml\"/>"
            + "<Override PartName=\"/xl/styles.xml\" ContentType=\"application/vnd.openxmlformats-officedocument.spreadsheetml.styles+xml\"/>"
            + each (fun i -> "<Override PartName=\"/xl/worksheets/sheet" + string i + ".xml\" ContentType=\"application/vnd.openxmlformats-officedocument.spreadsheetml.worksheet+xml\"/>")
            + "</Types>"
        let relationship (id: string) (kind: string) (target: string) =
            "<Relationship Id=\"" + id + "\" Type=\"" + relNs + "/" + kind + "\" Target=\"" + target + "\"/>"
        let rootRels = declaration + "<Relationships xmlns=\"" + packageRelNs + "\">" + relationship "rId1" "officeDocument" "xl/workbook.xml" + "</Relationships>"
        let workbookRels =
            declaration + "<Relationships xmlns=\"" + packageRelNs + "\">"
            + each (fun i -> relationship ("rId" + string i) "worksheet" ("worksheets/sheet" + string i + ".xml"))
            + relationship ("rId" + string (count + 1)) "styles" "styles.xml"
            + "</Relationships>"
        let workbook =
            declaration + "<workbook xmlns=\"" + mainNs + "\" xmlns:r=\"" + relNs + "\"><sheets>"
            + String.concat "" (names |> List.mapi (fun i n -> "<sheet name=\"" + Xml.escape n + "\" sheetId=\"" + string (i + 1) + "\" r:id=\"rId" + string (i + 1) + "\"/>"))
            + "</sheets><calcPr fullCalcOnLoad=\"1\"/></workbook>"
        let utf8 (s: string) = Encoding.UTF8.GetBytes s
        Zip.write
            ([ "[Content_Types].xml", utf8 contentTypes
               "_rels/.rels", utf8 rootRels
               "xl/workbook.xml", utf8 workbook
               "xl/_rels/workbook.xml.rels", utf8 workbookRels
               "xl/styles.xml", utf8 styles ]
             @ (sheets |> List.mapi (fun i s -> "xl/worksheets/sheet" + string (i + 1) + ".xml", utf8 (sheetXml s))))
