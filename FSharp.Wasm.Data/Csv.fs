namespace FSharp.Wasm.Data

open System.Text

/// CSV as RFC 4180 writes it: records of fields, a field in quotes when it holds the separator, a quote or a line break (a quote inside is doubled), any of CRLF, LF and CR ends a record, a
/// record that is empty is not a record, and a leading byte order mark is not text.  Like `Json`: nothing depends on the platform, and a document that is not CSV is an `Error` that names the
/// line and column of the first problem, not an exception (the WebAssembly target carries none with a payload).
module Csv =

    /// Records of fields.  `separator` is a comma for what Excel calls CSV and a semicolon for what a German Excel writes, a tab for TSV (what a spreadsheet copies to the clipboard).
    let parseWith (separator: char) (text: string) : Result<string[][], string> =
        let s = if text.Length > 0 && text.[0] = '\uFEFF' then text.Substring 1 else text
        let records = ResizeArray<string[]>()
        let fields = ResizeArray<string>()
        let field = StringBuilder()
        let mutable i = 0
        let mutable line = 1
        let mutable lineStart = 0
        let mutable problem = ""
        // something of the current record has been read: a character, a separator, a quoted field.  A line that has nothing is not a record.
        let mutable pending = false
        let endField () =
            fields.Add(field.ToString())
            field.Clear() |> ignore
        let endRecord () =
            endField ()
            records.Add(fields.ToArray())
            fields.Clear()
            pending <- false
        while problem = "" && i < s.Length do
            let c = s.[i]
            if c = '"' then
                if field.Length > 0 then problem <- $"{line}:{i - lineStart + 1}: a quote in the middle of a field that is not in quotes"
                else
                    // a quoted field: up to the closing quote; a doubled quote inside is one quote
                    let opened = i
                    i <- i + 1
                    let mutable closed = false
                    while not closed && problem = "" do
                        if i >= s.Length then problem <- $"{line}:{opened - lineStart + 1}: a quoted field that does not end"
                        elif s.[i] = '"' then
                            if i + 1 < s.Length && s.[i + 1] = '"' then
                                field.Append('"') |> ignore
                                i <- i + 2
                            else
                                closed <- true
                                i <- i + 1
                        else
                            if s.[i] = '\n' then
                                line <- line + 1
                                lineStart <- i + 1
                            field.Append(s.[i]) |> ignore
                            i <- i + 1
                    if problem = "" then
                        pending <- true
                        // after the closing quote: the separator, a line break or the end of the text, nothing else
                        if i < s.Length && s.[i] <> separator && s.[i] <> '\n' && s.[i] <> '\r' then
                            problem <- $"{line}:{i - lineStart + 1}: text after the closing quote of a field"
            elif c = separator then
                endField ()
                pending <- true
                i <- i + 1
            elif c = '\n' || c = '\r' then
                if pending then endRecord ()
                if c = '\r' && i + 1 < s.Length && s.[i + 1] = '\n' then i <- i + 2 else i <- i + 1
                line <- line + 1
                lineStart <- i
            else
                field.Append(c) |> ignore
                pending <- true
                i <- i + 1
        if problem <> "" then Error problem
        else
            if pending then endRecord ()
            Ok(records.ToArray())

    /// Records of fields, separated by commas.
    let parse (text: string) : Result<string[][], string> = parseWith ',' text

    let private needsQuotes (separator: char) (f: string) : bool =
        let mutable needed = false
        for c in f do
            if c = separator || c = '"' || c = '\n' || c = '\r' then needed <- true
        needed

    let private writeField (sb: StringBuilder) (separator: char) (f: string) : unit =
        if needsQuotes separator f then
            sb.Append('"').Append(f.Replace("\"", "\"\"")).Append('"') |> ignore
        else sb.Append(f) |> ignore

    /// The records as text, each ended by CRLF as the RFC says.  A field is quoted only where it has to be.
    let writeWith (separator: char) (records: string[][]) : string =
        let sb = StringBuilder()
        for r in records do
            for j in 0 .. r.Length - 1 do
                if j > 0 then sb.Append(separator) |> ignore
                writeField sb separator r.[j]
            sb.Append("\r\n") |> ignore
        sb.ToString()

    let write (records: string[][]) : string = writeWith ',' records
