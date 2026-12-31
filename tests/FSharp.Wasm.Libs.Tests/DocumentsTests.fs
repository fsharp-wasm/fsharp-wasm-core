/// The tests of DEFLATE, ZIP and XML of FSharp.Wasm.Data and of the Word and PDF readers of FSharp.Wasm.Documents.  The bytes were written by zlib and Python's zipfile.
module FSharp.Wasm.Libs.DocumentsTests

open System.Text
open Wasmecto
open FSharp.Wasm.Data
open FSharp.Wasm.Edit
open FSharp.Wasm.Documents

let private bytes (hex: string) : byte[] =
    let digit (c: char) = if c <= '9' then int c - int '0' else int c - int 'a' + 10
    Array.init (hex.Length / 2) (fun i -> byte (digit hex.[2 * i] * 16 + digit hex.[2 * i + 1]))

let private stored =
    "011000efff73746f7265642c206173206974206973"

let private fixedCodes =
    "4b4c4a4e842185c4bc1405309d9e98990700"

let private dynamicCodes =
    "85555b6ec34008fce7147b959ea2dfa4b294484e6ad5fde9ed63efdac0f07015c5daf52e030303e6f639dd3ed6757adee63f585375f0f5fd5c1ef3f4d36899f9d548f6ebfdb134de7e7df1\
     7b9f1a1e5990fe2298ee361d7447e98b60d3df466c3660fec462b09eee200a1922b46b713a28cb3663a10f1a847c008a232c1d84ec36561865e478e0c91eaf89750183b1415af1a250deff\
     2135a154c49d1c9a9795b85860aa85ca9698a4b8458aaaaa8adac8bf2544a29338b106e46db2e4f02941afef4432e2a33f3c3a1fd64e62817d59ceba15b9ba34fcaace0f3516c2a8fa2f6f\
     7dd4b9da92f19c8846bc6110a17e3285aed87216009b7170267ed0c73e721d877ccc1c33d4481b30d46ae8f0d480abb299a8a46110d497cc25685672e17250b7649ae270c5f4d3e5942ccb\
     914b401bedaa41ab338e801029e592f3907892a825555fb817e7fc2531544be295ff4fac1929944fb5a423ed28a92739a306aa6f907ab223b93fde"

let private document =
    "504b03041400000008000000215c047249354b0100000a03000011000000776f72642f646f63756d656e742e786d6c8d52cb4ec33010fc15cb483dc64e857a489b541ce004a8a2fc80eb6c\
     124b7ec97693f6ef71d2a4850285cbae573bb333f67ab53e28895a705e189de334a1785dacbaac347caf400714dbda675d8e9b106c4688e70d28e6136341c75e659c622196ae269d71a575\
     8683f742d74a9239a50ba298d0781a93de7f1ba40477c69b2a24dc2862aa4a701846457a4a879392b8f7b433e5b1cf76081bd727b30f5268786e25eab296c91c534c8a15390386305c23f3\
     9671c8b175e0c1b5808b8d64ba878681e04eb4b3c22de6b611167da17659b4dfbfd81bd3356c0373213a12e56868c4b893a9ddc9e258fda221347a618e3737641e75f983c884800a1c680e\
     9f21d3945bc268c6945da2c06a244272255f823cf3e3f91d0ea1a88d861e30d597d71cd142fb3f455fa14bae9731f0febd94399d2f12f4808ec01c9add1dd2a705a5cb1f164ca6bf442e1f\
     bdf800504b03041400000008000000215c5cf1c37d53000000ab0000001c000000776f72642f5f72656c732f646f63756d656e742e786d6c2e72656c73b3094acd492cc9cccf2bcec82c28\
     b6b341e62a78a6d82a252b29845416a4da2a55e827e7e7e6a6e695140345128bd2534b80925011bd8adc1c257d2cba533175bb5694a4e6a5a4a6609a02938199a68fea3600504b03041400\
     000008000000215c56933205eb000000be01000011000000776f72642f636f6d6d656e74732e786d6c858eb96ec33010447f85606f7129052e084986dda570aa54e9186a6509100f2c192b\
     f9fb50442ec001dc0c66afd9d7aeca786bd1a5c8deede2a25a3b3ea5149410d14c6875ac7c409767a327ab532ee922564f43206f30c6d95dec226a80bdb07a76fc3b463edc04d9d9908f7e\
     4c55fe29fc38ce064b543e97509c5d78dffe30b155cd43c78167a3dfd2e4a9e347e7b672d0093b5e43bddf41b303f92c4135a0005e4a40601940054dfa31071c6569d226690354316893ef\
     036144ba22ef9fb44596266483fea85a91f7fa4da96828fa0575cb27fff29dfceb3f04a7fa2e41c3ce9acc74b8f3fcd7c7fe13504b03041400000008000000215cdfadfdee440000009100\
     000019000000776f72642f636f6d6d656e7473457874656e6465642e786d6cb3293734b54acecfcd4dcd2b2976adb0b341e2bb56288078058945899e29b64a8e864a607e4a7e5eaaad92a1\
     923e3ec54e464a48fc80c422a01274230c4046e8a3390000504b010214031400000008000000215c047249354b0100000a030000110000000000000000000000800100000000776f72642f\
     646f63756d656e742e786d6c504b010214031400000008000000215c5cf1c37d53000000ab0000001c000000000000000000000080017a010000776f72642f5f72656c732f646f63756d65\
     6e742e786d6c2e72656c73504b010214031400000008000000215c56933205eb000000be010000110000000000000000000000800107020000776f72642f636f6d6d656e74732e786d6c50\
     4b010214031400000008000000215cdfadfdee4400000091000000190000000000000000000000800121030000776f72642f636f6d6d656e7473457874656e6465642e786d6c504b050600\
     000000040004000f0100009c0300000000"

/// the text `dynamicCodes` was made of
let private words () =
    let words = [| "plan "; "compiler "; "ship "; "the "; "a "; "WebAssembly "; "\n" |]
    let text = StringBuilder()
    let mutable seed = 7
    for _ in 1 .. 400 do
        seed <- (seed * 1103515245 + 12345) &&& 0x7fffffff
        text.Append(words.[(seed >>> 8) % words.Length]) |> ignore
    text.ToString()

let private unpack (hex: string) =
    let data = bytes hex
    match Inflate.inflate 100000 data 0 data.Length with
    | Ok out -> Encoding.UTF8.GetString out
    | Error e -> "ERROR " + e

let private failed (r: Result<'a, string>) =
    match r with
    | Error _ -> true
    | Ok _ -> false

let private read (data: byte[]) =
    match Docx.read data with
    | Ok d -> d
    | Error e -> { Lines = [| "ERROR " + e |]; Remarks = [] }

let private xml (source: string) =
    match Xml.parse source with
    | Ok root -> Xml.name root + ":" + Xml.text root
    | Error e -> "ERROR " + e

/// A PDF whose catalogue, page tree, page and font stand in an object stream, everything deflated.
let private packedPdf =
    "255044462d312e370a342030206f626a0a3c3c20202f46696c746572202f466c6174654465636f6465202f4c656e677468203439203e3e0a73747265\
     616d0a78da730a51d0773354303450084953303752303700b2521434021293b353531412cb132bf5341542b2145c4300e1ab0b200a656e6473747265\
     616d0a656e646f626a0a352030206f626a0a3c3c202f54797065202f4f626a53746d202f4e2034202f4669727374203230202f46696c746572202f46\
     6c6174654465636f6465202f4c656e67746820313533203e3e0a73747265616d0a78da658ec10ac23010447f65fe601b53e2a5f4a0208217a9dec443\
     ac4b2994469a54f0efdd74050521849dbc99d9181458c196b0583b3818675155a0f3ebc1a0ad4f7e081de8e83b8e622cd0a0ae7f1c0ae8d0df232e36\
     f3abc4c23c26987f67be2716a64d621c93c8885275c331cc532b8d39b713aa83919f7d56ebf9d62e263acdb7b4c8fc68401b1f59c99e8727a7bef539\
     f60663e741f50a656e6473747265616d0a656e646f626a0a372030206f626a0a3c3c202f54797065202f58526566202f53697a652038202f526f6f74\
     203120302052202f57205b31203220315d202f46696c746572202f466c6174654465636f6465202f4c656e677468203131203e3e0a73747265616d0a\
     78da6360800000000800010a656e6473747265616d0a656e646f626a0a2525454f460a"

// PDFs written by hand: the reader goes by the objects, not by a cross-reference table.  Without widths a character is half the size wide.

/// Text of one byte per character, as the file holds it.
let private latin (text: string) : byte[] = Array.init text.Length (fun i -> byte text.[i])

let private stream (entries: string) (data: string) =
    "<< " + entries + " /Length " + string data.Length + " >>\nstream\n" + data + "\nendstream"

/// The objects, numbered from 1 in this order.
let private file (trailer: string) (objects: string list) : byte[] =
    let body = objects |> List.mapi (fun i o -> string (i + 1) + " 0 obj\n" + o + "\nendobj\n") |> String.concat ""
    latin ("%PDF-1.7\n" + body + "trailer\n<< /Root 1 0 R " + trailer + ">>\n%%EOF\n")

/// One page with its content; the fonts /F1 (plain), /F2 (bold), /F3 (Courier); further objects start at number 8.
let private onePage (content: string) (pageEntries: string) (more: string list) : byte[] =
    let font (name: string) = "<< /Type /Font /Subtype /Type1 /BaseFont /" + name + " >>"
    file
        ""
        ([ "<< /Type /Catalog /Pages 2 0 R >>"
           "<< /Type /Pages /Kids [ 3 0 R ] /Count 1 >>"
           "<< /Type /Page /Parent 2 0 R /Contents 4 0 R /Resources << /Font << /F1 5 0 R /F2 6 0 R /F3 7 0 R >> >> " + pageEntries + " >>"
           stream "" content
           font "Helvetica"
           font "Helvetica-Bold"
           font "Courier" ]
         @ more)

/// A line of text in a font and size at a place.
let private at (font: string) (size: int) (x: int) (y: int) (text: string) =
    "BT /" + font + " " + string size + " Tf 1 0 0 1 " + string x + " " + string y + " Tm (" + text + ") Tj ET\n"

let private report =
    at "F1" 20 72 760 "Release plan"
    + at "F1" 10 72 730 "Ship the compiler to every one who asked for it, in the month of"
    + at "F1" 10 72 718 "March, and tell them what changed and what did not in an inter-"
    + at "F1" 10 72 706 "view."
    // a word spaced by the positions of its pieces, and bold words in a line
    + "BT /F1 10 Tf 72 682 Td [ (Measure ) -10 (first) ] TJ -800 0 Td ET\n"
    + "BT /F1 10 Tf 72 658 Td (Then ) Tj /F2 10 Tf (claim) Tj /F1 10 Tf ( it.) Tj ET\n"
    // a list with a mark written, and one with its mark drawn
    + at "F1" 10 72 634 "1. first"
    + at "F1" 10 72 622 "2. second"
    + "72 601 3 3 re f\n"
    + at "F1" 10 82 600 "drawn"
    + at "F3" 10 72 576 "let x ="
    + at "F3" 10 82 564 "1"

let private annotated =
    let mark (kind: string) (rect: string) (entries: string) = "<< /Type /Annot /Subtype /" + kind + " /Rect [ " + rect + " ] " + entries + " >>"
    onePage
        (at "F1" 10 72 700 "Ship it in March to all." + at "F1" 10 72 670 "A sentence too many.")
        "/Annots [ 8 0 R 9 0 R 10 0 R 11 0 R 12 0 R ]"
        [ // "in March": 8 characters from x = 112
          mark "Highlight" "112 698 152 710" "/QuadPoints [ 112 710 152 710 112 698 152 698 ] /T (Ann) /Contents (Name the day.) /CreationDate (D:20260301113000+01'00')"
          mark "Text" "112 698 122 708" "/IRT 8 0 R /T (Bob) /Contents (3 March?)"
          mark "Text" "112 698 122 708" "/IRT 8 0 R /T (Ann) /State (Completed) /StateModel (Review) /Contents (Completed set by Ann)"
          mark "StrikeOut" "72 668 172 680" "/T <FEFF004A00FC0072>"
          mark "Highlight" "72 698 92 710" "/T (Ann)" ]

let private readPdf (data: byte[]) =
    match Pdf.read data with
    | Ok d -> d
    | Error e -> failwith e

let private templates =
    let merge : Merge =
        { Field = fun name -> (match name with "learner" -> Some "Chipo Banda" | "class" -> Some "Sunbirds" | "second" -> Some "" | _ -> None)
          Table = fun name -> (match name with "fees" -> Some([ "Term", 1.0, false ], [ [ "Term 1" ] ]) | "none" -> Some([ "Term", 1.0, false ], []) | _ -> None) }
    testList "PdfTemplate" [
        testCase "headings, paragraphs, labelled values and tables are filled in, a line staying a line" <| fun () ->
            let items =
                PdfTemplate.render merge
                    "# Report of {{learner}}\n\nDear parents of {{learner}},\nwe write about **class** {{class}}.\n\n- Learner: {{learner}}\n- Class: {{ class }}\n- Second guardian: {{second}}\n\n{{table:fees}}\n\n---"
            Expect.equal
                items
                [ PdfItem.Heading "Report of Chipo Banda"
                  PdfItem.Paragraph "Dear parents of Chipo Banda,\nwe write about class Sunbirds."
                  PdfItem.Fields [ "Learner", "Chipo Banda"; "Class", "Sunbirds" ]
                  PdfItem.Table([ "Term", 1.0, false ], [ [ "Term 1" ] ])
                  PdfItem.Space ]
                "as written"
        testCase "what has only empty fields is left out; an unknown name stays and is named" <| fun () ->
            let text = "Also: {{second}}\n\n{{second}}\n\n{{table:none}}\n\nHello {{lerner}}\n\n1. Bring {{second}}\n2. Bring a pen"
            Expect.equal (PdfTemplate.render merge text) [ PdfItem.Paragraph "Hello {{lerner}}"; PdfItem.Paragraph "1. Bring a pen" ] "left out, the text around them too"
            Expect.equal (PdfTemplate.unknown merge text) [ "lerner" ] "the typo"
    ]

/// Word files: written from elements, read back by the reader, and revised in place.
let private word =
    let by = { Author = "AI"; Date = "2026-12-29T12:00:00Z" }
    let read (text: string) = FSharp.Wasm.Info.MarkdownElement.read text
    let original =
        "# Plan\n\nShip in March and announce it. The **team** meets.\n\n- freeze the branch\n- write the notes\n\n| Task | Weeks |\n| --- | --- |\n| Notes | 2 |\n\n## Risks\n\nThe schedule is tight."
    let revised =
        original.Replace("in March and announce it", "on 3 March").Replace("- freeze the branch\n", "").Replace("- write the notes", "- write the notes\n- tag the release").Replace("| 2 |", "| 3 |")
    let file = DocxWrite.write "Plan" PdfWrite.inlined (read original)
    let linesOf (bytes: byte[]) =
        match Docx.read bytes with
        | Ok document -> document.Lines |> Array.filter (fun l -> l.Trim() <> "") |> String.concat "\n"
        | Error e -> failwith e
    let part (bytes: byte[]) (name: string) =
        match Zip.entries bytes with
        | Ok entries ->
            let entry = entries |> List.find (fun e -> e.Name = name)
            match Zip.read 1000000 bytes entry with
            | Ok content -> System.Text.Encoding.UTF8.GetString content
            | Error e -> failwith e
        | Error e -> failwith e
    testList "Docx.write" [
        testCase "a document written as Word is read back as it was" <| fun () ->
            for line in [ "# Plan"; "## Risks"; "Ship in March and announce it. The **team** meets."; "- freeze the branch"; "| Notes | 2 |" ] do
                Expect.isTrue ((linesOf file).Contains line) ("has " + line + ":\n" + linesOf file)

        testCase "a revision is tracked changes, word by word, and accepted it reads as the revised text" <| fun () ->
            match DocxWrite.revise by file (read revised) with
            | Error e -> failwith e
            | Ok changed ->
                for line in [ "Ship on 3 March. The **team** meets."; "- write the notes\n- tag the release"; "| Notes | 3 |\n## Risks" ] do
                    Expect.isTrue ((linesOf changed).Contains line) ("has " + line + ":\n" + linesOf changed)
                Expect.isFalse ((linesOf changed).Contains "freeze") "what was deleted is not read"
                let body = part changed "word/document.xml"
                Expect.isTrue (body.Contains "<w:del " && body.Contains "w:author=\"AI\"" && body.Contains ">freeze the branch</w:delText>") "the deletion is kept to be seen"
                Expect.isFalse (body.Contains "March</w:delText>") "what stayed is not marked"
                Expect.equal (part changed "word/styles.xml") (part file "word/styles.xml") "every other part as it was"

        testCase "a word in the place of another looks as the new text says, not as what stood before it" <| fun () ->
            match DocxWrite.revise by (DocxWrite.write "Plan" (fun _ -> ValueNone) (read "The **plan** is final.")) (read "The draft is **open**.") with
            | Error e -> failwith e
            | Ok changed ->
                let body = part changed "word/document.xml"
                let inserted = body.Split("<w:ins ") |> Array.skip 1 |> Array.map (fun s -> s.Substring(0, s.IndexOf "</w:ins>"))
                let bold (word: string) = inserted |> Array.filter (fun s -> s.Contains(">" + word)) |> Array.map (fun s -> s.Contains "<w:b")
                Expect.equal (bold "draft", bold "open") ([| false |], [| true |]) (String.concat "\n" inserted)

        testCase "new text keeps its looks and links, and a paragraph added at the end is marked at the end before it" <| fun () ->
            match DocxWrite.revise by file (read (original + "\n\nThe **fallback** is [April](https://example.org/april).")) with
            | Error e -> failwith e
            | Ok changed ->
                let body = part changed "word/document.xml"
                Expect.isTrue (body.Contains "<w:rPr><w:b" && body.Contains ">fallback</w:t>") "bold stays bold"
                Expect.isTrue ((part changed "word/_rels/document.xml.rels").Contains "https://example.org/april") "the address has its relation"
                Expect.isTrue (body.Contains "<w:hyperlink r:id=") "and the text leads there"
                // the end of "The schedule is tight." is what came; the new last paragraph has no mark of its own
                let last = body.Substring(body.LastIndexOf "<w:p>")
                Expect.isFalse (last.Contains "<w:rPr><w:ins ") ("the last end is the file's: " + last)

        testCase "a text that reads as before gives the file back, byte for byte" <| fun () ->
            match DocxWrite.revise by file (read original) with
            | Ok same -> Expect.equal same file "untouched"
            | Error e -> failwith e
    ]

let private web =
    testList "HtmlWrite" [
        testCase "a document as a web page: its marks, its columns and shapes, and no address that runs" <| fun () ->
            let source =
                "# The <Plan>\n\nSee **[there](#the-plan)** and [run](javascript:alert(1)).\n\n::: columns\n::: box diamond\n- [x] done\n:::\n::: box round fill=#abc width=2\n| a |\n| ---: |\n| 1 |\n:::\n:::"
            let page = HtmlWrite.page "A & B" (FSharp.Wasm.Info.MarkdownElement.read source)
            for part in
                [ "<title>A &amp; B</title>"; "<h1 id=\"the-plan\">The &lt;Plan&gt;</h1>"; "<a href=\"#the-plan\"><strong>there</strong></a>"; "<div class=\"columns\">"
                  "style=\"flex-grow:2\""; "<polygon points="; "<input type=\"checkbox\" disabled checked>"; "border-radius:10px"; "background:#aabbcc"; "<td style=\"text-align:right\">1</td>" ] do
                Expect.isTrue (page.Contains part) ("has " + part + " in " + page)
            Expect.isFalse (page.Contains "javascript:") "an address that runs is left as text"
    ]

let private written =
    testList "PdfWrite" [
        testCase "a drawing handed in reaches the page: paths in their colours, and what nobody draws says what it is" <| fun () ->
            let chart = FSharp.Wasm.Info.Element.node FSharp.Wasm.Info.Kind.Chart [ "alt", FSharp.Wasm.Graph.Atom.Text "Sales by month" ] []
            let draw (_: FSharp.Wasm.Info.Element) (w: float) (h: float) =
                let point (x: float) (y: float) : FSharp.Wasm.Info.Flow.Point = { X = x; Y = y }
                ValueSome [|
                    FSharp.Wasm.Info.Flow.Shape(
                        [| FSharp.Wasm.Info.Flow.MoveTo(point 0.0 h); FSharp.Wasm.Info.Flow.CurveTo(point 0.0 0.0, point w 0.0, point w h); FSharp.Wasm.Info.Flow.Close |],
                        { Fill = ValueSome(FSharp.Wasm.Info.Flow.Ink.Rgb 0x3366FF); Stroke = ValueSome FSharp.Wasm.Info.Flow.Ink.Body; Width = 2.0 }) |]
            let file (bytes: byte[]) = System.String(bytes |> Array.map char)
            let drawn = file (PdfWrite.renderDrawn draw "Chart" FSharp.Wasm.Info.Flow.Setting.a4 PdfWrite.inlined chart)
            for part in [ "0.20 0.40 1.00 rg"; "0 0 0 RG 2.00 w"; " c\nh\nB\n" ] do
                Expect.isTrue (drawn.Contains part) ("has " + part)
            Expect.isTrue ((file (PdfWrite.render "Chart" FSharp.Wasm.Info.Flow.Setting.a4 PdfWrite.inlined chart)).Contains "(Sales by month) Tj") "undrawn"

        testCase "a drawing measures with the paper's widths, and turns a text about its start on the baseline" <| fun () ->
            let face : FSharp.Wasm.Info.Flow.Face = { Bold = false; Italic = false; Mono = false }
            Expect.equal (PdfWrite.advances face 10.0 "ii" |> Array.map (fun x -> int (x * 100.0 + 0.5))) [| 0; 222; 444 |] "Helvetica's"
            let chart = FSharp.Wasm.Info.Element.node FSharp.Wasm.Info.Kind.Chart [] []
            let title (angle: float) (_: FSharp.Wasm.Info.Element) (_: float) (_: float) =
                ValueSome [|
                    FSharp.Wasm.Info.Flow.Box.Run
                        { X = 10.0; Y = 100.0; H = 10.0; Angle = angle; Text = "Revenue"; Face = face; Size = 10.0; Ink = FSharp.Wasm.Info.Flow.Ink.Body
                          Strike = false; Link = ""; From = { At = []; Offset = 0; Line = -1; Col = 0 } } |]
            let written (angle: float) =
                System.String(PdfWrite.renderDrawn (title angle) "Chart" FSharp.Wasm.Info.Flow.Setting.a4 PdfWrite.inlined chart |> Array.map char)
            // a quarter turn against the clock: read from below
            Expect.isTrue ((written (-System.Math.PI / 2.0)).Contains "0.0000 1.0000 -1.0000 0.0000 66.00 677.50 Tm (Revenue) Tj") (written (-System.Math.PI / 2.0))
            Expect.isTrue ((written 0.0).Contains "66.00 677.50 Td (Revenue) Tj") "level as before"

        testCase "a document set by Flow: its text read back, headings as bookmarks, links live" <| fun () ->
            let source = "# Plan\n\nSee [the end](#the-end) and [the site](https://example.org/a).\n\n## The end\n\n- [x] done\n\n| A | B |\n| --- | --- |\n| 1 | 2 |\n\n```\ncode\n```"
            let bytes = PdfWrite.render "Plan" FSharp.Wasm.Info.Flow.Setting.a4 PdfWrite.inlined (FSharp.Wasm.Info.MarkdownElement.read source)
            let file = System.String(bytes |> Array.map char)
            match Pdf.read bytes with
            | Ok read ->
                let text = String.concat "\n" read.Lines
                for word in [ "Plan"; "the end"; "the site"; "done"; "code" ] do
                    Expect.isTrue (text.Contains word) ("the text has " + word + ": " + text)
            | Error e -> failwith e
            Expect.isTrue (file.Contains "/Type /Outlines" && file.Contains "/Title (The end)") "bookmarks"
            Expect.isTrue (file.Contains "/URI /URI (https://example.org/a)") "a link to the web"
            Expect.isTrue (file.Contains "/Border [0 0 0] /Dest [") "a link to a heading"

        testCase "pictures the document carries are in the file, with their coverage" <| fun () ->
            // 2 × 2 pixels, the second with an alpha channel
            let rgb = "data:image/png;base64,iVBORw0KGgoAAAANSUhEUgAAAAIAAAACCAIAAAD91JpzAAAAFElEQVR42mP4z8DAAMIM////ZwAAHu8E/HMcU8wAAAAASUVORK5CYII="
            let rgba = "data:image/png;base64,iVBORw0KGgoAAAANSUhEUgAAAAIAAAACCAYAAABytg0kAAAAFklEQVR42mP4z8DwHwgbGIC0w38gDwA+Gga7gpmj9AAAAABJRU5ErkJggg=="
            let source = "![one](" + rgb + ")\n\n![two](" + rgba + ")\n\n![gone](gone.png)"
            let file = System.String(PdfWrite.render "P" FSharp.Wasm.Info.Flow.Setting.a4 PdfWrite.inlined (FSharp.Wasm.Info.MarkdownElement.read source) |> Array.map char)
            let count (what: string) = (file.Length - file.Replace(what, "").Length) / what.Length
            Expect.equal (count "/Subtype /Image") 3 "two pictures and one coverage"
            Expect.equal (count "/SMask ") 1 "the second is covered in part"
            Expect.isTrue (file.Contains "/Im0 Do" && file.Contains "/Im1 Do") "both drawn"
            Expect.isTrue (file.Contains "(gone)") "what is not there is described"
        testCase "the comments of a document are the comments of a review" <| fun () ->
            let remark (author: string) (wish: Wish) (isDone: bool) =
                { Wish = wish; Note = { Author = author; Body = "shorter"; Created = 5L }; Replies = [ { Author = "B"; Body = "why?"; Created = 6L } ]
                  Done = isDone; From = { Line = 0; Col = 2 }; To = { Line = 0; Col = 5 } }
            let r = Reviews.ofDocument 1 "n" { Lines = [| "# Ab cd" |]; Remarks = [ remark "A" Wish.Remove true; remark "C" Wish.Add false ] }
            let first = r.Comments |> List.find (fun c -> c.Number = 1)
            Expect.equal (first.Kind, first.Status, first.Body, first.Quote) (FSharp.Wasm.Review.Kind.Remove, FSharp.Wasm.Review.Done, "A: shorter", "Ab ") "kind, state, signed, passage"
            Expect.equal (first.Replies |> List.map (fun p -> p.Body)) [ "B: why?" ] "the reply"
        testCase "what is written is read again, on as many pages as it needs" <| fun () ->
            let rows = [ for i in 1 .. 90 -> [ "Learner " + string i; "K" + string (i * 100) ] ]
            let bytes =
                PdfWrite.write "Statement"
                    [ [ PdfItem.Heading "Fee statement (Term 1)"; PdfItem.Fields [ "Name", "Chipo Banda"; "Note", "Grüße – 100 €" ]; PdfItem.Table([ "Learner", 3.0, false; "Amount", 1.0, true ], rows) ]
                      [ PdfItem.Paragraph(String.replicate 60 "words that wrap ") ] ]
            match Pdf.read bytes with
            | Ok document ->
                let text = String.concat "\n" document.Lines
                for expected in [ "Fee statement (Term 1)"; "Chipo Banda"; "Grüße – 100 €"; "Learner 1"; "Learner 90"; "K9000"; "words that wrap" ] do
                    Expect.stringContains text expected expected
            | Error why -> Expect.isTrue false why
        testCase "nothing to say is still a document" <| fun () ->
            match Pdf.read (PdfWrite.write "Empty" []) with
            | Ok _ -> Expect.isTrue false "there is nothing to read"
            | Error why -> Expect.stringContains why "no text" "a page without text, not a broken file"
    ]

let suites : Test list =
    [ templates
      web
      written
      word
      testList "Data.Inflate" [
          testCase "stored, fixed and dynamic blocks" <| fun () ->
              Expect.equal (unpack stored) "stored, as it is" "stored"
              Expect.equal (unpack fixedCodes) "abcabcabcabc and abc again" "fixed codes"
              Expect.equal (unpack dynamicCodes) (words ()) "dynamic codes"
          testCase "data that is cut off or damaged is an error, never a crash" <| fun () ->
              let data = bytes dynamicCodes
              let mutable wrong = 0
              for length in 0 .. data.Length - 1 do
                  if not (failed (Inflate.inflate 100000 data 0 length)) then wrong <- wrong + 1
              Expect.equal wrong 0 "every prefix is an error"
              // every byte turned over once: whatever comes of it, it comes back as a value
              let mutable answered = 0
              for i in 0 .. data.Length - 1 do
                  let damaged = Array.init data.Length (fun k -> if k = i then data.[k] ^^^ 0x5Auy else data.[k])
                  match Inflate.inflate 100000 damaged 0 damaged.Length with
                  | Ok _
                  | Error _ -> answered <- answered + 1
              Expect.equal answered data.Length "every damaged stream is answered"
          testCase "no more than it may be" <| fun () ->
              Expect.isTrue (failed (Inflate.inflate 100 (bytes dynamicCodes) 0 (bytes dynamicCodes).Length)) "the limit"
      ]
      testList "Data.Zip" [
          testCase "the members and their content, checked" <| fun () ->
              let data = bytes document
              match Zip.entries data with
              | Error e -> Expect.equal e "" "an archive"
              | Ok entries ->
                  Expect.equal (entries |> List.map (fun e -> e.Name)) [ "word/document.xml"; "word/_rels/document.xml.rels"; "word/comments.xml"; "word/commentsExtended.xml" ] "the members"
                  let first = entries.Head
                  Expect.isFalse (failed (Zip.read 100000 data first)) "read"
                  Expect.isTrue (failed (Zip.read 10 data first)) "too large"
                  Expect.isTrue (failed (Zip.read 100000 data { first with Crc = first.Crc + 1u })) "wrong CRC"
                  Expect.isTrue (failed (Zip.read 100000 data { first with Header = 2147483640 })) "header outside"
          testCase "what is no archive is said to be none" <| fun () ->
              Expect.isTrue (failed (Zip.entries [||])) "empty"
              Expect.isTrue (failed (Zip.entries (Encoding.UTF8.GetBytes "a text that is long enough to hold the end of a directory"))) "text"
      ]
      testList "Data.Xml" [
          testCase "what is written reads back as the same tree" <| fun () ->
              let tree =
                  XmlNode.Element("a", [ "k", "1 & <2> \"q\"\n" ], [ XmlNode.Text " x <y> & "; XmlNode.Element("b", [], []); XmlNode.Text "z" ])
              Expect.equal (Xml.parse (Xml.write tree)) (Ok tree) "names, attributes, order and every text"
          testCase "elements, attributes, references, CDATA; what is around is passed over" <| fun () ->
              let source = "<?xml version=\"1.0\"?><!DOCTYPE a [<!ENTITY x \"y\">]><!-- c --><a k='1 &amp; 2'><b>x &lt;y&gt; &#65;&#x42; &x; </b><![CDATA[<raw>]]><c/></a>\n"
              Expect.equal (xml source) "a:x <y> AB &x; <raw>" "text"
              Expect.equal (Xml.parse source |> Result.toOption |> Option.bind (Xml.attribute "k")) (Some "1 & 2") "attribute"
          testCase "what is not well formed is an error" <| fun () ->
              for source in [ ""; "<a>"; "<a></b>"; "<a k=1/>"; "<a/><b/>"; "text<a/>"; "<a><!-- </a>"; "<" ] do
                  Expect.equal (xml source |> fun t -> t.StartsWith "ERROR") true source
              Expect.isTrue ((xml (String.replicate 300 "<a>")).StartsWith "ERROR") "too deep"
      ]
      testList "Data.Dates" [
          testCase "a time of ISO 8601 and back" <| fun () ->
              Expect.equal (Dates.parse "1970-01-01T00:00:00Z") (ValueSome 0L) "the epoch"
              Expect.equal (Dates.parse "2026-03-01T10:30:00.123+01:00" |> ValueOption.map Dates.stamp) (ValueSome "2026-03-01 09:30") "with a zone"
              Expect.equal (Dates.parse "2024-02-29T23:59" |> ValueOption.map Dates.stamp) (ValueSome "2024-02-29 23:59") "a leap day"
              for wrong in [ ""; "2026-03-01"; "2026-13-01T00:00Z"; "2026-03-01T10:30:00X" ] do
                  Expect.equal (Dates.parse wrong) ValueNone wrong
      ]
      testList "Docx" [
          testCase "a document as Markdown: a heading, emphasis, tracked changes, what would be read as a list escaped" <| fun () ->
              let d = read (bytes document)
              Expect.equal (List.ofArray d.Lines) [ "# Plan"; ""; "Ship **in March** & tag it. New."; ""; "2026\\. A year \U0001F600" ] "lines"
          testCase "a comment with its passage, its reply and that it is done" <| fun () ->
              let d = read (bytes document)
              Expect.equal d.Remarks.Length 1 "one thread"
              let r = d.Remarks.Head
              Expect.equal (r.Note.Author, r.Note.Body, r.Done) ("Ann", "Name the day.", true) "the comment"
              Expect.equal (r.Replies |> List.map (fun n -> n.Author, n.Body)) [ "Bob", "3 March?" ] "the reply"
              Expect.equal (Lines.between d.Lines r.From r.To) "in March" "its passage"
              Expect.equal (Dates.stamp r.Note.Created) "2026-03-01 10:30" "its time"
          testCase "what is no document is an error" <| fun () ->
              Expect.isTrue (failed (Docx.read [||])) "empty"
              let data = bytes document
              // bytes turned over here and there: every answer is a value
              let mutable tried = 0
              let mutable answered = 0
              for i in 0 .. 7 .. data.Length - 1 do
                  let damaged = Array.init data.Length (fun k -> if k = i then data.[k] ^^^ 0xFFuy else data.[k])
                  tried <- tried + 1
                  match Docx.read damaged with
                  | Ok _
                  | Error _ -> answered <- answered + 1
              Expect.equal answered tried "every damaged file"
      ]
      testList "Pdf" [
          testCase "lines into paragraphs, the size into headings, lists written and drawn, code, a divided word" <| fun () ->
              let d = readPdf (onePage report "" [])
              Expect.equal
                  (List.ofArray d.Lines)
                  [ "# Release plan"
                    ""
                    "Ship the compiler to every one who asked for it, in the month of March, and tell them what changed and what did not in an interview."
                    ""
                    "Measure first"
                    ""
                    "Then **claim** it."
                    ""
                    "1. first"
                    "2. second"
                    "   - drawn"
                    ""
                    "```"
                    "let x ="
                    "  1"
                    "```" ]
                  "Markdown"
          testCase "annotations as comments on the words under them, with replies and what is done" <| fun () ->
              let d = readPdf annotated
              let seen =
                  d.Remarks |> List.map (fun r -> r.Wish, r.Note.Author, r.Note.Body, Lines.between d.Lines r.From r.To, r.Replies.Length, r.Done)
              Expect.equal
                  seen
                  [ Wish.Change, "Ann", "Name the day.", "in March", 1, true
                    Wish.Remove, "J\u00FCr", "Remove this.", "A sentence too many.", 0, false ]
                  "a highlight without a word says nothing"
              Expect.equal (Dates.stamp d.Remarks.Head.Note.Created) "2026-03-01 10:30" "its time"
          testCase "object streams, deflated" <| fun () ->
              Expect.equal (List.ofArray (readPdf (bytes packedPdf)).Lines) [ "Packed away." ] "text"
          testCase "codes through an encoding with differences, and through a map to Unicode" <| fun () ->
              let cmap =
                  "1 begincodespacerange <0000> <FFFF> endcodespacerange 2 beginbfchar <0001> <0048> <0002> <D83DDE00> endbfchar 1 beginbfrange <0003> <0004> <0069> endbfrange"
              let data =
                  file
                      ""
                      [ "<< /Type /Catalog /Pages 2 0 R >>"
                        "<< /Type /Pages /Kids [ 3 0 R ] /Count 1 >>"
                        "<< /Type /Page /Parent 2 0 R /Contents 4 0 R /Resources << /Font << /A 5 0 R /B 6 0 R >> >> >>"
                        stream "" "BT /A 10 Tf 72 700 Td (\\200 \\223q\\224 x) Tj ET BT /B 10 Tf 72 680 Td <0001000300040002> Tj ET"
                        "<< /Type /Font /Subtype /Type1 /BaseFont /Times /Encoding << /BaseEncoding /WinAnsiEncoding /Differences [ 120 /adieresis ] >> >>"
                        "<< /Type /Font /Subtype /Type0 /BaseFont /Any /Encoding /Identity-H /DescendantFonts [ << /DW 500 >> ] /ToUnicode 7 0 R >>"
                        stream "" cmap ]
              Expect.equal (List.ofArray (readPdf data).Lines) [ "\u20AC \u201Cq\u201D \u00E4"; ""; "Hij\U0001F600" ] "text"
          testCase "what cannot be read is said, and a damaged file never throws" <| fun () ->
              let why (data: byte[]) =
                  match Pdf.read data with
                  | Ok _ -> "read"
                  | Error e -> e
              Expect.equal (why (latin "PK no pdf at all")) "not a PDF file" "another file"
              Expect.equal (why (file "/Encrypt 2 0 R " [ "<< /Type /Catalog >>" ])) "the PDF is encrypted, which is not read" "encrypted"
              Expect.isTrue ((why (onePage "0 0 10 10 re f" "" [])).Contains "no text") "a picture"
              let data = bytes packedPdf
              let mutable tried = 0
              let mutable answered = 0
              for i in 0 .. 3 .. data.Length - 1 do
                  let damaged = Array.init data.Length (fun k -> if k = i then data.[k] ^^^ 0xFFuy else data.[k])
                  tried <- tried + 1
                  match Pdf.read damaged with
                  | Ok _
                  | Error _ -> answered <- answered + 1
              for length in 0 .. 11 .. annotated.Length do
                  tried <- tried + 1
                  match Pdf.read (Array.sub annotated 0 length) with
                  | Ok _
                  | Error _ -> answered <- answered + 1
              Expect.equal answered tried "every damaged file"
      ]
    ]
