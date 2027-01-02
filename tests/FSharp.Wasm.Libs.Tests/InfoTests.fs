/// The tests of FSharp.Wasm.Info: a document read into elements, kept as nodes, and read again as it changes: the ids stay with what stays, a small edit is a small patch, and every step can be
/// taken back.  With them the Markdown reader and writer of the elements.
module FSharp.Wasm.Libs.InfoTests

open Wasmecto
open FSharp.Wasm.Data
open FSharp.Wasm.Graph
open FSharp.Wasm.Info

let private plan =
    "---\nowner: team\n---\n\n# Plan 2027\n\nShip the **offline** editor,\nthen the *server*.\n\n- [x] parse\n- [ ] render\n  1. canvas\n  2. pdf\n\n> measure *first*\n\n```fsharp\nlet x = 1\n```\n\n| lib | licence |\n| --- | ---: |\n| pdf.js | Apache-2.0 |\n\n***\n\nThe end."

let private tricky =
    [ "a \\* b \\_ c \\[d\\] \\<e>"
      "**a *b* c** and ~~gone~~"
      "***both*** then plain"
      "[a **link**](https://example.org/x_y) after"
      "``a ` tick`` and `code`"
      "line one\\\nline two"
      "\\# no heading\n\\- no item\n1\\. no list"
      "- one\n\n* another list"
      "- a\n\n  second paragraph of a\n- b"
      "| a \\| b | `c` |\n|:---:|---|\n| 1 | 2 |"
      "````\n```\ninner\n```\n````"
      "snake_case stays"
      "![a \\[b\\]](i.png) and ![](e.png) in [![logo](l.png) home](u)"
      "**bold ![pic](p.png) bold**\n\n| ![in a cell](c.png) |\n|---|\n| x |"
      "> - quoted\n> - list" ]

let private ids (doc: Doc) (root: int) : (string * int) list =
    [ for a in doc.Items(root, "kids") do
          match a with
          | Ref id -> yield Element.plainText (Info.read doc id), id
          | _ -> () ]

let private idOf (text: string) (all: (string * int) list) : int =
    match all |> List.tryFind (fun (t, _) -> t = text) with
    | Some(_, id) -> id
    | None -> -1

let private loaded (markdown: string) =
    let doc = Doc(1)
    let placed, _ = Info.create doc (MarkdownElement.read markdown)
    doc, placed.Id

let private update (doc: Doc) (root: int) (markdown: string) =
    Info.update doc root (MarkdownElement.read markdown)

let private same (doc: Doc) (root: int) (markdown: string) =
    Element.same (Info.read doc root) (MarkdownElement.read markdown)

let graph =
    testList "Info.Graph" [
        testCase "a picture keeps its source and its description is text" <| fun () ->
            let doc = MarkdownElement.read "See ![the plan](plan.png)."
            let images = Element.fold (fun found e -> if e.Kind = Kind.Image then (Element.str "src" e, Element.plainText e) :: found else found) [] doc
            Expect.equal images [ "plan.png", "the plan" ] "image"
            Expect.equal (Element.plainText doc) "See the plan." "the description is read with the text"
        testCase "headings are named, doubles are numbered, and a reference to nothing is found" <| fun () ->
            let doc = MarkdownElement.read "# The Plan: 2027!\n\n## Steps\n\n## Steps\n\n[a](#the-plan-2027) [b](#steps-1) [c](#gone) [d](https://x.y/#z)"
            Expect.equal (Names.all doc |> List.map fst) [ "the-plan-2027"; "steps"; "steps-1" ] "names"
            Expect.equal (Names.find "#steps-1" doc |> Option.map Element.plainText) (Some "Steps") "found"
            Expect.equal (Names.broken doc |> List.map fst) [ "#gone" ] "broken"
        testCase "a reader of an edited text makes what a new one would, and keeps the blocks that read the same" <| fun () ->
            let reader = MarkdownElement.Reader()
            let read (lines: string[]) = reader.Read(lines, FSharp.Wasm.Markdown.Parser.parseLines lines)
            let first = [| "# Plan"; ""; "one"; ""; "- a"; "- b"; ""; "```"; "x"; "```" |]
            let before = read first
            let typed = Array.copy first
            typed.[2] <- "one and two"
            let after = read typed
            Expect.isTrue (obj.ReferenceEquals(before.Kids.[0], after.Kids.[0]) && obj.ReferenceEquals(before.Kids.[2], after.Kids.[2])) "kept"
            for lines in [ typed; Array.append [| "new"; "" |] typed; typed.[2..]; [| "" |]; first ] do
                Expect.equal (read lines) (MarkdownElement.ofNodes (FSharp.Wasm.Markdown.Parser.parseLines lines)) "as a new one"
        testCase "what is put into a document is read back" <| fun () ->
            let doc, root = loaded plan
            Expect.isTrue (same doc root plan) "the same content"

        testCase "the same text again writes nothing" <| fun () ->
            let doc, root = loaded plan
            let _, applied = update doc root plan
            Expect.equal applied.Patch.Ops.Length 0 "no operation"

        testCase "a word typed into one paragraph of many is one write, and every block keeps its id" <| fun () ->
            let doc, root = loaded plan
            let before = ids doc root
            let _, applied = update doc root (plan.Replace("The end.", "The very end."))
            Expect.equal applied.Patch.Ops.Length 1 "one operation"
            Expect.equal (idOf "The very end." (ids doc root)) (idOf "The end." before) "the paragraph is the one it was"

        testCase "a block put before an edited one does not take its id" <| fun () ->
            let doc, root = loaded "# T\n\nalpha beta gamma\n\nomega"
            let before = ids doc root
            update doc root "# T\n\nsomething new\n\nalpha beta delta gamma\n\nomega" |> ignore
            let after = ids doc root
            Expect.equal (idOf "alpha beta delta gamma" after) (idOf "alpha beta gamma" before) "the edited paragraph keeps its id"
            Expect.isTrue (before |> List.forall (fun (_, id) -> id <> idOf "something new" after)) "the new one has its own"

        testCase "a moved block keeps its id" <| fun () ->
            let doc, root = loaded "first\n\nsecond\n\nthird"
            let before = ids doc root
            let _, applied = update doc root "third\n\nfirst\n\nsecond"
            Expect.equal (ids doc root |> List.map snd) [ idOf "third" before; idOf "first" before; idOf "second" before ] "the same nodes in the new order"
            Expect.equal applied.Patch.Ops.Length 2 "taken out and put in"

        testCase "a step is taken back" <| fun () ->
            let doc, root = loaded plan
            let before = ids doc root
            let _, applied = update doc root "# Other\n\nnothing of the plan"
            doc.Apply applied.Inverse |> ignore
            Expect.isTrue (same doc root plan) "the content is back"
            Expect.equal (ids doc root) before "with the same ids"

        testCase "another replica takes the patches and reads the same" <| fun () ->
            let doc = Doc(1)
            let other = Doc(2)
            let placed, created = Info.create doc (MarkdownElement.read plan)
            other.Apply created.Patch |> ignore
            let _, changed = update doc placed.Id (plan.Replace("- [ ] render", "- [x] render").Replace("# Plan 2027", "# Plan 2028"))
            other.Apply changed.Patch |> ignore
            Expect.isTrue (Element.same (Info.read other placed.Id) (Info.read doc placed.Id)) "both hold the same"

        testCase "a place of the source is a node" <| fun () ->
            let doc = Doc(1)
            let placed, _ = Info.create doc (MarkdownElement.read "# Title\n\nsome **bold** words")
            let at = Info.Placed.at 2 8 placed
            Expect.equal (Element.plainText (Info.read doc at)) "bold" "the run under column 8"
    ]

let markdown =
    testList "Info.Markdown" [
        testCase "what is written is read as the same content" <| fun () ->
            for source in plan :: tricky do
                let once = MarkdownElement.read source
                let written = MarkdownElement.write once
                Expect.isTrue (Element.same (MarkdownElement.read written) once) ("round trip of " + source + " gave " + written)

        testCase "writing what was written changes nothing" <| fun () ->
            for source in plan :: tricky do
                let written = MarkdownElement.write (MarkdownElement.read source)
                Expect.equal (MarkdownElement.write (MarkdownElement.read written)) written source

        testCase "elements built in code are written" <| fun () ->
            let doc =
                Element.node Kind.Doc [] [
                    Element.node Kind.Heading [ "level", Num 2.0 ] [ Element.text "Built" ]
                    Element.node Kind.Paragraph [] [ Element.text "# not a heading" ] ]
            Expect.equal (MarkdownElement.write doc) "## Built\n\n\\# not a heading" "escaped where it has to be"
    ]

let private templates =
    let merge : Merge =
        { Field = fun name -> (match name with "learner" -> Some "Chipo" | "id" -> Some "7" | "second" -> Some "" | _ -> None)
          Table = fun name -> (match name with "fees" -> Some([ "Term", 2.0, false; "Paid", 1.0, true ], [ [ "1"; "50" ] ]) | _ -> None) }
    let read (source: string) = MarkdownElement.read source |> Template.fields
    testList "Info.Template" [
        testCase "a template is written as it was read, its places too" <| fun () ->
            let source = "# Report of {{learner}}\n\n**{{ first_name }}** `{{learner}}` `a {{id}} b` [pay {{learner}}](https://x.example/{{id}})\n\n{{table:fees}}"
            Expect.equal (MarkdownElement.write (read source)) source "round trip"

        testCase "the names of a template, those of an address too, each once" <| fun () ->
            Expect.equal (Template.names (read "{{learner}} [{{learner}}](/{{id}}) {{lerner}} {{table: fees}}")) [ "learner"; "id"; "lerner"; "table:fees" ] "in the order written"
            Expect.equal (Template.unknown merge (read "{{learner}} {{lerner}} {{table:fees}} {{table:none}}")) [ "lerner"; "table:none" ] "the typos"

        testCase "filled: marks stay, addresses too, what says nothing is left out, a table stands where its place was" <| fun () ->
            let source = "**{{learner}}** [pay](/p/{{id}}) {{lerner}}\n\nAlso {{second}}\n\n- {{second}}\n\n{{table:fees}}"
            Expect.equal
                (MarkdownElement.write (Template.fill merge (read source)))
                "**Chipo** [pay](/p/7) {{lerner}}\n\n| Term | Paid |\n| --- | ---: |\n| 1 | 50 |"
                "as a document"
    ]

let private flow =
    // every unit half the size wide
    let host : Flow.Host =
        { Draw = fun _ _ _ -> ValueNone
          Advances = fun _ size s -> [| for i in 0 .. s.Length -> float i * size * 0.5 |]
          Size = fun _ -> ValueNone
          Arrange = fun _ _ _ -> ValueNone }
    let setting : Flow.Setting = { Width = 200.0; Height = 200.0; Margin = 20.0; Size = 10.0; Header = ValueNone; Footer = ValueNone }
    let pages (source: string) = Flow.pages setting host (MarkdownElement.read source)
    let texts (page: Flow.Page) = [ for box in page.Boxes do match box with Flow.Box.Run r -> yield r.Text | _ -> () ]
    let inside (page: Flow.Page) =
        page.Boxes
        |> Array.forall (fun box ->
            let struct (top, bottom) = Flow.bounds box
            top >= 20.0 && bottom <= 180.0)
    let rows = String.concat "\n" [ for i in 1 .. 30 -> "| r" + string i + " | x |" ]
    let chart =
        Element.node Kind.Chart [ "of", Text "plot"; "name", Text "sales"; "alt", Text "Sales by month" ] [
            Element.leaf Kind.Series [ "x", Text "#data!A2:A13"; "y", Text "#gone!B2:B13"; "totals", Text "#lost!C2:C13"; "labels", Text "#yes"; "color", Text "#ff0000" ] ]
    let document (kids: Element list) = Element.node Kind.Doc [] kids
    testList "Info.Flow" [
        testCase "a div of Markdown is columns or a box, and is written back as it was" <| fun () ->
            let source = "::: columns\n::: box round fill=#eef width=2\nLeft\n:::\n\n::: aside\nRight\n:::\n:::"
            let made = MarkdownElement.read source
            let columns = made.Kids.Head
            Expect.equal (columns.Kind, columns.Kids |> List.map (fun k -> k.Kind)) (Kind.Columns, [ Kind.Box; Kind.Box ]) "nested"
            Expect.equal (Element.str "shape" columns.Kids.Head, Element.color "fill" columns.Kids.Head, Element.size "width" 1.0 columns.Kids.Head) ("round", ValueSome 0xEEEEFF, 2.0) "what it says"
            Expect.equal (MarkdownElement.write made) source "as it was"
            for plain in [ "::: box\nnever closed"; ":::\nalone"; "```\n::: box\n```" ] do
                Expect.isFalse ((MarkdownElement.read plain).Kids |> List.exists (fun k -> k.Kind = Kind.Box)) ("no box: " + plain)
            Expect.equal (MarkdownElement.read "::: box\n```\n:::\n```\n:::").Kids.Head.Kids.Head.Kind Kind.Code "a fence hides what would close"

        testCase "columns stand side by side and one under the other where narrow; a box holds its text within its shape" <| fun () ->
            let wide = { setting with Width = 440.0 }
            let runs (setting: Flow.Setting) (source: string) =
                (Flow.pages setting host (MarkdownElement.read source)).[0].Boxes |> Array.choose (function Flow.Box.Run r -> Some(r.Text, r.X, r.Y) | _ -> None)
            let two = "::: columns\n::: box none\nLeft\n:::\n::: box none width=3\nRight\n:::\n:::"
            // 400 wide, 12 between: a quarter and three quarters of 388
            Expect.equal (runs wide two) [| "Left", 20.0, 20.0; "Right", 129.0, 20.0 |] "beside"
            Expect.equal (runs setting two |> Array.map (fun (_, x, _) -> x)) [| 20.0; 20.0 |] "too narrow: under"
            let shaped = (Flow.pages wide host (MarkdownElement.read "::: box ellipse fill=#ff0000\nhi\n:::")).[0].Boxes
            match shaped with
            | [| Flow.Figure(form, frame, paint); Flow.Box.Run r |] ->
                Expect.equal (paint.Fill, paint.Stroke) (ValueSome(Flow.Ink.Rgb 0xFF0000), ValueNone) "filled"
                let struct (top, bottom) = Flow.bounds shaped.[0]
                Expect.equal (top, int (r.Y + r.H * 0.5 + 0.5)) (20.0, int ((top + bottom) * 0.5 + 0.5)) "the text in its middle"
                Expect.equal (form, (Flow.outline form frame).Length, int (r.X + 5.0)) (Flow.Form.Ellipse, 6, 220) "an ellipse, the text centred"
            | other -> failwithf "%d boxes" other.Length

        testCase "a reference names what it points at and a part of it; only what points can be broken" <| fun () ->
            Expect.equal (Names.reference "#data!A2:A13") (ValueSome("data", "A2:A13")) "name and part"
            Expect.equal (Names.reference "data") ValueNone "not a reference"
            let sheet = Element.node Kind.Sheet [ "name", Text "data" ] []
            Expect.equal (Names.find "#data!A2:A13" (document [ sheet; chart ])) (Some sheet) "found"
            Expect.equal (Names.broken (document [ sheet; chart ]) |> List.map fst) [ "#gone!B2:B13"; "#lost!C2:C13" ] "a flag and a colour are no references"

        testCase "a chart is left as an object, or drawn by the host where it stands" <| fun () ->
            let said = document [ Element.node Kind.Paragraph [] [ Element.text "Before" ]; chart ]
            match (Flow.pages setting host said).[0].Boxes |> Array.choose (function Flow.Object(r, e, from) -> Some(r, e.Kind, from.At) | _ -> None) with
            | [| r, kind, at |] -> Expect.equal (kind, at, r.W, r.H) (Kind.Chart, [ 1 ], 160.0, 90.0) "its place and shape"
            | other -> failwithf "%d objects" other.Length
            let draw (_: Element) (w: float) (h: float) =
                let line = [| Flow.MoveTo { X = 0.0; Y = h }; Flow.LineTo { X = w; Y = 0.0 } |]
                ValueSome [| Flow.Shape(line, { Fill = ValueNone; Stroke = ValueSome(Flow.Ink.Rgb 0xFF0000); Width = 2.0 }) |]
            let drawn = (Flow.pages setting { host with Draw = draw } said).[0].Boxes
            match drawn |> Array.pick (function Flow.Shape(s, _) -> Some s | _ -> None) with
            | [| Flow.MoveTo a; Flow.LineTo b |] ->
                Expect.equal (a.X, b.X, a.Y - b.Y) (20.0, 180.0, 90.0) "moved to where the chart is"
                Expect.isTrue (b.Y > 20.0) "under the paragraph"
            | _ -> failwith "not the line as it was drawn"

        testCase "what a drawing writes a little above its own top is on the page, and is no place in the source" <| fun () ->
            let draw (_: Element) (_: float) (_: float) =
                ValueSome [|
                    Flow.Box.Run
                        { X = 0.0; Y = -3.0; H = 10.0; Angle = 0.0; Text = "100"; Face = { Bold = false; Italic = false; Mono = false }; Size = 8.0; Ink = Flow.Ink.Body
                          Strike = false; Link = ""; From = { At = []; Offset = 0; Line = 4; Col = 0 } } |]
            let out = Flow.pages setting { host with Draw = draw } (document [ Element.at 0 0 chart ])
            match out.[0].Boxes with
            | [| Flow.Box.Run r |] -> Expect.equal (r.Text, r.Y, r.From.At, r.From.Line) ("100", 17.0, [ 0 ], -1) "kept, found as the chart, no text of the source"
            | other -> failwithf "%d boxes" other.Length

        testCase "a press on a page leads to the place in the source, and the place back to the page" <| fun () ->
            let out = pages "# Title\n\nDear {{learner}}, you are in."
            match Flow.caret host out 2 5 with
            | ValueSome(page, at) ->
                Expect.equal (page, at.W) (0, 0.0) "on the first page"
                match Flow.hit host out.[0] (at.X + 1.0) (at.Y + at.H * 0.5) with
                | ValueSome source -> Expect.equal (source.Line, source.Col) (2, 5) "the same place"
                | ValueNone -> failwith "nothing there"
            | ValueNone -> failwith "no caret"
            Expect.equal (Flow.caret host out 1 0) ValueNone "a blank line shows nothing"
            Expect.equal (Flow.hit host (pages "").[0] 10.0 10.0) ValueNone "an empty page"

        testCase "a page is a sheet of its own, its frames where they say, over each other" <| fun () ->
            let words (s: string) = Element.node Kind.Paragraph [] [ Element.text s ]
            let frame (x: float) (y: float) (s: string) = Element.node Kind.Frame [ "x", Num x; "y", Num y; "w", Num 60.0 ] [ words s ]
            let slide = Element.node Kind.Page [] [ frame 0.0 100.0 "low"; frame 90.0 10.0 "high" ]
            let out = Flow.pages setting host (document [ words "first"; slide; words "last" ])
            Expect.equal (out |> Array.map texts) [| [ "first" ]; [ "low"; "high" ]; [ "last" ] |] "three sheets"
            let placed = out.[1].Boxes |> Array.choose (function Flow.Box.Run r -> Some(r.X, r.Y, r.From.At) | _ -> None)
            Expect.equal placed [| 20.0, 120.0, [ 1; 0; 0; 0 ]; 110.0, 30.0, [ 1; 1; 0; 0 ] |] "from the margin"

        testCase "a long paragraph is cut between rows, nothing lost, nothing outside the margins" <| fun () ->
            let words = [ for i in 1 .. 200 -> "w" + string i ]
            let out = pages (String.concat " " words)
            Expect.isTrue (out.Length > 1) "more than a page"
            Expect.isTrue (Array.forall inside out) "within the margins"
            let read = [ for page in out do for t in texts page do yield! t.Split(' ') |> Array.filter (fun w -> w <> "") ]
            Expect.equal read words "every word once, in order"

        testCase "a table has its head on every page" <| fun () ->
            let out = pages ("| Name | Value |\n| --- | --- |\n" + rows)
            Expect.isTrue (out.Length > 2) "several pages"
            Expect.isTrue (Array.forall inside out) "within the margins"
            for page in out do
                Expect.equal (List.truncate 2 (texts page)) [ "Name"; "Value" ] "the head first"
            Expect.equal (out |> Array.sumBy (fun p -> texts p |> List.filter (fun t -> t.StartsWith "r") |> List.length)) 30 "every row once"

        testCase "a heading is not left alone at the foot, and a path leads to its element" <| fun () ->
            let out = pages ("one\n\ntwo\n\nthree\n\nfour\n\nfive\n\n## Below\n\nunder it\nand on")
            Expect.equal (texts out.[0] |> List.contains "Below") false "not at the foot"
            Expect.equal (List.head (texts out.[1])) "Below" "at the head of the next page"
            let at = out.[1].Boxes |> Array.pick (function Flow.Box.Run r -> Some r.From.At | _ -> None)
            Expect.equal at [ 5; 0 ] "the text of the sixth block"

        testCase "page numbers at the foot, inside the paper and clear of the text" <| fun () ->
            let words = String.concat " " [ for i in 1 .. 200 -> "w" + string i ]
            let out = Flow.pages (Flow.Setting.numbered setting) host (MarkdownElement.read words)
            out
            |> Array.iteri (fun i page ->
                let runs = [ for box in page.Boxes do match box with Flow.Box.Run r -> yield r | _ -> () ]
                let foot = runs |> List.filter (fun r -> not (r.Text.Contains "w"))
                Expect.equal (foot |> List.map (fun r -> r.Text) |> String.concat "") (string (i + 1) + " / " + string out.Length) "the number of the page"
                Expect.isTrue (foot |> List.forall (fun r -> r.Y + r.H <= 200.0)) "on the paper"
                let last = foot |> List.last
                Expect.equal (last.X + float last.Text.Length * last.Size * 0.5) 180.0 "at the end of the row"
                let lowest = runs |> List.filter (fun r -> r.Text.Contains "w") |> List.map (fun r -> r.Y + r.H) |> List.max
                Expect.isTrue (foot |> List.forall (fun r -> r.Y >= lowest)) "under the text")

        testCase "columns by their parts and their sides, fields as two columns" <| fun () ->
            let cell (align: string) (width: float) (text: string) =
                Element.node Kind.Cell [ "width", FSharp.Wasm.Graph.Num width; "align", FSharp.Wasm.Graph.Text align ] [ Element.text text ]
            let row cells = Element.node Kind.Row [] cells
            let table = Element.node Kind.Table [] [ row [ cell "" 3.0 "What"; cell "end" 1.0 "Sum" ]; row [ cell "" 3.0 "fee"; cell "end" 1.0 "2.50" ] ]
            let boxes (node: Element) = (Flow.block host 10.0 (fun _ -> ValueNone) 160.0 true node).Boxes
            let runs node = [ for box in boxes node do match box with Flow.Box.Run r -> yield r.Text, r.X, r.X + float r.Text.Length * 5.0 | _ -> () ]
            let placed = runs table
            Expect.equal (placed |> List.choose (fun (t, _, right) -> if t = "Sum" || t = "2.50" then Some right else None)) [ 152.0; 152.0 ] "both end where the column ends"
            Expect.equal (placed |> List.pick (fun (t, x, _) -> if t = "Sum" then Some(x > 120.0) else None)) true "the second column has one part of four"
            let item (text: string) = Element.node Kind.Item [] [ Element.node Kind.Paragraph [] [ Element.text text ] ]
            let fields = Element.node Kind.List [ "set", FSharp.Wasm.Graph.Text "fields" ] [ item "Name: Ada"; item "Class: 4b" ]
            let at = runs fields |> List.map (fun (t, x, _) -> t, x)
            Expect.equal (List.map fst at) [ "Name"; "Ada"; "Class"; "4b" ] "label and value"
            Expect.equal (snd at.[1]) (snd at.[3]) "the values under each other"
    ]

let diagrams =
    let source = "::: diagram right\n::: box round name=a\nStart\n:::\n\n::: box diamond name=b\nChecked?\n:::\n\na -> b\nb -> a: no\n:::"
    let said = MarkdownElement.read source
    let diagram = said.Kids.Head
    // the boxes in a row, each link a straight line between the two
    let row : Flow.Arrange =
        fun _ sizes links ->
            let at = sizes |> Array.mapFold (fun x (struct (w, _)) -> ({ X = x; Y = 0.0 } : Flow.Point), x + w + 40.0) 0.0 |> fst
            let centre (i: int) : Flow.Point = let struct (w, h) = sizes.[i] in { X = at.[i].X + w * 0.5; Y = h * 0.5 }
            let width = sizes |> Array.sumBy (fun (struct (w, _)) -> w + 40.0)
            ValueSome { At = at; Ways = [| for struct (a, b) in links -> [| centre a; centre b |] |]; Width = width - 40.0; Height = sizes |> Array.fold (fun m (struct (_, h)) -> max m h) 0.0 }
    let host : Flow.Host =
        { Advances = fun _ size s -> [| for i in 0 .. s.Length -> float i * size * 0.5 |]
          Size = fun _ -> ValueNone
          Draw = fun _ _ _ -> ValueNone
          Arrange = row }
    let setting : Flow.Setting = { Width = 400.0; Height = 400.0; Margin = 20.0; Size = 10.0; Header = ValueNone; Footer = ValueNone }
    let boxes (host: Flow.Host) = (Flow.pages setting host said).[0].Boxes
    let runs (drawn: Flow.Box[]) = drawn |> Array.choose (function Flow.Box.Run r -> Some r | _ -> None)
    testList "diagrams" [
        testCase "boxes and links are read from Markdown and written back" <| fun () ->
            Expect.equal (diagram.Kind, diagram.Kids |> List.map (fun k -> k.Kind)) (Kind.Diagram, [ Kind.Box; Kind.Box; Kind.Edge; Kind.Edge ]) "two of each"
            Expect.equal (DiagramElement.links diagram |> List.map (fun l -> l.From, l.To, Element.plainText l.Edge)) [ 0, 1, ""; 1, 0, "no" ] "by the names of the boxes"
            Expect.equal (MarkdownElement.write said) source "as it was"

        testCase "a link to a box that is not there is reported and not drawn" <| fun () ->
            let said = MarkdownElement.read "::: diagram\n::: box name=a\nStart\n:::\n\na -> gone\n:::"
            Expect.equal (Names.broken said |> List.map fst) [ "#gone" ] "named"
            Expect.equal (DiagramElement.links said.Kids.Head) [] "no link"

        testCase "the host arranges the boxes; their words keep their places in the source" <| fun () ->
            let drawn = boxes host
            Expect.equal (drawn |> Array.sumBy (function Flow.Arrow _ -> 1 | _ -> 0)) 2 "two links"
            Expect.equal (drawn |> Array.sumBy (function Flow.Figure _ -> 1 | _ -> 0)) 2 "two boxes"
            Expect.equal (runs drawn |> Array.map (fun r -> r.Text, r.From.Line)) [| "Start", 2; "Checked?", 6; "no", 10 |] "the words, and where they are written"
            let start, checked' = (runs drawn).[0], (runs drawn).[1]
            Expect.isTrue (start.X < checked'.X && start.X >= 20.0 && checked'.X + 8.0 * 5.0 <= 380.0) "side by side, on the page"

        testCase "a diagram wider than its place is made smaller" <| fun () ->
            let narrow = { setting with Width = 140.0 }
            let drawn = (Flow.pages narrow host said).[0].Boxes
            Expect.isTrue (runs drawn |> Array.forall (fun r -> r.Size < 10.0 && r.X >= 20.0 && r.X <= 120.0)) "smaller, and within the margins"

        testCase "without a layout it is the boxes and a line for each link" <| fun () ->
            let words = boxes { host with Arrange = fun _ _ _ -> ValueNone } |> runs |> Array.map (fun r -> r.Text) |> String.concat ""
            Expect.stringContains words "Start → Checked?" "said"
            Expect.stringContains words "Checked? → Start: no" "with its words"
    ]

let private embeds =
    let read = MarkdownElement.read
    let library (documents: (string * string) list) : EmbedElement.Resolve =
        fun name -> match documents |> List.tryFind (fun (n, _) -> n = name) with Some(_, text) -> ValueSome(read text) | None -> ValueNone
    let words (document: Element) =
        document.Kids |> List.collect (fun block -> (if block.Kind = Kind.Embed then block.Kids else [ block ]) |> List.map Element.plainText)
    let all (document: Element) = Element.plainText document
    let rollout = "# Rollout\n\n## Timeline\n\nFirst of May.\n\n## Risks\n\nNone."
    let page = "Before\n\n::: embed of=The rollout#timeline\n:::\n\nAfter"

    testList "embeds" [
        testCase "an embed is read from Markdown and written back, a name with spaces among them" <| fun () ->
            let source = "::: embed of=The rollout#timeline as=week\n:::"
            let said = (read source).Kids.Head
            Expect.equal (said.Kind, Element.str "of" said, Element.str "as" said, said.Kids.Length) (Kind.Embed, "The rollout#timeline", "week", 0) "a name, no copy"
            Expect.equal (MarkdownElement.write (read source)) source "as it was"
            Expect.equal (read "::: embed of=x\nKept\n:::").Kids.Head.Kind Kind.Box "with text in it, a group"

        testCase "a heading stands for its section, and what came in has no place in this text" <| fun () ->
            let shown = EmbedElement.expand (library [ "The rollout", rollout ]) "plan" (read page)
            Expect.equal (words shown) [ "Before"; "Timeline"; "First of May."; "After" ] "to the next heading of its level"
            let inside = shown.Kids.[1].Kids
            Expect.isTrue (inside |> List.forall (fun e -> e.Origin = ValueNone)) "not of this text"
            Expect.equal (MarkdownElement.write shown) page "written as the name"
            // every unit half the size wide
            let host : Flow.Host =
                { Draw = (fun _ _ _ -> ValueNone); Advances = (fun _ size s -> [| for i in 0 .. s.Length -> float i * size * 0.5 |])
                  Size = (fun _ -> ValueNone); Arrange = fun _ _ _ -> ValueNone }
            let drawn =
                (Flow.pages Flow.Setting.a4 host shown).[0].Boxes |> Array.choose (function Flow.Box.Run r -> Some r | _ -> None)
            let of' (word: string) = drawn |> Array.find (fun r -> r.Text.Contains word)
            Expect.isTrue ((of' "May").From.Line < 0 && (of' "After").From.Line = 5) "drawn, and only what is written here can be pointed at"

        testCase "an edit of the target reaches every document that embeds it" <| fun () ->
            let changed = library [ "The rollout", rollout.Replace("May", "June") ]
            for key in [ "plan"; "summary" ] do
                Expect.stringContains (all (EmbedElement.expand changed key (read page))) "First of June." key

        testCase "documents that embed each other are read to the end and say so" <| fun () ->
            let a, b = "A\n\n::: embed of=b\n:::", "B\n\n::: embed of=a\n:::"
            let shown = all (EmbedElement.expand (library [ "a", a; "b", b ]) "a" (read a))
            Expect.stringContains shown "a (a cycle: not shown again)" "B shows that A is where we came from"
            let own = "## Here\n\n::: embed of=#here\n:::"
            Expect.stringContains (all (EmbedElement.expand (library []) "a" (read own))) "#here (a cycle: not shown again)" "a part that holds its own embed"

        testCase "a reference in what came from another document says which one" <| fun () ->
            let series = Element.leaf Kind.Series [ "x", Text "#data!A2:A13"; "color", Text "#fff" ]
            let chart = Element.node Kind.Chart [ "of", Text "bar" ] [ series ]
            let other = { read "[there](#data)\n\n::: diagram\n::: box name=a\nA\n:::\n\na -> a\n:::" with Kids = chart :: (read "[there](#data)\n\n::: diagram\n::: box name=a\nA\n:::\n\na -> a\n:::").Kids }
            let shown = EmbedElement.expand (fun name -> if name = "b" then ValueSome other else ValueNone) "a" (read "[here](#data)\n\n::: embed of=b\n:::")
            let found (property: string) = Element.fold (fun all e -> match Element.str property e with "" -> all | v -> v :: all) [] shown |> List.rev
            Expect.equal (found "x") [ "b#data!A2:A13" ] "the data"
            Expect.equal (found "link") [ "#data"; "b#data" ] "a link of the host stays"
            Expect.equal (found "color", found "from") ([ "#fff" ], [ "#a" ]) "a colour and a diagram's own link are none"
            Expect.equal (EmbedElement.split "b#data!A2:A13") (struct ("b", "#data!A2:A13")) "for whoever looks it up"

        testCase "what is embedded keeps its names to itself, and what is not there is said" <| fun () ->
            let said = read "::: embed of=other\n:::\n\n## Risks\n\n::: embed of=#gone\n:::"
            let shown = EmbedElement.expand (library [ "other", "## Risks\n\nTheirs" ]) "a" said
            Expect.equal (Names.all shown |> List.map fst) [ "risks" ] "only its own heading"
            Expect.equal (Names.broken said |> List.map fst) [ "#gone" ] "reported"
            Expect.stringContains (all shown) "#gone (not found)" "and said where it stands"

        testCase "an expansion that would double at every step ends" <| fun () ->
            let chain = [ for i in 0 .. 20 -> string i, "::: embed of=" + string (i + 1) + "\n:::\n\n::: embed of=" + string (i + 1) + "\n:::" ]
            let shown = EmbedElement.expand (library chain) "0" (read (snd chain.Head))
            Expect.stringContains (all shown) "too many embeds" "at the limit"
    ]

let history =
    testList "Info.history" [
        testCase "an update made as a step of a Timeline is undone and done again, and the ids stay with what stays" <| fun () ->
            let doc = Doc(1)
            let one = Element.node "page" [ "w", Num 100.0 ] [ Element.leaf "box" [ "x", Num 1.0 ]; Element.leaf "box" [ "x", Num 2.0 ] ]
            let placed, _ = Info.create doc one
            let timeline = Timeline(doc)
            let two = Element.node "page" [ "w", Num 100.0 ] [ Element.leaf "box" [ "x", Num 1.0 ]; Element.leaf "box" [ "x", Num 9.0 ] ]
            let mutable now = placed
            timeline.Do("move", fun tx -> now <- Info.updateIn doc placed.Id two tx) |> ignore
            Expect.isTrue (Element.same (Info.read doc placed.Id) two) "the document holds the change"
            Expect.equal (now.Kids |> List.map (fun k -> k.Id)) (placed.Kids |> List.map (fun k -> k.Id)) "the same nodes"
            Expect.isTrue timeline.CanUndo "it is a step of the history"
            timeline.Undo() |> ignore
            Expect.isTrue (Element.same (Info.read doc placed.Id) one) "undone"
            timeline.Redo() |> ignore
            Expect.isTrue (Element.same (Info.read doc placed.Id) two) "done again"
            Expect.equal timeline.Tape.Length 3 "the tape has the step, its undo and its redo"
    ]

let schema =
    testList "Info.Schema" [
        testCase "a table gives the fields of a kind in order, a new element and nothing for a kind it does not know" <| fun () ->
            let table =
                [ Schema.kind "ui.button" "Button" [ Schema.field "text" "Label" Schema.Line "say what happens"; Schema.field "variant" "Style" (Schema.Choice [ "primary", "Primary"; "ghost", "Ghost" ]) "" ] [ "text", Text "Button" ]
                  Schema.kind "ui.divider" "Divider" [] [] ]
            Expect.equal (Schema.fieldsOf table "ui.button" |> List.map (fun f -> f.Key)) [ "text"; "variant" ] "in order"
            Expect.equal (Schema.fieldsOf table "ui.hologram") [] "no kind, no fields"
            Expect.isTrue (Element.same (Schema.blank table "ui.button") (Element.leaf "ui.button" [ "text", Text "Button" ])) "defaults"
            Expect.equal (Schema.blank table "ui.hologram").Kind "ui.hologram" "an unknown kind is still an element of that kind"
            Expect.equal (Schema.choiceLabel [ "primary", "Primary" ] "primary") (Some "Primary") "a choice shows its text"
        testCase "a property is checked against its field: choices, ranges, flags" <| fun () ->
            let choice = Schema.field "align" "Alignment" (Schema.Choice [ "left", "Left"; "center", "Centre" ]) ""
            let range = Schema.field "size" "Width" (Schema.Range(10, 100, "%")) ""
            let flag = Schema.field "on" "On" Schema.Flag ""
            Expect.equal (Schema.problem choice (Text "left")) None "a choice"
            Expect.isSome (Schema.problem choice (Text "middle")) "not a choice"
            Expect.equal (Schema.problem range (Num 50.0)) None "in range"
            Expect.isSome (Schema.problem range (Num 5.0)) "below"
            Expect.isSome (Schema.problem range (Num 50.5)) "not whole"
            Expect.equal (Schema.problem flag (Bool true)) None "a flag"
            Expect.isSome (Schema.problem flag (Num 1.0)) "a flag is a boolean"
            Expect.equal (Schema.problem range Nil) None "a property that is not there is not wrong"
    ]

let elementJson =
    testList "Info.ElementJson" [
        testCase "an element with every kind of property and nested children is written and read back the same" <| fun () ->
            let e =
                Element.node "page" [ "w", Num 420.0; "name", Text "Sign in"; "on", Bool true; "target", Ref 7 ]
                    [ Element.leaf "box" [ "x", Num 1.5; "text", Text "a \"quoted\" line\nand ünï" ]
                      Element.node "row" [] [ Element.leaf "cell" [ "n", Num -0.25 ] ] ]
            let text = Json.stringify (ElementJson.toJson e)
            match Json.parse text with
            | Ok j -> Expect.isTrue (Element.same (ElementJson.ofJson j) e) "the same element"
            | Error m -> failwith m
        testCase "what is not an element of the format reads as an empty one, and a property of another shape is none" <| fun () ->
            Expect.equal (ElementJson.ofJson (JObj [])).Kind "" "no kind"
            let odd = ElementJson.ofJson (JObj [ "kind", JStr "x"; "props", JObj [ "a", JArr []; "b", JNum 1.0 ] ])
            Expect.equal odd.Props [ "b", Num 1.0 ] "an array is no property"
    ]

let suites = [ graph; history; schema; elementJson; markdown; templates; flow; diagrams; embeds ]
