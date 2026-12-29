/// The tests of FSharp.Wasm.Info: a document read into elements, kept as nodes, and read again as it changes: the ids stay with what stays, a small edit is a small patch, and every step can be
/// taken back.  With them the Markdown reader and writer of the elements.
module FSharp.Wasm.Libs.InfoTests

open Wasmecto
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

let suites = [ graph; markdown; templates ]
