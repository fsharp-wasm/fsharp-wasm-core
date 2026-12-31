/// The tests of FSharp.Wasm.Markdown: blocks, inline styles and, what the library is for, the source positions.
module FSharp.Wasm.Libs.MarkdownTests

open Wasmecto
open FSharp.Wasm.Markdown

/// The blocks as one line: kind, lines, text with its styles.
let private style (r: Run) =
    let t = r.Text
    let t = if r.Style.Code then "`" + t + "`" else t
    let t = if r.Style.Bold then "*" + t + "*" else t
    let t = if r.Style.Italic then "/" + t + "/" else t
    let t = if r.Style.Strike then "~" + t + "~" else t
    let t = if r.Style.Image <> "" then "!" + t + "(" + r.Style.Image + ")" else t
    if r.Style.Link <> "" then "[" + t + "->" + r.Style.Link + "]" else t

let private text (runs: Run list) = runs |> List.map style |> String.concat ""

let rec private show (nodes: Node list) : string =
    nodes |> List.map block |> String.concat " | "

and private block (n: Node) =
    let span = string n.First + "-" + string n.Last
    match n.Block with
    | Heading(l, t) -> "h" + string l + "@" + span + " " + text t
    | Paragraph t -> "p@" + span + " " + text t
    | Code(lang, lines, _) -> "code:" + lang + "@" + span + " " + String.concat "/" lines
    | Quote c -> "quote@" + span + " (" + show c + ")"
    | Div(info, c) -> "div:" + info + "@" + span + " (" + show c + ")"
    | List(start, items) ->
        (match start with Some s -> "ol" + string s | None -> "ul") + "@" + span + " "
        + (items
           |> List.map (fun i ->
               "<" + (match i.Task with Some true -> "x " | Some false -> "o " | None -> "") + show i.Children + ">")
           |> String.concat "")
    | Table(_, header, rows) ->
        "table@" + span + " " + String.concat "," (List.map text header) + " : "
        + (rows |> List.map (fun r -> String.concat "," (List.map text r)) |> String.concat ";")
    | Rule -> "hr@" + span
    | FrontMatter l -> "front@" + span + " " + String.concat "/" l

let private parse (s: string) = show (Parser.parse s)

/// Every run stands where it says: the source at its position reads as its text (soft breaks are spaces at the end of a line).
let private positionsHold (s: string) =
    let lines = s.Split('\n')
    let rec runsOf (nodes: Node list) : Run list =
        nodes
        |> List.collect (fun n ->
            match n.Block with
            | Heading(_, t) | Paragraph t -> t
            | Quote c -> runsOf c
            | List(_, items) -> items |> List.collect (fun i -> runsOf i.Children)
            | Table(_, header, rows) -> List.concat header @ (rows |> List.collect List.concat)
            | _ -> [])
    runsOf (Parser.parse s)
    |> List.forall (fun r ->
        r.Text = "\n" || r.Text = " "
        || (r.Col + r.Text.Length <= lines.[r.Line].Length && lines.[r.Line].Substring(r.Col, r.Text.Length) = r.Text))

let private sample =
    "# Plan **one**\n\nThe _goal_ is `speed`, see [docs](http://d \"D\")\nand ~~not~~ size.\n\n- [x] a\n- [ ] b\n  wrapped\n\n  1. nested **x**\n\n> quoted\nlazy line\n\n| a | b |\n|:--|--:|\n| 1 | `|` |\n\n```fs\nlet x = 1\n```\n"

let blocks =
    testList "Markdown blocks" [
        testCase "headings, both ways, and rules" <| fun () ->
            Expect.equal (parse "## Two ##\n\nOne\n===\n\n---\n\n#no") "h2@0-0 Two | h1@2-3 One | hr@5-5 | p@7-7 #no" "headings"
        testCase "paragraphs, soft and hard breaks" <| fun () ->
            Expect.equal (parse "a\nb  \nc\\\nd") "p@0-3 a b  \nc\nd" "breaks"
        testCase "lists with tasks, lazy lines and nesting" <| fun () ->
            Expect.equal (parse "- [x] a\n- [ ] b\nc\n  - d\n\n3. e") "ul@0-3 <x p@0-0 a><o p@1-2 b c | ul@3-3 <p@3-3 d>> | ol3@5-5 <p@5-5 e>" "lists"
        testCase "quotes hold blocks" <| fun () ->
            Expect.equal (parse "> # t\n> - a\nrest") "quote@0-2 (h1@0-0 t | ul@1-2 <p@1-2 a rest>)" "quote"
        testCase "fenced and indented code, an open fence runs to the end" <| fun () ->
            Expect.equal (parse "```sh\n# no heading\n```\n\n    i = 1\n\n~~~\nx") "code:sh@0-2 # no heading | code:@4-4 i = 1 | code:@6-7 x" "code"
        testCase "tables, and a bar inside code does not split" <| fun () ->
            Expect.equal (parse "a|b\n-|-\n1|`x|y`\n2\n") "table@0-2 a,b : 1,`x|y` | p@3-3 2" "table"
        testCase "a rule is three of one mark and spaces, nothing else" <| fun () ->
            Expect.equal (parse "***\n___\n - - -\n\n--\n\n*-*\n\n** x") "hr@0-0 | hr@1-1 | hr@2-2 | p@4-4 -- | p@6-6 /-/ | p@8-8 ** x" "rules"
        testCase "front matter" <| fun () ->
            Expect.equal (parse "---\nt: 1\n---\nx") "front@0-2 t: 1 | p@3-3 x" "front"
    ]

let inlines =
    testList "Markdown inline" [
        testCase "emphasis, nesting and delimiters that do not close" <| fun () ->
            Expect.equal (parse "**a *b* c** ***d*** 2 * 3 **e") "p@0-0 *a */*b*/* c* /*d*/ 2 * 3 **e" "emphasis"
        testCase "underscores inside words stay" <| fun () ->
            Expect.equal (parse "snake_case_name _it_") "p@0-0 snake_case_name /it/" "underscore"
        testCase "links, images, autolinks and escapes" <| fun () ->
            Expect.equal (parse "[a](u) ![b](i.png) <http://x> https://y.z/p. \\*no\\*") "p@0-0 [a->u] !b(i.png) [http://x->http://x] [https://y.z/p->https://y.z/p]. *no*" "links"
        testCase "a picture is one run, also without a description and inside a link" <| fun () ->
            Expect.equal (parse "![](e.png) ![a *b* c](i.png) [![logo](l.png)](u)") "p@0-0 !(e.png) !a b c(i.png) [!logo(l.png)->u]" "pictures"
        testCase "what starts in the middle of plain text is found" <| fun () ->
            Expect.equal (parse "hi http://a.b, ohttp://c h! [x](y)z<http://d>e") "p@0-0 hi [http://a.b->http://a.b], ohttp://c h! [x->y]z[http://d->http://d]e" "found"
        testCase "code spans keep their content" <| fun () ->
            Expect.equal (parse "``a ` b`` `**c**` ` lone") "p@0-0 `a ` b` `**c**` ` lone" "code"
    ]

let positions =
    testList "Markdown positions" [
        testCase "every run stands in the source where it says" <| fun () ->
            Expect.isTrue (positionsHold sample) "sample"
        testCase "the section of a line" <| fun () ->
            let outline = Outline.headings (Parser.parse "# A\n## B\ntext\n## C\nmore\n# D\nx")
            Expect.equal (Outline.path outline 2) [ "A"; "B" ] "under B"
            Expect.equal (Outline.path outline 4) [ "A"; "C" ] "under C"
            Expect.equal (Outline.path outline 6) [ "D" ] "under D"
        testCase "random text never loops or throws, and positions hold" <| fun () ->
            let alphabet = [| "a"; "b "; "*"; "_"; "`"; "~"; "["; "]"; "("; ")"; "!"; "<"; ">"; "#"; "-"; " "; "\n"; "|"; "\\"; "1. "; "http://" |]
            let mutable seed = 7
            let next (n: int) =
                seed <- (seed * 1103515245 + 12345) &&& 0x7fffffff
                (seed >>> 8) % n
            let mutable ok = true
            for _ in 1 .. 1500 do
                let s = String.concat "" [ for _ in 1 .. next 40 -> alphabet.[next alphabet.Length] ]
                Parser.parse s |> ignore
                if not (positionsHold s) then ok <- false
            Expect.isTrue ok "positions"
    ]

let suites = [ blocks; inlines; positions ]
