/// A document as a web page of its own: one file, its style in its head, no script.  Columns wrap on a narrow screen, boxes keep their shapes; what a page cannot draw (a chart) says what it is.
[<RequireQualifiedAccess>]
module FSharp.Wasm.Documents.HtmlWrite

open System
open FSharp.Wasm.Graph
open FSharp.Wasm.Info
open FSharp.Wasm.Ui

let private el = Html.el
let private text = Html.text

/// An address a page may lead to: relative, or of a scheme that runs nothing.  A browser reads a scheme through spaces and control characters, so they are taken out before it is judged.
let private safe (schemes: string list) (address: string) : bool =
    let bare = String [| for c in address do if c > ' ' then yield Char.ToLowerInvariant c |]
    let colon = bare.IndexOf ':'
    let other = bare.IndexOfAny [| '/'; '?'; '#' |]
    colon < 0 || (other >= 0 && other < colon) || schemes |> List.exists (fun s -> bare.StartsWith s)

let private Links = [ "http:"; "https:"; "mailto:"; "tel:" ]
let private Pictures = [ "http:"; "https:"; "data:image/" ]

let private css =
    "body{font:16px/1.6 system-ui,sans-serif;max-width:48rem;margin:2rem auto;padding:0 1rem;color:#1b1f24;background:#fff}"
    + "h1,h2{border-bottom:1px solid #d0d7de;padding-bottom:.2em}img{max-width:100%}a{color:#0563c1}"
    + "pre{background:#f2f2f4;padding:.8em 1em;overflow:auto;border-radius:6px}code{font-family:ui-monospace,monospace;font-size:.9em}"
    + "blockquote{margin:0;padding-left:1em;border-left:4px solid #d0d7de;color:#57606a}"
    + "table{border-collapse:collapse}th,td{border-bottom:1px solid #d0d7de;padding:.3em .8em;text-align:left;vertical-align:top}"
    + ".columns{display:flex;flex-wrap:wrap;gap:1.2em;align-items:flex-start;margin:1em 0}.columns>*{min-width:12em;flex-basis:0}.columns>*>:first-child,.box>:first-child,.in>:first-child{margin-top:0}"
    + ".columns>*>:last-child,.box>:last-child,.in>:last-child{margin-bottom:0}.box{margin:1em 0;box-sizing:border-box}.columns>.box{margin:0}"
    + ".shaped{position:relative;text-align:center}.shaped>svg{position:absolute;inset:0;width:100%;height:100%}.shaped>.in{position:relative}"
    + "input[type=checkbox]{margin:0 .5em 0 0}li.task{list-style:none;margin-left:-1.4em}.sign{border-top:1px solid #1b1f24;width:18em;margin-top:3em;color:#57606a}.page{position:relative;min-height:40em}"

let private hex (color: int) =
    "#" + String [| for shift in [ 20; 16; 12; 8; 4; 0 ] -> "0123456789abcdef".[(color >>> shift) &&& 15] |]

let private style (parts: (string * string) list) =
    match parts |> List.map (fun (name, value) -> name + ":" + value) with
    | [] -> []
    | all -> [ "style", String.concat ";" all ]

let private aligned (e: Element) =
    match Element.str "align" e with
    | "end" -> style [ "text-align", "right" ]
    | "middle" -> style [ "text-align", "center" ]
    | _ -> []

let private inline' (e: Element) : Node =
    match e.Kind with
    | Kind.Break -> if Element.flag "hard" e then el "br" [] [] else text " "
    | Kind.Image ->
        let src = Element.str "src" e
        if safe Pictures src then el "img" [ "src", src; "alt", Element.plainText e ] [] else text (Element.plainText e)
    | _ ->
        let wrap (flag: string) (tag: string) (inner: Node) = if Element.flag flag e then el tag [] [ inner ] else inner
        text (Element.plainText e) |> wrap "code" "code" |> wrap "italic" "em" |> wrap "bold" "strong" |> wrap "strike" "del"

/// Runs that lead to the same place stand in one link.
let private inlines (kids: Element list) : Node list =
    let link (e: Element) = Element.str "link" e
    List.foldBack (fun (e: Element) (groups: (string * Element list) list) ->
        match groups with
        | (at, run) :: rest when at = link e -> (at, e :: run) :: rest
        | _ -> (link e, [ e ]) :: groups) kids []
    |> List.collect (fun (at, run) ->
        let nodes = List.map inline' run
        if at <> "" && safe Links at then [ el "a" [ "href", at ] nodes ] else nodes)

let rec private block (ids: Map<string, string>) (e: Element) : Node list =
    let all (kids: Element list) = List.collect (block ids) kids
    match e.Kind with
    | Kind.Heading ->
        let id = match Map.tryFind (Element.plainText e) ids with Some name -> [ "id", name ] | None -> []
        [ el ("h" + string (max 1 (min 6 (Element.int "level" 1 e)))) (id @ aligned e) (inlines e.Kids) ]
    | Kind.Paragraph -> [ el "p" (aligned e) (inlines e.Kids) ]
    | Kind.Code ->
        let language = Element.str "language" e
        [ el "pre" [] [ el "code" (if language = "" then [] else [ "class", "language-" + language ]) [ text (Element.plainText e) ] ] ]
    | Kind.FrontMatter -> []
    | Kind.Quote -> [ el "blockquote" [] (all e.Kids) ]
    | Kind.List when Element.str "set" e = "fields" ->
        [ el "dl" []
            [ for item in e.Kids do
                  let whole = Element.plainText item
                  let at = whole.IndexOf ": "
                  if at < 0 then yield el "dd" [] [ text whole ]
                  else
                      yield el "dt" [] [ el "strong" [] [ text (whole.Substring(0, at)) ] ]
                      yield el "dd" [] [ text (whole.Substring(at + 2)) ] ] ]
    | Kind.List ->
        let start = match Element.prop "start" e with Num n -> int n | _ -> -1
        let item (i: Element) =
            // a paragraph of its own in an item is the item's text
            let content =
                match i.Kids with
                | first :: rest when first.Kind = Kind.Paragraph -> inlines first.Kids @ all rest
                | kids -> all kids
            match Element.prop "task" i with
            | Bool on -> el "li" [ "class", "task" ] (el "input" ([ "type", "checkbox"; "disabled", "" ] @ (if on then [ "checked", "" ] else [])) [] :: content)
            | _ -> el "li" [] content
        [ el (if start < 0 then "ul" else "ol") (if start > 1 then [ "start", string start ] else []) (List.map item e.Kids) ]
    | Kind.Table ->
        let row (tag: string) (r: Element) = el "tr" [] [ for c in r.Kids -> el tag (aligned c) (inlines c.Kids) ]
        match e.Kids with
        | [] -> []
        | head :: rows -> [ el "table" [] [ el "thead" [] [ row "th" head ]; el "tbody" [] (List.map (row "td") rows) ] ]
    | Kind.Columns ->
        let column (kid: Element) =
            let share = match Element.prop "width" kid with Num n when n > 0.0 -> n | _ -> 1.0
            el "div" (style [ "flex-grow", Atom.toText (Num share) ]) (block ids kid)
        [ el "div" [ "class", "columns" ] (List.map column e.Kids) ]
    | Kind.Box -> [ boxed ids e ]
    | Kind.Diagram -> all (DiagramElement.flat e)
    | Kind.Rule when Element.str "set" e = "space" -> [ el "p" [] [ el "br" [] [] ] ]
    | Kind.Rule when Element.str "set" e = "sign" -> [ el "div" [ "class", "sign" ] (inlines e.Kids) ]
    | Kind.Rule -> [ el "hr" [] [] ]
    | Kind.Chart -> [ el "figure" [] [ el "figcaption" [] [ text (match Element.str "alt" e with "" -> "chart" | alt -> alt) ] ] ]
    | Kind.Page -> [ el "section" [ "class", "page" ] (all e.Kids) ]
    | Kind.Frame ->
        let at (name: string) = Atom.toText (Num(Element.size name 0.0 e)) + "pt"
        let width = if Element.prop "w" e = Nil then [] else [ "width", at "w" ]
        [ el "div" (style ([ "position", "absolute"; "left", at "x"; "top", at "y" ] @ width)) (all e.Kids) ]
    | Kind.Text
    | Kind.Break
    | Kind.Image
    | Kind.Field -> inlines [ e ]
    | _ -> all e.Kids

and private boxed (ids: Map<string, string>) (e: Element) : Node =
    let shape = Element.str "shape" e
    let content = List.collect (block ids) e.Kids
    let named = match Element.str "class" e with "" -> "" | name -> " " + name
    let fill = match Element.color "fill" e with ValueSome c -> ValueSome(hex c) | ValueNone -> ValueNone
    let stroke =
        match Element.color "stroke" e with
        | ValueSome c -> hex c
        | ValueNone -> if fill.IsSome then "none" else "#d0d7de"
    let line = Atom.toText (Num(Element.size "line" 1.0 e)) + "px"
    let high = if Element.prop "height" e = Nil then [] else [ "min-height", Atom.toText (Num(Element.size "height" 0.0 e)) + "pt" ]
    let pad = if Element.prop "pad" e = Nil then ValueNone else ValueSome(Atom.toText (Num(Element.size "pad" 0.0 e)) + "pt")
    match shape with
    | "none" -> el "div" ([ "class", "box" + named ] @ style high) content
    | "ellipse"
    | "diamond" ->
        let paint = [ "fill", (match fill with ValueSome c -> c | ValueNone -> "none"); "stroke", stroke; "stroke-width", line; "vector-effect", "non-scaling-stroke" ]
        let outline =
            if shape = "ellipse" then el "ellipse" ([ "cx", "50"; "cy", "50"; "rx", "49.5"; "ry", "49.5" ] @ paint) []
            else el "polygon" (("points", "50,0.5 99.5,50 50,99.5 0.5,50") :: paint) []
        el "div" ([ "class", "box shaped" + named ] @ style high)
            [ el "svg" [ "viewBox", "0 0 100 100"; "preserveAspectRatio", "none"; "aria-hidden", "true" ] [ outline ]
              el "div" ([ "class", "in" ] @ style [ "padding", (if shape = "ellipse" then "14%" else "24%") ]) content ]
    | _ ->
        let frame =
            [ if stroke <> "none" then yield "border", line + " solid " + stroke
              match fill with
              | ValueSome c -> yield "background", c
              | ValueNone -> ()
              if shape = "round" then yield "border-radius", "10px"
              yield "padding", (match pad with ValueSome p -> p | ValueNone -> ".8em 1em") ]
        el "div" ([ "class", "box" + named ] @ style (frame @ high)) content

/// The page of a document, `title` in its head.
let page (title: string) (document: Element) : string =
    let ids = Names.placed document |> List.map (fun (name, _, e) -> Element.plainText e, name) |> Map.ofList
    let head =
        el "head" []
            [ el "meta" [ "charset", "utf-8" ] []
              el "meta" [ "name", "viewport"; "content", "width=device-width, initial-scale=1" ] []
              el "title" [] [ text title ]
              el "style" [] [ Html.raw css ] ]
    let body = match document.Kind with Kind.Doc -> List.collect (block ids) document.Kids | _ -> block ids document
    "<!doctype html>\n" + Html.render Target.Web (el "html" [] [ head; el "body" [] body ])
