/// An embed holds the name of what is shown at its place, never a copy: `of` is `#name` (the same document), `document` or `document#name`, `as` which view of it where there is more than one.  What a
/// document keeps has no kids; `expand` gives them what the names lead to, for whoever draws or writes it.
module FSharp.Wasm.Info.EmbedElement

open FSharp.Wasm.Graph

/// The document of a name, when there is one: the application's to say (a `Store` key, a server).  Core knows no storage.
type Resolve = string -> Element voption

/// The most targets one expansion reads: a document that embeds another twice, which does the same, and so on, doubles at every step.
[<Literal>]
let Limit = 256

/// What `of` leads to: the document ("" for the one the embed stands in) and the name in it ("" for all of it).
let target (embed: Element) : struct (string * string) =
    let text = Element.str "of" embed
    match text.IndexOf '#' with
    | -1 -> struct (text, "")
    | at -> struct (text.Substring(0, at), text.Substring(at + 1))

/// A reference of an expanded document as the document it points into ("" for the expanded one) and the `#name!part` in it (`Names.reference`).
let split (reference: string) : struct (string * string) =
    match reference.IndexOf '#' with
    | -1 -> struct ("", reference)
    | at -> struct (reference.Substring(0, at), reference.Substring at)

/// What came from another document says so where it points (`#data!A2:A13` becomes `key#data!A2:A13`), or it would be looked up in the one it is shown in.  A diagram's links are between its own boxes.
let private from (doc: string) (e: Element) : (string * Atom) list =
    if e.Kind = Kind.Edge then e.Props
    else
        let pointing = Names.pointing e
        e.Props
        |> List.map (fun (name, value) ->
            match value with
            | Text text when text.StartsWith "#" && List.contains name pointing -> name, Text(doc + text)
            | _ -> name, value)

/// What a name stands for, each block with its place: a heading is its section, no name is the whole document without its front matter.
let private part (name: string) (source: Element) : (int list * Element) list =
    if name = "" then
        if source.Kind <> Kind.Doc then [ [], source ]
        else source.Kids |> List.mapi (fun i kid -> [ i ], kid) |> List.filter (fun (_, kid) -> kid.Kind <> Kind.FrontMatter)
    else
        match Names.placed source |> List.tryFind (fun (n, _, _) -> n = name) with
        | None -> []
        | Some(_, place, e) when e.Kind <> Kind.Heading || place.IsEmpty -> [ place, e ]
        | Some(_, place, heading) ->
            let above = List.take (place.Length - 1) place
            let parent = above |> List.fold (fun (node: Element) i -> List.item i node.Kids) source
            let start = List.last place
            let level = Element.int "level" 1 heading
            let rest = parent.Kids |> List.skip (start + 1) |> List.takeWhile (fun k -> k.Kind <> Kind.Heading || Element.int "level" 1 k > level)
            (heading :: rest) |> List.mapi (fun i e -> above @ [ start + i ], e)

let private within (place: int list) (at: int list) = place.Length <= at.Length && List.take place.Length at = place

/// A line in place of what is not shown.
let private says (embed: Element) (link: string) (why: string) : Element =
    let words = [ "text", Text(Element.str "of" embed + " (" + why + ")") ] @ (if link = "" then [] else [ "link", Text link ])
    Element.node Kind.Paragraph [] [ Element.leaf Kind.Text words ]

/// The document `key` with every embed filled with what it names, embeds in that filled too.  A target that is on its own path already is not filled again: the place says that it is a cycle
/// (a part that holds the embed that names it among them).  What came in has no place in this text (`Origin` none), and its names stay its own (`Names`).
let expand (resolve: Resolve) (key: string) (document: Element) : Element =
    let mutable left = Limit
    // `inside`: the targets the walk is in, by document and name; `at`: the place of `e` in the document `doc`, whose whole is `root`
    let rec walk (doc: string) (root: Element) (inside: Set<string * string>) (at: int list) (copied: bool) (e: Element) : Element =
        let kids =
            if e.Kind = Kind.Embed then shown doc root inside at e
            else e.Kids |> List.mapi (fun i kid -> walk doc root inside (at @ [ i ]) copied kid)
        { e with Kids = kids; Props = (if doc = key then e.Props else from doc e); Origin = (if copied then ValueNone else e.Origin) }

    and shown (doc: string) (root: Element) (inside: Set<string * string>) (at: int list) (embed: Element) : Element list =
        let struct (other, name) = target embed
        let other = if other = "" then doc else other
        let cycle () = [ says embed (if other = key && name <> "" then "#" + name else "") "a cycle: not shown again" ]
        if inside.Contains((other, name)) then cycle ()
        else
            let source = if other = doc then ValueSome root elif other = key then ValueSome document else resolve other
            match source with
            | ValueNone -> [ says embed "" "not found" ]
            | ValueSome source ->
                match part name source with
                | [] -> [ says embed "" "not found" ]
                | parts when other = doc && parts |> List.exists (fun (place, _) -> within place at) -> cycle ()
                | _ when left = 0 -> [ says embed "" "not shown: too many embeds" ]
                | parts ->
                    left <- left - 1
                    let inside = inside.Add((other, name))
                    parts |> List.map (fun (place, e) -> walk other source inside place true e)

    walk key document (Set.singleton (key, "")) [] false document
