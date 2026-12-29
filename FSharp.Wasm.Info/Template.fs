namespace FSharp.Wasm.Info

open System.Text
open FSharp.Wasm.Graph

/// What a template is filled from: a value by its name, and a table by its name; None for a name there is none of.
type Merge =
    { Field: string -> string option
      /// the columns (header, relative width, whether they hold figures) and the rows
      Table: string -> ((string * float * bool) list * string list list) option }

/// A document with places for values: `{{name}}` or `{{table:name}}` in its text, read by `Template.fields` into `field` elements (`key`, `table`, and the text as it was written, so that any
/// writer gives it back).  `fill` puts the values in: a name the merge does not know stays to be seen, and a block whose fields are all empty is left out, so that one template serves the learner
/// with a second guardian and the one without.
[<RequireQualifiedAccess>]
module Template =

    [<Literal>]
    let private tablePrefix = "table:"

    /// The text cut at its places: each piece as it is written, with the name it asks for when it is one.
    let private segments (text: string) : struct (string * string voption) list =
        let rec cut (at: int) =
            let opening = text.IndexOf("{{", at)
            let closing = if opening < 0 then -1 else text.IndexOf("}}", opening + 2)
            if closing < 0 then (if at < text.Length then [ struct (text.Substring at, ValueNone) ] else [])
            else
                let place = struct (text.Substring(opening, closing + 2 - opening), ValueSome(text.Substring(opening + 2, closing - opening - 2).Trim()))
                let rest = place :: cut (closing + 2)
                if opening > at then struct (text.Substring(at, opening - at), ValueNone) :: rest else rest
        cut 0

    let private nameOf (field: Element) : string =
        (if Element.flag "table" field then tablePrefix else "") + Element.str "key" field

    /// The properties that are text and may ask for a value: where a link leads, where a picture is.
    let private addressed (name: string) = name = "link" || name = "src"

    let private marks (e: Element) = e.Props |> List.filter (fun (n, _) -> n <> "text")

    /// Runs of one line that look alike are one, so that a name the reader cut apart is whole again.
    let rec private joined (kids: Element list) : Element list =
        match kids with
        | a :: b :: rest when a.Kind = Kind.Text && b.Kind = Kind.Text && marks a = marks b
                              && (match a.Origin, b.Origin with ValueSome x, ValueSome y -> x.Line = y.Line | _ -> true) ->
            let both = Element.node Kind.Text (("text", Text(Element.str "text" a + Element.str "text" b)) :: marks a) []
            joined ({ both with Origin = a.Origin } :: rest)
        | a :: rest -> a :: joined rest
        | [] -> []

    let private split (e: Element) : Element list =
        let text = Element.str "text" e
        if not (text.Contains "{{") then [ e ]
        else
            let piece (offset: int) (made: Element) =
                match e.Origin with
                | ValueSome o -> { made with Origin = ValueSome { o with Col = o.Col + offset } }
                | ValueNone -> made
            segments text
            |> List.mapFold (fun offset (struct (written: string, name)) ->
                let run = Element.node Kind.Text (("text", Text written) :: marks e) []
                let made =
                    match name with
                    | ValueNone -> run
                    | ValueSome name ->
                        let isTable = name.StartsWith tablePrefix
                        let key = if isTable then name.Substring(tablePrefix.Length).Trim() else name
                        Element.node Kind.Field (("key", Text key) :: ("table", (if isTable then Bool true else Nil)) :: marks e) [ piece offset run ]
                piece offset made, offset + written.Length) 0
            |> fst

    /// The text of the paragraphs of a list item, as written.
    let private said (item: Element) : string =
        item.Kids |> List.choose (fun k -> if k.Kind = Kind.Paragraph then Some(Element.plainText k) else None) |> String.concat "\n"

    /// An item written as "Label: value".
    let private isLabelled (item: Element) : bool =
        let text = said item
        let at = text.IndexOf ": "
        (at > 0 && at < 40) || (text.EndsWith ":" && text.Length < 40)

    /// The template that a document is: its places as `field` elements, and a list that is all "Label: value" marked to be set as labelled values.
    let rec fields (e: Element) : Element =
        if e.Kind = Kind.Field then e
        else
            let kids = joined e.Kids |> List.collect (fun k -> if k.Kind = Kind.Text then split k else [ fields k ])
            if e.Kind = Kind.List && not e.Kids.IsEmpty && List.forall isLabelled e.Kids then
                { Element.node e.Kind (("set", Text "fields") :: e.Props) kids with Origin = e.Origin }
            else { e with Kids = kids }

    /// The names a template asks for, in the order they are written, each once; a table's as "table:name".
    let names (template: Element) : string list =
        template
        |> Element.fold (fun found e ->
            let inAddress =
                e.Props
                |> List.collect (fun (n, v) -> if addressed n then segments (Atom.toText v) |> List.choose (fun (struct (_, name)) -> ValueOption.toOption name) else [])
            let own = if e.Kind = Kind.Field then [ nameOf e ] else []
            List.rev (own @ inAddress) @ found) []
        |> List.rev
        |> List.distinct

    /// The names a template asks for that the merge has nothing for: a mistyped field, shown to whoever writes the template.
    let unknown (merge: Merge) (template: Element) : string list =
        names template
        |> List.filter (fun name ->
            if name.StartsWith tablePrefix then (merge.Table(name.Substring(tablePrefix.Length).Trim())).IsNone
            else (merge.Field name).IsNone)

    /// What filling has found so far: whether anything was asked for, and whether any of it had something to say.
    [<Struct>]
    type private Heard = { Asked: bool; Told: bool }

    let private quiet = { Asked = false; Told = false }
    let private both (a: Heard) (b: Heard) = { Asked = a.Asked || b.Asked; Told = a.Told || b.Told }
    let private mute (h: Heard) = h.Asked && not h.Told

    /// A text with its places filled.
    let private fillText (merge: Merge) (text: string) : struct (string * Heard) =
        if not (text.Contains "{{") then struct (text, quiet)
        else
            let out = StringBuilder()
            let heard =
                segments text
                |> List.fold (fun heard (struct (written: string, name)) ->
                    match name with
                    | ValueNone ->
                        out.Append(written) |> ignore
                        heard
                    | ValueSome name ->
                        let value = merge.Field name
                        out.Append(defaultArg value written) |> ignore
                        both heard { Asked = true; Told = value <> Some "" }) quiet
            struct (out.ToString(), heard)

    let private tableElement (columns: (string * float * bool) list) (rows: string list list) : Element =
        let row (cells: string list) =
            Element.node Kind.Row []
                (cells |> List.mapi (fun i value ->
                    let width, figure = match List.tryItem i columns with Some(_, w, f) -> w, f | None -> 1.0, false
                    Element.node Kind.Cell [ "width", Num width; "align", (if figure then Text "end" else Nil) ] [ Element.text value ]))
        Element.node Kind.Table [] (row (columns |> List.map (fun (title, _, _) -> title)) :: List.map row rows)

    /// The table a paragraph stands for, when a place for one is all it says.
    let private tableFor (merge: Merge) (e: Element) =
        let isBlank (k: Element) = k.Kind = Kind.Break || (k.Kind = Kind.Text && (Element.str "text" k).Trim() = "")
        match e.Kids |> List.filter (isBlank >> not) with
        | [ field ] when field.Kind = Kind.Field && Element.flag "table" field -> merge.Table(Element.str "key" field)
        | _ -> None

    let private isEmpty (kids: Element list) =
        kids |> List.forall (fun k -> k.Kind = Kind.Break || (k.Kind = Kind.Text && (Element.str "text" k).Trim() = ""))

    /// What an element becomes (nothing when it is left out), and what was heard in it.
    let rec private filled (merge: Merge) (e: Element) : struct (Element list * Heard) =
        let addressedProps =
            e.Props |> List.map (fun (n, v) -> if addressed n then let struct (s, _) = fillText merge (Atom.toText v) in n, Text s else n, v)
        let e = { e with Props = addressedProps }
        let inside () =
            let results = e.Kids |> List.map (filled merge)
            let kids = results |> List.collect (fun (struct (made, _)) -> made)
            struct (kids, results |> List.fold (fun heard (struct (_, h)) -> both heard h) quiet)
        let keepWhen (keep: Element list -> Heard -> bool) =
            let struct (kids, heard) = inside ()
            struct ((if keep kids heard then [ { e with Kids = kids } ] else []), heard)
        match e.Kind with
        | Kind.Field ->
            match merge.Field(nameOf e) with
            | Some "" -> struct ([], { Asked = true; Told = false })
            | Some value ->
                let run = Element.node Kind.Text (("text", Text value) :: (e.Props |> List.filter (fun (n, _) -> n <> "key" && n <> "table"))) []
                struct ([ { run with Origin = e.Origin } ], { Asked = true; Told = true })
            | None -> struct ([ e ], { Asked = true; Told = true })
        | Kind.Paragraph ->
            match tableFor merge e with
            | Some(columns, rows) ->
                let made = if rows.IsEmpty then [] else [ { tableElement columns rows with Origin = e.Origin } ]
                struct (made, { Asked = true; Told = true })
            | None -> keepWhen (fun kids heard -> not (mute heard || isEmpty kids))
        | Kind.Heading -> keepWhen (fun kids heard -> not (mute heard || isEmpty kids))
        | Kind.Item -> keepWhen (fun kids heard -> not (mute heard || kids.IsEmpty))
        | Kind.List
        | Kind.Quote -> keepWhen (fun kids _ -> not kids.IsEmpty)
        | Kind.Code ->
            let lines =
                (Element.plainText e).Split('\n')
                |> List.ofArray
                |> List.choose (fun line ->
                    let struct (text, heard) = fillText merge line
                    if mute heard || text.Trim() = "" then None else Some text)
            struct ((if lines.IsEmpty then [] else [ { e with Kids = [ Element.text (String.concat "\n" lines) ] } ]), quiet)
        | _ when e.Kids.IsEmpty -> struct ([ e ], quiet)
        | _ -> keepWhen (fun _ _ -> true)

    /// The template with its values in.
    let fill (merge: Merge) (template: Element) : Element =
        let struct (made, _) = filled merge template
        match made with
        | [ one ] -> one
        | _ -> { template with Kids = [] }
