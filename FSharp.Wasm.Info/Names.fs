/// What an element can be pointed at by, and the references that point: `#name` in a link.  A heading is named by its title (as GitHub and most readers of Markdown name it), anything by its own
/// `name` property.  Names are derived, not stored: they follow what they name.
module FSharp.Wasm.Info.Names

open System
open System.Text

/// The name a title gives: lower case, letters, digits, `-` and `_` kept, a space is `-`, the rest is left out.
let slug (title: string) : string =
    let out = StringBuilder()
    for c in title.Trim() do
        if Char.IsLetterOrDigit c || c = '-' || c = '_' then out.Append(Char.ToLowerInvariant c) |> ignore
        elif c = ' ' then out.Append('-') |> ignore
    out.ToString()

let private own (e: Element) : string =
    match Element.str "name" e with
    | "" when e.Kind = Kind.Heading -> slug (Element.plainText e)
    | name -> name

/// Every named element with its name and its path, in reading order; a name that is taken gets `-1`, `-2` and so on.
let placed (document: Element) : (string * int list * Element) list =
    let rec walk (at: int list) (state: (string * int list * Element) list * Set<string>) (e: Element) =
        let named, taken = state
        let state =
            match own e with
            | "" -> state
            | name ->
                let rec free (n: int) =
                    let candidate = if n = 0 then name else name + "-" + string n
                    if taken.Contains candidate then free (n + 1) else candidate
                let unique = free 0
                (unique, List.rev at, e) :: named, taken.Add unique
        // what an embed shows is named in its own document
        if e.Kind = Kind.Embed then state
        else e.Kids |> List.indexed |> List.fold (fun state (i, kid) -> walk (i :: at) state kid) state
    walk [] ([], Set.empty) document |> fst |> List.rev

/// Every named element by its name, in reading order.
let all (document: Element) : (string * Element) list = placed document |> List.map (fun (name, _, e) -> name, e)

/// A reference `#name`, or `#name!part` for a part of what is named (the cells `A2:A13`, a column): the name and the part, "" for the whole.
let reference (text: string) : (string * string) voption =
    if not (text.StartsWith "#") then ValueNone
    else
        match text.IndexOf '!' with
        | -1 -> ValueSome(text.Substring 1, "")
        | at -> ValueSome(text.Substring(1, at - 1), text.Substring(at + 1))

/// The element that a reference points at.
let find (text: string) (document: Element) : Element option =
    match reference text with
    | ValueSome(name, _) -> all document |> List.tryPick (fun (n, e) -> if n = name then Some e else None)
    | ValueNone -> None

/// The properties of an element that point at a name: a link anywhere, the data of a chart's series, an edge's ends, an embed's target (a `color` of `#ff0000` is none).
let pointing (e: Element) =
    if e.Kind = Kind.Series then [ "link"; "x"; "y"; "size"; "totals" ]
    elif e.Kind = Kind.Edge then [ "from"; "to" ]
    // `of` of another document is not `#name`, so only one of this document is checked
    elif e.Kind = Kind.Embed then [ "of" ]
    else [ "link" ]

/// The references that point at nothing, each with the element that makes it, in reading order.
let broken (document: Element) : (string * Element) list =
    let names = all document |> List.map fst |> Set.ofList
    Element.fold (fun found e ->
        pointing e
        |> List.fold (fun found property ->
            let text = Element.str property e
            match reference text with
            | ValueSome(name, _) when not (names.Contains name) -> (text, e) :: found
            | _ -> found) found) [] document
    |> List.rev
