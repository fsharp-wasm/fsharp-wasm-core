namespace FSharp.Wasm.Data

open System
open System.Text

/// A node of an XML document.  Names are as written, with their prefix ("w:p").
[<RequireQualifiedAccess>]
type XmlNode =
    | Element of name: string * attributes: (string * string) list * children: XmlNode list
    | Text of string

/// XML as documents of offices write it, parsed to a tree: elements, attributes, text, CDATA, the five entities and the numbered ones.  Comments, instructions and a document type are passed
/// over; no entity is ever declared or fetched, so there is nothing to attack with one.
module Xml =

    /// deeper than any document a person writes, shallow enough that nothing that walks the tree runs out of stack
    let private Deepest = 256

    let private character (code: int) : string =
        if code < 0 || code > 0x10FFFF then "\uFFFD"
        elif code < 0x10000 then string (char code)
        else string (char (0xD800 + ((code - 0x10000) >>> 10))) + string (char (0xDC00 + ((code - 0x10000) &&& 0x3FF)))

    let private numbered (name: string) : string voption =
        let hex = name.Length > 1 && name.[1] = 'x'
        let mutable code = 0
        let mutable ok = name.Length > (if hex then 2 else 1)
        for i in (if hex then 2 else 1) .. name.Length - 1 do
            let c = name.[i]
            let digit =
                if c >= '0' && c <= '9' then int c - int '0'
                elif hex && c >= 'a' && c <= 'f' then int c - int 'a' + 10
                elif hex && c >= 'A' && c <= 'F' then int c - int 'A' + 10
                else -1
            if digit < 0 || code > 0x10FFFF then ok <- false
            else code <- code * (if hex then 16 else 10) + digit
        if ok then ValueSome(character code) else ValueNone

    let private entity (name: string) : string voption =
        match name with
        | "lt" -> ValueSome "<"
        | "gt" -> ValueSome ">"
        | "amp" -> ValueSome "&"
        | "quot" -> ValueSome "\""
        | "apos" -> ValueSome "'"
        | _ when name.Length > 0 && name.[0] = '#' -> numbered name
        | _ -> ValueNone

    /// Text with its references written out; what is no reference stays as it is.
    let private unescape (s: string) : string =
        if s.IndexOf('&') < 0 then s
        else
            let out = StringBuilder()
            let mutable i = 0
            while i < s.Length do
                let close = if s.[i] = '&' then s.IndexOf(';', i + 1) else -1
                match (if close > i && close - i <= 10 then entity (s.Substring(i + 1, close - i - 1)) else ValueNone) with
                | ValueSome written ->
                    out.Append(written) |> ignore
                    i <- close + 1
                | ValueNone ->
                    out.Append(s.[i]) |> ignore
                    i <- i + 1
            out.ToString()

    /// Text as XML and HTML take it, for content and for attributes in single or double quotes: the five markup characters escaped, the control characters XML forbids left out
    /// (HTML forbids them as well).  The one escaper of the platform (docs/duplicates-2.md, #4): `Ui.Html.escape` and the escapers of the SVG and HMI writers are this.
    let escape (text: string) : string =
        let sb = StringBuilder()
        for c in text do
            if c = '&' then sb.Append("&amp;") |> ignore
            elif c = '<' then sb.Append("&lt;") |> ignore
            elif c = '>' then sb.Append("&gt;") |> ignore
            elif c = '"' then sb.Append("&quot;") |> ignore
            elif c = '\'' then sb.Append("&#39;") |> ignore
            elif int c >= 32 || c = '\n' || c = '\t' || c = '\r' then sb.Append(c) |> ignore
        sb.ToString()

    let private isSpace (c: char) = c = ' ' || c = '\n' || c = '\t' || c = '\r'

    type private Open = { Name: string; Attributes: (string * string) list; Children: ResizeArray<XmlNode> }

    /// The root element of a document.
    let parse (source: string) : Result<XmlNode, string> =
        let s = source.Replace("\r\n", "\n")
        let stack = ResizeArray<Open>()
        let mutable root : XmlNode voption = ValueNone
        let mutable problem = ""
        let mutable i = 0
        let starts (marker: string) =
            let mutable k = 0
            while k < marker.Length && i + k < s.Length && s.[i + k] = marker.[k] do k <- k + 1
            k = marker.Length
        /// move past the next `marker`, and give what stood before it
        let until (marker: string) =
            let from = i
            while i < s.Length && not (starts marker) do i <- i + 1
            if i >= s.Length then
                problem <- "\"" + marker + "\" is missing"
                ""
            else
                let before = s.Substring(from, i - from)
                i <- i + marker.Length
                before
        let skipSpace () =
            while i < s.Length && isSpace s.[i] do i <- i + 1
        let name () =
            let from = i
            while i < s.Length && not (isSpace s.[i] || s.[i] = '>' || s.[i] = '/' || s.[i] = '=') do i <- i + 1
            s.Substring(from, i - from)
        let add (node: XmlNode) =
            if stack.Count > 0 then stack.[stack.Count - 1].Children.Add node
            else
                match node with
                | XmlNode.Element _ when root.IsNone -> root <- ValueSome node
                | XmlNode.Element _ -> problem <- "a second root element"
                | XmlNode.Text t when t.Trim() = "" || t = "\uFEFF" -> ()
                | XmlNode.Text _ -> problem <- "text outside the root element"
        let element () =
            i <- i + 1
            let tag = name ()
            let attributes = ResizeArray<string * string>()
            let mutable state = 0   // 1: it has content, 2: it is empty
            while problem = "" && state = 0 do
                skipSpace ()
                if starts "/>" then
                    i <- i + 2
                    state <- 2
                elif starts ">" then
                    i <- i + 1
                    state <- 1
                else
                    let key = name ()
                    skipSpace ()
                    if key = "" || not (starts "=") then problem <- "an attribute without a value in <" + tag + ">"
                    else
                        i <- i + 1
                        skipSpace ()
                        if starts "\"" || starts "'" then
                            let quote = string s.[i]
                            i <- i + 1
                            attributes.Add((key, unescape (until quote)))
                        else problem <- "an attribute value without quotes in <" + tag + ">"
            if problem = "" then
                if state = 2 then add (XmlNode.Element(tag, List.ofSeq attributes, []))
                elif stack.Count >= Deepest then problem <- "elements are nested too deeply"
                else stack.Add { Name = tag; Attributes = List.ofSeq attributes; Children = ResizeArray() }
        let close () =
            i <- i + 2
            let tag = (until ">").TrimEnd()
            if stack.Count = 0 || stack.[stack.Count - 1].Name <> tag then problem <- "</" + tag + "> closes nothing that is open"
            else
                let done' = stack.[stack.Count - 1]
                stack.RemoveAt(stack.Count - 1)
                add (XmlNode.Element(done'.Name, done'.Attributes, List.ofSeq done'.Children))
        while problem = "" && i < s.Length do
            if starts "<!--" then until "-->" |> ignore
            elif starts "<![CDATA[" then
                i <- i + 9
                add (XmlNode.Text(until "]]>"))
            elif starts "<?" then until "?>" |> ignore
            elif starts "<!" then
                // a document type, with its subset in brackets
                let mutable depth = 0
                while i < s.Length && not (s.[i] = '>' && depth = 0) do
                    if s.[i] = '[' then depth <- depth + 1
                    elif s.[i] = ']' then depth <- depth - 1
                    i <- i + 1
                i <- i + 1
            elif starts "</" then close ()
            elif starts "<" then element ()
            else
                let from = i
                while i < s.Length && s.[i] <> '<' do i <- i + 1
                add (XmlNode.Text(unescape (s.Substring(from, i - from))))
        match root with
        | _ when problem <> "" -> Error problem
        | _ when stack.Count > 0 -> Error("<" + stack.[stack.Count - 1].Name + "> is not closed")
        | ValueSome node -> Ok node
        | ValueNone -> Error "there is no element"

    let rec private add (out: StringBuilder) (node: XmlNode) =
        match node with
        | XmlNode.Text t -> out.Append(escape t) |> ignore
        | XmlNode.Element(name, attributes, children) ->
            out.Append('<').Append(name) |> ignore
            for key, value in attributes do
                // a line end of an attribute would be read back as a space
                let value = (escape value).Replace("\n", "&#10;").Replace("\r", "&#13;").Replace("\t", "&#9;")
                out.Append(' ').Append(key).Append("=\"").Append(value).Append('"') |> ignore
            if children.IsEmpty then out.Append("/>") |> ignore
            else
                out.Append('>') |> ignore
                List.iter (add out) children
                out.Append("</").Append(name).Append('>') |> ignore

    /// A document of the tree, as `parse` reads it back: names, attributes and their order, and every text kept.
    let write (root: XmlNode) : string =
        let out = StringBuilder("<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>\n")
        add out root
        out.ToString()

    let name (node: XmlNode) : string =
        match node with
        | XmlNode.Element(n, _, _) -> n
        | XmlNode.Text _ -> ""

    let children (node: XmlNode) : XmlNode list =
        match node with
        | XmlNode.Element(_, _, c) -> c
        | XmlNode.Text _ -> []

    let attribute (key: string) (node: XmlNode) : string option =
        match node with
        | XmlNode.Element(_, attributes, _) -> attributes |> List.tryPick (fun (k, v) -> if k = key then Some v else None)
        | XmlNode.Text _ -> None

    /// The first child of a name.
    let child (wanted: string) (node: XmlNode) : XmlNode option = children node |> List.tryFind (fun c -> name c = wanted)

    /// The children of a name.
    let elements (wanted: string) (node: XmlNode) : XmlNode list = children node |> List.filter (fun c -> name c = wanted)

    /// Every element of a name below a node, in document order; not looked for inside one that was found.
    let rec descendants (wanted: string) (node: XmlNode) : XmlNode list =
        children node |> List.collect (fun c -> if name c = wanted then [ c ] else descendants wanted c)

    /// All the text below a node.
    let rec text (node: XmlNode) : string =
        match node with
        | XmlNode.Text t -> t
        | XmlNode.Element(_, _, c) -> c |> List.map text |> String.concat ""
