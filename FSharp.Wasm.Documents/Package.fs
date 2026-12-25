/// The parts of a Word document: what its ZIP holds, read as XML, and what the styles and the numbering say a paragraph is.
namespace FSharp.Wasm.Documents

open System.Text
open FSharp.Wasm.Data

/// What a paragraph style stands for.
type internal Style =
    { Name: string
      BasedOn: string option
      /// the heading level the style gives, 1 to 6
      Level: int option
      Numbering: (string * int option) option
      Monospace: bool }

/// A level of a list.  Lists that share a definition count on together; a restart is taken the first time its list is met.
type internal Level =
    { Bulleted: bool
      Start: int
      List: string
      Restart: int option }

module internal Word =

    /// more than any document a person writes: what a part may unpack to
    let private Limit = 32 * 1024 * 1024

    let value (node: XmlNode) = Xml.attribute "w:val" node
    let childValue (name: string) (node: XmlNode) = Xml.child name node |> Option.bind value

    /// A property that is on when it stands there without saying otherwise.
    let on (name: string) (properties: XmlNode option) =
        match properties |> Option.bind (Xml.child name) with
        | None -> false
        | Some p ->
            match value p with
            | Some("0" | "false" | "none" | "off") -> false
            | _ -> true

    let number (text: string option) =
        match text with
        | Some t ->
            let mutable n = 0
            let mutable ok = t.Length > 0 && t.Length < 9
            for c in t do
                if c >= '0' && c <= '9' then n <- n * 10 + (int c - int '0') else ok <- false
            if ok then Some n else None
        | None -> None

    let monospace (font: string) =
        let f = font.ToLowerInvariant()
        f.Contains "courier" || f.Contains "consolas" || f.Contains "mono" || f.Contains "menlo"

    /// The part of an archive, parsed; `None` when the archive has no such part.
    let part (data: byte[]) (entries: ZipEntry list) (name: string) : Result<XmlNode option, string> =
        match entries |> List.tryFind (fun e -> e.Name = name) with
        | None -> Ok None
        | Some entry ->
            match Zip.read Limit data entry with
            | Error e -> Error e
            | Ok bytes ->
                if bytes.Length >= 2 && ((bytes.[0] = 0xFFuy && bytes.[1] = 0xFEuy) || (bytes.[0] = 0xFEuy && bytes.[1] = 0xFFuy)) then
                    Error(name + ": is written in UTF-16, which is not read")
                else
                    let text = Encoding.UTF8.GetString bytes
                    match Xml.parse (if text.Length > 0 && text.[0] = '\uFEFF' then text.Substring 1 else text) with
                    | Ok root -> Ok(Some root)
                    | Error e -> Error(name + ": " + e)

    /// Where a relationship target is, from the folder of the part that names it.
    let resolve (folder: string) (target: string) =
        if target.StartsWith "/" then target.Substring 1
        elif target.StartsWith "../" then target.Substring 3
        else folder + target

    /// The relationships of a part: id to (type, target).
    let relationships (root: XmlNode option) : Map<string, string * string> =
        match root with
        | None -> Map.empty
        | Some r ->
            Xml.elements "Relationship" r
            |> List.fold (fun map rel ->
                let get name = Xml.attribute name rel |> Option.defaultValue ""
                Map.add (get "Id") (get "Type", get "Target") map) Map.empty

    let private headingOf (name: string) =
        if name = "title" then Some 1
        elif name.StartsWith "heading " then number (Some(name.Substring 8)) |> Option.map (fun n -> max 1 (min 6 n))
        else None

    let styles (root: XmlNode option) : Map<string, Style> =
        match root with
        | None -> Map.empty
        | Some r ->
            Xml.elements "w:style" r
            |> List.fold (fun map style ->
                let paragraph = Xml.child "w:pPr" style
                let name = (childValue "w:name" style |> Option.defaultValue "").ToLowerInvariant()
                let outline = paragraph |> Option.bind (childValue "w:outlineLvl") |> number |> Option.filter (fun n -> n < 6)
                let numbering =
                    paragraph
                    |> Option.bind (Xml.child "w:numPr")
                    |> Option.bind (fun n -> childValue "w:numId" n |> Option.map (fun id -> id, number (childValue "w:ilvl" n)))
                let font = Xml.child "w:rPr" style |> Option.bind (Xml.child "w:rFonts") |> Option.bind (Xml.attribute "w:ascii")
                Map.add
                    (Xml.attribute "w:styleId" style |> Option.defaultValue "")
                    { Name = name
                      BasedOn = childValue "w:basedOn" style
                      Level = headingOf name |> Option.orElse (outline |> Option.map (fun n -> n + 1))
                      Numbering = numbering
                      Monospace = font |> Option.exists monospace }
                    map) Map.empty

    /// The first answer of a style or of the ones it is based on.
    let rec inherited (styles: Map<string, Style>) (depth: int) (ask: Style -> 'a option) (id: string) : 'a option =
        match Map.tryFind id styles with
        | Some style when depth < 16 ->
            match ask style with
            | Some answer -> Some answer
            | None -> style.BasedOn |> Option.bind (inherited styles (depth + 1) ask)
        | _ -> None

    /// "numId/level" to what the level is
    let numbering (root: XmlNode option) : Map<string, Level> =
        match root with
        | None -> Map.empty
        | Some r ->
            let levels =
                Xml.elements "w:abstractNum" r
                |> List.fold (fun map abstractNum ->
                    let id = Xml.attribute "w:abstractNumId" abstractNum |> Option.defaultValue ""
                    Map.add id (Xml.elements "w:lvl" abstractNum) map) Map.empty
            Xml.elements "w:num" r
            |> List.fold (fun map num ->
                let id = Xml.attribute "w:numId" num |> Option.defaultValue ""
                let definition = childValue "w:abstractNumId" num |> Option.defaultValue ""
                let restarts =
                    Xml.elements "w:lvlOverride" num
                    |> List.choose (fun o ->
                        number (childValue "w:startOverride" o) |> Option.map (fun n -> (Xml.attribute "w:ilvl" o |> Option.defaultValue "0"), n))
                    |> Map.ofList
                match Map.tryFind definition levels with
                | Some found ->
                    found
                    |> List.fold (fun map level ->
                        let depth = Xml.attribute "w:ilvl" level |> Option.defaultValue "0"
                        let format = childValue "w:numFmt" level |> Option.defaultValue "decimal"
                        Map.add
                            (id + "/" + depth)
                            { Bulleted = (format = "bullet" || format = "none")
                              Start = number (childValue "w:start" level) |> Option.defaultValue 1
                              List = definition
                              Restart = Map.tryFind depth restarts }
                            map) map
                | None -> map) Map.empty
