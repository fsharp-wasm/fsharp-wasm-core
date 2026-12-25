/// What the codes in a PDF's strings mean and how wide they are: the ToUnicode map of a font, or else its encoding and the names of its glyphs.
namespace FSharp.Wasm.Documents

open System.Collections.Generic
open System.Text

type internal Font =
    { /// bytes per code: 2 for composite fonts
      Width: int
      Text: int -> string
      /// in thousandths of the size of the font
      Advance: int -> float
      Bold: bool
      Italic: bool
      Monospace: bool }

module internal Fonts =

    let private character (code: int) : string =
        if code < 0 || code > 0x10FFFF then ""
        elif code < 0x10000 then string (char code)
        else string (char (0xD800 + ((code - 0x10000) >>> 10))) + string (char (0xDC00 + ((code - 0x10000) &&& 0x3FF)))

    let private code (bytes: byte[]) =
        let mutable n = 0
        for i in 0 .. bytes.Length - 1 do n <- n * 256 + int bytes.[i]
        n

    /// UTF-16, big-endian: how a PDF writes text in Unicode.
    let utf16 (bytes: byte[]) (from: int) : string =
        let text = StringBuilder()
        let mutable i = from
        while i + 1 < bytes.Length do
            text.Append(char (int bytes.[i] * 256 + int bytes.[i + 1])) |> ignore
            i <- i + 2
        text.ToString()

    /// The `bfchar` and `bfrange` entries of a CMap, and how many bytes its codes have.
    let private toUnicode (data: byte[]) : Dictionary<int, string> * int =
        let map = Dictionary<int, string>()
        let mutable width = 0
        let lexer = Lexer(data, 0)
        let operands = ResizeArray<Value>()
        let mutable reading = true
        while reading do
            match lexer.Read 0 with
            | Value.Keyword "" -> reading <- false
            | Value.Keyword word ->
                if word = "endcodespacerange" && operands.Count > 0 then
                    match operands.[0] with
                    | Value.Text low -> width <- low.Length
                    | _ -> ()
                elif word = "endbfchar" then
                    for k in 0 .. operands.Count / 2 - 1 do
                        match operands.[2 * k], operands.[2 * k + 1] with
                        | Value.Text from, Value.Text to' -> map.[code from] <- utf16 to' 0
                        | _ -> ()
                elif word = "endbfrange" then
                    for k in 0 .. operands.Count / 3 - 1 do
                        match operands.[3 * k], operands.[3 * k + 1], operands.[3 * k + 2] with
                        | Value.Text low, Value.Text high, target ->
                            let first = code low
                            // a range of more than a plane is a damaged file, not a font
                            let last = min (code high) (first + 0xFFFF)
                            match target with
                            | Value.Text start when start.Length >= 2 ->
                                let head = utf16 start 0
                                let stem = head.Substring(0, head.Length - 1)
                                let tail = int head.[head.Length - 1]
                                for c in first .. last do map.[c] <- stem + character (tail + (c - first))
                            | Value.Array targets ->
                                targets
                                |> List.iteri (fun i t ->
                                    match t with
                                    | Value.Text bytes -> map.[first + i] <- utf16 bytes 0
                                    | _ -> ())
                            | _ -> ()
                        | _ -> ()
                operands.Clear()
            | value -> operands.Add value
        map, width

    /// What the names of glyphs stand for: the ones an encoding's differences use in documents of Western languages.
    let private names : (string * int) list =
        [ "space", 32; "exclam", 33; "quotedbl", 34; "numbersign", 35; "dollar", 36; "percent", 37; "ampersand", 38; "quotesingle", 39; "parenleft", 40; "parenright", 41; "asterisk", 42
          "plus", 43; "comma", 44; "hyphen", 45; "period", 46; "slash", 47; "zero", 48; "one", 49; "two", 50; "three", 51; "four", 52; "five", 53; "six", 54; "seven", 55; "eight", 56
          "nine", 57; "colon", 58; "semicolon", 59; "less", 60; "equal", 61; "greater", 62; "question", 63; "at", 64; "bracketleft", 91; "backslash", 92; "bracketright", 93
          "asciicircum", 94; "underscore", 95; "grave", 96; "braceleft", 123; "bar", 124; "braceright", 125; "asciitilde", 126; "quoteleft", 0x2018; "quoteright", 0x2019
          "quotedblleft", 0x201C; "quotedblright", 0x201D; "quotesinglbase", 0x201A; "quotedblbase", 0x201E; "guillemotleft", 0xAB; "guillemotright", 0xBB; "endash", 0x2013
          "emdash", 0x2014; "bullet", 0x2022; "ellipsis", 0x2026; "fi", 0xFB01; "fl", 0xFB02; "ff", 0xFB00; "ffi", 0xFB03; "ffl", 0xFB04; "Euro", 0x20AC; "degree", 0xB0
          "section", 0xA7; "paragraph", 0xB6; "copyright", 0xA9; "registered", 0xAE; "trademark", 0x2122; "multiply", 0xD7; "divide", 0xF7; "plusminus", 0xB1; "minus", 0x2212
          "germandbls", 0xDF; "Adieresis", 0xC4; "Odieresis", 0xD6; "Udieresis", 0xDC; "adieresis", 0xE4; "odieresis", 0xF6; "udieresis", 0xFC; "eacute", 0xE9; "egrave", 0xE8
          "ecircumflex", 0xEA; "edieresis", 0xEB; "aacute", 0xE1; "agrave", 0xE0; "acircumflex", 0xE2; "aring", 0xE5; "atilde", 0xE3; "ae", 0xE6; "ccedilla", 0xE7; "iacute", 0xED
          "igrave", 0xEC; "icircumflex", 0xEE; "idieresis", 0xEF; "ntilde", 0xF1; "oacute", 0xF3; "ograve", 0xF2; "ocircumflex", 0xF4; "otilde", 0xF5; "oslash", 0xF8; "uacute", 0xFA
          "ugrave", 0xF9; "ucircumflex", 0xFB; "yacute", 0xFD; "Eacute", 0xC9; "Aring", 0xC5; "Oslash", 0xD8; "Ccedilla", 0xC7; "periodcentered", 0xB7; "nbspace", 0xA0 ]

    let private glyph (name: string) : string =
        if name.Length = 1 then name
        elif name.StartsWith "uni" && name.Length = 7 && [ 3 .. 6 ] |> List.forall (fun i -> Bytes.hex (byte name.[i]) >= 0) then
            character ([ 3 .. 6 ] |> List.fold (fun n i -> n * 16 + Bytes.hex (byte name.[i])) 0)
        else
            match names |> List.tryFind (fun (n, _) -> n = name) with
            | Some(_, c) -> character c
            | None -> ""

    /// 0x80 to 0x9F of Windows-1252 (0: not used)
    let private windows =
        [| 0x20AC; 0; 0x201A; 0x192; 0x201E; 0x2026; 0x2020; 0x2021; 0x2C6; 0x2030; 0x160; 0x2039; 0x152; 0; 0x17D; 0
           0; 0x2018; 0x2019; 0x201C; 0x201D; 0x2022; 0x2013; 0x2014; 0x2DC; 0x2122; 0x161; 0x203A; 0x153; 0; 0x17E; 0x178 |]

    /// 0x80 to 0xFF of Mac OS Roman
    let private mac =
        "ÄÅÇÉÑÖÜáàâäãåçéèêëíìîïñóòôöõúùûü†°¢£§•¶ß®©™´¨≠ÆØ∞±≤≥¥µ∂∑∏π∫ªºΩæø¿¡¬√ƒ≈∆«»…\u00A0ÀÃÕŒœ–—“”‘’÷◊ÿŸ⁄€‹›ﬁﬂ‡·‚„‰ÂÊÁËÈÍÎÏÌÓÔ\uF8FFÒÚÛÙıˆ˜¯˘˙˚¸˝˛ˇ"

    let private encoded (encoding: string) (byte': int) : string =
        if byte' < 32 then ""
        elif byte' < 127 then string (char byte')
        elif encoding = "MacRomanEncoding" then
            if byte' >= 128 && byte' - 128 < mac.Length then string mac.[byte' - 128] else ""
        elif byte' >= 160 then string (char byte')
        elif byte' >= 128 && windows.[byte' - 128] <> 0 then character windows.[byte' - 128]
        else ""

    let private style (name: string) (objects: Objects) (descriptor: Map<string, Value>) =
        let lower = name.ToLowerInvariant()
        let flags =
            match objects.Get "Flags" descriptor with
            | Value.Number n -> int n
            | _ -> 0
        lower.Contains "bold",
        lower.Contains "italic" || lower.Contains "oblique",
        flags &&& 1 = 1 || lower.Contains "mono" || lower.Contains "courier" || lower.Contains "consolas"

    let private number (value: Value) =
        match value with
        | Value.Number n -> Some n
        | _ -> None

    /// A font of a page's resources.
    let read (objects: Objects) (font: Map<string, Value>) : Font =
        let name key (entries: Map<string, Value>) =
            match objects.Get key entries with
            | Value.Name n -> n
            | _ -> ""
        let composite = name "Subtype" font = "Type0"
        let mapped, spaced =
            match objects.Data(objects.Get "ToUnicode" font) with
            | Ok data -> toUnicode data
            | Error _ -> Dictionary<int, string>(), 0
        let widths = Dictionary<int, float>()
        let mutable otherwise = 500.0
        let descriptorOf (entries: Map<string, Value>) = objects.Entries(objects.Get "FontDescriptor" entries)
        let described =
            if composite then
                match objects.Items(objects.Get "DescendantFonts" font) with
                | descendant :: _ ->
                    let descendant = objects.Entries descendant
                    otherwise <- number (objects.Get "DW" descendant) |> Option.defaultValue 1000.0
                    // [ first [ w w w ] first last w ... ]
                    let rec take (items: Value list) =
                        match items with
                        | first :: second :: rest ->
                            match objects.Resolve first, objects.Resolve second with
                            | Value.Number from, Value.Array list ->
                                list |> List.iteri (fun i w -> number (objects.Resolve w) |> Option.iter (fun w -> widths.[int from + i] <- w))
                                take rest
                            | Value.Number from, Value.Number to' ->
                                match rest with
                                | w :: more ->
                                    number (objects.Resolve w)
                                    |> Option.iter (fun w -> for c in int from .. min (int to') (int from + 0xFFFF) do widths.[c] <- w)
                                    take more
                                | [] -> ()
                            | _ -> ()
                        | _ -> ()
                    take (objects.Items(objects.Get "W" descendant))
                    descriptorOf descendant
                | [] -> Map.empty
            else
                let first = number (objects.Get "FirstChar" font) |> Option.defaultValue 0.0 |> int
                objects.Items(objects.Get "Widths" font)
                |> List.iteri (fun i w -> number (objects.Resolve w) |> Option.iter (fun w -> widths.[first + i] <- w))
                let descriptor = descriptorOf font
                number (objects.Get "MissingWidth" descriptor) |> Option.iter (fun w -> if w > 0.0 then otherwise <- w)
                descriptor
        let bold, italic, mono = style (name "BaseFont" font) objects described
        // the encoding of a simple font: a base, and the codes that differ from it by name
        let encoding = objects.Get "Encoding" font
        let differences = Dictionary<int, string>()
        let basis =
            match encoding with
            | Value.Name n -> n
            | Value.Dict entries ->
                let mutable next = 0
                for item in objects.Items(objects.Get "Differences" entries) do
                    match objects.Resolve item with
                    | Value.Number n -> next <- int n
                    | Value.Name glyphName ->
                        differences.[next] <- glyph glyphName
                        next <- next + 1
                    | _ -> ()
                name "BaseEncoding" entries
            | _ -> ""
        { Width = if composite then (if spaced = 1 then 1 else 2) else 1
          Text =
            fun c ->
                if mapped.ContainsKey c then mapped.[c]
                elif composite then ""
                elif differences.ContainsKey c then differences.[c]
                else encoded basis c
          Advance = fun c -> if widths.ContainsKey c then widths.[c] else otherwise
          Bold = bold
          Italic = italic
          Monospace = mono }
