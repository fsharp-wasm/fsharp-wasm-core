/// FSharp.Wasm.Core — what `%A`, `%O`, `string` and `x.ToString()` of a structured value are made of, so that they give what .NET gives.
/// Pure F#, compiled by the fsharp-wasm backend.  The compiler makes one small function per type that takes a value apart and builds a `Shown` from its parts with the
/// functions here; the names are the contract (`ShowHelpers_<name>`), as for ParseHelpers.
///
/// The layout (a tree of texts with places where a line may break, fitted to a width) is a port of FSharp.Core's `sformat.fs`
/// (https://github.com/dotnet/fsharp, MIT License, LICENSES/MIT-fsharp.txt).
/// No top-level values on purpose: there is no module static-init order to worry about in the WasmGC backend.
module ShowHelpers

type Joint =
    /// The two parts stay on one line.
    | Tight
    /// The line may break between the parts; the second one is then indented by so much.
    | Soft of int
    /// The line breaks here.
    | Hard of int

type Layout =
    /// A text; `juxt` says on which side no space goes (1 left, 2 right).
    | Leaf of juxt: int * text: string
    | Node of left: Layout * right: Layout * joint: Joint

/// A value's layout and what the places it is put in have to know about it: 1 = a union case with fields (or `set [...]`), which is put in brackets where it is the
/// one field of another case; 2 = a null, which alone is printed `<null>`.
type Shown = { Layout: Layout; Kind: int }

// ── the pieces ──────────────────────────────────────────────────────────────

let private plain (layout: Layout) : Shown = { Layout = layout; Kind = 0 }

/// wordL: spaces on both sides.
let private w (text: string) = Leaf(0, text)
/// leftL: the next part follows without a space (an opening bracket).
let private opening (text: string) = Leaf(2, text)
/// rightL: it follows the part before without a space (a closing bracket, a separator).
let private closing (text: string) = Leaf(1, text)

let private glue (a: Layout) (b: Layout) = Node(a, b, Tight)
let private soft (indent: int) (a: Layout) (b: Layout) = Node(a, b, Soft indent)

let private inBrackets (l: Layout) = glue (glue (opening "(") l) (closing ")")

/// `a; b; c` — the separator stays with the part before it, and the line may break after it.
let private separated (separator: string) (items: Shown list) : Layout =
    match items with
    | [] -> w ""
    | first :: rest ->
        let mutable acc = first.Layout
        for item in rest do
            acc <- soft 0 (glue acc (closing separator)) item.Layout
        acc

let private enclosed (before: string) (after: string) (items: Shown list) : Layout =
    match items with
    | [] -> w (before + after)
    | _ -> glue (glue (opening before) (separated ";" items)) (closing after)

/// At most `max` of the items, and `...` when there are more.
let private upTo (max: int) (items: Shown list) : Shown list =
    let mutable rest = items
    let mutable taken: Shown list = []
    let mutable n = 0
    while n < max && not rest.IsEmpty do
        taken <- rest.Head :: taken
        rest <- rest.Tail
        n <- n + 1
    if not rest.IsEmpty then taken <- plain (w "...") :: taken
    List.rev taken

// ── what the compiler builds a value from ───────────────────────────────────

let word (text: string) : Shown = plain (w text)

let quoted (s: string | null) : Shown =
    match s with
    | null -> { Layout = w "null"; Kind = 2 }
    | s -> word ("\"" + s + "\"")

let none () : Shown list = []

let push (x: Shown) (rest: Shown list) : Shown list = x :: rest

/// `Name = value`
let field (name: string) (value: Shown) : Shown =
    plain (soft 1 (glue (w name) (w "=")) value.Layout)

/// `{ A = 1`, the next field on a line of its own.
let record (fields: Shown list) : Shown =
    match fields with
    | [] -> word "{ }"
    | first :: rest ->
        let mutable body = first.Layout
        for f in rest do
            body <- Node(body, f.Layout, Hard 0)
        plain (glue (glue (w "{") body) (w "}"))

let tupled (items: Shown list) : Shown = plain (inBrackets (separated "," items))

/// A union case, an exception: the name, and its fields.
let applied (name: string) (args: Shown list) : Shown =
    match args with
    | [] -> word name
    | [ one ] -> { Layout = soft 2 (w name) (if one.Kind = 1 then inBrackets one.Layout else one.Layout); Kind = 1 }
    | _ -> { Layout = soft 2 (w name) (tupled args).Layout; Kind = 1 }

let listOf (items: Shown list) : Shown = plain (enclosed "[" "]" (upTo 100 items))

let arrayOf (items: Shown list) : Shown = plain (enclosed "[|" "|]" (upTo 100 items))

/// `seq [1; 2; 3; 4; ...]`, `set [...]`, `map [(1, "a")]`
let collection (name: string) (max: int) (items: Shown list) : Shown =
    { Layout = soft 2 (w name) (enclosed "[" "]" (upTo max items)); Kind = 1 }

// ── ToString of a tuple or a collection: one line, the parts as their own ToString ──

let private textOf (x: Shown) : string =
    match x.Layout with
    | Leaf(_, text) -> text
    | _ -> ""

let joined (before: string) (separator: string) (after: string) (items: Shown list) : string =
    before + System.String.Join(separator, List.toArray (List.map textOf items)) + after

/// F#'s own `ToString` of a list, a set, a map: three items, and `; ... ` when there are more.
let brief (before: string) (items: Shown list) : string =
    joined before "; " "]" (upTo 3 items |> List.map (fun x -> if textOf x = "..." then word "... " else x))

// ── numbers: %A prints a float with ten significant digits (the format "g10") ──

let floatText (x: float) : string =
    if System.Double.IsNaN x then "nan"
    elif System.Double.IsPositiveInfinity x then "infinity"
    elif System.Double.IsNegativeInfinity x then "-infinity"
    else
        // the shortest digits that read back as x, taken apart and rounded to ten
        let s = string x
        let sign = if s.[0] = '-' then "-" else ""
        let body = s.Substring sign.Length
        let e = body.IndexOf 'E'
        let mantissa = if e < 0 then body else body.Substring(0, e)
        let exponent = if e < 0 then 0 else int (body.Substring(e + 1))
        let point = mantissa.IndexOf '.'
        let all = if point < 0 then mantissa else mantissa.Substring(0, point) + mantissa.Substring(point + 1)
        let mutable zeros = 0
        while zeros < all.Length && all.[zeros] = '0' do
            zeros <- zeros + 1
        if zeros = all.Length then sign + "0.0"
        else
            // the value is 0.<digits> × 10^k
            let mutable k = (if point < 0 then mantissa.Length else point) - zeros + exponent
            let significant = all.Substring zeros
            let mutable digits = significant.ToCharArray()
            if digits.Length > 10 then
                let up = digits.[10] >= '5'
                digits <- Array.sub digits 0 10
                if up then
                    let mutable i = 9
                    while i >= 0 && digits.[i] = '9' do
                        digits.[i] <- '0'
                        i <- i - 1
                    if i >= 0 then digits.[i] <- char (int digits.[i] + 1)
                    else
                        digits.[0] <- '1'
                        k <- k + 1
            let mutable n = digits.Length
            while n > 1 && digits.[n - 1] = '0' do
                n <- n - 1
            let d = System.String(digits, 0, n)
            let scientific = k - 1
            if scientific < -4 || scientific >= 10 then
                let magnitude = abs scientific
                sign + d.Substring(0, 1)
                + (if n > 1 then "." + d.Substring 1 else "")
                + (if scientific < 0 then "e-" else "e+")
                + (if magnitude < 10 then "0" else "") + string magnitude
            elif k <= 0 then sign + "0." + System.String('0', -k) + d
            elif k >= n then sign + d + System.String('0', k - n) + ".0"
            else sign + d.Substring(0, k) + "." + d.Substring k

// ── fitting to a width ──────────────────────────────────────────────────────

/// The places a line could still break at, outermost first: the columns that breaking there saves, negative once it is broken.
type private Breaks = { Savings: ResizeArray<int>; mutable Outer: int }

let rec private juxtLeft (l: Layout) : bool =
    match l with
    | Leaf(juxt, _) -> juxt &&& 1 <> 0
    | Node(left, _, _) -> juxtLeft left

let rec private juxtRight (l: Layout) : bool =
    match l with
    | Leaf(juxt, _) -> juxt &&& 2 <> 0
    | Node(_, right, _) -> juxtRight right

/// A text that does not fit: break further out until it does, or nothing is left to break.
let rec private place (width: int) (breaks: Breaks) (pos: int) (length: int) : int =
    if pos + length <= width || breaks.Outer = breaks.Savings.Count then pos + length
    else
        let saving = breaks.Savings.[breaks.Outer]
        breaks.Savings.[breaks.Outer] <- -saving
        breaks.Outer <- breaks.Outer + 1
        place width breaks (pos - saving) length

/// The layout with its breaks decided, the column after it and the width of its last line.
let rec private fit (width: int) (breaks: Breaks) (pos: int) (layout: Layout) : Layout * int * int =
    match layout with
    | Leaf(_, text) -> layout, place width breaks pos text.Length, text.Length
    | Node(l, r, joint) ->
        let mid = if juxtRight l || juxtLeft r then 0 else 1
        let l, pos, offsetL = fit width breaks pos l
        match joint with
        | Tight ->
            let r, pos, offsetR = fit width breaks (pos + mid) r
            Node(l, r, joint), pos, offsetL + mid + offsetR
        | Hard indent ->
            let r, pos, offsetR = fit width breaks (pos - offsetL + indent) r
            Node(l, r, joint), pos, indent + offsetR
        | Soft indent ->
            let saving = offsetL + mid - indent
            if saving > 0 then
                breaks.Savings.Add saving
                let r, pos, offsetR = fit width breaks (pos + mid) r
                let last = breaks.Savings.Count - 1
                let broken = breaks.Savings.[last] < 0
                if breaks.Outer = breaks.Savings.Count then breaks.Outer <- breaks.Outer - 1
                breaks.Savings.RemoveAt last
                if broken then Node(l, r, Hard indent), pos, indent + offsetR
                else Node(l, r, joint), pos, offsetL + mid + offsetR
            else
                let r, pos, offsetR = fit width breaks (pos + mid) r
                Node(l, r, joint), pos, offsetL + mid + offsetR

let rec private write (out: System.Text.StringBuilder) (breaks: bool) (column: int) (indent: int) (layout: Layout) : int =
    match layout with
    | Leaf(_, text) ->
        out.Append text |> ignore
        column + text.Length
    | Node(l, r, joint) ->
        let after = write out breaks column indent l
        match joint with
        | Hard extra when breaks ->
            out.Append("\n").Append(System.String(' ', indent + extra)) |> ignore
            write out breaks (indent + extra) (indent + extra) r
        | _ ->
            let next =
                if juxtRight l || juxtLeft r then after
                else
                    out.Append " " |> ignore
                    after + 1
            write out breaks next next r

/// The text of a value at a width (0: one line, whatever it holds).
let render (width: int) (x: Shown) : string =
    if x.Kind = 2 then "<null>"
    else
        let layout =
            if width <= 0 then x.Layout
            else
                let fitted, _, _ = fit width { Savings = ResizeArray<int>(); Outer = 0 } 0 x.Layout
                fitted
        let out = System.Text.StringBuilder()
        write out (width > 0) 0 0 layout |> ignore
        out.ToString()
