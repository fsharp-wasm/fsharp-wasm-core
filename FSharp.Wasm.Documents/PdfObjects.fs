/// The objects of a PDF file: the syntax read, the streams unpacked, and every object found.  The cross-reference table is not trusted: the file is read from the start for "n g obj", which finds
/// the objects of a damaged file and of one that was updated in place (the later definition counts).
namespace FSharp.Wasm.Documents

open System.Collections.Generic
open System.Text
open FSharp.Wasm.Data

[<RequireQualifiedAccess>]
type internal Value =
    | Null
    | Bool of bool
    | Number of float
    | Name of string
    | Text of byte[]
    | Array of Value list
    | Dict of Map<string, Value>
    | Ref of int
    | Keyword of string
    /// a dictionary and where its packed data lies
    | Stream of Map<string, Value> * start: int * length: int

module internal Bytes =
    let isSpace (b: byte) = b = 32uy || b = 10uy || b = 13uy || b = 9uy || b = 12uy || b = 0uy
    let isDelimiter (b: byte) =
        b = 40uy || b = 41uy || b = 60uy || b = 62uy || b = 91uy || b = 93uy || b = 123uy || b = 125uy || b = 47uy || b = 37uy
    let isDigit (b: byte) = b >= 48uy && b <= 57uy
    let hex (b: byte) =
        if b >= 48uy && b <= 57uy then int b - 48
        elif b >= 65uy && b <= 70uy then int b - 55
        elif b >= 97uy && b <= 102uy then int b - 87
        else -1
    let at (data: byte[]) (i: int) (word: string) =
        let mutable k = 0
        while k < word.Length && i + k < data.Length && data.[i + k] = byte word.[k] do k <- k + 1
        k = word.Length
    let rec find (data: byte[]) (from: int) (word: string) =
        let mutable i = from
        while i < data.Length && not (at data i word) do i <- i + 1
        if i < data.Length then i else -1

/// Values one after another from a place in the data.
type internal Lexer(data: byte[], start: int) =
    let mutable at = start

    member _.At = at
    member _.Move(to': int) = at <- to'
    member _.End = at >= data.Length

    member _.SkipSpace() =
        let mutable comment = false
        while at < data.Length && (comment || Bytes.isSpace data.[at] || data.[at] = 37uy) do
            if data.[at] = 37uy then comment <- true
            elif data.[at] = 10uy || data.[at] = 13uy then comment <- false
            at <- at + 1

    member private _.Word() : string =
        let text = StringBuilder()
        while at < data.Length && not (Bytes.isSpace data.[at] || Bytes.isDelimiter data.[at]) do
            text.Append(char data.[at]) |> ignore
            at <- at + 1
        text.ToString()

    member private this.NameValue() : Value =
        at <- at + 1
        let raw = this.Word()
        if raw.IndexOf('#') < 0 then Value.Name raw
        else
            let text = StringBuilder()
            let mutable i = 0
            while i < raw.Length do
                if raw.[i] = '#' && i + 2 < raw.Length && Bytes.hex (byte raw.[i + 1]) >= 0 && Bytes.hex (byte raw.[i + 2]) >= 0 then
                    text.Append(char (Bytes.hex (byte raw.[i + 1]) * 16 + Bytes.hex (byte raw.[i + 2]))) |> ignore
                    i <- i + 3
                else
                    text.Append(raw.[i]) |> ignore
                    i <- i + 1
            Value.Name(text.ToString())

    member private _.Literal() : Value =
        let out = ResizeArray<byte>()
        let mutable depth = 1
        at <- at + 1
        while depth > 0 && at < data.Length do
            let b = data.[at]
            at <- at + 1
            if b = 92uy && at < data.Length then
                let e = data.[at]
                at <- at + 1
                if e = byte 'n' then out.Add 10uy
                elif e = byte 'r' then out.Add 13uy
                elif e = byte 't' then out.Add 9uy
                elif e = byte 'b' then out.Add 8uy
                elif e = byte 'f' then out.Add 12uy
                elif e >= 48uy && e <= 55uy then
                    let mutable code = int e - 48
                    let mutable digits = 1
                    while digits < 3 && at < data.Length && data.[at] >= 48uy && data.[at] <= 55uy do
                        code <- code * 8 + int data.[at] - 48
                        at <- at + 1
                        digits <- digits + 1
                    out.Add(byte (code &&& 255))
                // a backslash at the end of a line continues the string
                elif e = 13uy then (if at < data.Length && data.[at] = 10uy then at <- at + 1)
                elif e <> 10uy then out.Add e
            elif b = 40uy then
                depth <- depth + 1
                out.Add b
            elif b = 41uy then
                depth <- depth - 1
                if depth > 0 then out.Add b
            else out.Add b
        Value.Text(out.ToArray())

    member private _.Hexadecimal() : Value =
        let out = ResizeArray<byte>()
        let mutable half = -1
        at <- at + 1
        while at < data.Length && data.[at] <> 62uy do
            let h = Bytes.hex data.[at]
            if h >= 0 then
                if half < 0 then half <- h
                else
                    out.Add(byte (half * 16 + h))
                    half <- -1
            at <- at + 1
        at <- at + 1
        if half >= 0 then out.Add(byte (half * 16))
        Value.Text(out.ToArray())

    member private _.Numeral() : float voption =
        let negative = data.[at] = byte '-'
        if negative || data.[at] = byte '+' then at <- at + 1
        let mutable value = 0.0
        let mutable scale = 0.0
        let mutable digits = 0
        while at < data.Length && (Bytes.isDigit data.[at] || (data.[at] = 46uy && scale = 0.0)) do
            if data.[at] = 46uy then scale <- 1.0
            else
                value <- value * 10.0 + float (int data.[at] - 48)
                scale <- scale * 10.0
                digits <- digits + 1
            at <- at + 1
        if digits = 0 then ValueNone
        else
            let value = if scale > 0.0 then value / scale else value
            ValueSome(if negative then -value else value)

    /// The next value; `Keyword ""` at the end.
    member this.Read(depth: int) : Value =
        this.SkipSpace()
        if at >= data.Length || depth > 64 then Value.Keyword ""
        else
            let b = data.[at]
            if b = 47uy then this.NameValue()
            elif b = 40uy then this.Literal()
            elif b = 60uy && at + 1 < data.Length && data.[at + 1] = 60uy then
                at <- at + 2
                let mutable entries = Map.empty
                let mutable closed = false
                while not closed do
                    match this.Read(depth + 1) with
                    | Value.Name key ->
                        match this.Read(depth + 1) with
                        | Value.Keyword ">" ->
                            at <- at + 1
                            closed <- true
                        | value -> entries <- Map.add key value entries
                    | Value.Keyword ">" ->
                        at <- at + 1
                        closed <- true
                    | Value.Keyword "" -> closed <- true
                    | _ -> ()
                Value.Dict entries
            elif b = 60uy then this.Hexadecimal()
            elif b = 91uy then
                at <- at + 1
                let items = ResizeArray<Value>()
                let mutable closed = false
                while not closed do
                    match this.Read(depth + 1) with
                    | Value.Keyword "]"
                    | Value.Keyword "" -> closed <- true
                    | value -> items.Add value
                Value.Array(List.ofSeq items)
            elif Bytes.isDelimiter b then
                at <- at + 1
                Value.Keyword(string (char b))
            elif Bytes.isDigit b || b = byte '-' || b = byte '+' || b = 46uy then
                let from = at
                match this.Numeral() with
                | ValueNone ->
                    at <- from
                    Value.Keyword(this.Word())
                | ValueSome n ->
                    // "12 0 R" is a reference
                    if Bytes.isDigit b && n = floor n then
                        let after = at
                        this.SkipSpace()
                        let mutable digits = 0
                        while at < data.Length && Bytes.isDigit data.[at] do
                            at <- at + 1
                            digits <- digits + 1
                        this.SkipSpace()
                        if digits > 0 && at < data.Length && data.[at] = byte 'R'
                           && (at + 1 >= data.Length || Bytes.isSpace data.[at + 1] || Bytes.isDelimiter data.[at + 1]) then
                            at <- at + 1
                            Value.Ref(int n)
                        else
                            at <- after
                            Value.Number n
                    else Value.Number n
            else
                match this.Word() with
                | "true" -> Value.Bool true
                | "false" -> Value.Bool false
                | "null" -> Value.Null
                | word -> Value.Keyword word

module internal Filters =

    /// what one stream of a document may unpack to
    let private Limit = 48 * 1024 * 1024

    let private flate (data: byte[]) =
        // the zlib wrapper: two bytes before the DEFLATE data, a checksum behind it
        let wrapped = data.Length >= 2 && (data.[0] &&& 0x0Fuy) = 8uy && (int data.[0] * 256 + int data.[1]) % 31 = 0
        let start = if wrapped then 2 else 0
        Inflate.inflate Limit data start (data.Length - start)

    /// The predictors of PNG, which some streams are prepared with before they are packed.
    let private unpredict (columns: int) (colors: int) (bits: int) (data: byte[]) : byte[] =
        let width = (colors * bits * columns + 7) / 8
        let pixel = max 1 ((colors * bits + 7) / 8)
        let rows = data.Length / (width + 1)
        let out = Array.zeroCreate<byte> (rows * width)
        for r in 0 .. rows - 1 do
            let kind = int data.[r * (width + 1)]
            for i in 0 .. width - 1 do
                let raw = int data.[r * (width + 1) + 1 + i]
                let left = if i >= pixel then int out.[r * width + i - pixel] else 0
                let up = if r > 0 then int out.[(r - 1) * width + i] else 0
                let corner = if r > 0 && i >= pixel then int out.[(r - 1) * width + i - pixel] else 0
                let predicted =
                    match kind with
                    | 1 -> left
                    | 2 -> up
                    | 3 -> (left + up) / 2
                    | 4 ->
                        let p = left + up - corner
                        let a, b, c = abs (p - left), abs (p - up), abs (p - corner)
                        if a <= b && a <= c then left elif b <= c then up else corner
                    | _ -> 0
                out.[r * width + i] <- byte ((raw + predicted) &&& 255)
        out

    let private ascii85 (data: byte[]) : byte[] =
        let out = ResizeArray<byte>()
        let mutable group = 0u
        let mutable count = 0
        let mutable i = 0
        let put (n: int) =
            for k in 0 .. n - 1 do out.Add(byte ((group >>> (24 - 8 * k)) &&& 255u))
        while i < data.Length && data.[i] <> byte '~' do
            let b = data.[i]
            if b = byte 'z' && count = 0 then
                group <- 0u
                put 4
            elif b >= 33uy && b <= 117uy then
                group <- group * 85u + uint32 (b - 33uy)
                count <- count + 1
                if count = 5 then
                    put 4
                    group <- 0u
                    count <- 0
            i <- i + 1
        if count > 1 then
            for _ in count .. 4 do group <- group * 85u + 84u
            put (count - 1)
        out.ToArray()

    let private asciiHex (data: byte[]) : byte[] =
        let out = ResizeArray<byte>()
        let mutable half = -1
        for i in 0 .. data.Length - 1 do
            let h = Bytes.hex data.[i]
            if h >= 0 then
                if half < 0 then half <- h
                else
                    out.Add(byte (half * 16 + h))
                    half <- -1
        if half >= 0 then out.Add(byte (half * 16))
        out.ToArray()

    let private number (key: string) (otherwise: int) (parms: Map<string, Value>) =
        match Map.tryFind key parms with
        | Some(Value.Number n) -> int n
        | _ -> otherwise

    let apply (filter: string) (parms: Map<string, Value>) (data: byte[]) : Result<byte[], string> =
        match filter with
        | "FlateDecode"
        | "Fl" ->
            flate data
            |> Result.map (fun out ->
                if number "Predictor" 1 parms >= 10 then unpredict (number "Columns" 1 parms) (number "Colors" 1 parms) (number "BitsPerComponent" 8 parms) out
                else out)
        | "ASCII85Decode"
        | "A85" -> Ok(ascii85 data)
        | "ASCIIHexDecode"
        | "AHx" -> Ok(asciiHex data)
        | other -> Error("the filter " + other + " is not read")

/// Every object of a file, and the dictionaries that say where to start.
type internal Objects(data: byte[]) =
    let objects = Dictionary<int, int * Value>()
    let mutable trailers : Map<string, Value> list = []

    let define (number: int) (place: int) (value: Value) =
        if not (objects.ContainsKey number) || fst objects.[number] <= place then objects.[number] <- (place, value)

    /// the number before "n g obj", when "obj" at `i` ends such a header
    let header (i: int) : int voption =
        let mutable at = i - 1
        let skip (test: byte -> bool) =
            let from = at
            while at >= 0 && test data.[at] do at <- at - 1
            from - at
        if skip Bytes.isSpace = 0 || skip Bytes.isDigit = 0 || skip Bytes.isSpace = 0 then ValueNone
        else
            let last = at
            let digits = skip Bytes.isDigit
            if digits = 0 || digits > 8 then ValueNone
            else
                let mutable n = 0
                for k in at + 1 .. last do n <- n * 10 + int data.[k] - 48
                ValueSome n

    let stream (lexer: Lexer) (entries: Map<string, Value>) : Value =
        let mutable start = lexer.At + 6
        if start < data.Length && data.[start] = 13uy then start <- start + 1
        if start < data.Length && data.[start] = 10uy then start <- start + 1
        let said =
            match Map.tryFind "Length" entries with
            | Some(Value.Number n) when int n >= 0 && int n <= data.Length - start ->
                let after = Lexer(data, start + int n)
                after.SkipSpace()
                if Bytes.at data after.At "endstream" then int n else -1
            | _ -> -1
        let length =
            if said >= 0 then said
            else
                let close = Bytes.find data start "endstream"
                let mutable close = if close < 0 then data.Length else close
                if close > start && data.[close - 1] = 10uy then close <- close - 1
                if close > start && data.[close - 1] = 13uy then close <- close - 1
                max 0 (close - start)
        lexer.Move(start + length)
        Value.Stream(entries, start, length)

    do
        let mutable i = 0
        while i < data.Length do
            if data.[i] = byte 'o' && Bytes.at data i "obj" then
                match header i with
                | ValueSome number ->
                    let lexer = Lexer(data, i + 3)
                    let value =
                        match lexer.Read 0 with
                        | Value.Dict entries ->
                            lexer.SkipSpace()
                            if Bytes.at data lexer.At "stream" then stream lexer entries else Value.Dict entries
                        | other -> other
                    define number i value
                    i <- max (i + 3) lexer.At
                | ValueNone -> i <- i + 3
            elif data.[i] = byte 't' && Bytes.at data i "trailer" then
                let lexer = Lexer(data, i + 7)
                match lexer.Read 0 with
                | Value.Dict entries -> trailers <- entries :: trailers
                | _ -> ()
                i <- i + 7
            else i <- i + 1

    member _.Resolve(value: Value) : Value =
        let mutable v = value
        let mutable steps = 0
        while (match v with Value.Ref _ -> true | _ -> false) && steps < 32 do
            match v with
            | Value.Ref n -> v <- if objects.ContainsKey n then snd objects.[n] else Value.Null
            | _ -> ()
            steps <- steps + 1
        v

    /// The entries of a dictionary or of a stream's dictionary; none for anything else.
    member this.Entries(value: Value) : Map<string, Value> =
        match this.Resolve value with
        | Value.Dict entries
        | Value.Stream(entries, _, _) -> entries
        | _ -> Map.empty

    member this.Get (key: string) (entries: Map<string, Value>) : Value =
        match Map.tryFind key entries with
        | Some v -> this.Resolve v
        | None -> Value.Null

    member this.Items(value: Value) : Value list =
        match this.Resolve value with
        | Value.Array items -> items
        | _ -> []

    /// The unpacked data of a stream.
    member this.Data(value: Value) : Result<byte[], string> =
        match this.Resolve value with
        | Value.Stream(entries, start, length) ->
            let raw = Array.zeroCreate<byte> length
            Array.blit data start raw 0 length
            let filters =
                match this.Get "Filter" entries with
                | Value.Name n -> [ n ]
                | Value.Array names -> names |> List.choose (fun n -> match this.Resolve n with Value.Name x -> Some x | _ -> None)
                | _ -> []
            let parms =
                match this.Get "DecodeParms" entries with
                | Value.Array items -> items |> List.map this.Entries
                | other -> [ this.Entries other ]
            filters
            |> List.mapi (fun i f -> i, f)
            |> List.fold (fun state (i, filter) ->
                match state with
                | Ok bytes -> Filters.apply filter (List.tryItem i parms |> Option.defaultValue Map.empty) bytes
                | Error e -> Error e) (Ok raw)
        | _ -> Error "not a stream"

    /// Unpack the object streams, and give the dictionaries that say where the document starts.
    member this.Open() : Map<string, Value> list =
        let packed =
            [ for pair in objects do
                  match snd pair.Value with
                  | Value.Stream(entries, _, _) ->
                      match Map.tryFind "Type" entries with
                      | Some(Value.Name "ObjStm") -> yield fst pair.Value, snd pair.Value, entries
                      | Some(Value.Name "XRef") -> trailers <- entries :: trailers
                      | _ -> ()
                  | _ -> () ]
        for place, value, entries in packed do
            match this.Data value, this.Get "N" entries, this.Get "First" entries with
            | Ok content, Value.Number count, Value.Number first ->
                let index = Lexer(content, 0)
                let places =
                    [ for _ in 1 .. int count do
                          match index.Read 0, index.Read 0 with
                          | Value.Number n, Value.Number offset -> yield int n, int offset
                          | _ -> () ]
                for number, offset in places do
                    let at = int first + offset
                    if at >= 0 && at < content.Length then define number place (Lexer(content, at).Read 0)
            | _ -> ()
        trailers

    member _.All : Value seq = objects.Values |> Seq.map snd
