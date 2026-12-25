/// QR codes (ISO/IEC 18004): a text as UTF-8 bytes, in the smallest of the 40 versions that holds it at the asked level of error correction, with the mask that reads best.
/// The result is the square of modules without the quiet zone: whoever draws it leaves four light modules around it.
namespace FSharp.Wasm.Qr

/// How much of the code may be damaged: about 7, 15, 25 or 30 %.
type Level =
    | Low
    | Medium
    | Quartile
    | High

/// `Modules.[y * Size + x]` is true where the module is dark.
type Code =
    { Size: int
      Modules: bool array }

    member c.Dark(x: int, y: int) : bool = c.Modules.[y * c.Size + x]

module Qr =

    /// Error correction codewords per block, and blocks, by level (rows: L, M, Q, H) and version (1 to 40).
    let private eccPerBlock =
        [| [| 7; 10; 15; 20; 26; 18; 20; 24; 30; 18; 20; 24; 26; 30; 22; 24; 28; 30; 28; 28; 28; 28; 30; 30; 26; 28; 30; 30; 30; 30; 30; 30; 30; 30; 30; 30; 30; 30; 30; 30 |]
           [| 10; 16; 26; 18; 24; 16; 18; 22; 22; 26; 30; 22; 22; 24; 24; 28; 28; 26; 26; 26; 26; 28; 28; 28; 28; 28; 28; 28; 28; 28; 28; 28; 28; 28; 28; 28; 28; 28; 28; 28 |]
           [| 13; 22; 18; 26; 18; 24; 18; 22; 20; 24; 28; 26; 24; 20; 30; 24; 28; 28; 26; 30; 28; 30; 30; 30; 30; 28; 30; 30; 30; 30; 30; 30; 30; 30; 30; 30; 30; 30; 30; 30 |]
           [| 17; 28; 22; 16; 22; 28; 26; 26; 24; 28; 24; 28; 22; 24; 24; 30; 28; 28; 26; 28; 30; 24; 30; 30; 30; 30; 30; 30; 30; 30; 30; 30; 30; 30; 30; 30; 30; 30; 30; 30 |] |]

    let private blockCount =
        [| [| 1; 1; 1; 1; 1; 2; 2; 2; 2; 4; 4; 4; 4; 4; 6; 6; 6; 6; 7; 8; 8; 9; 9; 10; 12; 12; 12; 13; 14; 15; 16; 17; 18; 19; 19; 20; 21; 22; 24; 25 |]
           [| 1; 1; 1; 2; 2; 4; 4; 4; 5; 5; 5; 8; 9; 9; 10; 10; 11; 13; 14; 16; 17; 17; 18; 20; 21; 23; 25; 26; 28; 29; 31; 33; 35; 37; 38; 40; 43; 45; 47; 49 |]
           [| 1; 1; 2; 2; 4; 4; 6; 6; 8; 8; 8; 10; 12; 16; 12; 17; 16; 18; 21; 20; 23; 23; 25; 27; 29; 34; 34; 35; 38; 40; 43; 45; 48; 51; 53; 56; 59; 62; 65; 68 |]
           [| 1; 1; 2; 4; 4; 4; 5; 6; 8; 8; 11; 11; 16; 16; 18; 16; 19; 21; 25; 25; 25; 34; 30; 32; 35; 37; 40; 42; 45; 48; 51; 54; 57; 60; 63; 66; 70; 74; 77; 81 |] |]

    let private row (level: Level) : int =
        match level with
        | Low -> 0
        | Medium -> 1
        | Quartile -> 2
        | High -> 3

    /// The two bits the format information names a level with.
    let private formatLevel (level: Level) : int =
        match level with
        | Low -> 1
        | Medium -> 0
        | Quartile -> 3
        | High -> 2

    /// The modules of a version that carry codewords (all but the function patterns).
    let private rawModules (version: int) : int =
        let base' = (16 * version + 128) * version + 64
        if version < 2 then base'
        else
            let aligned = version / 7 + 2
            base' - ((25 * aligned - 10) * aligned - 55) - (if version >= 7 then 36 else 0)

    let private dataCodewords (level: Level) (version: int) : int =
        rawModules version / 8 - eccPerBlock.[row level].[version - 1] * blockCount.[row level].[version - 1]

    let private countBits (version: int) : int = if version < 10 then 8 else 16

    // ── codewords ────────────────────────────────────────────────────────────

    /// Mode, length, bytes, terminator and padding.
    let private dataBits (version: int) (capacity: int) (bytes: byte array) : int array =
        let words = Array.zeroCreate<int> capacity
        let mutable at = 0
        let put (value: int) (bits: int) =
            for i in bits - 1 .. -1 .. 0 do
                if (value >>> i) &&& 1 = 1 then words.[at >>> 3] <- words.[at >>> 3] ||| (0x80 >>> (at &&& 7))
                at <- at + 1
        put 4 4
        put bytes.Length (countBits version)
        for b in bytes do put (int b) 8
        // a terminator of up to four zeros, then up to a whole byte: both are zeros already
        let used = (min (at + 4) (capacity * 8) + 7) / 8
        for i in used .. capacity - 1 do words.[i] <- if (i - used) % 2 = 0 then 0xEC else 0x11
        words

    /// Multiplication in GF(256) modulo x^8 + x^4 + x^3 + x^2 + 1.
    let private times (x: int) (y: int) : int =
        let mutable z = 0
        for i in 7 .. -1 .. 0 do
            z <- (z <<< 1) ^^^ ((z >>> 7) * 0x11D)
            z <- z ^^^ (((y >>> i) &&& 1) * x)
        z

    /// The Reed-Solomon generator of a degree, without its leading 1.
    let private generator (degree: int) : int array =
        let g = Array.zeroCreate<int> degree
        g.[degree - 1] <- 1
        let mutable root = 1
        for _ in 1 .. degree do
            for j in 0 .. degree - 1 do
                g.[j] <- times g.[j] root
                if j + 1 < degree then g.[j] <- g.[j] ^^^ g.[j + 1]
            root <- times root 2
        g

    let private remainder (divisor: int array) (data: int array) : int array =
        let r = Array.zeroCreate<int> divisor.Length
        for b in data do
            let factor = b ^^^ r.[0]
            for i in 0 .. r.Length - 2 do r.[i] <- r.[i + 1]
            r.[r.Length - 1] <- 0
            for i in 0 .. r.Length - 1 do r.[i] <- r.[i] ^^^ times divisor.[i] factor
        r

    /// The data in blocks, each with its correction, one codeword of each in turn.
    let private interleave (level: Level) (version: int) (data: int array) : int array =
        let blocks = blockCount.[row level].[version - 1]
        let ecc = eccPerBlock.[row level].[version - 1]
        let total = rawModules version / 8
        let short = blocks - total % blocks
        let shortData = total / blocks - ecc
        let start (i: int) = i * shortData + max 0 (i - short)
        let size (i: int) = shortData + (if i < short then 0 else 1)
        let parts = Array.init blocks (fun i -> Array.sub data (start i) (size i))
        let divisor = generator ecc
        let checks = parts |> Array.map (remainder divisor)
        let out = Array.zeroCreate<int> total
        let mutable at = 0
        let take (from: int array array) (length: int) =
            for i in 0 .. length - 1 do
                for part in from do
                    if i < part.Length then
                        out.[at] <- part.[i]
                        at <- at + 1
        take parts (shortData + 1)
        take checks ecc
        out

    // ── the square ───────────────────────────────────────────────────────────

    type private Grid = { Size: int; Dark: bool array; Fixed: bool array }

    /// A module of a function pattern: the data flows around it.
    let private fix' (g: Grid) (x: int) (y: int) (dark: bool) : unit =
        g.Dark.[y * g.Size + x] <- dark
        g.Fixed.[y * g.Size + x] <- true

    let private alignmentPositions (version: int) : int array =
        if version = 1 then [||]
        else
            let count = version / 7 + 2
            let step = if version = 32 then 26 else (version * 4 + count * 2 + 1) / (count * 2 - 2) * 2
            Array.init count (fun i -> if i = 0 then 6 else version * 4 + 10 - (count - 1 - i) * step)

    /// The 15 bits that say level and mask, twice.
    let private format (g: Grid) (level: Level) (mask: int) : unit =
        let data = (formatLevel level <<< 3) ||| mask
        let mutable r = data
        for _ in 1 .. 10 do r <- (r <<< 1) ^^^ ((r >>> 9) * 0x537)
        let bits = ((data <<< 10) ||| r) ^^^ 0x5412
        let bit (i: int) = (bits >>> i) &&& 1 = 1
        for i in 0 .. 5 do fix' g 8 i (bit i)
        fix' g 8 7 (bit 6)
        fix' g 8 8 (bit 7)
        fix' g 7 8 (bit 8)
        for i in 9 .. 14 do fix' g (14 - i) 8 (bit i)
        for i in 0 .. 7 do fix' g (g.Size - 1 - i) 8 (bit i)
        for i in 8 .. 14 do fix' g 8 (g.Size - 15 + i) (bit i)
        fix' g 8 (g.Size - 8) true

    let private patterns (version: int) : Grid =
        let size = version * 4 + 17
        let g = { Size = size; Dark = Array.zeroCreate (size * size); Fixed = Array.zeroCreate (size * size) }
        for i in 0 .. size - 1 do
            fix' g 6 i (i % 2 = 0)
            fix' g i 6 (i % 2 = 0)
        // finders with their separators: rings by the distance from the centre
        let ring (cx: int) (cy: int) (reach: int) (light: int -> bool) =
            for dy in -reach .. reach do
                for dx in -reach .. reach do
                    let x, y = cx + dx, cy + dy
                    if x >= 0 && x < size && y >= 0 && y < size then fix' g x y (not (light (max (abs dx) (abs dy))))
        for cx, cy in [ 3, 3; size - 4, 3; 3, size - 4 ] do ring cx cy 4 (fun d -> d = 2 || d = 4)
        let at = alignmentPositions version
        let last = at.Length - 1
        for i in 0 .. last do
            for j in 0 .. last do
                // the three corners belong to the finders
                if not ((i = 0 && j = 0) || (i = 0 && j = last) || (i = last && j = 0)) then ring at.[i] at.[j] 2 (fun d -> d = 1)
        // keeps the places of the format information free of data; written for good when the mask is chosen
        format g Low 0
        if version >= 7 then
            let mutable r = version
            for _ in 1 .. 12 do r <- (r <<< 1) ^^^ ((r >>> 11) * 0x1F25)
            let bits = (version <<< 12) ||| r
            for i in 0 .. 17 do
                let a, b = size - 11 + i % 3, i / 3
                let dark = (bits >>> i) &&& 1 = 1
                fix' g a b dark
                fix' g b a dark
        g

    /// The codewords go up and down in columns of two, from the right, around what is fixed.
    let private place (g: Grid) (words: int array) : unit =
        let mutable bit = 0
        let mutable right = g.Size - 1
        while right >= 1 do
            if right = 6 then right <- 5
            let upward = ((right + 1) &&& 2) = 0
            for step in 0 .. g.Size - 1 do
                let y = if upward then g.Size - 1 - step else step
                for x in [ right; right - 1 ] do
                    let i = y * g.Size + x
                    if not g.Fixed.[i] && bit < words.Length * 8 then
                        g.Dark.[i] <- (words.[bit >>> 3] >>> (7 - (bit &&& 7))) &&& 1 = 1
                        bit <- bit + 1
            right <- right - 2

    let private inverts (mask: int) (x: int) (y: int) : bool =
        match mask with
        | 0 -> (x + y) % 2 = 0
        | 1 -> y % 2 = 0
        | 2 -> x % 3 = 0
        | 3 -> (x + y) % 3 = 0
        | 4 -> (x / 3 + y / 2) % 2 = 0
        | 5 -> x * y % 2 + x * y % 3 = 0
        | 6 -> (x * y % 2 + x * y % 3) % 2 = 0
        | _ -> ((x + y) % 2 + x * y % 3) % 2 = 0

    let private masked (g: Grid) (level: Level) (mask: int) : Grid =
        let out = { g with Dark = Array.copy g.Dark }
        for y in 0 .. g.Size - 1 do
            for x in 0 .. g.Size - 1 do
                let i = y * g.Size + x
                if not g.Fixed.[i] && inverts mask x y then out.Dark.[i] <- not out.Dark.[i]
        format out level mask
        out

    /// What makes a code hard to read: long runs, blocks, what looks like a finder, an uneven share of dark.
    let private penalty (g: Grid) : int =
        let n = g.Size
        let mutable score = 0
        let line (get: int -> bool) =
            let mutable run = 0
            let mutable previous = false
            // the last eleven modules as bits, for the finder look-alike: 1011101 with four light on one side
            let mutable window = 0
            for i in 0 .. n - 1 do
                let dark = get i
                if i > 0 && dark = previous then run <- run + 1 else run <- 1
                if run = 5 then score <- score + 3
                elif run > 5 then score <- score + 1
                previous <- dark
                window <- ((window <<< 1) ||| (if dark then 1 else 0)) &&& 0x7FF
                if i >= 10 && (window = 0x5D0 || window = 0x05D) then score <- score + 40
        for k in 0 .. n - 1 do
            line (fun i -> g.Dark.[k * n + i])
            line (fun i -> g.Dark.[i * n + k])
        let mutable dark = 0
        for y in 0 .. n - 1 do
            for x in 0 .. n - 1 do
                let d = g.Dark.[y * n + x]
                if d then dark <- dark + 1
                if x < n - 1 && y < n - 1 && d = g.Dark.[y * n + x + 1] && d = g.Dark.[(y + 1) * n + x] && d = g.Dark.[(y + 1) * n + x + 1] then score <- score + 3
        let total = n * n
        score + ((abs (dark * 20 - total * 10) + total - 1) / total - 1) * 10

    /// The code of a text, or why there is none (it does not fit the largest version).
    let encode (level: Level) (text: string) : Result<Code, string> =
        let bytes = System.Text.Encoding.UTF8.GetBytes text
        let fits (version: int) = 4 + countBits version + bytes.Length * 8 <= dataCodewords level version * 8
        match List.tryFind fits [ 1 .. 40 ] with
        | None -> Error("too long for a QR code: " + string bytes.Length + " bytes")
        | Some version ->
            let grid = patterns version
            place grid (interleave level version (dataBits version (dataCodewords level version) bytes))
            let mutable best = masked grid level 0
            let mutable lowest = penalty best
            for mask in 1 .. 7 do
                let candidate = masked grid level mask
                let score = penalty candidate
                if score < lowest then
                    best <- candidate
                    lowest <- score
            Ok { Size = best.Size; Modules = best.Dark }
