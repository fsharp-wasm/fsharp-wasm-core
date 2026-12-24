namespace FSharp.Wasm.Data

/// DEFLATE (RFC 1951), the compression inside ZIP, PNG and PDF, undone: canonical Huffman codes, read bit by bit from the counts of their lengths.  Like `Json`: nothing of the platform, and
/// data that is not DEFLATE is an `Error`, not an exception.
module Inflate =

    /// A canonical code: how many codes there are of each length, and the symbols in the order of their codes.
    type private Code = { Count: int[]; Symbol: int[] }

    /// The code of the lengths `lengths.[from .. from + n - 1]`.
    let private code (lengths: int[]) (from: int) (n: int) : Result<Code, string> =
        let count = Array.zeroCreate<int> 16
        for i in from .. from + n - 1 do
            count.[lengths.[i]] <- count.[lengths.[i]] + 1
        let mutable left = 1
        let mutable over = false
        for length in 1 .. 15 do
            left <- (left <<< 1) - count.[length]
            if left < 0 then over <- true
        if over then Error "a Huffman code with more symbols than codes"
        else
            let next = Array.zeroCreate<int> 16
            for length in 1 .. 14 do next.[length + 1] <- next.[length] + count.[length]
            let symbol = Array.zeroCreate<int> n
            for i in 0 .. n - 1 do
                let length = lengths.[from + i]
                if length <> 0 then
                    symbol.[next.[length]] <- i
                    next.[length] <- next.[length] + 1
            Ok { Count = count; Symbol = symbol }

    /// The input, bit by bit (the low bit of a byte first).  Past the end it reads zeros and says `Short`.
    type private Input(data: byte[], start: int, length: int) =
        let stop = start + length
        let mutable at = start
        let mutable held = 0
        let mutable left = 0
        let mutable short = false
        member _.Short = short
        member _.Bit() : int =
            if left = 0 then
                if at < stop then held <- int data.[at] else short <- true
                at <- at + 1
                left <- 8
            let bit = held &&& 1
            held <- held >>> 1
            left <- left - 1
            bit
        member this.Bits(n: int) : int =
            let mutable value = 0
            for i in 0 .. n - 1 do value <- value ||| (this.Bit() <<< i)
            value
        /// drop what is left of the byte that is being read
        member _.Align() = left <- 0
        /// The next symbol of a code, -1 when the bits are none of its codes.
        member this.Symbol(c: Code) : int =
            let mutable value = 0
            let mutable first = 0
            let mutable index = 0
            let mutable length = 1
            let mutable symbol = -1
            while symbol < 0 && length <= 15 do
                value <- value ||| this.Bit()
                let count = c.Count.[length]
                if value - first < count then symbol <- c.Symbol.[index + value - first]
                else
                    index <- index + count
                    first <- (first + count) <<< 1
                    value <- value <<< 1
                    length <- length + 1
            symbol

    /// What has been written; it grows as needed and never past `limit` (a small file must not fill the memory).
    type private Output(limit: int) =
        let mutable data = Array.zeroCreate<byte> (min limit 4096)
        let mutable count = 0
        let mutable full = false
        member _.Count = count
        member _.Full = full
        member _.Add(b: byte) =
            if count = limit then full <- true
            else
                if count = data.Length then
                    let bigger = Array.zeroCreate<byte> (min limit (max 16 (data.Length * 2)))
                    Array.blit data 0 bigger 0 count
                    data <- bigger
                data.[count] <- b
                count <- count + 1
        /// `length` bytes that stand `distance` back, one by one: they may overlap what is being written
        member this.Repeat(distance: int, length: int) =
            for _ in 1 .. length do
                if not full then this.Add data.[count - distance]
        member _.ToArray() : byte[] =
            let out = Array.zeroCreate<byte> count
            Array.blit data 0 out 0 count
            out

    let private lengthBase = [| 3; 4; 5; 6; 7; 8; 9; 10; 11; 13; 15; 17; 19; 23; 27; 31; 35; 43; 51; 59; 67; 83; 99; 115; 131; 163; 195; 227; 258 |]
    let private lengthExtra = [| 0; 0; 0; 0; 0; 0; 0; 0; 1; 1; 1; 1; 2; 2; 2; 2; 3; 3; 3; 3; 4; 4; 4; 4; 5; 5; 5; 5; 0 |]
    let private distanceBase = [| 1; 2; 3; 4; 5; 7; 9; 13; 17; 25; 33; 49; 65; 97; 129; 193; 257; 385; 513; 769; 1025; 1537; 2049; 3073; 4097; 6145; 8193; 12289; 16385; 24577 |]
    let private distanceExtra = [| 0; 0; 0; 0; 1; 1; 2; 2; 3; 3; 4; 4; 5; 5; 6; 6; 7; 7; 8; 8; 9; 9; 10; 10; 11; 11; 12; 12; 13; 13 |]
    /// the order in which the lengths of the code of code lengths are written
    let private order = [| 16; 17; 18; 0; 8; 7; 9; 6; 10; 5; 11; 4; 12; 3; 13; 2; 14; 1; 15 |]

    /// A block of literals and back references up to its end symbol; "" when it ended well.
    let private block (input: Input) (output: Output) (literals: Code) (distances: Code) : string =
        let mutable problem = ""
        let mutable ended = false
        while not ended && problem = "" do
            let symbol = input.Symbol literals
            if input.Short then problem <- "the data ends in the middle of a block"
            elif symbol < 0 || symbol > 285 then problem <- "a code that stands for nothing"
            elif symbol < 256 then output.Add(byte symbol)
            elif symbol = 256 then ended <- true
            else
                let length = lengthBase.[symbol - 257] + input.Bits lengthExtra.[symbol - 257]
                let d = input.Symbol distances
                if d < 0 || d > 29 then problem <- "a distance code that stands for nothing"
                else
                    let distance = distanceBase.[d] + input.Bits distanceExtra.[d]
                    if distance > output.Count then problem <- "a reference to before the beginning"
                    else output.Repeat(distance, length)
            if output.Full then problem <- "more data than it may be"
        problem

    let private stored (input: Input) (output: Output) : string =
        input.Align()
        let length = input.Bits 16
        let check = input.Bits 16
        if input.Short || length <> (check ^^^ 0xFFFF) then "a stored block whose length does not check"
        else
            for _ in 1 .. length do output.Add(byte (input.Bits 8))
            if input.Short then "the data ends in the middle of a stored block"
            elif output.Full then "more data than it may be"
            else ""

    let private fixedBlock (input: Input) (output: Output) : string =
        let lengths = Array.init 318 (fun i -> if i < 144 then 8 elif i < 256 then 9 elif i < 280 then 7 elif i < 288 then 8 else 5)
        match code lengths 0 288, code lengths 288 30 with
        | Ok literals, Ok distances -> block input output literals distances
        | Error e, _
        | _, Error e -> e

    /// A block that brings its own codes: their lengths, themselves in a code.
    let private dynamicBlock (input: Input) (output: Output) : string =
        let literalCount = input.Bits 5 + 257
        let distanceCount = input.Bits 5 + 1
        let codeCount = input.Bits 4 + 4
        let codeLengths = Array.zeroCreate<int> 19
        for i in 0 .. codeCount - 1 do codeLengths.[order.[i]] <- input.Bits 3
        match code codeLengths 0 19 with
        | Error e -> e
        | Ok lengthCode ->
            let total = literalCount + distanceCount
            let lengths = Array.zeroCreate<int> total
            let mutable at = 0
            let mutable problem = if literalCount > 286 || distanceCount > 30 then "too many codes" else ""
            while problem = "" && at < total do
                let symbol = input.Symbol lengthCode
                if input.Short || symbol < 0 then problem <- "the code lengths do not read"
                elif symbol < 16 then
                    lengths.[at] <- symbol
                    at <- at + 1
                else
                    let value = if symbol = 16 && at > 0 then lengths.[at - 1] else 0
                    let times = if symbol = 16 then 3 + input.Bits 2 elif symbol = 17 then 3 + input.Bits 3 else 11 + input.Bits 7
                    if (symbol = 16 && at = 0) || at + times > total then problem <- "a repeated code length with nothing to repeat or no room"
                    else
                        for _ in 1 .. times do
                            lengths.[at] <- value
                            at <- at + 1
            if problem <> "" then problem
            elif lengths.[256] = 0 then "a block without an end"
            else
                match code lengths 0 literalCount, code lengths literalCount distanceCount with
                | Ok literals, Ok distances -> block input output literals distances
                | Error e, _
                | _, Error e -> e

    /// The data that `data.[start .. start + length - 1]` stands for, at most `limit` bytes of it.
    let inflate (limit: int) (data: byte[]) (start: int) (length: int) : Result<byte[], string> =
        if start < 0 || length < 0 || length > data.Length - start then Error "the compressed data is not where it was said to be"
        else
            let input = Input(data, start, length)
            let output = Output limit
            let mutable problem = ""
            let mutable last = false
            while problem = "" && not last do
                last <- input.Bit() = 1
                let kind = input.Bits 2
                problem <-
                    if input.Short then "the data ends before its last block"
                    elif kind = 0 then stored input output
                    elif kind = 1 then fixedBlock input output
                    elif kind = 2 then dynamicBlock input output
                    else "a block of no known kind"
            if problem = "" then Ok(output.ToArray()) else Error problem
