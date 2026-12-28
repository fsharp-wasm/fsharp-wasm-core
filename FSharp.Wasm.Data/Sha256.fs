namespace FSharp.Wasm.Data

/// SHA-256 (FIPS 180-4) and HMAC-SHA256 (RFC 2104): what a server keeps of a secret it only has to recognise, what names bytes by their content, and what proves who wrote them.  Not for passphrases: those are stretched (PBKDF2) where they are typed.
module Sha256 =

    let private constants =
        [| 0x428a2f98u; 0x71374491u; 0xb5c0fbcfu; 0xe9b5dba5u; 0x3956c25bu; 0x59f111f1u; 0x923f82a4u; 0xab1c5ed5u
           0xd807aa98u; 0x12835b01u; 0x243185beu; 0x550c7dc3u; 0x72be5d74u; 0x80deb1feu; 0x9bdc06a7u; 0xc19bf174u
           0xe49b69c1u; 0xefbe4786u; 0x0fc19dc6u; 0x240ca1ccu; 0x2de92c6fu; 0x4a7484aau; 0x5cb0a9dcu; 0x76f988dau
           0x983e5152u; 0xa831c66du; 0xb00327c8u; 0xbf597fc7u; 0xc6e00bf3u; 0xd5a79147u; 0x06ca6351u; 0x14292967u
           0x27b70a85u; 0x2e1b2138u; 0x4d2c6dfcu; 0x53380d13u; 0x650a7354u; 0x766a0abbu; 0x81c2c92eu; 0x92722c85u
           0xa2bfe8a1u; 0xa81a664bu; 0xc24b8b70u; 0xc76c51a3u; 0xd192e819u; 0xd6990624u; 0xf40e3585u; 0x106aa070u
           0x19a4c116u; 0x1e376c08u; 0x2748774cu; 0x34b0bcb5u; 0x391c0cb3u; 0x4ed8aa4au; 0x5b9cca4fu; 0x682e6ff3u
           0x748f82eeu; 0x78a5636fu; 0x84c87814u; 0x8cc70208u; 0x90befffau; 0xa4506cebu; 0xbef9a3f7u; 0xc67178f2u |]

    let private rotate (x: uint32) (n: int) : uint32 = (x >>> n) ||| (x <<< (32 - n))

    /// The 32 bytes of the digest.
    let hash (data: byte[]) : byte[] =
        // the data, a one bit, zeros, and its length in bits, to a whole number of 64-byte blocks
        let size = ((data.Length + 8) / 64 + 1) * 64
        let padded : byte[] = Array.zeroCreate size
        Array.blit data 0 padded 0 data.Length
        padded.[data.Length] <- 0x80uy
        let bits = uint64 data.Length * 8UL
        for i in 0 .. 7 do
            padded.[size - 1 - i] <- byte ((bits >>> (8 * i)) &&& 0xFFUL)
        let state = [| 0x6a09e667u; 0xbb67ae85u; 0x3c6ef372u; 0xa54ff53au; 0x510e527fu; 0x9b05688cu; 0x1f83d9abu; 0x5be0cd19u |]
        let w : uint32[] = Array.zeroCreate 64
        for block in 0 .. size / 64 - 1 do
            let at = block * 64
            for t in 0 .. 15 do
                let j = at + 4 * t
                w.[t] <- (uint32 padded.[j] <<< 24) ||| (uint32 padded.[j + 1] <<< 16) ||| (uint32 padded.[j + 2] <<< 8) ||| uint32 padded.[j + 3]
            for t in 16 .. 63 do
                let x, y = w.[t - 15], w.[t - 2]
                w.[t] <- w.[t - 16] + (rotate x 7 ^^^ rotate x 18 ^^^ (x >>> 3)) + w.[t - 7] + (rotate y 17 ^^^ rotate y 19 ^^^ (y >>> 10))
            let mutable a, b, c, d = state.[0], state.[1], state.[2], state.[3]
            let mutable e, f, g, h = state.[4], state.[5], state.[6], state.[7]
            for t in 0 .. 63 do
                let one = h + (rotate e 6 ^^^ rotate e 11 ^^^ rotate e 25) + ((e &&& f) ^^^ (~~~e &&& g)) + constants.[t] + w.[t]
                let two = (rotate a 2 ^^^ rotate a 13 ^^^ rotate a 22) + ((a &&& b) ^^^ (a &&& c) ^^^ (b &&& c))
                h <- g
                g <- f
                f <- e
                e <- d + one
                d <- c
                c <- b
                b <- a
                a <- one + two
            for i, v in [ 0, a; 1, b; 2, c; 3, d; 4, e; 5, f; 6, g; 7, h ] do
                state.[i] <- state.[i] + v
        let out : byte[] = Array.zeroCreate 32
        for i in 0 .. 31 do
            out.[i] <- byte ((state.[i / 4] >>> (24 - 8 * (i % 4))) &&& 0xFFu)
        out

    /// The bytes as lower-case hex.
    let toHex (bytes: byte[]) : string =
        let digits = "0123456789abcdef"
        let chars : char[] = Array.zeroCreate (2 * bytes.Length)
        for i in 0 .. bytes.Length - 1 do
            chars.[2 * i] <- digits.[int bytes.[i] >>> 4]
            chars.[2 * i + 1] <- digits.[int bytes.[i] &&& 15]
        System.String(chars)

    /// HMAC-SHA256 of the data under the key (RFC 2104).  Compare two of them with `equal`.
    let hmac (key: byte[]) (data: byte[]) : byte[] =
        let block : byte[] = Array.zeroCreate 64
        let short = if key.Length > 64 then hash key else key
        Array.blit short 0 block 0 short.Length
        let keyed (pad: byte) (message: byte[]) = hash (Array.append (Array.map (fun b -> b ^^^ pad) block) message)
        keyed 0x5cuy (keyed 0x36uy data)

    /// Equal digests, in a time that does not tell where they differ.
    let equal (a: byte[]) (b: byte[]) : bool =
        let mutable differences = a.Length ^^^ b.Length
        for i in 0 .. (min a.Length b.Length) - 1 do
            differences <- differences ||| int (a.[i] ^^^ b.[i])
        differences = 0
