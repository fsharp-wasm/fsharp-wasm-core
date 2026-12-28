namespace FSharp.Wasm.Data

open System.Text

/// RFC 4648 base64: how bytes cross a boundary that only takes text (a module hands a file to the browser, a header carries credentials).
/// `encode`/`decode` are section 4 (with padding); `encodeUrl`/`decodeUrl` are section 5 as tokens use it (JWS, PKCE): `-` and `_`, no padding.
module Base64 =

    let private alphabet = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"

    let encode (bytes: byte[]) : string =
        let sb = StringBuilder()
        let mutable i = 0
        while i < bytes.Length do
            let b0 = int bytes.[i]
            let b1 = if i + 1 < bytes.Length then int bytes.[i + 1] else 0
            let b2 = if i + 2 < bytes.Length then int bytes.[i + 2] else 0
            sb.Append(alphabet.[b0 >>> 2]).Append(alphabet.[((b0 &&& 3) <<< 4) ||| (b1 >>> 4)]) |> ignore
            sb.Append(if i + 1 < bytes.Length then alphabet.[((b1 &&& 15) <<< 2) ||| (b2 >>> 6)] else '=') |> ignore
            sb.Append(if i + 2 < bytes.Length then alphabet.[b2 &&& 63] else '=') |> ignore
            i <- i + 3
        sb.ToString()

    let private value (plus: char) (slash: char) (c: char) : int =
        if c >= 'A' && c <= 'Z' then int c - int 'A'
        elif c >= 'a' && c <= 'z' then int c - int 'a' + 26
        elif c >= '0' && c <= '9' then int c - int '0' + 52
        elif c = plus then 62
        elif c = slash then 63
        else -1

    /// `digits` characters of `text` as bytes; None for a character of another alphabet, a length no encoding has, or bits left over that are not zero.
    let private read (plus: char) (slash: char) (digits: int) (text: string) : byte[] option =
        if digits % 4 = 1 then None
        else
            let out : byte[] = Array.zeroCreate (digits * 3 / 4)
            let mutable bits = 0
            let mutable held = 0
            let mutable n = 0
            let mutable i = 0
            let mutable ok = true
            while ok && i < digits do
                let v = value plus slash text.[i]
                if v < 0 then ok <- false
                else
                    bits <- ((bits <<< 6) ||| v) &&& 0xFFFFFF
                    held <- held + 6
                    if held >= 8 then
                        held <- held - 8
                        out.[n] <- byte ((bits >>> held) &&& 0xFF)
                        n <- n + 1
                i <- i + 1
            if ok && (bits &&& ((1 <<< held) - 1)) = 0 then Some out else None

    /// The bytes of padded base64; None when the text is not exactly that (no white space, no missing padding).
    let decode (text: string) : byte[] option =
        if text.Length % 4 <> 0 then None
        else
            let pad = if text.EndsWith "==" then 2 elif text.EndsWith "=" then 1 else 0
            read '+' '/' (text.Length - pad) text

    let encodeUrl (bytes: byte[]) : string = (encode bytes).Replace("+", "-").Replace("/", "_").Replace("=", "")

    /// The bytes of unpadded base64url; None when the text is not exactly that.
    let decodeUrl (text: string) : byte[] option = read '-' '_' text.Length text
