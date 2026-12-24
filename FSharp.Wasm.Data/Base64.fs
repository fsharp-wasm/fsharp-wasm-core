namespace FSharp.Wasm.Data

open System.Text

/// RFC 4648 base64: how bytes cross a boundary that only takes text (a module hands a file to the browser, a header carries credentials).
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
