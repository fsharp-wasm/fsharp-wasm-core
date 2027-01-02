namespace FSharp.Wasm.Secrets

// The cipher of a .NET host.  A module has none of its own: its host does this (fsharp-wasm-edge, host/runtime/secrets.js, the same format).
#if !FABLE_COMPILER
open System
open System.Security.Cryptography
open System.Text
open FSharp.Wasm.Data

module Aes256 =

    let private ivLength, tagLength = 12, 16
    // strict both ways: a text that is not UTF-16 or bytes that are not UTF-8 are refused, never replaced
    let private utf8 = UTF8Encoding(false, true)
    let private bound (key: string) (name: string) : byte[] = utf8.GetBytes("fw-secret/1\n" + key + "\n" + name)

    let private isId (id: string) =
        id.Length > 0 && id.Length <= 32 && id |> Seq.forall (fun c -> Char.IsAsciiLetterOrDigit c || c = '-' || c = '_')

    /// `"k2:<base64 of 32 bytes>,k1:<...>"`: the first key seals, every one opens.
    let private ring (spec: string) : Result<(string * byte[]) list, string> =
        let entry (text: string) =
            match text.Trim().Split ':' with
            | [| id; key |] when isId id ->
                match Base64.decode key with
                | Some bytes when bytes.Length = 32 -> Some(id, bytes)
                | _ -> None
            | _ -> None
        let entries = spec.Split ',' |> Array.toList |> List.map entry
        let keys = List.choose id entries
        if keys.Length = entries.Length && (keys |> List.distinctBy fst).Length = keys.Length then Ok keys
        else Error "the secret keys are \"id:<base64 of 32 bytes>\", separated by commas, each id once"

    let private sealWith (key: byte[]) (id: string) (name: string) (plain: string) =
        let iv = RandomNumberGenerator.GetBytes ivLength
        let data = utf8.GetBytes plain
        let cipher, tag = Array.zeroCreate<byte> data.Length, Array.zeroCreate<byte> tagLength
        use gcm = new AesGcm(key, tagLength)
        gcm.Encrypt(iv, data, cipher, tag, bound id name)
        $"s1.{id}.{Base64.encodeUrl iv}.{Base64.encodeUrl (Array.append cipher tag)}"

    let private openWith (key: byte[]) (id: string) (name: string) (iv: byte[]) (boxed': byte[]) =
        let plain = Array.zeroCreate<byte> (boxed'.Length - tagLength)
        use gcm = new AesGcm(key, tagLength)
        gcm.Decrypt(iv, boxed'.AsSpan(0, plain.Length), boxed'.AsSpan plain.Length, plain.AsSpan(), bound id name)
        utf8.GetString plain

    /// The cipher under the keys of `spec` (an environment variable or the operating system's key store; `openssl rand -base64 32` makes a key).
    let cipher (spec: string) : Result<Cipher, string> =
        ring spec
        |> Result.map (fun keys ->
            let current, key = keys.Head
            let refused = Error "the secret does not open"
            { Seal =
                fun name plain answer ->
                    answer (try Ok(sealWith key current name plain) with :? EncoderFallbackException -> Error "the secret is not text")
              Open =
                fun name sealedText answer ->
                    answer (
                        match Sealed.parse sealedText with
                        | None -> refused
                        | Some(id, iv, boxed') ->
                            match List.tryFind (fst >> (=) id) keys, Base64.decodeUrl iv, Base64.decodeUrl boxed' with
                            | None, _, _ -> Error("no secret key " + id)
                            | Some(_, key), Some iv, Some bytes when iv.Length = ivLength && bytes.Length >= tagLength ->
                                try Ok(openWith key id name iv bytes) with
                                | :? CryptographicException | :? ArgumentException -> refused
                            | _ -> refused) })
#endif
