namespace FSharp.Wasm.Secrets

// The signer of a .NET host, with the rules and the texts of a module host (fsharp-wasm-edge, host/runtime/secrets.js).
#if !FABLE_COMPILER
open System
open System.Security.Cryptography
open System.Text
open FSharp.Wasm.Data

module Hmac256 =

    /// The signer over the cipher that holds the keys (`Aes256.cipher`).
    let signer (cipher: Cipher) : Signer =
        let mac (name: string) (sealedKey: string) (text: string) (answer: Result<byte[], string> -> unit) =
            if not (name.StartsWith(SecretName.forSigning "", StringComparison.Ordinal)) then answer (Error "the secret is not one for signing")
            else
                cipher.Open name sealedKey (fun opened ->
                    answer (
                        opened
                        |> Result.bind (fun key ->
                            let key = Encoding.UTF8.GetBytes key
                            if key.Length < 32 then Error "a signing key has at least 32 bytes"      // RFC 7518, 3.2
                            else Ok(HMACSHA256.HashData(key, Encoding.UTF8.GetBytes text)))))
        { Sign = fun name sealedKey text answer -> mac name sealedKey text (Result.map Base64.encodeUrl >> answer)
          Verify =
            fun name sealedKey text signature answer ->
                mac name sealedKey text (
                    Result.map (fun expected ->
                        match Base64.decodeUrl signature with
                        | Some given -> CryptographicOperations.FixedTimeEquals(ReadOnlySpan given, ReadOnlySpan expected)
                        | None -> false)
                    >> answer) }
#endif
