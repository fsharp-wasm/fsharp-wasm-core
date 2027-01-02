namespace FSharp.Wasm.Secrets

/// AES-256-GCM under keys that the program never sees: what a host provides.  The name is bound to the sealed text, so a value cannot be moved under
/// another one.  Continuation style, because a platform's cryptography does not answer at once.  In a module: `{ Seal = Host.seal; Open = Host.unseal }`.
type Cipher =
    { /// name, plain text -> sealed text
      Seal: string -> string -> (Result<string, string> -> unit) -> unit
      /// name, sealed text -> plain text; `Error` under another name, without its key, or when a character of it changed
      Open: string -> string -> (Result<string, string> -> unit) -> unit }

/// HMAC-SHA-256 with a key that is sealed under `SecretName.forSigning` and has at least 32 bytes: the key is opened where it is used, never handed to
/// the caller.  In a module: `{ Sign = Host.secretSign; Verify = Host.secretVerify }`.
type Signer =
    { /// name, sealed key, text -> signature (base64url)
      Sign: string -> string -> string -> (Result<string, string> -> unit) -> unit
      /// name, sealed key, text, signature -> whether it is the one of this key over this text
      Verify: string -> string -> string -> string -> (Result<bool, string> -> unit) -> unit }

/// The sealed text, `s1.<key id>.<iv>.<cipher and tag>` (base64url), with "fw-secret/1\n<key id>\n<name>" as associated data: what an application stores.
module Sealed =

    /// The key id, IV and cipher of a sealed text; None: it is not one.
    let parse (text: string) : (string * string * string) option =
        match text.Split '.' with
        | [| "s1"; key; iv; cipher |] -> Some(key, iv, cipher)
        | _ -> None

    /// Which key sealed a text: an old key is removed once no stored value names it.
    let keyId (text: string) : string option = parse text |> Option.map (fun (key, _, _) -> key)

/// What a module host may use a secret for is part of its name, which the sealed text is bound to (docs/sealing.md): a value sealed under one of these does
/// not open in a module, and under no other name.  Every other name opens.
module SecretName =

    /// For a header of a request to `origin` ("https://api.example.com"), which the host fills (`Host.sendWith` of the server layer).
    let forSending (origin: string) (name: string) : string = "use:send:" + origin + "|" + name

    /// For HMAC-SHA-256 signatures that the host makes and checks (`Host.secretSign`, `Host.secretVerify`).
    let forSigning (name: string) : string = "use:sign|" + name

module Secrets =

    /// The plain value of what is stored under `name`, for one use: opened, handed to `using`, not kept.
    let withSecret (cipher: Cipher) (name: string) (stored: string option) (using: string -> 'r) (answer: Result<'r, string> -> unit) : unit =
        match stored with
        | Some sealedText -> cipher.Open name sealedText (Result.map using >> answer)
        | None -> answer (Error("no secret " + name))

    /// The same value sealed anew, with the key that seals now (rotation).
    let reseal (cipher: Cipher) (name: string) (sealedText: string) (answer: Result<string, string> -> unit) : unit =
        cipher.Open name sealedText (function
            | Ok plain -> cipher.Seal name plain answer
            | Error why -> answer (Error why))
