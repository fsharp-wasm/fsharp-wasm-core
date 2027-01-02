/// The tests of FSharp.Wasm.Secrets: the ports under .NET and as WebAssembly GC, the .NET cipher and signer under .NET.
module FSharp.Wasm.Libs.SecretsTests

open Wasmecto
open FSharp.Wasm.Secrets

/// What a call answered; every cipher here answers at once.
let private answered (call: ('a -> unit) -> unit) : 'a =
    let mutable got = None
    call (fun a -> got <- Some a)
    match got with Some a -> a | None -> failwith "no answer"

/// A cipher that writes the name into what it seals: enough to see what the port hands on.
let private fake : Cipher =
    { Seal = fun name plain answer -> answer (Ok("s1.new." + name + "." + plain))
      Open =
        fun name text answer ->
            answer (match Sealed.parse text with
                    | Some(_, bound, plain) when bound = name -> Ok plain
                    | _ -> Error "the secret does not open") }

let private port =
    [ testCase "the key of a sealed text; what is not one has none" <| fun () ->
        Expect.equal (Sealed.keyId "s1.k2.iv.cipher", Sealed.keyId "s2.k2.iv.cipher", Sealed.keyId "plain") (Some "k2", None, None) "key ids"
      testCase "a name says what the host may use a secret for, as the hosts read it" <| fun () ->
        Expect.equal
            (SecretName.forSending "https://api.example.com" "tenant/crm", SecretName.forSigning "tenant/jwt")
            ("use:send:https://api.example.com|tenant/crm", "use:sign|tenant/jwt")
            "names"
      testCase "a stored secret is opened for one use; without one, or when it does not open, nothing is used" <| fun () ->
        let mutable uses = 0
        let using (plain: string) = uses <- uses + 1; plain.Length
        let ask name stored = answered (Secrets.withSecret fake name stored using)
        Expect.equal (ask "a" (Some "s1.k.a.four")) (Ok 4) "used"
        Expect.equal (ask "b" None) (Error "no secret b") "missing"
        Expect.equal (ask "b" (Some "s1.k.a.four")) (Error "the secret does not open") "another name"
        Expect.equal uses 1 "used once"
      testCase "reseal seals the same value with the current key, and says why it cannot" <| fun () ->
        Expect.equal (answered (Secrets.reseal fake "a" "s1.old.a.four")) (Ok "s1.new.a.four") "resealed"
        Expect.equal (answered (Secrets.reseal fake "b" "s1.old.a.four")) (Error "the secret does not open") "another name" ]

#if !FABLE_COMPILER
let private k1 = "k1:AAECAwQFBgcICQoLDA0ODxAREhMUFRYXGBkaGxwdHh8="
let private k2 = "k2:" + FSharp.Wasm.Data.Base64.encode (Array.init 32 (fun i -> byte (255 - i)))

let private under (spec: string) = match Aes256.cipher spec with Ok c -> c | Error e -> failwith e
let private seal (cipher: Cipher) name plain = match answered (cipher.Seal name plain) with Ok s -> s | Error e -> failwith e
let private unseal (cipher: Cipher) name text = answered (cipher.Open name text)

/// `text` with the character at `at` replaced by another one of the alphabet.
let private changed (at: int) (text: string) = text.Substring(0, at) + (if text.[at] = 'A' then "B" else "A") + text.Substring(at + 1)

let private aes =
    [ testCase "what the Web Crypto side sealed opens here" <| fun () ->
        let webSealed = "s1.k1.ZGVmZ2hpamtsbW5v.O3CBChCfM8F5EJxUGfoP3aBAqk050PU5EhBQbk-hWbx7i8s"
        Expect.equal (unseal (under k1) "tenant/flow/stripe" webSealed) (Ok "sk_live_Grüße €") "the shared format"
      testCase "a value comes back; two seals of it differ; the empty one too" <| fun () ->
        let c = under k1
        let a, b = seal c "n" "Grüße €", seal c "n" "Grüße €"
        Expect.equal (unseal c "n" a, unseal c "n" b, unseal c "n" (seal c "n" "")) (Ok "Grüße €", Ok "Grüße €", Ok "") "round trip"
        Expect.notEqual a b "a new IV each time"
        // a marker long enough not to turn up in random base64url by chance
        Expect.equal (Sealed.keyId a, (seal c "n" "PLAINTEXTPLAINTEXT").Contains "PLAINTEXT") (Some "k1", false) "sealed"
      testCase "under another name, or with any character of it changed, it does not open" <| fun () ->
        let c = under k1
        let text = seal c "tenant-a/crm" "token"
        Expect.equal (unseal c "tenant-b/crm" text) (Error "the secret does not open") "moved"
        for at in 0 .. text.Length - 1 do
            if text.[at] <> '.' then Expect.isTrue (Result.isError (unseal c "tenant-a/crm" (changed at text))) ("character " + string at)
        Expect.isTrue (Result.isError (unseal c "tenant-a/crm" (text.Substring(0, text.Length - 2)))) "cut"
      testCase "rotation: the new key seals, the old one still opens, and reseal moves a value over" <| fun () ->
        let old = seal (under k1) "n" "v"
        let both = under (k2 + "," + k1)
        let moved = match answered (Secrets.reseal both "n" old) with Ok s -> s | Error e -> failwith e
        Expect.equal (unseal both "n" old, Sealed.keyId moved, unseal (under k2) "n" moved) (Ok "v", Some "k2", Ok "v") "moved"
        Expect.equal (unseal (under k2) "n" old) (Error "no secret key k1") "the old key is gone"
      testCase "keys that are no keys are refused, and text that is no text" <| fun () ->
        for spec in [ ""; "k1"; "k1:short"; "k.1:" + k1.Substring 3; k1 + "," + k1; k1 + "," ] do
            Expect.isTrue (Result.isError (Aes256.cipher spec)) spec
        // (a literal "\ud800" is already U+FFFD when it is compiled)
        Expect.equal (answered ((under k1).Seal "n" (System.String(char 0xD800, 1)))) (Error "the secret is not text") "a lone surrogate" ]

let private hmac =
    let cipher = under k1
    let signer = Hmac256.signer cipher
    let name = SecretName.forSigning "tenant/jwt"
    let key = seal cipher name (String.replicate 32 "k")
    let sign name key text = answered (signer.Sign name key text)
    let holds name key text signature = answered (signer.Verify name key text signature)
    [ testCase "what the module host signed holds here, and the signature is that of HMAC-SHA-256" <| fun () ->
        // sealed and signed by fsharp-wasm-edge host/runtime/secrets.js
        let webKey = "s1.k1.2l_0C_Gg86i-TJ3n.ueK7W_ex0WfKfuP0-94VAVobn6VwHmsMrjhxh9zrbIhEahZfhW9DXlmHm8VrXZtm"
        Expect.equal (holds name webKey "header.payload" "Xsc3KP5NLkJBO5Sgz_m4XXY75y94_ihalDVYntkflsU") (Ok true) "the host's signature"
        Expect.equal (sign name key "header.payload") (Ok "Xsc3KP5NLkJBO5Sgz_m4XXY75y94_ihalDVYntkflsU") "the same one"
      testCase "a sealed key verifies what it signed and nothing else; another key does not" <| fun () ->
        let signature = match sign name key "a.b" with Ok s -> s | Error e -> failwith e
        let other = seal cipher name (String.replicate 32 "x")
        Expect.equal (holds name key "a.b" signature, holds name other "a.b" signature, holds name key "a.c" signature) (Ok true, Ok false, Ok false) "one key, one text"
        for bad in [ ""; signature.Substring 1; signature + "A"; "!" + signature.Substring 1 ] do
            Expect.equal (holds name key "a.b" bad) (Ok false) bad
      testCase "only a key sealed for signing signs, and one of 32 bytes" <| fun () ->
        Expect.equal (sign "tenant/jwt" (seal cipher "tenant/jwt" (String.replicate 32 "k")) "t") (Error "the secret is not one for signing") "another use"
        Expect.equal (sign name (seal cipher name "short") "t") (Error "a signing key has at least 32 bytes") "short"
        Expect.equal (holds (SecretName.forSigning "other") key "t" "s") (Error "the secret does not open") "moved" ]
#else
let private aes, hmac = [], []
#endif

let suites = [ testList "Secrets" (port @ aes @ hmac) ]
