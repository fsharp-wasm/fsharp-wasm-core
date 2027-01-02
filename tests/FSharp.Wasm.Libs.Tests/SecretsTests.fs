/// The tests of FSharp.Wasm.Secrets: the port under .NET and as WebAssembly GC, the .NET cipher under .NET.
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
#else
let private aes = []
#endif

let suites = [ testList "Secrets" (port @ aes) ]
