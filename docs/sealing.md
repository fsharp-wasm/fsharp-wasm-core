# Sealing: a secret kept unreadable, opened where it is used

[#57](https://github.com/fsharp-wasm/fsharp-wasm-core/issues/57), 2027-01-02.  Decided by the coordinator (the maintainer can overrule): the port lives in the core, and a module should not see a plain
value where its host can do the operation itself.  Built for .NET, module hosts and the browser; released in 0.2.12-preview is the first slice (the port, `seal` and `open`), the rest is on `develop`.

## What is built

`FSharp.Wasm.Secrets` (on `Data` alone) holds no algorithm in a module and no key:

```fsharp
type Cipher =                                   // AES-256-GCM under the host's keys
    { Seal: string -> string -> (Result<string, string> -> unit) -> unit     // name, plain
      Open: string -> string -> (Result<string, string> -> unit) -> unit }   // name, sealed

Secrets.withSecret cipher name (store.Get name) (fun plain -> ...) answer     // opened for one use
Secrets.reseal cipher name sealed answer                                      // rotation
Sealed.keyId sealed                                                          // which key a stored value still needs
```

| host | the cipher | the key |
|---|---|---|
| .NET | `Aes256.cipher spec` (`AesGcm`) | what the application passes: environment, the system's key store |
| a module on Node, Bun, Deno, Cloudflare, Vercel, Netlify | `{ Seal = Host.seal; Open = Host.unseal }` (`FSharp.Wasm.Server.Host`), done by fsharp-wasm-edge `host/runtime/secrets.js` | the platform secret `FW_SECRET_KEYS`, read by the host alone |
| a program in a page | `Browser.Sealing.cipher key` (`FSharpWasmRuntime.Secrets`), done by `runtime/vault.js` | an open `Browser.Vault`: not extractable, gone when locked |

**Sealed text:** `s1.<key id>.<iv>.<cipher and tag>` (base64url), a random 12-byte IV each time, associated data `fw-secret/1\n<key id>\n<name>`.  The name carries the scope (`tenant/flow/stripe`):
a value copied to another tenant or credential does not open.  **Keys:** `"k2:<base64 of 32 bytes>,k1:<...>"`; the first seals, all open.  Rotation: put the new one first, `reseal`, remove the old one.
On a host every `seal` and `unseal` counts against the 16 calls one request may make.

Tests, 2027-01-02: under .NET and as WebAssembly GC in the core; .NET, the module host and the browser open one shared format; 8 on the host, one more for what a failed request says; the probe, 24
checks on the 8 targets of edge with identical answers; in Chromium the glue and a compiled module.  Not checked: a deployment with a real `FW_SECRET_KEYS`.

## The host does the operation

So that a credential or a signing key never enters the module.  Doing the operation in the host is not enough for that: if `unseal` opened any name, the module could ask for the value beside it.  So
**what a secret may be used for is part of its name** (`SecretName`), which the sealed text is bound to:

| name | `unseal` | the host uses it for |
|---|---|---|
| `tenant/flow/crm` | opens | nothing |
| `SecretName.forSending "https://api.stripe.com" "tenant/flow/stripe"` | refused | a header of a request to that origin |
| `SecretName.forSigning "tenant/jwt-key"` | refused | HMAC-SHA-256: make and check |

The module cannot change the use: under another name the value does not open.  It can seal a new value under any name, which gives it nothing it does not have.

```fsharp
Host.sendWith [ { Header = "authorization"; Prefix = "Bearer "; Name = name; Sealed = stored } ] "POST" url headers body answer
Host.secretSign name stored signed answer                // base64url; the key has at least 32 bytes
Host.secretVerify name stored signed signature answer    // bool, compared by Web Crypto
```

Code that has to run under .NET and in a module takes the port `Signer` (`Sign` and `Verify`, each with name and sealed key): `{ Sign = Host.secretSign; Verify = Host.secretVerify }` in a module,
`Hmac256.signer cipher` under .NET, with the same rules and texts; each checks what the other signed.  HS256 tokens of an application's own are issued and checked over them by `FSharp.Wasm.Auth`
(`Token.issue`, `Token.validate`, `Gate.authorizeThen`).

The host's rules, each with a test: `unseal` refuses every name that starts with `use:`; a secret for `send` goes to exactly the origin of its name, over https (a loopback address excepted, for tests),
and a redirect is not followed; **a failure says nothing of the value** (Node's own message for a bad header value repeats it, so a request with a secret fails with a fixed reason).

What this does not prevent: the module chooses path and body of a request to the allowed origin and reads the answer, so an origin that echoes headers gives the value back.  The origin is for whoever
saves the credential to choose, never the flow.  A value that is saved passes the module once, in the request that saves it.

## The Workflow service: which operation needs what

| operation | `seal` and `unseal` (0.2.12) | the host does it |
|---|---|---|
| save a credential | `Host.seal name value`, store the result | the name is `forSending origin ...`: saving asks for the destination |
| list and remove credentials | store; no cipher | unchanged |
| send a request with a credential | opened just before `send` | `Host.sendWith`: the module passes name and sealed text on and never opens |
| check a token of the service (HS256) | key sealed, opened per request | `Host.secretVerify`: the key never enters the module |
| issue a token | key opened for the signature | `Host.secretSign` |

Every one of these answers in a later turn.  A token provider that answers at once has to take a continuation before it can use `secretVerify`.

## The browser

`Browser.Sealing.cipher key` is the same port in a page.  The key id is the salt of a passphrase key, so a value says which vault sealed it; an adopted key has no salt, seals as `adopted` and opens
whatever its bytes sealed.  It protects what a browser keeps or sends away.  It does not protect against script injected into the page while the vault is open, against the program itself, or against a
weak passphrase.  A provider's key does not belong in a browser at all: it is sent once to the host, sealed there, and never read back.

## What it does not protect against

- **A compromised host**, or whoever holds the platform account: they read the key and the store.
- **A memory dump** of the host or the module while a value is open.
- **The program itself**: code of the module can open every name it can spell.  Who may ask is the gate's question (`FSharp.Wasm.Auth`), not the cipher's.
- **An opened value**: it is in the module's memory, and it leaks if the program logs or returns it.  A secret is never in a payload, an event or a file.
- **An older value put back** under its name: it opens.  The store is trusted to be current.
- **Names, sizes and times** are visible, and a value can be deleted.

## Beside it

Runtime `Browser.Vault` seals a text under a passphrase in a browser; `FSharp.Wasm.Accounts` seals the compartments of accounts through it.  Keys in layers (who of several may open) are the matter of
[FSharp.Wasm.Crypto](https://github.com/fsharp-wasm/fsharp-wasm-crypto): its `Provider` can implement `Cipher` later.
