# Sealing: a secret kept unreadable, opened where it is used

[#57](https://github.com/fsharp-wasm/fsharp-wasm-core/issues/57), 2027-01-02.  Decided by the coordinator (the maintainer can overrule): the port lives in the core, and a module should not see a plain
value where its host can do the operation itself.  The first slice is built (.NET and module hosts); the host doing the operation itself is not, nor is the browser.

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
| browser | not built (next: `Browser.Vault` of the runtime with the name as associated data) | |

**Sealed text:** `s1.<key id>.<iv>.<cipher and tag>` (base64url), a random 12-byte IV each time, associated data `fw-secret/1\n<key id>\n<name>`.  The name carries the scope (`tenant/flow/stripe`):
a value copied to another tenant or credential does not open.  **Keys:** `"k2:<base64 of 32 bytes>,k1:<...>"`; the first seals, all open.  Rotation: put the new one first, `reseal`, remove the old one.
On a host every `seal` and `unseal` counts against the 16 calls one request may make.

Tests, 2027-01-02: 7 in the core (3 of them also as WebAssembly GC), each cipher opens what the other sealed; 5 on the host; the probe seals and opens on the 8 targets of edge with identical answers.
Not checked: a deployment with a real `FW_SECRET_KEYS`.

## The Workflow service: which operation needs what

| operation | today | with this slice | target: the host does it |
|---|---|---|---|
| save a credential | plain in the store | `Host.seal name value`, store the result | unchanged |
| list and remove credentials | store | store; no cipher | unchanged |
| send a request with a credential | read plain, header set by the module | opened just before `send` | the module names the credential, the host opens it and sets the header |
| check a token of the service (HS256) | key read plain, checked in the module | key sealed, opened per request | `verify` names the key; it never enters the module |
| issue a token | key plain | key opened for the signature | the host signs |

To use the slice the service has to change more than where it stores: its `Secret` port and the gate's token provider answer at once, and opening answers in a later turn.  Both need a continuation.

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
