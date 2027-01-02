# Sealing: a secret kept unreadable, opened where it is used

A decision page for [#57](https://github.com/fsharp-wasm/fsharp-wasm-core/issues/57), 2027-01-02.  **Nothing of the proposal is built.**  "Exists" was read from the sources that day.

The need: the workflow service keeps provider credentials and its JWT key in the host's store as plain text.  Whoever reads the store, a backup or an export of it, has them.

## What exists

| Where | What it seals, with what | Why it is not the answer here |
|---|---|---|
| runtime `Browser.Vault` (`vault.js`) | a text: AES-256-GCM, key from a passphrase (PBKDF2, 600 000 rounds) or 256 adopted bits; the key stays in JavaScript | browser only; no associated data, so a sealed text can be moved under another name |
| `FSharp.Wasm.Accounts` (`Driver.Crypto`, `Effect.Seal`) | the compartments of a person's accounts, through that `Vault` | its own protocol; needs an account and its password |
| [FSharp.Wasm.Crypto](https://github.com/fsharp-wasm/fsharp-wasm-crypto) (`Provider.Seal` / `Open`) | AES-256-GCM with a context, keys arranged in layers | synchronous JavaScript libraries with the key as text in the module; no .NET provider; not published |
| edge host | `verify` (signatures) by Web Crypto | no sealing |

## Proposal: one port and one format in the core, the primitive and the key in the host

The same shape as the signature check of `FSharp.Wasm.Auth`: the library holds no algorithm, the program holds no key.

```fsharp
/// AES-256-GCM of the platform under the host's keys.  Continuation style: Web Crypto does not answer at once.
type Cipher =
    { /// name, plain text -> sealed
      Seal: string -> string -> (Result<string, string> -> unit) -> unit
      /// name, sealed -> plain text; `Error` under another name, with another key, or when changed
      Open: string -> string -> (Result<string, string> -> unit) -> unit }

/// The sealed values of an application by name; kept wherever it keeps anything else.
type Secrets = Map<string, string>
```

`Secrets.put`, `reveal`, `remove`, `names` (without values), `stale` (what an old key still seals) and `reseal`; all but the two calls of `Cipher` are pure.  A new project `FSharp.Wasm.Secrets`,
on `Data` alone.  The issue's `seal : SecretKey -> ... -> Sealed` is not possible as written: Web Crypto is asynchronous, and the key should not be in the module.

**Sealed text:** `s1.<key id>.<iv>.<cipher>` (base64url), a random 12-byte IV for every sealing, associated data `fw-secret/1 \n <key id> \n <name>`.  The name carries the scope
(`tenant/flow/stripe`): a value copied to another tenant or another credential does not open.

**Keys:** 32 random bytes each, `FW_SECRET_KEYS="k2:<base64>,k1:<base64>"`.  The first seals, all open.  Rotation: put the new one first, `reseal`, remove the old one.

## Where the key lives

| Host | The key | Who implements `Cipher` |
|---|---|---|
| a module on Node, Bun, Deno, Cloudflare, Vercel, Netlify | a secret of the platform, read by the host process alone (Deno: `--allow-env`) | edge: imports `secretSeal`, `secretOpen`, answered through `resume` like `verify` |
| browser | derived from a passphrase, not extractable; gone when locked | runtime: `vault.js` takes the name as associated data.  A device key without a passphrase: not designed |
| .NET | environment or the key store of the operating system | `System.Security.Cryptography.AesGcm`, in the application |

Keys in layers (who of several may open) stay the matter of `FSharp.Wasm.Crypto`: a `Cipher` over one node of its vault would be a small adapter there, not a second sealing here.

## What it does not protect against

- **Whoever runs the host** or holds the platform account: they read the key and the store.
- **The program itself**: code of the module can open every name it can spell.  Who may ask is the gate's question (`FSharp.Wasm.Auth`), not the cipher's.
- **An opened value**: it is in the module's memory, and it leaks if the program logs or returns it.  A secret is never in a payload, an event or a file.
- **An older value put back** under its name: it opens.  The store is trusted to be current.
- **Names, sizes and times** are visible, and a value can be deleted.
- In a browser: a weak passphrase, and script injected into the page while the vault is open.

## To decide

1. **Port in the core, primitives in the hosts** (recommended), or the workflow service takes `FSharp.Wasm.Crypto`'s `Provider` (no async, but the key in the module and libraries to ship).
2. **May the module see the plain text?**  Recommended for the first slice: yes (the JWT key is used in the module).  Stronger, later: the host puts a credential into the
   outgoing request itself (`send`), so that the module never holds it.

First consumers: the credentials and the JWT key of the workflow engine, then the provider keys of `fsharp-wasm-finance-connectors`.
