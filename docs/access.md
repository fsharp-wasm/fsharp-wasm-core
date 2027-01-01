# FSharp.Wasm.Access: one sign-in for every layer

Status 2026-12-30: design.  The library is not built.  First slice: Teach hands the login of the site lock to its accounts, so that nobody types it twice.

**Goal.**  A person types name and password once, and every layer they may pass opens.  Where one does not open, its own form says why.

## The layers

| layer | answers | today | opened with | enforced by |
|---|---|---|---|---|
| gate | may this device open the application? | runtime `lock.js` | PBKDF2 of name and password, salt of the lock, 600 000 rounds: unseals the module's key | the module is ciphertext; the logins are fixed **at build** |
| account | who, and which role? | `FSharp.Wasm.Accounts` | PBKDF2 of the password, salt `scope:school:login`: the proof | the device; a server keeps the SHA-256 of the proof |
| compartments | what may be read and written? | `Account.Keyring` | the AES keys of the role, sealed under the password with a salt of their own | decryption |

Each layer derives its own key with its own salt, none from another's: a leaked proof or module key opens nothing else.  They share the **password**, so the weakest layer sets the strength: who holds the lock file can guess offline, and a right guess opens the account too.  Twelve characters at least.

## Shape

```fsharp
/// Name and password as typed once: in memory only, handed on once, never stored.
type Credential = { Login: string; Password: string }

type Step<'s> =
    | Opened of 's
    | Working of 's            // the layer has asked for something; its reply comes as a message
    | Form of 's * why: string // this layer asks the person itself

type Layer<'s> = { Name: string; Open: Credential -> 's -> Step<'s> }
```

The layers of an application are a list, opened in order; the first that does not open decides what is shown.  Which role reads which compartment stays data of the application (`Policy<'r, 'c>`, `Teach.Roles`).  Another layer (a tenant, a second factor) is another entry of the list.

In the place model ([navigation.md](navigation.md), #61) a compartment is what locks a **drawer**: a node that is entered.  The guard checks the right when a place is entered and shows a drawer that does not open as locked, in words, not hidden without a trace; what enforces it stays the key (design, 2027-01-01).

What a credential from the gate does to the accounts of a device: **sign in** where an account of that name is, **found** the school with it (as its first role) where the device holds none, and otherwise **show the form**.

## What the gate cannot do

It knows the logins of the build only (`SITE_LOGINS`).  An account that a director makes later cannot pass it, and a password changed in the application does not change it: then the person is asked twice.  Today's answer: a site login for each person, with the name and password of their account.

A gate per person needs a **server** that checks the account's proof before it hands out the module or its key.  Teach's sync module already checks login and proof per school, but the change is **not small**: the proof has to be derived before the module is loaded (in the runtime, not in F#), a school that never connected is unknown to the server, and a start without a network needs the key kept on the device, sealed.  Not part of the first slice.

Two consequences of founding from the gate: on an empty device, whoever passes the gate founds a school there as its director (which "Set up my school" allows today), and a second device of an existing school uses "Start over", then "Join".

## Where the parts live

- **runtime** `lock.js`, `vault.js`: the gate, as now.  New: `takeLogin`, which hands name and password once to the module that is starting and forgets them when it has started.
- **core** `FSharp.Wasm.Accounts`: the account and compartment layers, unchanged.
- **core** `FSharp.Wasm.Access` (later): `Credential`, the layer list and the rule above, which starts in Teach and moves here with its second application.
- `FSharp.Wasm.Auth` (identities, capabilities, tokens on a server) is one library since 2026-12-28 (`consolidation.md`) and stays the server side.  Its name is why the client library is `Access`.
