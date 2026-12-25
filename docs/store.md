# Where documents are kept: `FSharp.Wasm.Store`

Written 2026-12-24. An application keeps a document (the plan of the accounting grid, the settings and the customers of the SaaS demo) by text under a key, and it does so through one record of
functions, `Store`, whatever is behind it:

| store | where | host | how |
|---|---|---|---|
| `Store.memory ()` | the process | any | what a test and a first run use |
| `Browser.Stores.local` | `localStorage` | browser (`fsharp-wasm-runtime`, `src/Store`) | answers before the call returns; a few megabytes for the origin |
| `Browser.Stores.indexedDb name` | IndexedDB | browser | asynchronous, documents of many megabytes; a write answers when its transaction has completed |
| `FileStore.create dir` | a directory of files | .NET (`FSharp.Wasm.Store.Files`) | one file for each key, written whole to a file of its own name and moved over the old one, so a crash leaves the old document or the new one |
| `Surreal.store config http` | SurrealDB | any host that has an HTTP call | `POST /sql`; the call is `Browser.Stores.http` (fetch) or `Http.call` (`HttpClient`) |

`Store.prefixed "app/" inner` keeps an application's documents under a prefix of another store, so two applications share a browser's storage or a directory without meeting. `Store.unavailable reason` is
the store of a host that has none (a private window, a refused permission): every operation answers the reason, and the application goes on without saving.

Every operation answers by a callback, once, with a `Result`: a failure is text a person can read, never an exception (a module cannot catch an exception of the host). A store that answers at once (memory,
files, `localStorage`) and one that answers later (IndexedDB, a server) are used the same way.

## Which store: the address, and where a store is made

A browser page asks `Browser.Stores.ofLocation "<prefix>"` (fsharp-wasm-runtime): `?store=local` (the default), `?store=indexeddb`, or `?store=surreal&surreal=http://host:8000&ns=…&db=…` with a bearer token in `token`
(an address with a token is in the history and in the logs of every server it passes: it is for a development server, and a product asks the person for it). The two applications that use the store do not know which they
got: fsharp-wasm-accounting (the single page, and the workbench with the plan of every book) and fsharp-wasm-saas (the settings and the customers). Their hosts' part is in their libraries (`Accounting.Keep`, `Saas.Persist`
and a `Document`), so a program under .NET makes a `FileStore` and calls the same `Open`, `Frame` and `Leave`: the tests run the workbench round trip over memory and over a directory.

## What an application writes

- **One document, versioned**: `Envelope.wrap kind version body` / `Envelope.unwrap kind newest text`. A text of another kind, or of a newer version than the program knows, is refused with a reason and not
  guessed at. An application that cannot open a saved text keeps it under another key (`plan.refused`, `settings.refused`) before the next change writes over it.
- **One document, from the load to the last write**: `Document` is what every application had to write for itself: nothing is saved before the load has answered (a store that answers later is not written over by the document
  the application started with), a load that fails blocks the document and says so, a text that `restore` refuses is kept as `<key>.refused` and the changes made meanwhile are not taken for clean, what goes wrong is told once and
  taken back when a save has gone through.
- **Saved by itself**: `Autosaver(store, key, quietMs, maxWaitMs, start)`: the host tells it a stamp of the document (a number that changes when the document does: the length of a log, a version) and the time on
  every frame; it waits for a quiet moment, never longer than the longest wait (a person who types for a minute is saved too), and asks for the text (`encode`) only then. Loading a document is no change
  (`Reset`). A canvas module that exports `onLeave` (`runtime/gfx.js`) is told when the page is hidden or closed and `Flush`es.
- **What is saved is what the document is**: the accounting plan is a graph with an undo, so it is saved as the log of its steps (`PlanLog`) and opened by taking them again, which gives the cells, the totals,
  the tape and the undo back; a snapshot of the cells would lose what a person can still take back. The SaaS customers are one record for each changed customer over the demo's seed
  (`Persist.Repository`), which is the shape of a table.

## SurrealDB

Prepared, not used by any application yet. `Surreal.store { Url; Namespace; Database; Table; Auth } http` sends `UPSERT`, `SELECT` and `DELETE` of SurrealQL through `POST /sql` with the headers of the
namespace and the database (`Surreal-NS`, `Surreal-DB`, `NS`, `DB`) and basic or bearer authentication. Record ids are written as literals (`doc:⟨key⟩`) and no function builds them: `type::thing` of
SurrealDB 2 is `type::record` in 3, the literal is the same in both. A prefix is filtered by the client after `SELECT key FROM doc`. A response is an array with one `{ status, result | detail }` for each
statement, and a request that the server refuses before it runs is an object with `description`; both come back as an `Error` with the server's words.

Every request is `DEFINE TABLE IF NOT EXISTS <table>;` and then the statement: SurrealDB 3 answers a `SELECT` from a table that was never written to with an error ("The table 'doc' does not exist") and not with no
rows, so the first load of an application in a new database would have failed and, with `Document`, blocked the document from being saved. The real engine found it; the fake of the tests could not. It needs the right to
define a table: a token that may only read and write records of an existing table is for a database that has been prepared.

Checked 2026-12-24 with `bash tools/surreal/check.sh`: the embedded engine of the Node package (`@surrealdb/node` 3.2.0, which is SurrealDB 3) behind a shim that answers in the shape of `/sql`, 12 texts
(300 000 characters, control characters, a NUL, emoji, an injection attempt) and 9 keys round-trip, `Keys`, `Remove` and a replacing save behave, a bearer token is wanted and a wrong one refused, and another database of the same namespace has none of the documents. The shim answers the preflight of a browser (CORS), so that `tests/e2e/persist-surreal.mjs` of fsharp-wasm-accounting runs a compiled page against it. **Not checked**: a server over the network (the
headers, a refusal, CORS from a browser), authentication, and SurrealDB 2. What comes next, when an application moves its data there: a schema (`DEFINE TABLE doc SCHEMAFULL`) instead of the schemaless
table the first write makes, a token for a signed-in person instead of a database user, and live queries, which would let two clients see each other's changes (the autosave and the record repository
write whole documents; a merge belongs to the document, as `FSharp.Wasm.Graph.Doc` does it).

## The desktop

`FSharp.Wasm.Store.Files` is for a .NET host (a tool, a server, a desktop application). The universal shell (`fsharp-wasm-embedded`) is not built yet: when it is, its web view reaches the stores of the
browser (`localStorage`, IndexedDB) through the same module, and the native API of `fsharp-wasm-mobile` (`storage`: files in the application's own directory) answers the same `Store` record behind the bridge,
so an application that is written against `Store` saves to a file on a desktop without a line that knows which. Until then `Store.Files` is used by the tests of the applications (the plan and the SaaS
workspace are saved to a directory and opened by a fresh model) and by `tools/surreal`; its first application is that shell, which makes it a library on its way to its first consumer (2026-12-24).

## Limits

- A store holds text. A binary document is Base64 text or a store of another kind.
- `Repository.load` of the SaaS demo reads the records one after the other: for the changes of a workspace made by hand, not for thousands.
- Nothing here is encrypted, and `localStorage` is readable by every script of the page's origin.
- Two tabs of one browser write the same keys: the last write wins, and nothing tells the other tab.

## A document that is changed offline: `Replica`

For a document that several devices change by commands (not by saving its text over), `Replica` and `Authority` (2026-12-24, first consumer: fsharp-wasm-logistic).  The authority applies the commands in
the order they arrive and logs every one, the refused ones with the reason; a replica shows its pending commands on top of the log it has read, and learns from that log alone what arrived and what was
refused, so a lost answer costs a repeated delivery and nothing else (a command is identified by device and number).  `apply` is the application's pure function and must be deterministic.  The log is
replayed on start and is not compacted yet.
