# The data layer: one model, and what every application builds on it

Status: **in progress**, 2026-12-22.  Written 2026-12-18 from a measurement (below) and from the notes `_NEXT_edge-ghost-enhancement-05…09`; the maintainer's go followed ("yes" to the decision of section 3, and "HLC yes": the stamp is a hybrid logical clock).
What is built is in the progress table at the end of section 4; the rest of the document is the plan it follows.

## 1. Where it stands (read from the code and the project files, 2026-12-18)

| What | Where | Lines | Applications that build on it |
|---|---|---|---|
| `Edit`: operations on a tree of items by path, each with its inverse, a `History` | core | 229 | workflow editor, newsletter designer, widget editor |
| `Graph`: nodes and fields, stamped operations (`Set`, `Put`, `Insert`, `Drop`, `Append`…), patches, the engine of calcs, `Timeline` (undo per actor) | core | 784 | accounting |
| GGBP: `PatchOp` (`UpdateLeaf`, `ReplaceBranch`, `ListMutation`, `DeleteNode`), the codec, the transport; `Ghost`: its own graph of nodes, dependency graph, shadow manager, sync | backend | 481 + 728 | the backend's own demo |
| `Persist`: a persistent vector and a persistent int map (32-way, path copying, diff that skips shared subtrees) | core | 442 | **none** |
| `Frame` (hierarchies, cube, pivot), `Live` (filter, group, pivot as calcs), `Formula` | core | 318, 238, 809 | accounting (`Frame` also SaaS, for formatting an amount only) |
| An event log | `Graph.Timeline` (the tape), `Workflow.Ledger` and `Lease`, the SCADA historian | 64, 61, own | each its own |

So there are **three ways to describe a change to a document** (`Edit`, `Graph` patches, GGBP), **two engines that keep derived data up to date** (`Graph.Engine` 277 lines, `Ghost.DependencyGraph` 162), **at least
three event logs**, and a persistent library that nobody uses. The split follows the repositories, not any need: the workflow editor, built the same day, took `Edit` because it was the one at hand, and
nothing said that `Graph` was meant to be the model. That is the failure §14 of the compiler's `AGENTS.md` names.

## 2. The nine notes, and the rule that the later one wins

The notes `_NEXT_edge-ghost-enhancement-01…09` are one conversation. The maintainer's rule for reading them (2026-12-18): **the later the idea, the better; a later note replaces an earlier one where they differ.**
What stands, note by note, and who replaced what:

| Note | What it set | Replaced by |
|---|---|---|
| 01 | the topology: client UI (canvas, TEA) ↔ edge actor (canonical state, GGBP broadcast, fast tool calls) ↔ Claude managed agents (through MCP tools and webhooks) ↔ heavy compute off the edge; the 5–10 ms edge CPU budget, async I/O, queues | stands: nothing later contradicts it |
| 02 | GGBP is server-to-client only; the client needs a persistent outbox (IndexedDB/OPFS) with a base revision, coalescing of redundant operations, and rebase by intents or per-field clocks; no separate agent service | the clock and rebase rules are settled in 04/05; the outbox stands |
| 03 | ring buffers on both sides, snapshot initialisation, compaction on wrap-around, semantic mutations (intents and field patches), not byte offsets | the **ring buffer** survives as the arena of events and audit (06, 09); compaction by policy per field (04, 05); state itself is not a ring but a persistent tree (09) |
| 04 | a schema-aware data layer with a policy per field and subtree; a four-stage reconciliation worker (causal check, policy, unresolved conflicts shown by the widget, audit); the flow of an offline reconnect; chunks of 250 mutations per tick | `ConflictPolicy` as a plain union and `NodeState.Conflicted` **inside** the tree → the `conflictPolicy` DSL (05) and a conflict tree **beside** the state (06) |
| 05 | `conflictPolicy { … }`: built-in policies (`LastWriteWins`, `SetUnion`, `NumericDelta`), custom ones, invariants over the merged node, outcomes `Accept` / `AutoFix` / `Unresolved` / `DeferToAgent`, rules compiled to a flat table indexed by (type, field), the same on client and edge | stands (the newest word on merging) |
| 06 | state stays pure; a parallel **event and conflict tree** on the same dense node ids; events in one arena with a chain per node; dirty bitmask per subtree; two channels on one socket (state patches, event/conflict frames) | stands; the arena is made persistent by 09 |
| 07 | a columnar index over node ids (`dataIndex { … }`), topology as CSR, bitsets, a spatial grid, unit-checked vectorised queries; agents ask the index and get node ids, not the whole graph | stands |
| 08 | no SIMD on GC arrays; **agentic functional** (intents, `(State, Intent) -> (State, Events)`, persistent and event-sourced) and not copy-on-write | stands |
| 09 | a persistent 32-way radix tree for state and for events (`ref.eq` skips shared branches), paged columns in linear memory, one `WorldSnapshot` of the roots handed to workers and agents, a ring arena for audit | stands (the newest word on memory) |

So the design is 09's, with 08's intents, 07's index, 06's two trees, 05's merge DSL, and 01's topology and 02's outbox around it.

Where each block lands in the code (checked today):

| Block | Layer | State |
|---|---|---|
| persistent radix tree (state, events) | `Persist.Vec` and `Persist.IntMap` | exists, 32-way, path copying, diff that skips shared subtrees |
| the event arena with a chain per node | `Persist.Journal` | **added 2026-12-18** (this change); first consumer `Graph.Timeline` |
| `WorldSnapshot` (the roots of state, events and index) | a record in `Graph` | new, small |
| state kept apart from stamps, chains and conflicts | `Graph.Doc` keeps a stamp inside every register today; the later notes put it in the event tree | decision in section 3 |
| `conflictPolicy` DSL | `Graph` (`MergeDsl`) | new; `Graph` has last-writer-wins by stamp and nothing more |
| columnar index over node ids | `Frame` columns (`Graph` has `Column` fields already: `Append`, `Write`), tensors in `fsharp-wasm-sci` | new; the README of `sci` says "not started" |
| intents | the application's `Msg` (the TEA loop of `FSharp.Graphics.Tea`) turned into a `Doc` patch | exists as a pattern; `Edit` ops and `Graph` patches are already data |
| client outbox, rebase, audit | `Persist` + the runtime's storage glue (IndexedDB/OPFS) + backend `Ghost` | new |
| edge actor, GGBP broadcast | `FSharp.Wasm.Actors`, `fsharp-wasm-edge`, backend `Protocol` | exists in parts; nothing runs on a Durable Object yet |

Checked today: the compiler's `src/` has no `v128` anywhere, so the SIMD and the paged linear-memory columns of note 09 need compiler work first (section 4, step 8); the remark that GC arrays cannot be
read with SIMD is the notes' own claim, not tested here.

## 3. The decision proposed

1. **One model: `Graph.Doc` is the document of every application.** Nodes, fields, operations and patches, the engine for what is derived, `Timeline` for undo per actor. Following 06 and 09 the
   values are the **state tree** and the stamps, the chains of events and the conflicts are a **parallel meta tree** on the same node ids; today a stamp lives inside every register, and that is what moves.
2. **GGBP is the wire encoding of `Graph` patches**, not a second model: the schema map (`FieldMap`: field name to `FieldIndex`, `WasmType`) is the dictionary between the two. `Ghost`'s node graph, dependency graph and shadow
   manager are an inventory item (consolidation step 1) and go once `Graph.Engine` and the patches do what they did, with the characterisation tests moved over.
3. **`Edit` stays as the tree view of a `Doc`**: a tree of items is a list field of `Ref`s; `Insert`, `Remove`, `Move`, `Replace` and `drop` stay the editors' vocabulary (a drag ends in one), and their history is
   `Timeline`. The editors keep their code and gain offline, merge and the wire.
   **Changed 2027-01-01 (the coordinator's decision, which the maintainer can overrule; see `histories.md` sec. 9):** `Timeline` is the history of every application whose model **is** a `Doc` (accounting, teach, review, and the widget editor since ide bec876c).  `Edit.History` stays as the **pure** history of an editor whose items are **values** in its model (the workflow editor: an operation log, bounded at 50, inside a model that is a value and is tested directly).  The workflow editor moves onto a `Doc` and `Timeline` when its items become a document for their own reasons (flows edited by several people, the wire), not for the history.
4. **State sits in `Persist`**, so that a snapshot of the whole document is one reference (`WorldSnapshot`), a worker or an agent reads it frozen while the writer goes on, and a diff skips every shared subtree.
5. **There is one `Journal`** (append-only, persistent, a chain per key) for the tape of `Timeline`, the run log and leases of the workflow engine, the SCADA alarm journal and historian, and the shop's outbox.
6. **Merge rules are a DSL on `Graph`'s operations** (`conflictPolicy`, note 05), written beside the schema, run by the client and by the edge; `DeferToAgent` is how an agent of the shop or of an editor
   is asked, with the fallback shown to the user meanwhile.
7. **Derived tables come from `Frame`/`Live` over the `Doc`'s columns**: the SaaS data view, the cockpit tables, accounting's ledger and the shop's catalogue are the same code.

What is not decided: whether the stamp stays a Lamport clock (`clock * 1024 + actor`, no wall time) or becomes the hybrid logical clock of notes 04 to 06 (after hours offline a Lamport clock lets the edits of
the people who stayed online win over later ones, which a hybrid clock does not); whether `Doc` on `Persist` is fast enough for accounting (a benchmark before and after decides it, not an assumption), and how far a sequence CRDT list (`Insert` after an item) and GGBP's
index-based `ListMutation` can be mapped one to the other (the schema map needs a test with random patches both ways, as the GGBP codec has).

JSON (2026-12-26): `Data.Json` is the wire, `Persist.JsonTree` a held value of open shape, `Graph.Doc` stays the model of point 1; a typed contract over HTTP is `FSharp.Wasm.Api` ([api.md](api.md)).

### What Ghost has, and what stays (the union, nothing lost)

Inventory of the backend's `Ghost` and `Protocol` (read from the code, 2026-12-18) against `Graph`, as `consolidation.md` asks for (step 1). A feature that only one side has is carried over; no innovation
of Ghost is dropped.

| Ghost / GGBP has | `Graph` today | What happens |
|---|---|---|
| nodes with a version counter and a lifecycle `Clean → Pending → Committed` | stamps per field, no lifecycle | **kept**: the lifecycle becomes the state of an outbox entry (pending, sent, acknowledged) in `Persist` beside the document |
| `signal` marks a node and all its transitive dependents dirty (explicit dependency edges) | the engine discovers dependencies by what a calc reads | **both kept**: reads stay automatic; explicit edges are `Ref` fields, and "dirty down the edges" is a calc over them |
| `currentDirtyPatch`: the dirty nodes as one patch | `Doc.Edit` returns the patch of the step | kept: the outbox collects the patches of the steps not yet acknowledged and compacts them (notes 02, 03) |
| transactions: `commit`, `handleAck`, `handleNack` with a rollback patch | every patch has an inverse (`Applied.Inverse`) | **kept and simpler**: a nack applies the inverse of the pending patch; the transaction id is the outbox entry's key |
| sync modes: optimistic, pessimistic, eventual; retries, timeouts, a transport | none | **kept** as the policy of the outbox (a union, as in `SyncMode`/`SyncConfig`), with the transport as an interface |
| `SubscriptionManager`: callbacks by path pattern, notified with the patch | calcs and `Live` rows depend on what they read; no patch subscription | **kept**: a subscription is a filter over the patch stream (path pattern), used by widgets and agents; it sits on the engine's flush |
| attributes `Checkpoint`, `EdgeOnly`, `ClientOk`, `WasmEntry`, `GhostIgnore` | none | **kept** as they are: they classify code for the compiler and the edge host, not data |
| GGBP: magic, version, `ModelVersion`, `FieldMap`/`RecordMap`, `WasmType`, `PatchOp`s, `FullResync`, `Ack`, `Nack`, `Ping` | the patches of `Graph` have names, atoms and stamps | **kept as the wire**: a codec from `Graph` patches to GGBP frames (field name ↔ `FieldIndex` by the schema map), `FullResync` is a snapshot of the state tree |

What `Ghost` lacks and `Graph` has: undo per actor, merge by stamp, ordered lists, maps, columns, derived data. So the union is Ghost's lifecycle, transport and subscriptions on the model of `Graph`; the
tests of Ghost (`GhostTodo`, the codec's 2000 random patches) move over first and are the characterisation.

## 4. The order: every step ships its block and its first consumers

Each step is done under .NET and as WebAssembly GC, with the tests of both copies as characterisation (steps 2 and 3 of `consolidation.md`), and each is checked by `docs/stack-map.md` of the compiler
repository: the library it adds or moves must show consumers there.

1. **`Persist.Journal`** (done 2026-12-18) → consumers: `Timeline`'s tape (it copied the whole tape on every read; now a frozen value, and `HistoryOf node` follows one node's steps), then the workflow `Ledger` and the SCADA journal.
2. **`Money` in `Data`** → SaaS's `Money.fs` and accounting's amounts; the shop's prices.
3. **`Doc` on `Persist` and `Doc.Snapshot`** → accounting (benchmark before and after); then the workflow editor's `Items` as a tree view of a `Doc` (the first editor to move).
4. **Columnar `Frame`** (typed columns, group-by, join, sort, CSV) → SaaS data view, accounting's ledger, the shop's tables.
5. **`MergeDsl`** → accounting scenarios (task: parameter store apart from formulas) and the workflow editor offline.
6. **GGBP as the wire of `Doc` patches**; `Ghost` retired after its inventory.
7. **The other editors on a `Doc`**: newsletter, widget editor, SCADA designer: the one editor base.
8. **Linear memory columns and SIMD** only when a measured scan needs them, and then as compiler work first.

### Progress, 2026-12-22

| Step | State | Where, and what was measured |
|---|---|---|
| hybrid logical clock for the stamp | done 2026-12-18 | `Graph`, `dcc639e` |
| 1. `Persist.Journal` | done 2026-12-18 | `Graph.Timeline`'s tape; **2026-12-22**: the workflow engine's `Sink` (the record of what it applied; 20 000 writes 4 250 ms to 51 ms, .NET 10) and the alarm journal of `FSharp.Wasm.Telemetry` (a history per tag, a rebuild at twice the retention) are on it |
| `Persist` compares by content | done 2026-12-22 | `Vec`, `IntMap` and `Journal` had `NoEquality`, so a record that held one had no `=`; the shape of the trie is canonical, so the generated comparison is the right one (3 tests, 280 of 280 under .NET and as WebAssembly GC) |
| 2. `Money` in `Data` | partly, 2026-12-18 | the SaaS demo is on it; accounting's amounts and the shop's prices are not |
| 3. `Doc` on `Persist`, `WorldSnapshot` | **decided and done, 2026-12-23** | The live state stays the state: a write is a write in place, and the engine's calcs are incremental on it.  `Doc.Snapshot` is the persistent value, made lazily: the first is built from the live state, and an edit afterwards only notes what it touched, so the next snapshot is made from exactly that (about 2.5 µs per touched node; edits that touch one node twice cost once).  Measured on .NET 10, 100 000 mixed edits, second run of two (the first warms the JIT): while nobody asks for a snapshot a write costs 1.0 to 1.4 times an untracked one (the eager mirror it replaces: 1.8 to 2.7 times, always); one snapshot at the end 1.0 to 2.6 times (the edits spread over 100 000 nodes are all dirty at once); one every 1 000 edits 2.6 to 3.3 times; one after every single edit 2.8 to 3.1 times (the eager mirror: 1.8 to 2.7), which is the one pattern where the eager one was better and nothing uses.  A snapshot is not obsolete: it is what a worker or an agent reads while the document goes on, what a checkpoint keeps, and what `IntMap.diff` compares with another by skipping what the two share.  Not done: a benchmark against accounting's ledger |
| 4. columnar `Frame`, tensors | **tables done, 2026-12-23**; tensors open | `Frame.Table`: typed columns (`Ints`, `Floats`, `Texts`, `Bools`), filter, stable multi-key sort, group-by (count, sum, mean, min, max), inner and left join, select, add, a page (`slice`), CSV in and out (`Data.Csv`: RFC 4180, a separator of choice, an error that names line and column). 319 of 319 under .NET and as WebAssembly GC. First consumer: the SaaS data view (`Customers.rows` and its export); next the cockpit tables of the shop and accounting's ledger. Tensors and ragged arrays wait for `fsharp-wasm-sci` |
| 5. `MergeDsl` | open | |
| 6. GGBP as the wire, `Ghost` retired | open | the backend's 11 libraries are built on by its own demo only |
| 7. the other editors on a `Doc` | open | |
| 8. SIMD and linear-memory columns | open | compiler work first (`v128`) |

**Registers (2026-12-25).** An application whose data is typed lists that name each other (a school, a warehouse, a club) declares them with `FSharp.Wasm.Registers` instead of writing its own record
index: the registers as data (columns, links, codes), a record as a node of a `Doc`, values as a person writes them, derived columns and pivots.  Tables that are computed over many rows or have their own
columnar life stay `Frame.Table` (step 4).  First consumer: the school application (`fsharp-wasm-teach`); its `Book` (patches per compartment, the sealing) is still its own.

The public view of this table, with the stack map of who builds on what, is the page `/stack` of the site.

Where a document is kept (the browser, a directory of files, SurrealDB) is one seam, `Store`; the way an application keeps its document through it is in [store.md](store.md) (2026-12-24).

## 5. Not measured

- The cost of a write to `Doc` on `Persist` against today's dictionaries (step 3 measures it).
- How many of the 47 libraries' public functions are called at all: the stack map counts project references, not calls.
- Whether the notes' latency figures (sub-millisecond edge ticks) hold: nothing here runs on an edge host yet.
