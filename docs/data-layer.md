# The data layer: one model, and what every application builds on it

Status: **proposal**, 2026-12-18; written from a measurement (below) and from the notes `_NEXT_edge-ghost-enhancement-05…09`; it waits for the maintainer's go on the decision (section 3).
Nothing in this document is built yet except what the table of section 1 says exists.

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

## 2. What the notes ask for, and where each part lands

| Note | The block | Layer | State |
|---|---|---|---|
| 05 | `conflictPolicy { … }`: per field a policy (`LastWriteWins`, `SetUnion`, `NumericDelta`, custom), invariants over the merged node, outcomes `Accept` / `AutoFix` / `Unresolved` / `DeferToAgent`, the same rules client and edge | on `Graph` ops (`MergeDsl`) | new; `Graph` has last-writer-wins by stamp and nothing more |
| 06 | state kept pure; a parallel event and conflict tree on the same dense node ids; per-node chains of events in one arena; subtree dirty masks; a second wire channel for events | state = `Persist.IntMap`; events = a `Journal` in `Persist`; the channel byte in GGBP | new, small |
| 07 | columnar index over node ids (`dataIndex { … }`), graph topology as CSR, bitsets, spatial grid, unit-checked queries | `Frame` columns (`Graph` already has `Column` fields: `Append`, `Write`); tensors in `fsharp-wasm-sci` | new; the README of `sci` says "not started" |
| 08 | no SIMD on GC arrays; **intents** (`(State, Intent) -> (State, Events)`), event-sourced, not copy-on-write | already how `Edit` ops and `Graph` patches work: every action is data | decided in the code; an application writes its intent type on top |
| 09 | a persistent radix tree for state and events; `ref.eq` skips shared branches; one `WorldSnapshot` of the roots handed to a worker or an agent; paged columns in linear memory | `Persist.Vec` and `IntMap` are this tree; `WorldSnapshot` is a record of roots; paged columns need linear memory | half exists |

Checked today: the compiler's `src/` has no `v128` anywhere, so the SIMD of note 08 and the paged linear-memory columns of note 09 need compiler work first (section 4, step 8); the note's remark that GC
arrays cannot be read with SIMD is its own claim, not tested here.

## 3. The decision proposed

1. **One model: `Graph.Doc` is the document of every application.** Nodes, fields, stamped operations and patches, the engine for what is derived, `Timeline` for undo per actor.
2. **GGBP is the wire encoding of `Graph` patches**, not a second model: the schema map (`FieldMap`: field name to `FieldIndex`, `WasmType`) is the dictionary between the two. `Ghost`'s node graph, dependency graph and shadow
   manager are an inventory item (consolidation step 1) and go once `Graph.Engine` and the patches do what they did, with the characterisation tests moved over.
3. **`Edit` stays as the tree view of a `Doc`**: a tree of items is a list field of `Ref`s; `Insert`, `Remove`, `Move`, `Replace` and `drop` stay the editors' vocabulary (a drag ends in one), and their history is
   `Timeline`. The editors keep their code and gain offline, merge and the wire.
4. **State sits in `Persist`**, so that a snapshot of the whole document is one reference (`WorldSnapshot`), a worker or an agent reads it frozen while the writer goes on, and a diff skips every shared subtree.
5. **There is one `Journal`** (append-only, persistent, a chain per key) for the tape of `Timeline`, the run log and leases of the workflow engine, the SCADA alarm journal and historian, and the shop's outbox.
6. **Merge rules are a DSL on `Graph`'s operations** (`conflictPolicy`), written beside the schema, run by the client and by the edge.
7. **Derived tables come from `Frame`/`Live` over the `Doc`'s columns**: the SaaS data view, the cockpit tables, accounting's ledger and the shop's catalogue are the same code.

What is not decided: whether `Doc` on `Persist` is fast enough for accounting (a benchmark before and after decides it, not an assumption), and how far a sequence CRDT list (`Insert` after an item) and GGBP's
index-based `ListMutation` can be mapped one to the other (the schema map needs a test with random patches both ways, as the GGBP codec has).

## 4. The order: every step ships its block and its first consumers

Each step is done under .NET and as WebAssembly GC, with the tests of both copies as characterisation (steps 2 and 3 of `consolidation.md`), and each is checked by `docs/stack-map.md` of the compiler
repository: the library it adds or moves must show consumers there.

1. **`Persist.Journal`** → consumers: `Timeline`'s tape (today a copy of the whole tape on every read), the workflow `Ledger`. Persist goes from 0 consumers to 2.
2. **`Money` in `Data`** → SaaS's `Money.fs` and accounting's amounts; the shop's prices.
3. **`Doc` on `Persist` and `Doc.Snapshot`** → accounting (benchmark before and after); then the workflow editor's `Items` as a tree view of a `Doc` (the first editor to move).
4. **Columnar `Frame`** (typed columns, group-by, join, sort, CSV) → SaaS data view, accounting's ledger, the shop's tables.
5. **`MergeDsl`** → accounting scenarios (task: parameter store apart from formulas) and the workflow editor offline.
6. **GGBP as the wire of `Doc` patches**; `Ghost` retired after its inventory.
7. **The other editors on a `Doc`**: newsletter, widget editor, SCADA designer: the one editor base.
8. **Linear memory columns and SIMD** only when a measured scan needs them, and then as compiler work first.

## 5. Not measured

- The cost of a write to `Doc` on `Persist` against today's dictionaries (step 3 measures it).
- How many of the 47 libraries' public functions are called at all: the stack map counts project references, not calls.
- Whether the notes' latency figures (sub-millisecond edge ticks) hold: nothing here runs on an edge host yet.
