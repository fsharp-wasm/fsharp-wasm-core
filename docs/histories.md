# One history (characterisation, 2027-01-01)

Issue: fsharp-wasm-core#33 (row 3 of `fsharp-wasm/docs/sdk-reorg.md`).  Steps 1 and 2 of `consolidation.md`; nothing is changed by this page.  Read from the `develop` checkouts of 2027-01-01.  `data-layer.md` (2026-12-18) already decided the direction (*`Graph.Doc` is the document of every application; `Edit` stays as the tree view of a `Doc`, and its history is `Timeline`*); this page measures what stands in the way and orders the steps.

## 1. What exists

| | `Edit.History<'item>` (core, `Edit.fs`, ~70 lines) | `Graph.Timeline` (core, `Timeline.fs`, 99 lines) |
|---|---|---|
| what it keeps | `Past`/`Future` lists of `Op<'item>` (`Insert`, `Remove`, `Move`, `Replace`, `Many` at a **path** of a tree), a `Limit` (oldest dropped), an `Open` key | a **tape** (`Persist.Journal<Entry>`, append-only, a chain per node) of every step, and two stacks of inverse **patches** of this actor |
| the document | none: the caller holds `roots: 'item list` and passes it to `undo`/`redo`/`commit` with the tree's `Shape` | a `Graph.Doc` (nodes, fields, stamped operations), the history wraps it |
| do | `commit shape key op roots h` (applies and records) or `record key op h` (the caller applied it) | `Do(label, build)`: the edit of a `Tx` is applied, its patch and inverse are taken |
| typing folded into one step | `key`: a `Replace` of the same place with the same key as the last one is folded (`Open`) | `Extend(label, …)` folds the steps of the same label; `Seal()` ends the fold |
| undo | `Ops.invert` of the last op, applied to the roots; a failing inverse gives `None` | the inverse **patch** is applied to the doc: an undo is a new edit, so it travels like any other (offline, merge, wire) |
| other actors / remote steps | none (one writer) | `Receive(patch)`: on the tape, not undoable by this actor |
| what happened to one node | no | `HistoryOf node` (the chain) |
| size limit | yes (`Limit`) | none: the undo stacks grow with the session |
| tests | `EditTests.fs`: 30 cases, among them the inverse law on 3000 random operations and every drop against every place | `GraphTests.fs`, suite `Graph.Timeline`: 20 cases (undo/redo, extend/seal, receive, the tape, history of a node, the journal frozen) |

## 2. Who uses which

- **`Edit.History` (real undo over a tree): the workflow editor** (`Workflow.Editor/Model.fs`: `History.commit Doc.shape key op m.Items m.History`, real operations on its items) and its tests.
- **`Edit.History` (as a log of whole states): the widget editor** (`WidgetEditor/Model.fs`): one `Replace([0], snapshot m, snapshot m')` per step, so each history entry holds **two snapshots of the model** (nodes, next id, selection, page; the nodes are an immutable list, so they share what did not change, but **not the list cells in front of the changed element**: the cost of a step grows with the size of the page, measured below) and the tree operations of `Edit` are not used for undo at all; the fold key is the only thing it takes from the library.  This is the snapshot log that `consolidation.md` lists as `Newsletter.Studio`'s undo (whose 53 checks were its characterisation); the newsletter repository is not in this session's checkout, so its use is not read here again.
- **`Graph.Timeline`: accounting** (`Planning.fs`: `Timeline.Do/Undo/Redo/Tape` for the plan of a company), **`Review`** (core: comments anchored to text, undo), **teach** (`Book.fs`: the records are a `Doc`, undo by `Timeline`), and the SCADA mining plant and the charts-live tests.  So the two histories are used by **different applications for the same job** (11 applications build on `Edit` per the catalogue, of which 2 use its `History`).
- **Two more things called undo that are neither**: `Workflow.Process.Case.undo` (a fact of the case that takes the last one back: business history, stays its own) and the Plot demo's `Undo` (the last edit of a user; a demo).

## 3. What each can do that the other cannot (the union)

From `Edit`: a **tree vocabulary** (`Move` with the off-by-one of `drop`, `Ops.insertAt`, `Many`), a **limit**, a fold rule that needs no label (`key`), a history of values that **are not a Doc** (the widget editor's snapshot).
From `Timeline`: **actors** (whose undo is it), **remote steps** on the tape, the **chain per node**, patches that **travel** (so an undo is a message), the engine's report per step (`Flushed`).
What neither has: a **limit in `Timeline`**, **folding by key in `Timeline`** (it folds by label), and a **named way for the widget editor to have structural undo** instead of snapshots (a snapshot per step costs in proportion to the size of the page).

## 4. The decision that is already taken, and the order of steps

`Edit` becomes a view of a `Doc`: the items of a tree are a list field of `Ref`s; `Insert`/`Remove`/`Move`/`Replace`/`drop` stay the editors' vocabulary and **compile to a `Tx`** (one `Timeline.Do` per operation, `Many` is one step); the history is `Timeline`.  The steps, each with its characterisation first:

1. **`Timeline` gets what only `Edit.History` has**: a `limit` (oldest undo steps dropped; the tape keeps them) and folding by key (`Extend` by label already exists; the key is a label that is compared the same way, so this may be *no code*: check that `Extend("type", …)` on the same node is what `key` + `Replace` of the same place does).  Tests: the 30 cases of `EditTests` that concern `History` (fold, limit, undo of a failing inverse) run against the `Timeline` form.
2. **`Edit.Doc`: the tree view** (`FSharp.Wasm.Edit` cannot reference `Graph` today: *no dependencies*): either a new small project `FSharp.Wasm.Edit.Doc` beside both (references `Edit` and `Graph`; the compile of an `Op` to a `Tx`, and the read of a tree from a `Doc`), or the compile lives in `Graph`.  Decide after step 1; the first choice keeps `Edit` dependency-free as its page promises.  Characterisation: the inverse law of `EditTests` (3000 random operations) **through the `Doc`**: apply an op as a `Tx`, undo by `Timeline`, read the tree back, equal to the original.
3. **First consumer: the workflow editor** (its `Items` become a view of a `Doc`; `data-layer.md` planned it as the first editor to move): `History.commit` becomes `Timeline.Do`; its `Tests`/`EditorTests` are the check.  Gains: offline, merge, the wire.
4. **The widget editor**: replace the snapshot log by operations on the same `Doc` (this is where `docs/widget-graph.md`, item 3, joins: the widget graph *is* that `Doc`, so the editor's undo and a running program's edits are the same history).  Measure before and after: bytes held by 200 steps of typing.
5. **`Edit.History` becomes a forwarding module** (same names, `[<Obsolete>]`), removed when the consumers have moved (a release, and the changelog, per `consolidation.md` 7); **deleting it is the maintainer's go** (asked by the coordinator).

What is **not** merged: `Workflow.Process.Case.undo` (a business fact), and the following.

## 5. The third thing: the history of a place (core#61, `navigation.md`)

`navigation.md` says "a history (back and forward) is a list of places" with `enter`/`leave`/`jump`, **coalescing ranges** (a wheel tick replaces the top step instead of pushing) and a `back` key.  That is **not an edit history**: it holds places, not operations; it never changes a document; it is per window, not per document, and it is not undone by anyone else.  It must not be merged into `Timeline`.
It does share one shape with `Edit.History` (`Past`, `Future`, the present, a limit, and a "replace the top instead of pushing" rule, which is the fold of `History.record` with a key).  The Browser's own `back`/`forward` (`Browser.Location`) is the third instance of the list, and it is a host's, not ours.  So: **do not build a fourth list zipper**.  Proposal (to be agreed with whoever builds `Place`, core#61): a tiny generic **`Trail<'a>`** (`Past`, `Future`, limit, `push`, `replaceTop`/fold, `back`, `forward`) in `FSharp.Wasm.Core` or `Persist`, used by `Place` now; `Edit.History` keeps its own until it is retired in step 5 above, so that nothing is forced to wait for it.  Looked for: `undo redo history back forward` (find.mjs, 2027-01-01): `Edit.History`, `Graph.Timeline`, `Browser.Location.back/forward`, `Workflow.Process.Case`, `Review`; no `Trail`/zipper.

## 6. Risks and what is measured first

- `Timeline`'s stacks are unbounded: a session of typing grows them; the limit of step 1 is not optional.
- A snapshot log has no failing inverse; an operation log does (`Ops.apply` may be `Error`); the widget editor's move to operations must keep "undo never loses the document" (today `undo` returns `None` on a failing inverse; the `Timeline` form applies a patch that cannot fail by construction, but a *remote* step in between can make an inverse meaningless: `Timeline` already treats an undo as a new edit, so it applies).
- Measured **before** any move (2027-01-01 not yet done): the bytes of 200 snapshot steps of the widget editor, and the time of `commit` + `undo` on the workflow editor's items, as the baseline for steps 3 and 4.

## 7. Measured 2027-01-01: what 200 steps of the widget editor's undo log hold

(ide session test, .NET 10, Release, `GC.GetTotalMemory(true)` of the model with the log minus the model with an empty log; 200 different `MoveTo` steps on a page of N labels and buttons)

| page | the page itself | the log of 200 steps | per step |
|---|---|---|---|
| 6 elements | 1 040 bytes | 113 600 bytes | 568 bytes |
| 50 elements | 7 432 bytes | 394 440 bytes | 1 972 bytes |
| 200 elements | 28 976 bytes | 1 352 096 bytes | 6 760 bytes |

So the log is 109 times the page for 6 elements, 53 times for 50 and 47 times for 200, and grows with the page: **not 400 complete copies** (an earlier sentence of this page and of gui's `widget-graph.md` said so: the nodes share what did not change), but every step copies the list cells in front of the changed element twice.  The baseline for step 3 of the order: a patch log holds the changed field (tens of bytes a step) whatever the page size; the number after the move goes next to this table.

## 8. Done 2027-01-01: the widget editor's log is a Timeline (ide bec876c)

The editor's model lost its `History<Snapshot>` (it has `CanUndo` and `CanRedo`); the host holds a `Graph.Timeline` over a document (`Page.historyRoot`: the elements with ids, the next id, the selection), each change of the elements is `Do`/`Extend` with `Info.updateIn` (core 9eab870), the limit is 200 (the first consumer of `Timeline.Limit`).  The 105 checks of the session test pass unchanged.  200 steps hold (patches, inverses and tape): **603 / 708 / 1054 bytes a step** for pages of 6 / 50 / 200 elements, against 568 / 1972 / 6760 of the snapshot log (section 7): 6 % more for the small page, 2.8 and 6.4 times less for the others.
Found on the way: the selection is not part of the document's changes, so a document that is written only when the elements change gives a stale selection back on undo (two checks failed): the host brings the selection into the document, outside the log, before it writes a step.  And: the tape keeps every step and has no limit (only the undo has): a long session grows it; `Persist.Journal` could drop what nobody reads.
`Edit.History` now has one user: the workflow editor (step 3 of the order above).

## 9. Decision of 2027-01-01 (the coordinator's; the maintainer can overrule it): two histories for two kinds of model

Step 3 above ends at the widget editor.  The last user of `Edit.History`, the workflow editor, **stays on it**, and this page says why, from its `Model.fs` (read 2027-01-01) and the answer of the session that owns it:

- Its `Edit.History` is already a true **operation log** (`Insert`, `Remove`, `Replace`, `Many`; a drag folded by the key `drag/<id>`, one `Many` for a connection that replaces a wire and adds another), **bounded** at 50, **pure** (inside the model, which is a value) and tested **directly** (`Tests.fs` calls `History.create/commit/undo`).  The snapshot log of the widget editor was none of these things, and moving it paid (2.8 and 6.4 times less memory for pages of 50 and 200 elements, and the model is still a value: the log went to the host together with a document).
- Moving the workflow editor means a `Doc` for its items (a mapping of every flow item to an element and back), a history held by the host (impure), its history tests rewritten as host tests, and the pins of two repositories: **no size win** (its operations are small), and a model that stops being a value.

So: **`Timeline` for an application whose model is a `Doc`; `Edit.History` for an editor whose items are values in a pure model.**  Each stays documented as such in `data-layer.md` (decision 3).  The workflow editor moves when its items become a document for their own reasons; then its operations become `Tx`s and `Many` one step, as the widget editor's steps are.  Nothing in `fsharp-wasm-workflow` was touched.

## 10. The tape is bounded on request (core, 2027-01-01)

`Timeline.TapeLimit` (default: unlimited, so nothing changes for anyone): a tape that reaches twice the limit forgets its oldest half, the chains of the nodes are made again for what is kept, and the numbers of the entries go on (`Entry.Number` counts every step of the session).  `HistoryOf` then knows the kept entries only; the undo has its own `Limit` and is not touched.  Tested: 1000 steps with a limit of 100 hold between 100 and 200 entries, the last is number 1000, the chain of the node is the kept entries, the undo goes on after the start was forgotten (and the test fails when the trimming is switched off: 2 of 636).

## 11. The third measured case: the newsletter designer (2027-01-02)

`Newsletter.Studio` keeps `Edit.History<Snapshot { Doc; Profile }>` of whole-project `Replace [0]`, folded by key, bounded at 100, inside a **pure** model whose 87 tests (53 of the Studio) thread model values (`send [Undo] m1`, `m2`, `m3`).  Measured (.NET 10, `Sample.issue`: 10 blocks, 630 bytes of text; 100 distinct `EditField` steps): the log holds **87 232 bytes, 872 a step**, against about 1 KB for the document; it is bounded by its 100 steps and cannot grow.  Moving it to `Timeline` means a host that holds the timeline, an element encoding of `Document` and `Profile`, and rewriting ten undo tests and five that read `m.History.Past.Length` to thread a session: a patch log of this size would be perhaps half as big.

So the rule of section 9 has **three measured cases**:

| editor | model | log | per step | rule |
|---|---|---|---|---|
| widget editor | a page of elements (values) | was snapshots, whole page each | 568 / 1972 / 6760 bytes for 6 / 50 / 200 elements, growing with the page | **moved** to `Timeline` over a document (603 / 708 / 1054) |
| workflow editor | a tree of items (values) | operations (`Insert`, `Remove`, `Replace`, `Many`), bounded at 50, tested directly | small (operations) | **stays** `Edit.History` |
| newsletter designer | a document of blocks (values) | whole-project snapshots, bounded at 100 | 872 bytes for 10 blocks | **stays** `Edit.History`; moves when its file becomes a `Doc` (ide `docs/editor-base.md` step 4) |

What decided the widget editor was not the type of its log but the **growth with the size of the page** and a log that nothing bounded by size; the newsletter's is bounded and small, and its tests are values.  (The coordinator agreed on 2027-01-02.)
