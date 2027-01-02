# Navigation: where am I, where can I go, how do I come back

A guide, 2027-01-01, for fsharp-wasm#83 (part 4).  It is written from the maintainer's picture: *a person flies through an application; a layer is a widget, a widget has drawers, and an
entered drawer opens like a window that one goes through and comes back from; the person always knows where they are and where they can go; and the same application can still be a
power tool, without a screen that is overloaded.*  "Exists" below was read from the sources on that day (`find.mjs`); nothing of the new is built.

## The one sentence

**There is one graph, the data graph, and its ids are the spine *inside a document*; navigation, workflow and status are typed views of it, not further graphs that hold copies.**  Across documents, and in anything saved or sent, a thing is named by its **Store key and its name** (node ids are local to one `Doc` and do not survive a reload of a text format: the plan editor keeps Markdown); ids are for what is live or persisted as a `Doc`.

| View | What it answers | Where it lives | Exists |
|---|---|---|---|
| Data graph | what is there, and what it refers to | `Graph.Doc`, `Info`, `Frame.Hierarchy` | yes |
| Workflow (processes, flows) | what may happen next, by whom | `Workflow.Process`, the flow engine | yes (in progress) |
| **Status** | in which state a thing is | a `Process` case on the node, its journal | yes, per application; not per node yet |
| **Navigation** | where I am, what I can enter, how I get back | a **place**: a path of ids, a history | **no** (flat pages in `Shell`, `back` of the browser) |
| Widget tree | what is on the screen | the view functions (`FSharp.Gui`) | yes |
| Scene graph | what is drawn, picked, read aloud | `FSharp.Graphics.Scene` | yes |

The widget tree and the scene graph are **outputs**: a view of the data and of the place.  Do not add a graph that keeps its own copy of the nodes: it goes stale, and it is what we have done
too often (AGENTS.md 18).  What a navigation "graph" is, is: the nodes that can be **entered** (they have an area, see `composition.md`), the edges **enter**, **leave** and **jump** (a
reference), and a **place** as state.

## The place

A **place** is a path of **steps**, and says **where the focus is**: `[ workspace; plan; "2027"; cell B7 ]`.  It lives in the application's model (and in the address bar and the browser's history where the host has them), never in a widget.

- **A step is a node in its parent** (an embed, a row, a cell), **not the target it leads to**: the same document embedded twice is two different steps, and back returns to the one you came from.  A step is `Node of id` (an id local to the document that the previous step opened, so across documents the step is `(Store key, node)`) or **`Range of axis * lo * hi`** (a zoomed range of a chart or a grid axis: a range is not an id).
- **Ranges coalesce**: while a gesture goes on (wheel ticks, a drag) the top `Range` step is *replaced*, not pushed, so that back returns to where the zoom began and not to the last tick; entering a node pushes.
- `enter step` pushes, `leave` pops, `jump path` replaces; a history (back and forward) is a list of places.
- **A link** (a place that is saved or sent) is written with **keys and names** (`plans/rollout › timeline › week`), never with ids, and is resolved against the data when it is opened.
- The place drives: the breadcrumb (a path of names, each one a way out), the screen reader ("Accounting, 2027, cell B7, level 3 of 4"), the window title and the **back** key and gesture.  It does **not** say which areas are open: columns, split views and inline embeds show several at once, and what is shown comes from the data and from view state (scroll, selection: the parent's, as in `composition.md`).
- A place is checked against the data: a step that is gone (a deleted row) shows where the path broke and the nearest place that exists, not an empty screen.
- **Entering is the continuous case of zooming**: a chart that you zoom into, a grid cell that you open into its sub-grid, a card that opens into a week are one gesture at different sizes; the level
  of detail is the depth.  The transition is an animation on the one clock (graphics#29), which is what makes it feel like flying and not like a page load; without the clock it is a cut, and that is
  allowed (reduced motion).

## One model, several faces: the modes of the tree

A list of things that contain things is **one model** (`Hierarchy`, a `Doc` subtree, a menu) and it has **several presentations**.  The widget takes the model and a `Mode`; the *host* chooses
the mode from the room and the input, the person may override it.

| Mode | What it is | When |
|---|---|---|
| **Tree** | indented rows with twisties (`FSharp.Gui.Tree`, ARIA keys) | wide, a pointer, an outline is the task |
| **Drop-down** | the current node as a field, the subtree in a popover | a toolbar, a form field, a few choices |
| **Drill-down** | only the children of the current node, a header with the way back | a phone; "enter and show only the submenu" |
| **Breadcrumb + list** | the path above, the siblings below | one-handed, deep trees |
| **Columns** | one column per level, the path highlighted | wide, many levels, browsing |
| **Search** | a field and the matches with their path | big trees, a keyboard |

The accounting grid's rows and columns are the same model: folding a group is **tree** mode, *jumping into* a cell's lines (its tab) is **drill-down** on the data; the charts' zoom is
**enter** on a range (an axis, graphics#28).  The school application's lists are flat today: they are the first consumer for **drill-down** on a phone.

## Calm, and still a power tool

- **One task a screen** (AGENTS.md 15) is a rule about *depth*: what is rarely needed is one enter away, not on the screen.  The power of a classic tool is kept by **density** and **shortcuts**, not
  by showing everything: an expert sees the same model as a compact tree with keys and chords, a newcomer the drill-down with big targets; the *application does not fork*.
- Every place has: a name, a way out, and (where it makes sense) a **map**: the whole tree at a glance, with "you are here" marked.
- A command palette (search across places and actions) is the flight computer: it reaches any place in a few keys.  It already exists as `Commands` in the GUI.
- **No place without a way back** (Esc, back, the breadcrumb) and **no way back that leaves unsaved work without saying so**.

## What to build, in this order, each with its first consumers (AGENTS.md 14)

1. **Core: `Place`** (steps, enter/leave/jump, history, coalescing ranges, validity against the data, the link form by key and name).  No geometry and no GUI: it does not wait for 2 and can go beside core#59.  Consumers: the accounting workbench (its tabs are places), the document editor.
2. **GUI: ids scoped per area** (`composition.md`, gui#20): what the screen reader and the focus follow is only as good as its ids.  This is the prerequisite of 3 and 4 (not of 1).
3. **GUI: `Tree` takes a `Mode`** (tree, drop-down, drill-down, breadcrumb + list, columns), the host picks by room and input.  Consumers: the school application's lists (drill-down on a phone) and the accounting grid.
4. **GUI `Shell`: a place instead of a flat page**: the bar, the tabs and the drawer show the path; the screen reader speaks it.
5. **Scene graph: a layer as a widget**: the layer is an area (`composition.md`), entering it is `enter`.
6. **The map and the transition** on the clock of graphics#29.

## Rules for every session

- Before you write a list, tree, menu, breadcrumb or "back": `find.mjs navigate place path tree mode` (AGENTS.md 18), and use or extend these; a screen with its own navigation logic is a finding.
- A new screen says which place it is, what it can enter and how one leaves it, in its first commit message.
- Measure what a person needs on a phone, read the screenshots at phone width (AGENTS.md 15), and keep the expert path: keys for everything that the pointer does.

## Reviewed, and what was corrected (2027-01-01)

The document editor session read this against `composition.md` and found: the cycle guard of an embed is **the path** (do not expand a target already on it; entering stays allowed), not `Graph.Engine`, which gives every cell of a cycle the cycle's value and would empty both documents (fixed there, 763b7ce); a step is the node in its parent and not the target; across documents a step carries the Store key; saved and sent links go by key and name, not by id; a range is not an id (now a step of its own, coalesced); one place cannot say which areas are open (it says where the focus is).  Still open, and to be decided before `area` of gui#20: a child's `Program.Update` has no way to hand an edit to the target's `Doc`: the decision proposed by the coordinator is that **the update stays pure and the edit travels out as data** (an `Edit` operation addressed to the target's key) through the lift to the parent, which owns the documents and is the one writer.

## Built: slice 1 of the place (core#61, 2027-01-02)

`FSharp.Wasm.Nav` (`Nav.fs`, 150 lines, depends on Core only).  **Name:** the type is `Nav.Place`; `Edit.Place` (Before/After/Into) is an insertion point for a drop and stays as it is.

| | |
|---|---|
| `Step` | `Node of doc * id` (id is text: a tree node id, a cell name; doc = Store key, "" for the document the path is in) or `Range of axis * lo * hi` |
| `Place` | `{ Steps }`, root first; `Place.enter/leave/depth/last` |
| `Entrances` | `Step list -> (string * Step) list`: what can be entered from a place, with names; **the host gives it** (for a `Graph.Doc`: the children of the last node). Nav knows no document type, so it needs no `Graph` and a list, a tree or a menu can use it |
| `Trail` | `Now`, `Back`, `Forward`; `jump` (the same place is no entry), `enter`, `leave`, `back`, `forward`, `zoom` + `settle` (ticks of one gesture replace each other: one entry), `repair` after the data changed |
| check | `Place.check data place` = None, or `{ At; Gone; Nearest }`; `Place.say` in words; `Place.nearest` |
| words | `names`, `breadcrumb` (each name with the place it leads to), `speak` ("Accounting, 2027, B7, level 3") |
| link | `Place.link` (names, `%2F` `%7E` `%25` escaped, a range is `~axis=lo..hi`), `Place.ofLink` resolves against the data and says the segment that names nothing |

Decisions, open to the review of the Documents session: `Range` is valid when finite and ordered (it has no identity to check); names that repeat among siblings are told apart in the link by an ordinal (`Doc`, `Doc~2`; a node with no name is `~1`, `~2`), so the link of the second opens the second; "level n" is the depth (no "of m"); history is the trail's, the address bar and the browser's history are a host's (a later slice with `Browser.Location`).
Not yet: the host functions for `Graph.Doc`, the accounting workbench and the document editor as consumers, the Tree modes (gui#21).

Review of slice 1 by the Documents session (core#61), 2027-01-02, five faults, all fixed with a test each: (1) a pinch: the trailing run of `Range` steps holds one step per axis, so x and y ticks are two steps and one history entry; (2) zooming out is the same step with a wider range (a new history entry), not a level deeper; (3) equal names: `name~n`; (4) an unnamed node: `~n`, never the link of the root; (5) `ofLink` refuses a range that `check` would refuse (`Place.validRange`).  Also: `link` writes the nearest true place (no `node 9`), `tryLink` says when the place was not true; the float round trip of a range through a link is tested under WasmGC.
