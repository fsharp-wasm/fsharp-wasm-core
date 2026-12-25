# The information graph: one model for documents

Status: **first step built**, 2026-12-25.  Steps 2 to 6 are a proposal.

## 1. Why

A document has a different shape in every place that handles one: the Markdown syntax tree (`Markdown.Node`), the blocks inside the Word reader, `Documents.Document` (lines and remarks: the structure
of a Word file or a PDF is flattened away), the newsletter's `Block`, the widget editor's and the workflow editor's `Node`, `Edit`'s item tree.  Each needs its own traversal, its own diff and its own
renderer, so every new format times every new output is new work.

The graph that holds a document exists: `Graph.Doc` (nodes, fields, stamped patches, inverses, a history, calcs), and GGBP carries its patches ([data-layer.md](data-layer.md), decision 1).  What was
missing is the meaning on top of it.  `FSharp.Wasm.Info` is that layer and **not a second store**.

```
 Markdown  DOCX  XLSX  PPTX  PDF  HTML           formats: read ⇅ write
        \    |    |    |    |    /
                  Element                        one tree: kind, properties, children, where it was read
                     ⇅  Info.update / Info.read  a new reading is laid over the old one as the smallest patch
                 Graph.Doc  ──  GGBP, Timeline, calcs
                     ↓
                  Flow (step 3)                  layout, independent of what draws it
        /            |             \
    Scene          cells            PDF / HTML
```

## 2. What is taken from where

| from | taken | left |
|---|---|---|
| the scene graph | one tree of one shape, so that one `fold` and one `map` serve everything; a description apart from the resolve step that measures it | the `Scene` itself as a model: it holds handlers and glyph positions, it is what a document looks like, not what it says |
| amano.tui | the constraint layout (`Fixed`, `Min`, `Max`, `Fill`), styled spans, a surface apart from the renderer; a cell grid as a second output keeps the layout honest | the widget as a function `Canvas -> Rect -> unit`: it cannot be read, searched or compared |
| `Graph`, Ghost | nodes, patches, inverses, GGBP on the wire | Ghost's own node graph (`Data: obj`), as data-layer.md already decided |

The graph is more than the tree: a property may be a `Ref`.  A comment to the paragraph it is about, a footnote to its place, a chart on a slide to the table it shows: the last one is the point of one
model, because a calc on the table draws the chart again.  Step 1 has the tree; references come with their first user.

## 3. Built: step 1

- `Element`: `Kind` (open, the shared ones named), `Props`, `Kids`, `Origin` (line and column it was read from; no part of its content).
- `Info.create`, `Info.read`, `Info.update`.  `update` aligns the children of each node (equal ones first, then alike ones of the same kind, in order), finds moved ones, and writes only what differs.
  It answers with `Placed`, the ids beside their origins: `Placed.at line col` turns a place of the source into a node, which is what a comment can hold on to.
- `Documents.MarkdownElement.read` and `write`.  `read (write (read s))` has the content of `read s` (tested on a corpus of the awkward cases, not proved).

Tests: 11, in `InfoTests.fs`; with them the suites are 457 of 457 under .NET and 452 of 452 as WebAssembly GC.

Measured 2026-12-25, .NET 10, medians of 9, a document of 1 920 lines, 4 801 elements:

| | time | operations in the patch |
|---|---:|---:|
| parse to elements | 7 ms | |
| create in a new document | 53 ms | |
| update: one word in the middle | 21 ms | 1 |
| update: a paragraph added at the top | 18 ms | 5 |
| update: every paragraph rewritten (160) | 33 ms | 160 |

## 4. What it does not do yet

- **Not fast enough for every key press.**  `update` reads the whole document before it compares; an editor has to update at a pause until the read is kept between updates.
- A block that moves to another parent (a list item into a quote) is a new node.
- Two replicas that move the same block at once can leave it in two places (a list CRDT without a move operation).
- The text of a run is one register: two people typing in the same paragraph, and the later write wins.  A sequence CRDT for text is a step of its own.
- A sheet of 100 000 cells must not be 100 000 nodes: its values go into columns (`Append`, `Frame.Table`), the element describes the sheet.
- Lossless Word and Excel need what is not understood kept beside what is (a property with the unknown XML); see [office-formats.md](office-formats.md).
- Run time as WebAssembly GC is not measured.

## 5. Next, each with its consumer

`FSharp.Wasm.Info` has no application yet; step 2 is its first.

2. **The plan editor**: a comment holds a node (and a place in its text) instead of lines; the preview is drawn from elements.  A comment then stays on its paragraph when the paragraph moves.
3. **Flow**: blocks and runs with constraints, measured once, drawn on a `Scene` and written as PDF.  It replaces the layout inside `MarkdownPage`.
4. **Word** read into elements (not by way of Markdown), then written, with the comments of the review.
5. **Sheets and slides**: XLSX into `Frame.Table` under a node, PPTX into elements placed by the flow.
6. The newsletter and the widget editor, if their own trees then carry nothing that this one does not.
