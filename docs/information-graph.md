# The information graph: one model for documents

Status: **step 1 built, step 2 built in part**, 2026-12-25.  Steps 3 to 6 are a proposal.
The plan for one model across the platform, which orders the next steps anew, is [document-model.md](document-model.md) (2026-12-29).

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
- `Info.MarkdownElement.read` and `write` (`FSharp.Wasm.Info.Markdown`), and `MarkdownElement.Reader` for a text that is edited.  `read (write (read s))` has the content of `read s` (tested on a corpus of the awkward cases, not proved).

All text of an element is in `text` leaves, and an element knows the lines it spans: that is what a view needs.

Tests: in `InfoTests.fs`.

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

## 5. Built in part: step 2, the plan editor

- The preview is drawn from elements (`FSharp.Gui.Document`, any document that is `Element`); Markdown is one reader.  Compared with the page it replaced, 2026-12-25: the same pixels (13 screenshots;
  the only difference is an ellipsis in the comment tree, which is not the preview), and the same time per key stroke at 2 045 lines (8.2 to 9.3 ms before, 8.7 to 9.2 ms after, as WebAssembly GC in
  Chromium).
- A comment stays on its passage when the passage is cut and pasted elsewhere.  This is done where comments are anchored (`Review`, on lines), not with node ids: a paragraph that is cut and pasted
  is new text, and a graph derived from the text gives it new nodes.
- **Not built:** a comment that holds a node of the graph.  **`Info.create`, `read` and `update` (the graph half) have no application yet** (2026-12-25); their first is a document whose model is the
  graph and not a text: Word, step 4.

## 6. Next, each with its consumer

3. **Flow**: blocks and runs with constraints, measured once, drawn on a `Scene` and written as PDF.  It replaces the layout inside `DocumentPage`.
4. **Word** read into elements (not by way of Markdown), then written, with the comments of the review.
5. **Sheets and slides**: XLSX into `Frame.Table` under a node, PPTX into elements placed by the flow.
6. The newsletter and the widget editor, if their own trees then carry nothing that this one does not.
