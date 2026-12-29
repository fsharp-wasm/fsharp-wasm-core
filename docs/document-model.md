# One document model

Status: **proposal**, 2026-12-29 ([fsharp-wasm-core#41](https://github.com/fsharp-wasm/fsharp-wasm-core/issues/41)).  Design only: nothing here is built unless it says so.  It continues
[information-graph.md](information-graph.md), follows [consolidation.md](consolidation.md) for every merge and [office-formats.md](office-formats.md) for the office packages.

## The decision

- **What a document says is an `Info.Element`.**  Its living form (patches, history, sync) is a `Graph.Doc`.  This is built and is not a second model: `Info.create` / `read` / `update` move between them.
- **What it looks like is a `Scene`**, derived from it and never stored.
- **Between the two is one layout, `Flow`**, so that the screen, the PDF and the SVG break the same lines on the same pages.

```
 Markdown  DOCX  XLSX  PPTX  newsletter  template          readers and writers
        \    |     |     |       |         /
                    Element  ⇄  Graph.Doc ── patches: Timeline, GGBP, calcs
                       │
                     Flow (measures with what it is given)
              ┌────────┼─────────┐
            Scene     PDF       HTML (from Element, not from Flow: a browser lays out itself)
          canvas, SVG
```

## 1. What exists

Read from the sources on 2026-12-29.

| tree | where | what a node can say | edited, compared | drawn or written |
|---|---|---|---|---|
| `Element` | core `Info` | open `Kind`, `Atom` properties, children, `Origin` | a value; `Info.update` finds the smallest patch | `DocumentPage`, Markdown |
| `Graph.Doc` | core `Graph` | nodes with registers, maps, lists, number columns, `Ref` | stamped, invertible patches; `Timeline` | not drawn: calcs read it |
| item tree | core `Edit` | any `'item` with children | path operations with inverses, `History` | by the application |
| `Scene` | graphics `Scene` | shapes, text, layout, clip, transform, handlers, semantics | rebuilt each frame | canvas, window, SVG |
| page | gui `Gui.Document` | text fragments and decorations with their place in the source | set again block by block | `DocumentView` |
| `PdfItem` | core `Documents` | heading, paragraph, fields, table, space | none | `PdfWrite` (A4, Helvetica, Windows-1252) |
| `Document` | core `Documents` | Markdown lines and remarks (what the DOCX and PDF readers give) | none | `Review` |
| `Block` | `Newsletter.Core` | nine kinds in one record | by field, snapshots | email, web, text |
| `Node` | widget editor | a widget at `X`, `Y`, `W`, `H` with its look | snapshots | the widgets themselves |
| cells | core `Formula` | text and formulas by address; can live in a `Doc` | calcs | `Gui.Grid` |
| tables | core `Frame.Table` | typed columns | values | grids, charts |
| chart spec | graphics `Plot` | series, scales and marks as an F# value | rebuilt | `Scene` |

Who builds on `Element`: the plan editor, through `Gui.Document`.  **No application calls `Info.create`, `read` or `update` yet**, so the graph half is unproven outside its tests.  Teach uses `Documents`
(`PdfTemplate`, `PdfWrite`); the newsletter, the widget editor and SCADA use neither.

## 2. Why the element tree, and why not the scene

A `Scene` holds functions (`Reactive`, the `Act` of its semantics), and once resolved it holds glyph positions of one font at one width.  It cannot be saved, compared or merged, and two devices rightly
build different scenes of the same document.  An `Element` is data: it can be.  The scene graph keeps what it is good at (drawing, hit testing, routing, accessibility) and is what every document is shown
with.  "Together with the scene graph" therefore means: one direction, `Element → Flow → Scene`, and hit testing on the scene answers with the element it came from.

## 3. What is not in the model

**The user interface of a running application is not a document.**  The shell, its windows and panels, the inspector, a dialog: they are code, a function of the application's state to a `Scene`.  Putting
them into the tree would give up the types of the widgets for string properties and gain nothing that anyone saves.  What a person **authors** is a document, including a screen they design (widget editor,
SCADA mimic, a slide).  This reads the wish "the widgets become views of it" narrowly; it is the maintainer's to decide (section 9).

## 4. What `Element` needs

### Names and references

A comment, a chart or a cross reference has to point at another element.  `Atom.Ref` holds a node id of a `Doc`, which a value read from a file does not have.  So in the value an element may have the
property `name`, and a property that points holds `"#name"`; `Info.create` and `update` turn those into `Ref`s and `read` turns them back.  A name nothing has stays the text it is.

### Kinds

| kind | properties (beside `name`) | from | first consumer |
|---|---|---|---|
| `image` (media too) | `src`, `alt`, `width` | Markdown, DOCX | plan editor |
| `field` | `name` of the value; `table` when it is one | templates | Teach |
| `sheet` | `cells` (a map in the `Doc`) or `table` | XLSX | Teach or accounting |
| `chart` | `data` = `"#sheet"`, `range`, the spec | XLSX, PPTX, authors | with the plots session |
| `embed` | `type` (the application's), `src` | any | when a consumer asks |
| `page`, `frame` | `x`, `y`, `w`, `h`, `rotate` for what is placed, not flowed | PPTX, designers | widget editor |

`Kind` stays open: what only one application has is its own, with a prefix (`mail.button`).  Its typed record stays its view (`Block ⇄ Element`), so that its inspector and renderers do not change.

**Bytes are never in the tree.**  `src` is `sha256:<hex>` into a package (a `Zip`) beside the document.  `Store` holds text under a key; a blob seam beside it is needed (the sealed files of
`FSharp.Wasm.Accounts` are a candidate to build on, not yet looked at).

**Data is not copied into nodes.**  A sheet's cells are a map of its node and are computed by `Formula`; a table of many rows stays a `Frame.Table` the node names.  A chart depends on them by reference,
so that a calc draws it again when a cell changes.

## 5. One layout: `Flow`

Today a document is set twice: `DocumentPage` (screen, measured fonts) and `PdfWrite` (its own wrapping with Helvetica's widths).  `Flow` is what `DocumentPage` does, moved down and given pages:

```fsharp
/// What a layout needs to know of fonts, handed in: the canvas, GlyphAura or a PDF's standard fonts.
type Metrics = { Advances: Face -> float -> string -> float[] }

type Box =
    | Run of x: float * y: float * text: string * face: Face * size: float * from: Source
    | Fill of Rect * Ink
    | Stroke of Rect * Ink
    | Object of Rect * element: Element            // image, chart, sheet: drawn by whoever knows the kind

type Page = { Width: float; Height: float; Boxes: Box[] }

Flow.set : Metrics -> Setting -> Element -> Page[]   // Setting: page size (or one endless page), margins, styles by kind
```

It lives in core (`FSharp.Wasm.Info.Flow`), because an application that only hands out a PDF must not need graphics.  `DocumentView` draws the boxes as a `Scene` (SVG follows from `Scene.Svg`), `PdfWrite`
writes them.  The same pages on screen and paper also need the same fonts: `PdfWrite` embeds none, so until fonts are embedded (GlyphAura reads them; the writer does not yet) a PDF uses Helvetica
metrics and a preview of it has to measure with those.

## 6. Templates

A template is an `Element` tree with `field`s.  `Template.fill : Merge -> Element -> Element` with the rules `PdfTemplate` has (an unknown name stays to be seen, a block whose fields are all empty is left
out), and the result goes wherever an `Element` goes: screen, PDF, HTML mail, DOCX.  Markdown with `{{name}}` stays one way to write one.  `PdfTemplate.render` keeps its signature and forwards; its tests
are the characterisation, and Teach's templates keep working unchanged.

## 7. Office formats

As [office-formats.md](office-formats.md) says: the package is the truth of a file that has to survive a round trip, and a typed view reads it into elements.  The reader keeps beside them which XML node
each element came from (as `Placed` keeps the ids), and saving applies what `Info.update` says has changed to exactly those nodes.  `Origin` stays a place in a text: it is published and `Gui.Document`
reads it.

## 8. Order

Each step ships with its consumer and leaves the old surface in place until that consumer has moved (`AGENTS.md` of the compiler, sections 13 and 14).

| step | change | consumer | proof |
|---|---|---|---|
| 1 | `image` (Markdown keeps it), names and references | plan editor | screenshots; `read (write (read s))` keeps both |
| 2 | `field`, `Template.fill`; `PdfTemplate` forwards | Teach | `PdfTemplate`'s tests, byte-equal PDFs |
| 3 | `Flow`, from `DocumentPage` | plan editor preview, then its export as PDF | the same pixels as before; time per key at 2 000 lines |
| 4 | `Flow` under `PdfWrite` | Teach's papers | papers compared page by page before and after |
| 5 | `sheet`, `chart` | plots session, accounting or Teach | a cell changed redraws the chart |
| 6 | the DOCX package, round trip | plan editor | files opened again in LibreOffice in CI |
| 7 | `page` / `frame`; newsletter, widget editor, SCADA as views | each in its repository | their outputs byte for byte |

History for a document in a `Doc` is `Timeline`; `Edit`'s operations stay the words of the editors ([data-layer.md](data-layer.md), point 3;
[#33](https://github.com/fsharp-wasm/fsharp-wasm-core/issues/33) settles the two histories).

Limits that are known and not solved by this design (from [information-graph.md](information-graph.md)): `Info.update` reads the whole document (21 ms for 1 920 lines on .NET 10, 2026-12-25; not measured
as WebAssembly GC), a block moved to another parent is a new node, two replicas moving the same block can leave it twice, and two people in one paragraph lose one edit until text has a sequence CRDT.

## 9. For the maintainer

1. **Running user interface outside the model** (section 3): recommended.
2. **PDF fonts**: embed our fonts (any script, the same as the screen; work in `PdfWrite`) or stay with Helvetica and Windows-1252 for now.  Recommended: Helvetica until step 4, then embedding.
3. **Lossless Word before PowerPoint** (step 6 before slides): recommended, because comments going back into the file they came from is what a user of the plan editor lacks.
