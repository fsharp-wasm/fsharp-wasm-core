# One document model

Status: **proposal**, 2026-12-29 ([fsharp-wasm-core#41](https://github.com/fsharp-wasm/fsharp-wasm-core/issues/41)), with the reviews of the Teach and plots sessions of the same day worked in.
Design only: nothing here is built unless it says so.  It continues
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
SCADA mimic, a slide).  **Decided by the maintainer, 2026-12-29:** the user interface of the applications stays outside the model.

## 4. What `Element` needs

### Names and references

A comment, a chart or a cross reference has to point at another element.  `Atom.Ref` holds a node id of a `Doc`, which a value read from a file does not have.  So in the value an element may have the
property `name`, and a property that points holds `"#name"`.  A heading is named by its title, as readers of Markdown do it.  **Built (step 1):** names are derived from the value
(`Info.Names`: `all`, `find`, `broken`) and a reference stays text; turning it into an `Atom.Ref` in a `Doc` comes with the first calc that depends on one (chart data, step 5).  A name nothing has stays
the text it is.

| kind | properties (beside `name`) | from | first consumer |
|---|---|---|---|
| `image` (media too) | `src`, `width`; its text is the description | Markdown, DOCX | plan editor |
| `field` | `key` of the value; `table` when it is one | templates | Teach |
| `sheet` | `cells` (a map in the `Doc`) or `table` | XLSX | Teach or accounting |
| `chart` | `of`, with `series`, `axis` and `note` children (below) | XLSX, PPTX, authors | with the plots session |
| `embed` | `of` (`#name`, `document`, `document#name`), `as` (a view); no kids until expanded | Markdown (`::: embed`), authors | plan editor |
| `page`, `frame` | `x`, `y`, `w`, `h`, `rotate` for what is placed, not flowed | PPTX, designers | widget editor |
| `diagram`, `edge` | `direction` (`right`, else top down); `from`, `to` (`#name` of a box), the label as text | Markdown (`::: diagram`), authors | plan editor |
| `columns`, `box` | `width` of a column (its share); `shape` (`rect`, `round`, `ellipse`, `diamond`, `none`), `fill`, `stroke`, `line`, `pad`, `height` | Markdown (`:::`), authors | plan editor |

`name` is only ever what a reference points at; what a `field` asks for is its `key`, so that `{{school}}` can stand twice.

What a printed paper says beyond text is a property, not a kind: `newPage` on a block that starts a sheet, `width` (relative) on a header `cell`, `set="fields"` on a list set as label and value,
`set="space"` on a `rule` that is room and no line.

`Kind` stays open: what only one application has is its own, with a prefix (`mail.button`).  Its typed record stays its view (`Block ⇄ Element`), so that its inspector and renderers do not change.

**Bytes are never in the tree.**  `src` is `sha256:<hex>` into a package (a `Zip`) beside the document.  `Store` holds text under a key; a blob seam beside it is needed.  The sealed files of
`FSharp.Wasm.Accounts` (`Driver.Files`, at most 500 000 bytes a file) can carry it, but **a server must not see the hash of what it cannot read**: it could confirm a guess of a known file.  The hash stays
inside the sealed package, and the sealed shelf has ids of its own.

**Data is not copied into nodes.**  A sheet's cells are a map of its node and are computed by `Formula`; a table of many rows stays a `Frame.Table` the node names.

### Charts

An `Atom` has no arrays, so a chart **names** its data (a range of a `sheet`, or columns of a table); values cached in an XLSX or PPTX become a sheet of their own, so that there is one way.  Parts are
children, so that `Info.update` patches one series and two people editing two series do not collide:

```
chart       of="plot" title subtitle stacking horizontal legend hole start sweep alt
  series    title kind x="#data!A2:A13" y="#data!B2:B13" size totals curve group secondary labels color
  axis      which="x|y|y2" title scale min max format grid zero
  note      kind="hline|vline|band" value hi label color
```

`format` is a named atom (`number`, `fixed:2`, `percent`, `si`, `date`); `AxisSpec.Format` is a function and stays code-only, and writing a spec that has one into a document is an error, not a silent
loss.  Style, motion and theme colours are the host's.  A `Figure` is a function and cannot be stored: figure families (`sankey`, `treemap`, `graph`, `atlas`) become further values of `of`, one at a time
with a consumer.  The codec (`Element -> (range -> float[]) -> Spec`, run as a calc) belongs to `FSharp.Graphics.Charts.Live`; the resolver is handed in, so it depends on neither `Formula` nor `Frame`,
and a changed cell redraws the chart.

## 5. One layout: `Flow`

A document was set twice: `DocumentPage` (screen, measured fonts) and `PdfWrite` (its own wrapping with Helvetica's widths).  `Flow` is what `DocumentPage` did, moved down and given pages (built 2026-12-29):

```fsharp
/// Where a box comes from: the element by its path (an element made in an editor has no `Origin`), how far into its text, and its place in the source.
type Source = { At: Edit.Path; Offset: int; Line: int; Col: int }
type Box =
    | Run of Run                                             // text of one face on a row: place, angle, face, size, ink, link, source
    | Fill of Rect * Ink                                     // panels, bars, lines
    | Object of Rect * element: Element * from: Source       // a picture, a task box: left to whoever knows the kind
    | Shape of Segment[] * Paint                             // lines and curves of a drawing, filled and stroked
type Page = { Width: float; Height: float; Boxes: Box[] }

/// What a layout cannot know itself: the widths of text and the sizes of objects.
type Host =
    { Advances: Face -> float -> string -> float[]
      Size: Element -> struct (float * float) voption
      Draw: Element -> float -> float -> Box[] voption }     // a chart at a width and a height, where the host can

Flow.block : Host -> size -> source -> width -> first -> Element -> Block      // one block, for a screen that keeps what it has set
Flow.pages : Setting -> Host -> Element -> Page[]                             // paper: page size, margin, size of text, header, footer
```

Curves (`Shape`) and a drawing handed in for an object (`Draw`) are built for the chart (step 5): `PdfWrite.renderDrawn` puts it on paper, lowering a chart's `Scene` into boxes is the graphics' part.
A `page` is a sheet of its own whose `frame`s stand at their `x`, `y`, `w`, `h`; turning a frame (`rotate`) is not built.

### Columns and boxes

`columns` sets its kids side by side, `box` puts blocks in an outline, and each holds the other; rows are the flow itself, and a `box` with `shape=none` groups several of them into one column.  In
Markdown they are the fenced divs of Pandoc, closed by `:::` (more colons may be written, they do not have to match):

```
::: columns
::: box round fill=#eef2ff
**Teacher**
:::
::: box ellipse width=2
Signs
:::
:::
```

A name of its own (`::: aside`) is a group without an outline that keeps its name, so that no div is lost on the way back.  Every output has its own means and they all read the same tree: `Flow`
(PDF, screen) gives shapes as paths and puts the text of an ellipse or a diamond in the rectangle inside it, centred; columns narrower than nine times the size of the text stand one under the other, and a
row of columns or a framed box is not cut at the foot of a page.  `HtmlWrite.page` makes one file without script (flex that wraps, CSS frames, SVG behind an ellipse or a diamond).  `DocxWrite.write`
makes them tables: Word has no flowing ellipse, so a shaped box is a framed cell there.  `DocxWrite.revise` changes their text in place, as that of any table.

### Embeds

An `embed` holds the name of what is shown at its place, never a copy:

```
::: embed of=The rollout#timeline as=week
:::
```

`EmbedElement.expand resolve key document` fills every embed for whoever draws or writes the document; the document itself keeps the name.  The application says where documents are (`resolve`, a
`Store` key); core knows no storage.  A heading stands for its section, no name for the whole document.  A target that is on its own path already is not filled again, and one expansion reads 256
targets at most: both places say so in words.  What came in has no place in this text and its names stay its own.  A fence of that name with something in it is a group, so no text is lost.

What came from another document and points at a name says which one (`#data!A2:A13` becomes `key#data!A2:A13`); whoever looks a reference up takes the document with `EmbedElement.split`.

Not done: the expansion is a function and runs again as a whole; it is not a calc of `Graph.Engine` yet.

### Diagrams

A `diagram` is boxes (any block with a `name`) and `edge`s between them.  In Markdown:

```
::: diagram right
::: box round name=draft
Draft
:::

::: box diamond name=check
Checked?
:::

draft -> check
check -> draft: no
:::
```

`Flow` sets each box as it sets any block, as wide as its words, so that their places in the source stay; **where** the boxes stand is not its own: `Flow.Host.Arrange` takes their sizes and
the links and answers with places and ways (`Flow.Arrangement`).  The layered layout of `FSharp.Graphics.Diagrams.Layered` is the one to hand in; a link is a `Flow.Box.Arrow`, drawn by each
writer with its own means, and a diagram wider than its place is made smaller.  Without a layout (`PdfWrite.render`, `DocxWrite`) it is written flat: the boxes, then a line for each link.
A link to a name that is not there is one of `Names.broken`.

It lives in core (`FSharp.Wasm.Info.Flow`), because an application that only hands out a PDF must not need graphics.  `DocumentView` draws the boxes as a `Scene` (SVG follows from `Scene.Svg`) and an
`Object` live, by its kind; `PdfWrite` writes boxes, so for paper graphics hands in `Draw`, lowering a `Scene` as `Svg` does (gradients flattened to one colour at first).  That is how a chart reaches a
PDF without core knowing graphics.  Without a drawing, an object shows its `alt`.  `Flow` keeps what `PdfWrite` does today: a heading is not left alone at the foot, a table repeats its head, and `newPage`
starts a sheet, so that many records are one file.  Header and footer are elements of the setting, with `field`s for the page and the number of pages.  The same pages on screen and paper also need the same fonts: `PdfWrite` embeds none, so until fonts are embedded (GlyphAura reads them; the writer does not yet) a PDF uses Helvetica
metrics and a preview of it has to measure with those.

## 6. Templates

A template is an `Element` tree with `field`s.  `Template.fill : Merge -> Element -> Element` with the rules `PdfTemplate` has (an unknown name stays to be seen, a block whose fields are all empty is left
out), and the result goes wherever an `Element` goes: screen, PDF, HTML mail, DOCX.  `Template.names` and `unknown` tell whoever writes one which names the data does not have.  `fill` walks the tree,
never `plainText`, which would turn line ends into spaces.

A template is **stored as text**: Markdown with `{{name}}`, which the writer gives back as it was read, so that an application can keep it in one field and sync it without a `Doc`, and templates that
people have changed keep working.  `PdfTemplate.render` keeps its signature and forwards; its tests are the characterisation.

## 7. Office formats

As [office-formats.md](office-formats.md) says: the package is the truth of a file that has to survive a round trip, and a typed view reads it into elements.  The reader keeps beside them which XML node
each element came from (as `Placed` keeps the ids), and saving applies what `Info.update` says has changed to exactly those nodes.  `Origin` stays a place in a text: it is published and `Gui.Document`
reads it.

## 8. Order

Each step ships with its consumer and leaves the old surface in place until that consumer has moved (`AGENTS.md` of the compiler, sections 13 and 14).

| step | change | consumer | proof |
|---|---|---|---|
| 1 (built) | `image` (Markdown keeps it), names and references | plan editor | screenshots; `read (write (read s))` keeps both |
| 2 (built) | `field`, `Template.fill` / `names` / `unknown`; `PdfTemplate` forwards | Teach | `PdfTemplate`'s tests, byte-equal PDFs |
| 3 (built) | `Flow`, from `DocumentPage` | plan editor preview, then its export as PDF | the same fragments and decorations as before on 525 Markdown files at 5 widths and 3 sizes (with one slack of 0.001 px for exact fits on both sides) |
| 4 (built in core) | `Flow` under `PdfWrite.render`; header, footer, page numbers, images in a PDF, a line to sign | plan editor, then Teach's papers | papers compared page by page before and after, when Teach moves; `PdfWrite.write` stays until then |
| 4b | a template edited on the page it prints as; fields and tables picked from a list, by finger and by keyboard | Teach | a school changes a paper without writing markup |
| 5 (core built) | `sheet`, `chart`: on screen first (needs no `Flow`), then into the PDF through `Draw` | plots session, Teach or accounting | a changed cell redraws the chart |
| 6 (first part built) | the DOCX package, round trip; new letters written from it | plan editor, then Teach | `build/office.sh` in CI since 2026-12-29: LibreOffice accepts and rejects every change |
| 7 (core built) | `page` / `frame`; newsletter, widget editor, SCADA as views | each in its repository | their outputs byte for byte |

For step 7: HTML from `Element` draws a chart as inline SVG through the same hand-in; mail clients do not show that reliably, so a newsletter needs a raster picture as well.

History for a document in a `Doc` is `Timeline`; `Edit`'s operations stay the words of the editors ([data-layer.md](data-layer.md), point 3;
[#33](https://github.com/fsharp-wasm/fsharp-wasm-core/issues/33) settles the two histories).

Limits that are known and not solved by this design (from [information-graph.md](information-graph.md)): `Info.update` reads the whole document (21 ms for 1 920 lines on .NET 10, 2026-12-25; not measured
as WebAssembly GC), a block moved to another parent is a new node, two replicas moving the same block can leave it twice, and two people in one paragraph lose one edit until text has a sequence CRDT.

## 9. For the maintainer

Decided 2026-12-29: the running user interface stays outside the model (section 3).  Open, with the recommendation:

1. **PDF fonts**: embed our fonts (any script, the same as the screen; work in `PdfWrite`) or stay with Helvetica and Windows-1252 for now.  Recommended: Helvetica until step 4, then embedding.
2. **Lossless Word before PowerPoint** (step 6 before slides): recommended, because comments going back into the file they came from is what a user of the plan editor lacks.
