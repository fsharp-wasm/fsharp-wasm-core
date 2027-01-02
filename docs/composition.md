# Composition: one thing inside another, to any depth

A design, 2027-01-01, for fsharp-wasm#83 (parts: core#59, gui#20, graphics#29).  Nothing of it is built; "exists" was read from the sources that day.

## The model in one sentence

**An embed holds a name, never a copy; what is shown at that place is the view of the kind that the name leads to.**  Data composes by names, screens by programs, paper by drawings, and the
three meet in one element.

## What exists

| | Where | Composes already |
|---|---|---|
| Blocks in blocks: boxes, columns, diagrams | `Info`, `Flow` | a tree; no way back, so no cycle |
| Names: `#name`, `#name!part`, dangling ones reported | `Info.Names` | within one document |
| A chart that reads a table by name | `ChartElement` (graphics), `Flow.Host.Draw` / `Size` | the first embed by reference |
| A layout from whoever has one | `Flow.Host.Arrange` | core asks, graphics answers |
| References between nodes, and all of them as edges | `Graph.Doc`: `Atom.Ref`, `Links` | within one `Doc` |
| Calcs that find that they read each other, and take the value of a cycle | `Graph.Engine` | formulas; **not** embeds (below) |
| A program whose toolkit messages are lifted into the application's | `FSharp.Gui.Program` (`Lift`, `Unlift`), `Ui<'Msg>` is a record | a child view needs no new type |

Missing: a kind that embeds another document, a resolver between documents, a program inside a program as one call, and ids that stay apart when the same view stands twice.

## 1. Data (core#59)

```
::: embed of=plans/rollout#timeline as=week
:::
```

- An element `embed`: `of` is `#name` (this document) or `document#name`; `as` picks a view where the kind of the target has more than one.  Its kids are empty: nothing is copied.
- A resolver, as charts have one: `string -> Element voption`.  The application says where documents are (a `Store` key, a server).  Core knows no storage.
- The expansion walks a **path** and stops where a target is already on it: that place shows the name as a link.  A embeds B embeds A: A shows B, B shows a link to A, and A may still be
  entered from there.  (`Graph.Engine`'s cycle detection gives every cell of a cycle the cycle's value, so A and B would both show nothing: it is not the guard for this.  An earlier text of
  this page said it was.)
- An edit goes to the **target's** `Doc` and history.  Every place that embeds it reads the new value.  The embedding document's history holds the name only.
- `Names.broken` reports an `of` that leads nowhere.  What is embedded has no source lines here (`From.Line = -1`, as a drawing): a press on it opens the target.

## 2. Screen (gui#20)

No fourth program type.  A child is an ordinary `FSharp.Gui.Program`; an area calls its view with the parent's `Ui`, lifted:

```fsharp
let area (ui: Ui<'m>) (id: string) (wrap: 'c -> 'm) (child: Program<'cm, 'c>) (size: Vec2) (model: 'cm) : Scene =
    child.View { ui with Lift = child.Lift >> wrap; Send = wrap >> ui.Send; State = UiState.within id ui.State } size model
    |> fun content -> Semantic({ Semantics.create id Role.Region id with Scopes = true }, content)
```

- The parent keeps the child's model and routes one message: `Child(path, msg)` to `child.Update`.  A message reaches its path and nothing else.  That model is **view state only** (scroll,
  selection); the content is read from the target, or two areas on one target would drift apart.  The path is that of the embed **nodes**, not of the targets: the same target twice is two areas.
- **An edit leaves as data** (decided by the coordinator, 2027-01-01).  `child.Update` stays pure.  A change to the target's content is a message of the child that carries an `Edit` operation
  addressed to the target's `Store` key; it travels through the lift to the parent, which owns the documents and is the one writer: one history per document, nothing writes from inside a child.
- There stays one `UiState`, the host's.  `within` shows a child its own ids, and its toolkit messages carry the area's id in front on the way up (`Lift`); the area's semantic node
  says `Scopes`, and `SemanticTree` names what is below it `<area>/<id>`.  Focus order, reveal, the semantic tree and `Program.Focus` go by those ids.
- **Measured 2027-01-02, no walk is added**: the tree that is walked anyway adds the names (graphics `1bccc49`).  503 elements, 375 of them in three areas inside one another: a walk takes
  66 µs instead of 49 µs under .NET, 80 µs instead of 59 µs as WebAssembly GC (Node 22).
- A child takes the parent's theme and clock (`ui.Time`) and the size it is given; `Fit` and `Theme` of its program are for when it is the whole window.
- An area of its own kind inside it ends where the room does: below a smallest size, or a depth, it shows the name.

## 3. One kind, both outputs

The application names its kinds once; screen and paper read the same table:

```fsharp
type Kind = { View: string -> Ui<Msg> -> Vec2 -> Scene        // the area, interactive
              Size: Element -> struct (float * float) voption  // Flow.Host.Size
              Draw: Element -> float -> float -> Flow.Box[] voption }  // Flow.Host.Draw: PDF, preview without interaction
```

## First consumers, and the order

1. **Core**: `embed`, the resolver, the expansion with its cycle test (A embeds B embeds A: every read ends and says so; an edit of B reaches both).  Consumer: the plan editor (a plan embeds a
   section of another).
2. **GUI**, ids first: `within` / `scoped` with a keyboard and screen-reader test, then `area`.  Consumers: a cell of the accounting grid that holds a chart; a card of the school
   application that holds a week.
3. **Workflow** embeds a process by (1) and shows it by (2); no part of its own.
4. **Animation and physics** (graphics#29) stand beside this: they move what a view draws, on the one clock a child already gets.

1 and 2 do not depend on each other.  core#32 (one Elmish loop) does not block 2: `area` is built on `FSharp.Gui.Program`, which the applications use.

## Decided (the coordinator, 2027-01-01)

- A document is named by its `Store` key; the application gives the resolver, core knows no storage.
- What a person has open in a child (scroll, selection) belongs to the **parent's** state, keyed by the path of the area: two places that embed one target may scroll differently.  The target
  keeps its content and history only.
- Order after the 0.2.8 release: core#59, then gui#20.  gui#20 starts with the measurement: can a scene's ids be scoped without a walk per frame (a number, dated).
