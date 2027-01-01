# FSharp.Wasm.Edit

The edits of a document, as data. A document is a **tree of items** (a flat list is a tree whose items have no children); an edit is one **operation** on it,
and every operation has an **inverse**, so that undo and redo are the same function and a history is a list of operations. Gestures (a drag, typing in
place, a paste) end in an operation; nothing in this library knows about pixels, the DOM or a canvas, so the newsletter designer (DOM) and the widget editor
(canvas) use the same code. No dependencies; it runs under .NET and as WasmGC, and is tested both ways (`tests/FSharp.Wasm.Libs.Tests/EditTests.fs`).

## The model

```fsharp
type Path = int list                       // the child indices from the top-level list: [2; 0] is the first child of the third item
type Shape<'item> = { Kids: 'item -> 'item list; WithKids: 'item -> 'item list -> 'item }   // how a document is a tree
type Place = Before of Path | After of Path | Into of Path                                   // a position, relative to an item
type Op<'item> =
    | Insert  of at: Path * item: 'item
    | Remove  of at: Path * item: 'item                    // carries what it removes: that is what makes it invertible
    | Move    of source: Path * target: Path
    | Replace of at: Path * before: 'item * after: 'item   // an edit in place: the item as it was and as it is
    | Many    of Op<'item> list                            // one step of a history: a paste, a drop that also renames
```

`Ops.apply shape op roots` gives the new document or an error that says which part found no place (the document is not changed then).
`Ops.invert op` gives the operation that undoes it; `invert (invert op) = op`, and applying one after the other gives the document back
(a property test runs 3000 random operations on a tree and checks it).

### Move, and where a drop lands

`Move (source, target)` takes the item at `source` out and puts it at `target` **as that path reads in the document without the item**. That makes
the inverse exact (`Move (target, source)`), but it is not what a view knows: a view knows where the pointer is in the document as it is.
`Ops.drop shape source place roots` is the conversion, and the place where everybody gets the off-by-one wrong:

- `Before p` puts the item at `p`, `After p` behind it, `Into p` as the last child of the item at `p`;
- an index behind the source in the same list shifts down by one once the source is out;
- a place inside the item itself (`Into` itself, next to its own grandchild) is **none**, and so is a drop that changes nothing
  (`Before` the next sibling): a view shows no drop mark for a place that gives `None`.

`Ops.insertAt shape place item roots` is the same for a new item (dragged from a palette): the `Insert` for that place, or none when there is no such place. It has no
shift to think of, because nothing is taken out.

A test tries every source against every target with every kind of place on a tree and checks that each drop that is possible ends where it said.

## History

`History<'item>` holds the operations done and undone, up to a limit. `History.commit shape key op roots h` does an operation and notes it; `undo` and `redo`
apply the inverse and the operation. **Typing is many small edits of one thing, which one undo takes back**: an edit with the same non-empty `key` as the one
before (`"name:3"`: the field of the block that is being typed in), on the same path, is folded into it. Undo and redo end the open edit, so typing again
after an undo is a step of its own. A new edit ends the redo list.

## Editing in place

`Inline.start path item`, `Inline.change draft`, `Inline.commit` (a `Replace` of what was there, or none when nothing changed: typed and typed back).
Escape is dropping the session. The DOM has its own caret (an input, `contenteditable`); on a canvas the caret is placed with GlyphAura's `TextNode.hitTest`
(glyph index under a pixel), which is why no hit test is written again here.

### A line of text: `TextBuf` (since 2026-12-23)

What the draft of a text is while it is typed, for the canvas, where there is no `<input>`: `{ Text; Caret; Anchor }` and the functions on it. `TextBuf.typed` (a text the platform made, control characters dropped), `TextBuf.create`
(caret at the end) and `selectedAll` (a name just asked for: the first character replaces it); `insert` (replaces the selection, and a pasted text is one line), `delete`
and `move` by `Char`, `Word` or `Line` in a `Way`, `moveTo` (a click or a drag, with `extend`), `selectAll`, `cut`, `selected`; and `key shift name`, which turns the key
names of the toolkit (`"Left"`, `"Home"`, `"Backspace"`, `"Ctrl+Left"`, `"Ctrl+A"`, `"Ctrl+X"`, `"Space"`, a character) into those operations, or says `None` for a key that is the caller's (Enter, Escape,
Tab, the up and down arrows). The clipboard is not here: `cut` and `selected` give the text, `insert` takes what is pasted. A position is a place between UTF-16 units and
never inside a surrogate pair. Tested under .NET and as WasmGC (11 tests, 2000 random keys among them).

## Where the rest lives (no second copy of anything)

| need | where | status |
|---|---|---|
| areas, the drag session (threshold, capture, Escape, auto-scroll), where a pointer is in a list (before, after, inside) | `FSharp.Graphics.Interact` in fsharp-wasm-graphics, depending on `FSharp.Math` only; the scene adapter reads the bounds that `Hit` and `Layout` already compute | planned |
| picking, hover, press capture, bubbling on the canvas | `FSharp.Graphics.Scene` (`Hit.pick`, `Hit.Router`) | exists |
| the caret under a pointer in text | GlyphAura (`TextNode.hitTest`) | exists |
| the keyboard way to drag (Alt+arrows, announced in a live region: WCAG 2.5.7) | `Interact`, on the same operations | planned |
| the operations on the wire: sync, a second window, a collaborator | **Ghost** (GGBP) in fsharp-wasm-backend, carried by fsharp-wasm-edge | below |

## The operations as GGBP patches (Ghost, with Edge)

GGBP is the patch format of the shadow graph (`UpdateLeaf`, `ReplaceBranch`, `ListMutation` with `Insert`/`Remove`/`Update`/`Clear`, `DeleteNode`) that a server
sends to a client; it has no move and no inverse. The mapping, to be built in the backend with the byte-equality test of its other patches:

| `Op` | GGBP |
|---|---|
| `Replace` | `UpdateLeaf` per field that differs (a diff of the two items), `ReplaceBranch` for a changed subtree |
| `Insert`, `Remove` | `ListMutation` `Insert`, `Remove` |
| `Move` | **a new operation** (`MoveNode`), with a version byte: the protocol has none, and a remove plus an insert would lose the identity of the item |
| `Many` | one patch (a transaction) |

The transport (WebSocket, SSE, fetch) and the client's shadow are fsharp-wasm-edge's. A history, undo included, stays on the client; what goes over the wire
is the operation, so that a second client can apply it. Nothing of this is built yet.

## What compiling it found

The library is also a test of the compiler: it is compiled as a referenced project of the test module (the Dogfood suite `core-libs` of fsharp-wasm). Two faults
showed up, and both were fixed in the compiler rather than written around here (fsharp-wasm `docs/STATUS.md`, 2026-11-21): a lambda in an argument whose type
variable only the callee fixes (the `put` steps of `Ops`) was compiled with an `int` for it, and a private `show` of a test file was taken for the generic `show`
of Wasmecto. The code reads the way one writes it, and that gate keeps both from coming back.

### A whole editor without a widget: `Editor` (since 2027-01-01)

`Editor` is a `Buffer` with undo: `Editor.ofText "…" |> Editor.run [ Command.Find("a", false); Command.Type "b" ] |> Editor.text`. No UI is needed, so a script, a test, a server or a
model of language edits with the same rules as a person. A `Command` is data: typing, keys by name, placing and selecting, a `Splice`, find and replace all, moving and doubling lines,
marks around the selection, cut, undo and redo. Typed words and runs of Backspace or Delete are one step each; 500 steps are kept. A view calls `Editor.key rows page shift name`,
where `rows` says how its text is wrapped (`lineRows` without a view); `None` is a key that is the caller's. The clipboard stays with the host (`Editor.selected`, `Editor.cut`).
What changed between two states is `Diff.splices`.
