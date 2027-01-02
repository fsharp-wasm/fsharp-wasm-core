# One Elmish loop (characterisation, 2027-01-01)

Issue: fsharp-wasm-core#32 (row 2 of `fsharp-wasm/docs/sdk-reorg.md`).  This is step 1 and 2 of `consolidation.md`: what exists, what each copy can say, who uses it.
Nothing is changed by this page.  Everything below was read from the `develop` checkouts of 2027-01-01.  Answer of the Documents session (2027-01-01): `area` uses `Update`, `Lift`, `Unlift`, `View` and `Focus` (mapped into its id scope) of `FSharp.Gui.Program` and `Ui<'Msg>` as a record, and no `Cmd` for now; so `Program` and `Ui` stay as they are.

## 1. The three loops

| | `FSharp.Graphics.Tea` (graphics, 161 lines) | `Browser.Elmish.Core` (runtime, 56 lines) | `FSharp.Gui.Program` + `Host` (gui, 105 lines) |
|---|---|---|---|
| model | `Init: unit -> Model * Cmd` | `Init: unit -> Model * Cmd` | none: the host is given the first model (`Host(text, program, init, clock)`) |
| update | `Model -> Msg -> Model * Cmd` | `Msg -> Model -> Model * Cmd` (**arguments reversed**) | `Model -> Msg -> Model` (**no Cmd**) |
| view | `Model -> Scene` | `Model -> Dispatch -> Node` | `Ui<'Msg> -> Vec2 -> Model -> Scene`; `Ui` carries theme, text engine, pointer/focus state, time, `Lift`, `Send` |
| `Cmd` | a **union**: `CmdNone`, `Batch`, `Emit msg`, `Timer(ms,msg)`, `LoadImage(url, ImageId->msg)`, `LoadFont(url,px, FontId->msg)`, `Http(url, string->msg)` | a **list of functions** `Dispatch -> unit`; `none`, `ofMsg`, `batch` | none |
| `Sub` | `type Sub = (('Msg->unit)->unit) list`, "for future use"; **no code reads it** | none | none |
| who performs effects | `Runtime.start`/`runHeadless`: **only `Emit`** (the other four cases are dropped, in the headless runtime and nowhere else: there is no browser host for Tea in the checkouts) | `runWith` runs every function after the render | the application's `Env` (functions it is given: storage, clock, network), called from its own `update`; the host does not know of effects |
| what else the host does | headless frames: resolve, diff, encode to a draw list | DOM `render` of the whole tree per message | holds `UiState` (hover, press, focus, finger, reveal) **for everything on the canvas**; `Unlift`/`Lift` route toolkit messages; `Focus before after` moves the focus after a model change; `Fit size` feeds the window size into the model; `Theme size model`; `Reveal` scrolls the focus into view; `Version`, `LastUpdateMs` |
| tests | 6 in `WasmTests.fs` (`teaTests`: init, dispatch, frame non-empty, frame count, determinism, `Cmd.emit` on init) | 5 in `tests/Unit/ElmishTests.fs`: they only build the values (`Cmd.none` is `[]`, a program can be constructed): they never run a loop | `WidgetTests.fs` (`Host<Counter,CounterMsg>`: dispatch, focus, finger, build twice) and `KeyboardTests.fs`; every application tests its own `update` |

## 2. Who uses which

- **`Gui.Program` + `Host`: 7 applications** build their program on it (accounting, saas, workflow editor, storefront, lumen, teach, logistic; grep of `Program<`/`Host(` 2027-01-01; the stack map says 10 reference `FSharp.Gui`); the widget editor (ide) has its own class `Host` that calls its `Model.update`.  This is the loop that runs.
- **`Tea`: 5 projects reference it, and none runs its loop.**  The widget editor (`Model.fs`) and the accounting grid (`Model.fs`) use it for the *type* `Cmd<'Msg>` and the value `Cmd.none`: their `update` returns `Model * Cmd` and the host drops the second half (`let after, _ = Model.update ...`, ide `App.fs:67`).  Saas, workflow and storefront reference the project and use no name of it.  So what Tea *can* say (`Timer`, `Http`, `LoadImage`, `LoadFont`) is **said nowhere and performed nowhere**.
- **`Browser.Elmish`: 0 applications** (**corrected 2027-01-02: one**: the newsletter designer, `NewsletterDesigner.fs`, whose checkout was not beside me on 2027-01-01; its `Studio.update` already returns its effects as a union `Effect`, which is the design of `Cmd`; see fsharp-wasm-ide `docs/editor-base.md`).  Its users are 8 demos of the runtime and its own 5 tests.  (`FSharpWasmRuntime` has 12 applications, but they use `Browser.Dom`/`Html`/`Store`, not the loop.)

What the applications really do about effects: a `Cmd` is never needed because `Env` carries them (the same functions in every test: a pure `update env model msg`).  That is the model that works today and it is the one the merge has to keep: **a command is data that the host performs, and the application's `update` is pure under every host**, as the issue says.

## 3. What each one can say that the others cannot (the union)

From **Tea**: commands as data that a test can read (`Cmd.flatten`, equality on the union), `Emit` (a message now), `Timer`, the asset loads, `Http`.  
From **Browser.Elmish**: an arbitrary effect (`Dispatch -> unit`), which is what a browser API that answers later needs (IndexedDB, worker, pub/sub in the demos); not readable by a test.  
From **Gui**: the host state of the toolkit (`Lift`/`Unlift`), focus follow-up, fit to the window, theme by size and model, and **a pure update without a command** (a `Program` for which nothing happens outside is the common case: all 7 applications).

What none has: subscriptions as data (a timer, a resize, a key, a storage event that lives while the model says so), a `Cmd.map` (the child of an area needs it), a `step` that a test runs without any host.

## 4. Proposal (to be agreed before code)

**Place.** A new small project `FSharp.Wasm.Elmish` in fsharp-wasm-core, no dependency but `FSharp.Wasm.Core` (the lowest layer all three reach; the graphics ids and the DOM `Node` stay above).  `Looked for: elmish program cmd sub -> FSharp.Graphics.Tea, Browser.Elmish.Core, FSharp.Gui.Program (the three of this page); the core has no loop (Actors is a mailbox, Live is rows)`.

```fsharp
type Cmd<'Msg> =
    | None
    | Batch of Cmd<'Msg> list
    | Emit of 'Msg                                   // a message now (Tea)
    | After of ms: int * 'Msg                        // (Tea Timer)
    | Call of service: string * request: string * reply: (string -> 'Msg)   // Http, LoadImage, LoadFont, storage: a named service the host performs; data, so a test reads it
    | Run of (('Msg -> unit) -> unit)                // the escape hatch of Browser.Elmish; the only case a test cannot read

type Sub<'Msg> = Sub of key: string * ...           // Every(ms,msg), On(event, payload->msg): keyed, so that a host diffs two subscription sets

type Program<'Model,'Msg> =
    { Init: unit -> 'Model * Cmd<'Msg>
      Update: 'Model -> 'Msg -> 'Model * Cmd<'Msg>   // the order of Tea and Gui
      Subscribe: 'Model -> Sub<'Msg> list }

module Program = ofUpdate (pure update, no command) | step (model, msgs) -> model, cmds   // the test of an update under no host
module Cmd = none | batch | emit | after | call | map | flatten | ofFunction
```

- **`Cmd.map` and `Sub.map`** exist from day one: the child of an `area` (gui#20) is a `Program` whose messages are lifted, and a command of the child must be lifted with it.
- **`LoadImage`/`LoadFont`** stay as functions of graphics that build `Call("image", url, parse)`; core knows no `ImageId`.
- **Browser.Elmish** gets `Update` in the order of the others (an obsolete forwarding module keeps the old order for a while).

### The constraint: a superset of `FSharp.Gui.Program` (Documents session, gui#20)

`FSharp.Gui.Program` keeps **every field and its type as it is today** (`Update: Model -> Msg -> Model`, `Lift`, `Unlift`, `Focus`, `Theme`, `Fit`, `View: Ui<'Msg> -> Vec2 -> Model -> Scene`), and `Ui<'Msg>` stays a record with `Lift` and `Send`.  The new loop is **added beside** it, not instead:

1. slice 1: the core project, with its tests under .NET and WebAssembly GC; no consumer changes.
2. slice 2: `Host` accepts a core program too: `Host.ofProgram` / a field `Effects: (Cmd<'Msg> -> unit) option` that the host runs after `Update` when the application gives one (a new *optional* field would break record construction in 7 applications, so the proposal is a **second constructor** and a function `Program.withCommands`, not a new field).  A child program of an `area` then is the core `Program` plus a lift, and `Cmd.map` is the seam the issue asked for.
3. slice 3: Tea and Browser.Elmish become forwarding definitions over the core (their tests move with them); the widget editor and accounting drop `open FSharp.Graphics.Tea` for the core `Cmd`.
4. later: a browser interpreter for `Call` and `After` (only then Timer and Http are performed anywhere), written once in the runtime; the headless interpreter (`Emit`, `After` on a fake clock, `Call` answered by a table) in the core for tests.

**Asked of the Documents session before slice 2**: does `area` need more from the child than `Update`, `Lift`, `Unlift`, `View` and `Focus`?  In particular: does the child's `Init` matter (today `Host` takes the model), and does it want `Cmd` at all (the decision in gui#20 is that edits travel out as data, which is a message lifted to the parent, not a command)?

## 5. What is not merged

- The **renderers**: the scene diff/encode of Tea's runtime, the DOM `render`, the canvas `Host` with its pointer and focus state stay where they are; only `Program`, `Cmd`, `Sub` and `step` move down.
- `Ui<'Msg>` and `UiState`: they are the toolkit's, not the loop's.

## 6. Characterisation before merging (step 2)

Tests to write first, running on both sides: (a) the six `teaTests` cases against the core `step`; (b) `Cmd.flatten`/`map` laws (`map id = id`, `flatten (batch [a;b]) = flatten a @ flatten b`); (c) `Emit` chains terminate in order; (d) the same `update` function gives the same model under the headless runner, the Gui `Host` and the DOM loop (the ElmishTests of the runtime never ran a loop: this is the missing test).

## 7. Slice 1 (2027-01-01): the library

`FSharp.Wasm.Elmish` (`Elmish.fs`, 120 lines): `Cmd`, `Sub`, `Program`, `Cmd.map`/`flatten`/`asked`, `Sub.map`/`diff`, `Program.ofUpdate`/`init`/`step`/`stepLimit`.  15 checks (`tests/FSharp.Wasm.Libs.Tests/ElmishTests.fs`, shared by the WasmGC project).
Measured 2027-01-01: the .NET suite of the core, 601 of 601 pass; the 15 checks compiled alone with the released tool `FSharp.Wasm.Cli` 0.2.7-preview and run in Node: 15 of 15 pass.  **Not measured:** the whole WasmGC suite of the core: with the released 0.2.7 the compile of the 172 files did not finish in 36 minutes (one core at 100 %, memory constant), with and without the new project it was not tried; the compiler's own CI is the check.
A finding of the characterisation: a union that holds functions (`Call`, `Run`) has no equality, so "a test reads it" needs a projection: `Cmd.asked` gives `Asked<'Msg>` (service and request, without the reply function), comparable when the message is.  `Tea`'s union had the same property and its tests never compared commands.
The library has no consumer yet: slice 2 (a second `Host` constructor over a core program) and slice 3 (Tea and Browser.Elmish forward here; the widget editor and the accounting grid take `Cmd` from it) are its first ones, per AGENTS.md 14.

## 8. How the three old ones end (2027-01-01, the coordinator's conditions)

The goal is one loop, not a fourth; so each old one has an exit, and none is deleted by a session (deleting a package is the maintainer's go, asked by the coordinator per package when its consumers are gone).

| old | ends like this | step |
|---|---|---|
| `FSharp.Graphics.Tea` | the 5 projects that reference it use it for the type `Cmd` and `Cmd.none` only (widget editor and accounting grid in code; saas, workflow editor and storefront by reference): they move onto `FSharp.Wasm.Elmish`'s `Cmd`/`Cmd.none` (mechanical), Tea's `Runtime` (headless frames) moves to a test helper of graphics that runs a core `Program`; then Tea is a package with no consumer | slice 2 (the move), the deletion asks the maintainer |
| `Browser.Elmish` | its 8 runtime demos and 5 tests move onto the core `Program`; its `Update: Msg -> Model` (reversed) is **not kept**; the DOM `render` stays in the runtime as the renderer of a core program; then the module has no consumer | slice 3 |
| `FSharp.Gui.Program` | keeps **every field** and `Ui<'Msg>` as a record; gains a second `Host` constructor over a core program now; later becomes a thin adapter over the new loop (its `Update` is `Program.ofUpdate`) | slice 2 (constructor), later (adapter) |

**The first consumer of the new project** (AGENTS.md 14): the **widget editor** (`fsharp-wasm-ide`) and the **accounting grid** take `Cmd` from it in slice 2: both already return `Model * Cmd<Msg>` from `update` and drop the `Cmd` in their host (`let after, _ = Model.update ...`), so moving them is a change of an `open` and shows that the type fits; the Gui `Host` constructor is the second.  Chosen because they are the only applications whose own code says `Cmd` today; Lumen and the workflow editor have no `Cmd` to move.  Until a platform release carries the package, the move is built against the latest state (`latest.sh`, AGENTS.md 16) and is a commit of its own in each repository.

## 9. Why commands as data, and what it costs

Today an application gets its effects through `Env`, a record of functions that its pure `update env model msg` calls (storage, clock, network): it is simple and it runs.  What it cannot do: (1) **replay a run**: the messages of a session can be journalled (`Persist.Journal`) and played again, but the effects that `update` *did* are not in the journal, so a replay either does them again or needs a second fake `Env`; a `Cmd` is a value, so a run is `(messages, commands asked)` and both are data; (2) **tests that read what an update asked** (`Cmd.asked`) instead of building a fake `Env` per test; (3) **one host-independent interpreter** for timers and requests instead of every application wiring its own; (4) **child programs** (`area`) lift commands with `Cmd.map`, which a function record cannot do.
The cost of moving an application from `Env` to `Cmd`: its `update` changes from `Model -> Msg -> Model` (effects called inside) to `Model -> Msg -> Model * Cmd<Msg>` (effects returned), and each effect gets a message for its answer (the answer used to be the return value of the call).  For an effect that is a plain read of something that cannot fail (a clock, a measure of text) the `Env` stays: it is not an effect, it is an input.  Only the effects that happen later (a request, a timer, a storage write that can fail) become commands.  None of the 7 applications is asked to move in slice 1 or 2; which one moves first is decided with its owner, measured by how many `Env` functions are such effects.

## 10. Done by 2027-01-02

Slices 1 to 3 as far as they go: `FSharp.Wasm.Elmish` (core 0.2.11), `Host.ofCore` in the GUI, the accounting page on it, the eight demos of the runtime on `Browser.Elmish.Loop` (page tests identical before and after), the four unused `Tea` references dropped or moved.  **Left:** the newsletter designer (the one application of `Browser.Elmish.Core`: its `Effect` union becomes `Cmd`, ide `docs/editor-base.md` step 3), then `Browser.Elmish.Core` has no user and its deletion is the maintainer's go; `Tea` has no user in the checkouts either.
