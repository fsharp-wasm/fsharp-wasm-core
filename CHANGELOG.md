# Changelog

All notable changes to this project are documented here.

*The sections per release were cut on 2027-01-01 from one long `[Unreleased]`: an entry stands under the first release whose `CHANGELOG.md` already contained it, so what 0.2.6 carried that was not written down until later is listed under 0.2.7, and everything in 0.2.5 or before is in one section.  From 0.2.8 on the section is cut when the release is made (AGENTS.md of the compiler, 7).*

## [Unreleased]

### Added
- 2027-01-02: **A register field can begin a section of the form** (`Field.Heading`, `Columns.head`); the GUI's `Form` draws the heading.

## [0.2.13-preview] - 2027-01-02

### Added
- 2027-01-02: `Signer` and `Hmac256.signer` (`FSharp.Wasm.Secrets`, #57): HMAC-SHA-256 with a sealed key that the caller never gets; in a module it is `Host.secretSign` and `Host.secretVerify`.
- 2027-01-02: `SecretName.forSending` and `forSigning` (`FSharp.Wasm.Secrets`, #57): the names under which a module host uses a secret without the module seeing it (docs/sealing.md).
- 2027-01-02: **`FSharp.Wasm.Nav`** (#61, docs/navigation.md, slice 1): a place is a path of steps (`Node(doc, id)` or `Range(axis, lo, hi)`), a `Trail` has enter, leave, jump, back, forward (limit 100) and one history entry per zoom gesture, a place is checked against the data (`Place.check`, `say`, `nearest`, `Trail.repair`) and written as a link by names (`Place.link`, `ofLink`). The type is `Nav.Place`, not `Edit.Place` (an insertion point). 13 checks, .NET and WasmGC.

### Changed

- 2027-01-02: **one markup escaper** (duplicates-2 #4): `FSharp.Wasm.Data.Xml.escape` is the one: five entities (`&`, `<`, `>`, `"`, and `'` as `&#39;`) and the control characters that XML forbids are dropped; `Ui.Html.escape` forwards to it, and `FSharp.Wasm.Ui` now references `FSharp.Wasm.Data` (its first dependency).  Behaviour: HTML text loses control characters below U+0020 except tab, newline and carriage return (they were kept; they are not valid in HTML), and text written into an XLSX file gains `&#39;` for a single quote.  No caller emitted a single-quoted attribute, so no injection was possible before; the fault was latent.  Measured by the session that made it, 2027-01-02: core 648 of 648 under .NET and 636 of 636 as WebAssembly GC, three new checks.  The escapers of `FSharp.Graphics.Scene` (Svg) and of the SCADA demo follow with the next release.
- 2027-01-02: `Forecast.Calendar` (`daysIn`, `isLeap`, `monthNames`) is `Data.Dates`: the leap rule is written once (duplicates-2 #6).  No change of results: 648 of 648.

## [0.2.12-preview] - 2027-01-02

### Added
- 2027-01-02: **`FSharp.Wasm.Secrets`** (#57, docs/sealing.md): a secret kept sealed. The port `Cipher`, the sealed text `s1.<key id>.<iv>.<cipher>` (AES-256-GCM, bound to a name), `Secrets.withSecret` and
  `reseal`, and `Aes256` for .NET; a module has its host do it (`Host.seal` of the server layer). No key is ever in a module.
- 2027-01-02: `FSharp.Wasm.Info.ElementJson`: an element as JSON and back (`{ kind, props, kids }`), the text form of the element tree that an editor saves. `FSharp.Wasm.Info` now references `FSharp.Wasm.Data`. Second user of the codec the widget editor wrote for itself (the newsletter's file, ide#14 step 4a).

## [0.2.11-preview] - 2027-01-02

### Added
- 2027-01-02: `FSharp.Wasm.Info.Schema`: what an editor offers for each kind of element, as data (`KindSpec`: fields with label, `Input` = `Line`/`Area`/`Choice`/`Range`/`Flag`, help, defaults), with `fieldsOf`, `blank` and `problem` (a property checked against its field). Step 1 of fsharp-wasm-ide#14 (docs/editor-base.md); first consumer the newsletter designer's inspector.

- 2027-01-01: `Graph.Timeline.TapeLimit`: the tape (every step of a session) forgets its oldest half when it holds twice the limit; default unlimited. The numbers of the entries go on. histories.md sec. 9 and 10; data-layer.md decision 3 says which history is for which model.
- 2027-01-01: **`FSharp.Wasm.Data.Format`**: the one way to write a number (docs/number-format.md, graphics#28): amounts, counts, fixed decimals, percent, abbreviations (`short`, `tick`), with two named styles (`Ledger`: a comma between the thousands; `Chart`: a thin space) and one rule for a value that is not finite (a dash for NaN, `∞` and `-∞` for infinity, nothing in a field; a number too large for its digits is not written as another number). Half is rounded up, a negative that rounds to zero has no minus, and 999 999.5 is `1M`. `Frame.Format` forwards to it, `Forecast.Engine.format` and `Money` use it; what they wrote for infinity (a saturated integer) is now `∞`. Still to move: `Charts.Format`, `Plot.Fmt`, accounting's `Figures.money`, SCADA's `Draw.fmt` (which overflowed above 2 147 483 647 / 10).
- 2027-01-01: `Info.updateIn`: `Info.update` as a function of the step being made, so that a `Graph.Timeline` makes the change a step of its actor's history (`timeline.Do(label, fun tx -> Info.updateIn doc root next tx)`). First consumer: the widget editor's history.
- 2027-01-01: `Graph.Timeline.Limit`: how many steps of an actor can be undone (the oldest are forgotten, the tape keeps all); typing folded by `Extend` under one label is the fold that `Edit.History` does by key (tested). Not set by `Review`, whose undo goes back to the start of the document (its test says so); the first consumer is the widget editor (`History.create 200` today). Step 1 of the merge of the two histories (docs/histories.md).

## [0.2.10-preview] - 2027-01-01

### Changed

### Added
### Fixed

- 2027-01-01: `FSharp.Wasm.Elmish` is **packed from this release** (0.2.9 had it in the tree with `IsPackable=false`, no consumer yet): its first consumer is the accounting page, through `FSharp.Gui.Host.ofCore` (fsharp-wasm-core#32).

- 2027-01-01: `FSharp.Wasm.Edit.Editor`: a multi-line editor without a widget (docs/edit.md): undo and redo, `Command`s as data (keys, find and replace, move and double lines, marks around a selection, cut), Up and Down by the rows a view names.

- 2027-01-01: `EmbedElement.expand`: a reference in what came from another document names that document (`key#name`), so it is not looked up in the one it is shown in; `EmbedElement.split` takes it apart (fsharp-wasm-core#59).

## [0.2.9-preview] - 2027-01-01

### Added
- 2027-01-01: embeds (`Kind.Embed`, `FSharp.Wasm.Info.EmbedElement`): a document holds the name of another, or of a section of one, and `expand` shows it, to an end where they embed each other (fsharp-wasm#83).
- 2027-01-01: `FSharp.Wasm.Elmish`: the one Elmish loop without a view: `Program` (pure `Update`), `Cmd` (`Emit`, `After`, `Call`, `Run`, with `map`, `flatten`, `asked`), keyed `Sub` (`diff`, `map`), `Program.step` under no host (docs/elmish.md). First consumers to follow: `FSharp.Gui.Host`, `FSharp.Graphics.Tea`, `Browser.Elmish`.
- 2027-01-01: `FSharp.Wasm.Formula` text functions `UPPER LOWER TRIM LEN LEFT RIGHT MID SUBSTITUTE FIND CONTAINS TEXTJOIN` (docs/formula.md), as a spreadsheet has them, in the invariant culture; the flows of fsharp-wasm-workflow used them as host functions until now (fsharp-wasm-workflow#13).

- 2026-12-31: `FSharp.Wasm.Documents.HtmlWrite.page`: a document as one web page without script; addresses that run (`javascript:` and the like) are written as text.

## [0.2.8-preview] - 2027-01-01

### Added

- 2027-01-01: **diagrams in documents**: `diagram` and `edge` (`::: diagram` with `a -> b: words` lines), set by `Flow` with the boxes arranged by whoever has a graph layout (`Flow.Host.Arrange`, a new field; `Flow.Box.Arrow`, a new case); `PdfWrite.renderArranged`.
- 2027-01-01: `FSharp.Wasm.Api.Form`: `application/x-www-form-urlencoded` (`encode`, `decode`, `query`), next to `Url`. It was `Form` of `FSharp.Wasm.Auth`.
- 2026-12-31: `FSharp.Wasm.Forecast`: a driver model of a company over time (docs/forecast.md). Rows with names and formulas that read each other by name (`Units * Price`, `Cash[-1]`), months that fold into quarters and years by what a row is (flow, balance, rate, result), scenarios that change drivers, checks (the balance sheet balances), and the templates `Templates.service` and `Templates.products` with the three statements. Under .NET and as WebAssembly GC.
- 2026-12-31: `DocxWrite.revise`: a word put in the place of another is bold, italic, struck or code as the new text says, not as an earlier run was.
- 2026-12-31: element kinds `columns` and `box` (shapes `rect`, `round`, `ellipse`, `diamond`, `none`; `fill`, `stroke`, `line`, `pad`, `height`; boxes within columns within boxes), written in Markdown
  as `::: columns` / `::: box ellipse fill=#eee` … `:::` (`Block.Div`; a matcher over `Block` has one case more). `Flow` sets them for screen and PDF, `DocxWrite.write` makes tables of them. A box is a `Flow.Box.Figure` of a `Flow.Form` (rectangle, ellipse, diamond), so that a scene draws it with its own primitives; `Flow.outline` is its path.

## [0.2.7-preview] - 2026-12-30

### Added

- 2026-12-29: `System.Random` for programs compiled by fsharp-wasm (fsharp-wasm#67): a seed gives .NET's sequence (`Next`, `NextDouble`, `NextSingle`, `NextInt64`, `NextBytes`, `Random.Shared`); an unseeded one takes its seed from the host's
  `Math.random`, which only a module that makes one imports. The class cannot be derived from.
- 2026-12-29: `FSharp.Wasm.Info`: pictures and names (`Kind.Image`, `Names`), templates (`Kind.Field`, `Template.fields` / `fill` / `names` / `unknown`, `Merge`). `PdfTemplate` is now this template set on pages; it renders as before, save that a value with a line end inside a code block of a template is a paragraph for each line.
- 2026-12-29: `FSharp.Wasm.Info.Flow`: one layout for screen and paper. A document is set into runs, fills and objects that know their place in the source, and cut into pages (a heading is not left
  alone at the foot, a table repeats its head, `newPage` starts a sheet), with a head and a foot on each page and their `page` / `pages` fields (`Flow.Setting.numbered`).
- 2026-12-29: element kinds `sheet`, `chart`, `series`, `axis`, `note`, `page`, `frame`. `Names.reference` reads `#name!part`; `broken` also checks the data of a chart's series. `Flow` places a
  `page` on a sheet of its own with its `frame`s where they say, takes a drawing of a chart from its host (`Host.Draw`, `Box.Shape`, `Ink.Rgb`), and `PdfWrite.renderDrawn` puts it on paper. `Flow.hit` and `Flow.caret` map a point of a
  page to the source and back, for editing a template on the page it prints as.
- 2026-12-29: `DocxWrite.revise`: new text keeps bold, italic, strike, code and links, and a paragraph added or removed before a table or at the end leaves no empty one behind. Found by the new gate
  `build/office.sh`, in which LibreOffice accepts and rejects every change.
- 2026-12-29: for a drawing: `PdfWrite.advances` is public, `Flow.Run` has an `Angle` (a turned title), a series refers by `totals` (not `labels`, a flag), and what a drawing puts above the first
  block of a page is no longer dropped.
- 2026-12-29: `FSharp.Wasm.Documents.DocxWrite`: Word files. `write` makes one from any element tree (headings, lists, tables, links, pictures); `revise` brings the text of an existing file to a
  revised document as tracked changes, word by word, and leaves every other part of the file as it was. A row added to a table arrives as paragraphs after it. `FSharp.Wasm.Data.Xml.write`.
- 2026-12-29: `FSharp.Wasm.Documents.PdfWrite.render`: any element tree as a PDF, set by `Flow`: JPEG and PNG pictures (with transparency), bookmarks from the headings, live links, aligned and
  proportioned table columns, `set="fields"` lists as two columns, `set="sign"` and `set="space"` rules.  `PdfWrite.write` is unchanged.

## [0.2.5-preview] - 2026-12-28 (and every entry before it)

### Fixed

- 2026-12-26: `FSharp.Wasm.Persist.StrMap`: two keys of one hash stayed in the order they were added, so two maps with the same entries could be unequal.
- 2026-12-26: `FSharp.Wasm.Store.Files.Http` sent every body as `text/plain`, whatever `Content-Type` the request named, and gave a request without a body an empty content. An API that reads JSON refused it (found building fsharp-wasm-finance-connectors).
- 2026-12-25: `ParseHelpers` come with every selection of groups (`FSharpWasmCoreOnly`): `int "42"` is F#, not a part of the library a program opts into.
- 2026-12-25: under .NET the library no longer builds its own exception classes: they hid the runtime's in every project that referenced it, so `with :? System.FormatException` caught nothing .NET threw.
- 2026-12-25: `Parse` of the numbers and `int s`, `int64 s`, `float s` compiled for WebAssembly GC answered wrongly and silently (`int64 "1798756200000"` was cut to 32 bits, `int "x"` was 0). `ParseHelpers` has `parseWhole` and `parseNumber`, which give the value `TryParse` gives or raise what .NET raises; needs a compiler of 2026-12-25 or later.
- 2026-12-25: `System.Math.Round` of the base library has the two overloads with a `MidpointRounding` mode (they did not compile for WebAssembly GC; needs a compiler of 2026-12-25 or later, which honours the mode)
- 2026-12-25: `Money.scale` with `Rounding.HalfEven` took the even neighbour of the remainder's share and not of the result: 15/30 of 100001 was 50001, it is 50000.

### Changed

- 2026-12-27: `tools/fw`: `smoke-pack.sh` (the packages of a repository as an application takes them, compiled to WebAssembly GC) and the finance connectors as a layer of `feed.sh`.
- 2026-12-26: `tools/fw`: `feed.sh` and `latest.sh` pack the backend too (its portable server libraries are packable; `to-packages.mjs` leaves the submodule until they are released); `site.mjs` moved
  to fsharp-wasm-runtime (`tools/site.mjs`, in the npm package).
- The exception classes (`Exception.fs`) come with the group `Collections`, the default, and not only with `Bcl`; `KeyNotFoundException` is in `System.Collections.Generic`, where .NET has it (was `System`). `Stack` and `Queue` raise `InvalidOperationException` when empty, `Dictionary.Add` of a key that is there `ArgumentException`, `Option.get None` `ArgumentException`, `Math.Clamp` with `min > max` `ArgumentException`, `Math.Sign` of NaN an exception (was 0). Needs fsharp-wasm with the same change. 2026-12-24.
- `Map` and `Set` raise what .NET raises: `KeyNotFoundException` for a key that is not there (`find`, `pick`, `findKey`), `ArgumentException` for `minElement` and `maxElement` of an empty set (were `failwith`). With `FSZ` defined (fsharp-zero compiles the two files) their modules sit in `FSharp.Wasm.Core`.
- `Map` and `Set` (`Collections/Map.fs`, `Set.fs`) are weight-balanced trees (were unbalanced: 20 000 ascending keys overflowed the stack of the host), `count` is O(1), with the members of the .NET types (`FSharpMap__get_Count`, `__get_Item`, `__ContainsKey`, …; `FSharpSet__Contains`, …) and more of the F# surface (`Map.change`, `foldBack`, `partition`, `tryFindKey`, `findKey`, `pick`, `tryPick`, `minKeyValue`, `maxKeyValue`, `toSeq`, `toArray`, `ofSeq`, `ofArray`; `Set.foldBack`, `partition`, `isSuperset`, `isProperSubset`, `toSeq`, `toArray`, `ofSeq`; `Set.map` takes the comparison of its result). 2026-12-22.
- `FSharp.Wasm.Actors`: the results of a pool are a `Map<int,'Result>` again (were a list of pairs): the compiler compiles a Map as a record field now. `Pool.Results` changes its type.
- The props file of the `FSharp.Wasm.Core` package moved from `build/` to `buildTransitive/`: NuGet imports it into the projects that reference the package and into those that reference a package that depends on it. A library can now name the base library as its dependency (`PrivateAssets="none"`, `ExcludeAssets="compile;runtime"`: the sources, and not a second `Dictionary` under .NET), and a program that references only that library still gets the sources.
- Merged with `develop`, which already carried a library of the same purpose: the System.* surface in F# (`Interfaces`, `Exception`,
  `Math`, `Task`, `RuntimeHelper`) and its Expecto tests are part of `FSharp.Wasm.Core` now, as the group `Bcl`. Where both
  libraries defined the same types (`Dictionary`, `Stack`, `StringBuilder`, a placeholder `ResizeArray`) the one the compiler builds
  and tests is kept — `Collections/System.Collections.Generic.fs` — and `StringBuilder` is the compiler's own (`src/Bcl` of
  fsharp-wasm). `Stack` gained `TryPop`, `TryPeek` and a constructor from a sequence, which the old tests asked for.
- The project is `FSharp.Wasm.Core.fsproj` (it was `FSharp.WasmCore.fsproj` with the assembly name `FSharp.Wasm.Core`).
- The nested submodules `vendor/fsharp` and `vendor/fsharp-wasm` are gone: nothing here used them, and `vendor/fsharp` pinned a commit that
  does not exist in the organization, so a recursive checkout of any repository that contains this one failed.

### Added

- **`PdfTemplate` in `FSharp.Wasm.Documents`** (2026-12-28): a paper from a text a person can edit: Markdown with `{{field}}` and a paragraph `{{table:name}}`; lines stay lines, a list of `Label: value` items is set as fields,
  and a block whose fields are all empty is left out. First user: the print templates of fsharp-wasm-teach.
- **Files in `FSharp.Wasm.Accounts`** (2026-12-28): `Driver.Files` keeps a file sealed on the device (`FileEffect.Keep`), hands it to the server (`Send`) and opens it (`Fetch`), beside the records and not in them;
  `Ledger.file` holds a request to the role and answers where the host is to keep it (`Wire.FileHeader`, at most `Wire.LargestFile` bytes). First user: the documents of fsharp-wasm-teach.
- 2026-12-27: `Base64.decode`, `encodeUrl` and `decodeUrl`, and `Sha256.hmac`, `equal` and `toHex` (`FSharp.Wasm.Data`). First user: fsharp-wasm-auth.
- 2026-12-26: **`FSharp.Wasm.Api`**: a JSON API as one contract (codecs with JSON Schema, typed routes, dispatcher, client, OpenAPI 3.1, MCP tools), [docs/api.md](docs/api.md). Needs a compiler of 2026-12-26 or later for WebAssembly GC.
- 2026-12-26: `FSharp.Wasm.Persist.JsonTree` (a persistent JSON document: pointers, merge patch, diff) and `StrMap.diff`. For WebAssembly GC, `JsonTree` needs a compiler of 2026-12-26 or later: with 0.2.3-preview the module of a program that calls `tryFind` does not validate (measured); `Vec`, `IntMap` and `StrMap` are unaffected.
- 2026-12-26: `FSharp.Wasm.Accounts`: guessing a password is slowed (ten different wrong ones shut the account for 15 minutes, answered 429).  Breaking: `Ledger.Table` has a clock, `Now`.
- 2026-12-25: `Format.editable` of `FSharp.Wasm.Frame`: an amount as it is typed or copied, in whole cents and without separators.  First user: the accounting grid, whose plan cells opened with the float of a sum (`784049.3600000002`).
- 2026-12-25: the functions of `List`, `Array` and `Seq` that no program could call: by index (`insertAt`, `removeAt`, `updateAt`, `insertManyAt`, `removeManyAt`), from the back, `scan`, `map3`, `permute`, `transpose`, `mapFoldBack` and the rest (`Collections/Seq.fs` is new; they need the compiler of the same date).
- 2026-12-25: `FSharp.Wasm.Registers`: registers as data (columns, links, codes, typed values, derived columns, pivots), from the school application, generic over its union of registers and its compartments.
- 2026-12-25: **`FSharp.Wasm.Qr`**: QR codes (byte mode, all versions and levels), under .NET and as WebAssembly GC.
- 2026-12-25: **documents and their review**: `FSharp.Wasm.Markdown` (parser with source positions), `FSharp.Wasm.Review` (comments anchored to lines of a `Graph` document, export for a model of language
  and the check of its answer), `FSharp.Wasm.Documents` (Word and PDF read with their comments), `Store.Projects`, and `FSharp.Wasm.Info` with `Info.Markdown` (documents as one kind of graph,
  [docs/information-graph.md](docs/information-graph.md)). A comment whose passage is cut and pasted elsewhere stays on it.
- 2026-12-25: `FSharp.Wasm.Accounts`: accounts, roles and end-to-end sealed offline sync, lifted out of `fsharp-wasm-teach`. An application brings a `Policy`; `Session` is the client as a state with an outbox, `Driver` carries out its effects over ports, `Ledger` is the server over a get and a put. 439 tests pass as WebAssembly GC, 444 under .NET.
- 2026-12-25: `FSharp.Wasm.Payroll`: the pay of a month from dated rules that are data (shares with a ceiling, progressive bands, employee and employer parts, proration, remittances) and the rules of Zambia with their sources. First user: fsharp-wasm-teach.
- `FSharp.Wasm.Documents`: `Docx.read` and `Pdf.read : byte[] -> Result<Document,string>`; a remark says what it asks for (`Wish`). In `FSharp.Wasm.Data`: `Inflate`, `Zip`, `Xml`, `Dates.days` and `Dates.parse` (2026-12-24).
- `FSharp.Wasm.Data.Csv` (`Csv.fs`): CSV as RFC 4180 writes it: `parse`, `parseWith` (a semicolon, a tab for TSV), `write`, `writeWith`; fields in quotes with doubled quotes and line breaks inside, any of CRLF, LF and CR, a byte order mark ignored, and an `Error` that names line and column for what is not CSV.
- `FSharp.Wasm.Frame.Table` (`Table.fs`): a table of typed columns (`Ints`, `Floats`, `Texts`, `Bools`): `make`, `filter`, `take`, `slice`, `select`, `add`, a stable multi-key `sortBy`, `groupBy` with `Reduce.Count`, `Sum`, `Mean`, `Min` and `Max`, `join` (`Inner`, `Left`), `toCsv` and `ofCsv` (the column types are read from the text). `Frame` references `Data` now. 9 tests of the table and 7 of the CSV, under .NET and as WebAssembly GC.
- `FSharp.Wasm.Edit.TextBuf` (`Text.fs`): a line of text being edited, with a caret and a selection: motion by character, word and line, Shift to extend, deletion by character and word, cut, a pasted text as one line, surrogate pairs whole (docs/edit.md). Accounting, the widget editor, the newsletter and SCADA each had, or were going to write, a text that grows at its end.
- `Collections/List.fs`, `Array.fs` and `Seq2.fs`: `List.mapi2`, `zip3`, `foldBack2`, `transpose`, `allPairs`, `except`, `mapFold`, `scanBack`, `compareWith` and `Array.allPairs`, `compareWith`, `foldBack2`, `mapFold`, `mapFoldBack`, `scanBack`, which the compiler had no form of. 2026-12-22.
- `FSharp.Wasm.Persist.StrMap<'T>`: a persistent map from text (an `IntMap` of the hash of the text), the same under .NET and as WebAssembly GC. `FSharp.Wasm.Graph`: `Doc.Snapshot`, the whole graph as one value (`World`), made lazily from what the edits touched (`Doc.TrackWorld` builds the first one early or forgets it). `Interop.JsObj`: a value of the host held as it is. 2026-12-22.
- `ParseHelpers` (`Math/ParseHelpers.fs`): what `Int32.TryParse`, `Int64.TryParse`, `UInt64.TryParse` and `Double.TryParse` are compiled to by fsharp-wasm (`isWhole`, `wholeValue`, `isNumber`, `numberValue`). What .NET accepts for the plain overloads (white space around, one sign, ASCII digits; for a double also a point, an exponent, NaN, Infinity and the group separator: `Double.TryParse "1,5"` is 15 in the invariant culture) and the nearest double, ties to even, for every text: one exact multiplication or division when the mantissa is under 2^53 and the power of ten is within 22, exact integer arithmetic on up to 768 digits for the rest. Measured 2026-12-19 against `Int32`, `Int64`, `UInt64`, `UInt32`, `Int16`, `SByte` and `Byte` `TryParse` and `Double.TryParse` of .NET 10: 3 579 473 texts (every double of 400 000 random bit patterns as R, E16 and G17, short numbers, random decimals of up to 30 digits with a point and an exponent, 20 000 midpoints between neighbouring doubles with a hair either side, 400 000 random whole numbers and 300 000 junk strings) with 0 differences. Suite 277 of 277 under .NET and as WebAssembly GC.
- `FSharp.Wasm.Sim`: `Rng` (the seeded generator that Accounting, SaaS and the backend tests each had a copy of, as a value: `create`, `next`, `value`, `below`, `unit`, `range`, `draw`), `Clock` (a fixed step with a capped backlog), `Replay` (the inputs of a run on the `Persist` journal: `record`, `at`, `run`, `states`) and `Particles`; 18 checks, the same under .NET and as WebAssembly GC.
- `FSharp.Wasm.Persist`: `Vec<'T>`, a persistent vector in a trie of 32-way nodes (`get`, `set`, `push`, `pop`, `ofArray`, `fold`, `iter`, and `changed`, which finds what differs between two versions by skipping the subtrees they share). One write on a million elements allocates 1 110 bytes (an array copy: 4 MB). Eleven checks, under .NET and as WebAssembly GC. See [docs/persist.md](docs/persist.md).
- `FSharp.Wasm.Persist.IntMap<'T>`: a persistent map from `int` to a value in a bitmap trie (`add`, `update`, `remove`, `tryFind`, `fold`, `toList`, and `diff`, which names what was added, removed or changed between two versions by skipping the subtrees they share). The shape depends on the keys only. Twelve checks, under .NET and as WebAssembly GC. See [docs/persist.md](docs/persist.md).
- 42 more Lucide icons (`FSharp.Wasm.Icons.Lucide`, 93 in all, from lucide-static 1.77.0): align and distribute, zoom, ruler, clipboard, files and the elements of a palette, for the widget editor and the editors after it. Core suite 203 of 203 under .NET (2026-12-07).
- 8 more Lucide icons (`FSharp.Wasm.Icons.Lucide`, 107 in all, from lucide-static 1.77.0): layout-dashboard, users, user, credit-card, log-out, cloud, chart-line and bell, for the shell of a SaaS application (fsharp-wasm-saas). Icons suite under .NET (2026-12-18).
- `FSharp.Wasm.Interop`: the host-interop attributes (`[<Import>]`, `[<Export>]`, `nativeOnly`, module `Fable.Core`) as a package of their own, a compiled library and nothing else. A library that declares host imports takes a `PackageReference` to it, as it would to any package, instead of compiling `FSharp.Wasm.Core/Interop.fs` of another repository into itself by a path (a path that exists in a checkout and not in a package: `FSharp.Graphics.Canvas` could not be restored from its package because of it). The front end identifies the attributes by their qualified names, so a reference is enough: a program compiled with the package and with the source is the same module, byte for byte (measured 2026-11-29).
- `Dictionary` and `HashSet` take an `IEqualityComparer` (`Dictionary(comparer)`, `Dictionary(capacity, comparer)`, `Dictionary(items, comparer)`, the same for `HashSet`): the comparer decides what the same key is and what its hash is. The interfaces `IEqualityComparer<'T>` and `IComparer<'T>`, and `StringComparer` (`Ordinal`, `OrdinalIgnoreCase`, in its own file `Collections/System.StringComparer.fs`; ignoring case folds the ASCII letters only, like `Char.ToUpper` of the compiler). Needs a compiler with a vtable per instantiation of a generic interface.
- `Doc.Nodes` and `Doc.Links` in `FSharp.Wasm.Graph`: the nodes that exist and the `Ref`s of their fields (a register, an entry of a map, an item of a list) as `(from, to)` pairs, read inside a calc. A calc over them depends on which nodes there are and which links, and an edit of a number, a text or a column does not reach it: what a diagram of the data graph is made of. Tests in `GraphTests.fs`, under .NET and as WebAssembly GC (176 tests, 2026-11-27).
- Packages: `Directory.Build.props` holds the metadata every library repeated, each library has a description and tags, and a package carries its sources (`fable/`), the README, LICENSE, NOTICE and the XML documentation. `build/pack.sh`, `build/smoke-pack.sh` (the packages restored by a new project) and `.github/workflows/release.yml` (a tag on `main` releases; run by hand it is a dry run that publishes nothing).
- `Cubes.pivotOver` in `FSharp.Wasm.Live`: the pivot of facts that are written into in place (a line of the ledger is corrected). The owner of the facts writes the number into the array and a `revision` (a function that reads a `Source<int>`, or a calc of the graph that applies the correction) says so by another number; the cube is then built again from the facts (one pass), and not before. `Cubes.pivot` is `pivotOver` with a revision that nobody raises. A test under .NET and as WebAssembly GC (174).
- `FSharp.Wasm.Live`: filter, group by (count, sum, min, max, mean), the pivot of facts, a plan written over a measure of a cube, and the visible lines of a hierarchy, as calcs of the graph engine; a table that only grew costs its new rows. `Source.Version` in `FSharp.Wasm.Graph`. 8 tests under .NET and as WasmGC.
- `FSharp.Wasm.Formula`: the cells are calcs of the graph engine (`Sheet`, over text that can live in a `Doc`); `Book` keeps its API. A formula depends on what it read, so the branch `IF` does not take is no dependency.
- `FSharp.Wasm.Graph`: an incremental data graph. `Engine` with `Source<'a>` and `Calc<'a>` (a calc reads what it needs and is run again, once each and after the cells it reads, only when something it read came out different; reads may differ from run to run; cells that read each other have the value of a cycle; a chain a hundred thousand long is a walk, not a call stack; `Flushed` says how many were reached, ran and changed). `Doc`: nodes with registers, maps, lists (a sequence CRDT) and columns, changed by `Patch`es of `Op`s that are data (stamped, last writer wins, the same graph in any order) whose inverse is made when they are applied; `Timeline` keeps the tape, undo and redo. Runs under .NET and as WasmGC (151 tests each).
- `Cube.leaf` and `Cube.withLeaves` in `FSharp.Wasm.Frame`: one leaf cell of a measure read back from the prefix sums, and a cube whose leaf cells are replaced by values of their own (a plan that overrides a budget): the difference of a leaf is added to the prefix sums below and to the right of it, so the totals of every group that holds it move by exactly that and no others do; the measure's sums are copied, the other measures' shared. 2 tests (130 in all).
- `FSharp.Wasm.Formula`: the formulas of a spreadsheet. `Parser.parse` (references `A1` and `$A$1`, ranges, names, numbers with exponents and percent, text with doubled quotes, calls, the operators with their precedence, errors with the position of the first problem), `Parser.print`, `Parser.shift` (a copied formula), `Eval.eval` over an `Env` (cells, names and functions of the host) with the spreadsheet's errors as values, 18 functions (SUM, AVERAGE, MIN, MAX, COUNT, PRODUCT, ABS, INT, SQRT, ROUND, MOD, POWER, IF, IFERROR, AND, OR, NOT, CONCAT), and `Book`: cells that hold a number, text or a formula; `Set` recalculates the cell and what reads it, once each and after the cells it reads, and returns the cells whose value changed with what they were (the patch of the edit); cycles are `#CYCLE!` for every cell of the cycle; a chain as long as the sheet (16 384 rows) needs no deep stack. 39 tests under .NET and as WasmGC (docs/formula.md).
- `FSharp.Wasm.Actors`: a supervisor (`OneForOne`, `OneForAll`, restart intensity, give up) and a pool of workers (a mailbox per worker, at-least-once delivery with an idempotent end, the jobs of a dead worker back to the queue) as pure state machines: an event and a state give a new state and commands. 13 tests under .NET and as WasmGC, among them 120 seeded runs each with workers that crash at random and answers that arrive late and out of order; docs/actors.md. Uses lists where `Map` belongs, until fsharp-wasm#33 (Map as a record field) is fixed.
- `FSharp.Wasm.Design`: the look of the platform as data. Seven OKLCH colour ramps, the roles (`Tokens`: page, surface, raised, line, control, text, heading, muted, primary and its states, link, accent, secondary, signal, focus, success, warning, danger) for a light and a dark theme, the scales (`Scale`), the contrast every pair of roles has to keep (`Tokens.checks`, 29 pairs in each theme, all above their minimum on 2026-11-24), and `Export.css` / `Export.json`; `tools/design` writes `design/tokens.css` and `design/tokens.json` (`--check` fails when they are stale, as in CI); 14 tests under .NET and as WasmGC; docs/design.md.
- `Color.oklchInGamut` and `Color.fitOklch` in `FSharp.Wasm.Ui`: a colour sRGB cannot show gives up chroma, and keeps lightness and hue, instead of having a channel clipped (which turns the hue); 1 test.
- `FSharp.Wasm.Frame`: hierarchies of ordered leaves, a cube of prefix sums over two of them (`Cube.value`: the total of a row group over a column group, by sum, average, first or last), `Facts.pivot` and `Facts.entries` (drill-down), formulas over measures (`Expr`; a division by zero is `nan`), and `Format.amount`; 8 tests under .NET and as WasmGC, among them every pair of nodes against a plain sum of the leaves.
- `FSharp.Wasm.Icons`: icons as typed shapes (path, circle, ellipse, rect, line, polyline, polygon) on a 24 x 24 grid, `Icons.svg` and `Icons.element` (the tag and attributes of a shape, for a DOM view or a canvas), and 51 icons of Lucide 1.77.0 (ISC; those it took from Feather are MIT) generated by `tools/icons/generate.mjs`; licence text in `LICENSES/ISC-MIT-lucide.txt`; 4 tests under .NET and as WasmGC; docs/icons.md.
- `FSharp.Wasm.Edit`: the edits of a document as data (operations with inverses, `Ops.drop`, `Ops.insertAt` for a new item put at a place, `History`, `Inline`), 16 tests under .NET and as WasmGC; docs/edit.md.
- docs/consolidation.md: how a copy is merged without breaking anyone and without losing anything.
- The F# base library of fsharp-wasm as its own repository, moved from `fable-library-wasmgc/` of the compiler repository:
  `FSharp.Wasm.Core` (Interop, Option, Result, Map, Set, System.Collections.Generic, ListHelpers, MathHelpers) with one compile
  list (`FSharp.Wasm.Core.props`) that replaces the two the compiler repository kept (`Fable.LibraryWasmGc.fsproj`,
  `Collections.props`).
- Apache License 2.0.

### Moved

- `FSharp.Wasm.Plc` (IEC 61131-3 Structured Text) and `FSharp.Wasm.Telemetry` (tags, ISA-18.2 alarms, historian) with their suites to [fsharp-wasm-scada](https://github.com/fsharp-wasm/fsharp-wasm-scada), 2026-12-04: SCADA and programmable control are one subject and have a repository of their own. Their history up to the move is here (the PLC: 6eb5406). The base library, the supervisor of `FSharp.Wasm.Actors` and the numbers of `FSharp.Wasm.Data` that they build on stay.

### Removed

- Duplicates and leftovers of the old directory: a second `Interop.fs` (the `Core/` one is the superset), an int-only `Map.fs`
  next to the generic `Collections/Map.fs`, an unused `Seq.fs` (the backend handles `Seq` itself), the empty `WasmGcModule.fs`
  and a shell script that had been committed as `current_interop_location.txt`.
- 2026-12-23: `Chord` and `TextBuf.chord` in `FSharp.Wasm.Edit`: what a chord of the host asks for (a copy and a cut for the clipboard, a paste, or a key of `TextBuf.key`); it was written in accounting and is the same for every application with a text field. 321 of 321 under .NET and as WebAssembly GC.
- 2026-12-23: `TextBuf.keyWith copy paste`: `key` with the clipboard of the host (Ctrl+C gives the selection to `copy`, Ctrl+X gives it and takes it away, Ctrl+V asks the host to `paste`); the SaaS fields and the storefront's code field are this. 322 of 322 under .NET and as WebAssembly GC.
- 2026-12-23: `Table.view keep sort ties`: the places of the rows a data view shows, in the order of a sort and its tie-breakers (all turned round when the sort goes down); customers and orders were each a copy of it. 323 of 323 under .NET and as WebAssembly GC.
- 2026-12-24: **`FSharp.Wasm.Store`**, where documents are kept: `Store` (text under a key, every answer by a callback; memory, prefixed, unavailable), `Autosaver` (a debounced save with a longest wait), `Envelope` (a saved document says its kind and version) and `Surreal` (a SurrealDB store over any HTTP call: `UPSERT`, `SELECT`, `DELETE` of SurrealQL 2 and 3 through `/sql`). **`FSharp.Wasm.Store.Files`** (.NET only): a directory of files with atomic writes and an `HttpClient` for the SurrealDB store. `tools/surreal` runs the statements in a real SurrealDB engine (the embedded engine of the Node package): 12 texts (300 000 characters, control characters, emoji, an injection attempt) and 9 keys round-trip. 344 of 344 under .NET.
- 2026-12-24: **`Document`** in `FSharp.Wasm.Store`: one document from the load to the last write (nothing is saved before the load has answered, a load that fails blocks the document, a text that cannot be opened is kept as `<key>.refused`, what goes wrong is told once). **SurrealDB**: every request defines the table first (`DEFINE TABLE IF NOT EXISTS`), because SurrealDB 3 errors on a `SELECT` from a table that was never written to; `tools/surreal` checks a bearer token, the separation of databases and the preflight of a browser too (31 checks). 350 of 350 under .NET.
