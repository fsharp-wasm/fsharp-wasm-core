# PDF, DOCX, XLSX, PPTX: where we stand and what to translate

Date: 2026-12-25.  Licences and sizes were read from the registry archives of that day (PyPI, crates.io, npm, NuGet, opam); nothing was built or tried.  Our code stays Apache-2.0, so only MIT, BSD, ISC and
Apache-2.0 sources are translated (`AGENTS.md` of the compiler, section 10), with their notice in `NOTICE`.

## What we have

| format | read | write | where |
|---|---|---|---|
| DOCX | text as Markdown, comments with replies | no | `FSharp.Wasm.Documents` |
| PDF | text, structure from glyph positions, annotations | no | `FSharp.Wasm.Documents` |
| XLSX | no | sheets of typed cells, formulas with their cached value | `FSharp.Wasm.Data/Xlsx.fs` (on `develop`) |
| PPTX | no | no | |

Under them: `Inflate`, `Zip` (reads; writes members uncompressed), `Xml` (reads only).  Next to them: `FSharp.Wasm.Formula`, the grid and the sheets of `FSharp.Gui`, GlyphAura for fonts, the scene graph.

## What "completely" takes

No library gives all of a format.  Two things are meant by it, and they cost very differently:

1. **Nothing is lost.**  Open a file, change what you understand, save: everything else is still there.  This is done by keeping the whole package (every part, every element and attribute) and putting typed
   views on top of it, not by converting into a model of our own.  It needs an XML writer that preserves namespaces and order, and it is the basis of all three office formats.
2. **It looks as in Word, Excel, PowerPoint.**  That is a layout engine per format.  The libraries below do not render at all.  Slides (absolute positions) and sheets (the grid) are within reach on the scene
   graph; Word's page layout and a full PDF renderer are projects of their own.

## Sources to translate

| for | library | language | licence | source lines | why |
|---|---|---|---|---|---|
| DOCX | python-docx | Python | MIT | 16 081 | the API people like: paragraphs, runs, styles, tables |
| XLSX | openpyxl | Python | MIT | 29 237 | reads and writes, styles, defined names, charts |
| PPTX | python-pptx | Python | MIT | 27 830 | slides, layouts, shapes, charts; the same package model as python-docx |
| all office | the schemas as the Open XML SDK uses them | C# | MIT | not measured | element and attribute types can be generated instead of typed by hand |
| PDF read | pdfminer.six | Python | MIT | 21 493 | text and layout; our reader grows towards it |
| PDF read | PdfPig | C# | Apache-2.0 | not measured | the nearest to F#: same types, same BCL, translates almost line by line |
| PDF write | pdf-lib | TypeScript | MIT | 22 740 | create, fill forms, merge, embed fonts; a small and clear API |
| PDF write, edit | pypdf | Python | BSD-3 | 52 944 | incremental update, encryption, forms |
| PDF render | pdf.js | JavaScript | Apache-2.0 | 71 724 (worker) | the reference for what a renderer must handle |
| XLSX read | calamine | Rust | MIT | 25 097 | fast reading, also the old `.xls` and `.ods` |

**Not used**: CamlPDF (the OCaml library) is LGPL-2.1-or-later with a linking exception; a translation is a derived work, which the exception does not cover.  fpdf2 is LGPL.  The nuspec of PDFsharp 6.5.1
names AGPL-3.0.

## Design

```
FSharp.Wasm.Data        Zip (+ deflate), Xml (+ writer)
FSharp.Wasm.Info        the model the typed views read into (information-graph.md)
FSharp.Wasm.Office      the package: parts, relationships, content types; lossless open and save
  .Word  .Sheet  .Slides   typed views and builders over it, one assembly each
FSharp.Wasm.Documents   conversions between those and Markdown (what the plan editor uses)
FSharp.Wasm.Pdf         objects, fonts, read, write (the reader moves here out of Documents)
```

The builders are computation expressions over the same views the readers give, so that what is written can be read back and tested by equality:

```fsharp
deck {
    slide { title "Plan 2027"; bullets [ "compiler"; "editor" ] }
}
```

## Order

1. XML writer, deflate, the lossless package (`Office`): everything else needs it.
2. DOCX round trip: comments and accepted changes go back into the Word file they came from.  This is what the plan editor lacks most.
3. XLSX reading, into the grid and `Formula` (writing exists).
4. PPTX: read and write, then slides on the scene graph.
5. PDF: writing (a plan or a review as PDF) from pdf-lib; then deeper reading; rendering last.

Every step is checked against files of the real programs: a corpus of documents, opened and saved, compared part by part, and opened again in LibreOffice in CI.
