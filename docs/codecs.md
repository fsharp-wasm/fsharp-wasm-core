# Hand-written JSON codecs against `FSharp.Wasm.Api.Codec` (duplicates-2 #3)

Measured 2027-01-02 over the 19 checkouts (`grep` for `JObj`, `Json.stringOr|numberOr|field|listOf|asString`, without tests, `Json.fs`, `JsonTree.fs`
and the Api library itself): **38 files, 593 lines that build or take a JSON value apart by hand**, in files of 5 – 540 lines.
Users of `Api.Codec` today: the Api library itself and Logistics.Api (1 of 38). Nobody else reads or writes a schema.

## What a `Codec<'T>` gives that a hand-written pair does not
One definition is write, read and JSON Schema; the reader returns **every** problem with its JSON Pointer (the hand-written ones stop at the first, or,
with `Json.stringOr "x" ""`, say nothing and fill a default); `withDefault`/`optional` keep the lenient reading of old files; `patch` gives partial updates.

## Three kinds, and what would change
| kind | files (lines touching JSON) | fit | what changes |
|---|---|---|---|
| **Wire types** of a service: `Logistics.Api` (25), `Logistics.Domain/Codec` (24), `Commerce.Domain/Wire` (17), `Accounts/Wire` (17), `Workflow.Server.Host/{Codec 28, Api 11}`, `SmartInvoice/Vsdc` (28), `Teach.Server/Sync` (1) | 8 (151) | **good**: records and unions with fixed names; the schema is what an OpenAPI/tool description needs anyway | each pair of functions becomes one `Codec.record`/`union`; about 1 line per field saved (the `stringOr name ""` reader and the `"name", JStr x` writer are the same line twice); errors gain a pointer; the bytes written stay identical (goldens first) |
| **File formats** with versions and lenient readers: `WidgetEditor/Persist` (47), `Review/Codec` (36), `Newsletter/Codec` (35) + `Projects` + `Profile`, `Workflow/FlowFile`, `Accounting/{PlanLog,Arrangement}`, `Forecast/Keep`, `Saas/Persist` (17), `Store/{Projects,ReplicaWire,ReplicaStore,Envelope}`, `Forecast/ModelJson`, `Design/Export` | 17 (≈300) | **partial**: the fields map 1:1 to `withDefault`; the *version switch* (v1 readable, v2 written) and the migration stay code around the codec | a codec per version, `convert` between; gains the schema of a saved file (no tool reads it today); risk: the old readers accept wrong types silently, a codec would reject them (a change to announce per file) |
| **Trees and dynamic shapes**: `Info/ElementJson` (15), `Forecast/ModelJson`, `Figures/Geo` (24), `Workflow.Connectors/{Connectors 36,Fields 13}`, `Store/Surreal`, `Accounts/{Session,Driver,Ledger}` | 13 (≈140) | **poor today**: `Codec` has no recursion (no `lazy`/`fix`), no "object with open keys plus known ones" | needs one primitive first (`Codec.delay`/`fix`); until then these stay by hand |

## Recommendation
1. Do not convert in bulk. The 17 file-format readers are lenient on purpose and version-switched; their value is the tests that hold old files (goldens), not the schema.
2. Convert the wire types (8 files) **together with the service that owns them**, one at a time, each with a byte-for-byte golden of today's output and a list of what the reader now rejects. Owners: Logistic (Api, Domain, Vsdc), Ecommerce, Accounts (core), Workflow, Teach.
3. Add recursion to `Codec` (a `Codec.fix` over a `Lazy`) before touching the third group; `ElementJson` is the first case that wants it.
4. Measure after each: lines before/after, written bytes equal, rejected inputs listed. Estimated saving for group 1: ≈150 of 151 JSON lines halved → ~70 lines; group 2: ≈30%; neither is the reason to do it — the reason is one error report with places, and a schema for every service.

Not done here: no code changed. Owner decisions needed before step 2 for Logistic (their repository).
