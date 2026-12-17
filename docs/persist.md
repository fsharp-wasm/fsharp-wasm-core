# FSharp.Wasm.Persist

Persistent collections: a write gives a new value and leaves the old one as it was, and the two share what did not change. Dated 2026-12-17; every number below was measured that day, and what was not measured is said.

## `Vec<'T>`

A vector in a trie of 32-way nodes, filled from the left (`Leaf of 'T[] | Branch of Node<'T>[]`, `Shift` = the level of the root). A node is never changed after it was made, so a reader holds a snapshot
without a lock and without a copy, and a writer pays for one path, not for the whole vector.

| | |
| --- | --- |
| `Vec.empty`, `ofArray`, `ofSeq` | `ofArray` builds bottom-up, one pass |
| `Vec.get`, `tryGet` | four steps for a million elements (`Shift` 15) |
| `Vec.set`, `push`, `pop` | path copy: one array of at most 32 per level; `pop` lets the root collapse a level when it has one child |
| `Vec.fold`, `iter`, `toArray`, `toList` | in index order |
| `Vec.changed equal a b` | the indices at which two versions differ; subtrees that are the same object (`obj.ReferenceEquals`) are skipped without a look |
| `Vec.sharedLeaves`, `leafCount` | how much two versions share (the number the tests use) |

`changed` is the reason the structure is here: a state that is a `Vec` can be diffed against the last one it sent, and the work is proportional to what changed, not to what there is. Versions of different
height are compared element by element (rare: a push that adds a level); an index that only one of the two has counts as changed.

### Measured (2026-12-17, .NET, 1 000 000 `int`s, Release)

| | `Vec` | `Array.copy` and write |
| --- | --- | --- |
| one write, allocated | 1 110 bytes | 4 000 024 bytes |
| one write, time | about 1.5 µs | about 2.3 ms |
| which indices differ after one write | about 2.9 µs (`Vec.changed`) | about 3.1 ms (element by element) |

The 1 110 bytes are the path (four arrays of at most 32 references plus the union wrappers); a bare array of 32 `int`s would be less, and the wrappers are the price of one type for leaves and branches.
**Not measured:** the allocation under WebAssembly GC (the suite runs there and passes, 214 of 214, but no byte count was taken), `get` against an array, and a vector of structs.

### Tests

`tests/FSharp.Wasm.Libs.Tests/PersistTests.fs`: the lengths around the powers of 32, `ofArray`, that a `set` leaves the old version alone, `pop` and the shift of the root, a history of 3 000 random
`push`/`pop`/`set` steps in which every version keeps the elements it had, `fold`/`iter`, the sharing of a million elements, that a `push` copies only the right-hand edge, and `changed`. They run under .NET and as WebAssembly GC.

Found on the way and closed in the compiler (see its `docs/STATUS.md`, 2026-12-17): `fold` with a state of type `unit`, which `Vec.iter` is.
