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

## `IntMap<'T>`

A map from `int` (a node id, a slot) to a value, in a trie that takes five bits of the key at every level from the lowest and keeps only the slots that are used (a bitmap and a packed array: `Leaf`,
`Branch of bitmap * children`). A leaf sits as high as its key is the only one below that prefix. The shape is a function of the keys only, not of the order they were added in, because a branch that is left
with one leaf is that leaf (`remove` tidies); that is what lets `diff` compare two versions node by node.

| | |
| --- | --- |
| `IntMap.empty`, `ofSeq`, `add`, `update`, `remove` | path copy: at most seven small arrays (four for a million dense ids); `remove` and `update` of a key that is not there give the same object |
| `IntMap.tryFind`, `find`, `containsKey`, `count` | a loop over the levels, no allocation |
| `IntMap.fold`, `iter`, `toList` | `fold` and `iter` in the order of the trie; `toList` by key |
| `IntMap.diff equal older newer` | `(key, Added v | Removed v | Changed(before, after))` by key; a subtree both versions share is skipped without a look |
| `IntMap.nodes`, `sharedWith` | how many nodes a map has and how many of them two versions share |

Keys are `int`s on purpose: the state tree and the event tree of an application share one dense id space, so a parallel map keyed by the same ids has the same shape for the same keys and the same cost.
A key of another type is mapped to an id by the program (an interned name, a slot number).

## `StrMap<'T>`

A persistent map from text: an `IntMap` keyed by a hash of the text, each slot holding the keys that share it in ordinal order, so that two maps with the same entries are equal whatever the order of insertion
(fixed 2026-12-26: two keys of one hash stayed in insertion order). `StrMap.diff equal older newer` is `IntMap.diff` by key.

## `JsonTree`

A JSON document that is held and edited, on the structures above: `Obj of StrMap<JsonTree> | Arr of Vec<JsonTree> | …`. Places are JSON Pointers (RFC 6901): `tryFind`, `set` (`-` appends), `remove`; `merge` is a JSON
Merge Patch (RFC 7386); `diff` names the places that differ and skips what two versions share. An object has no member order (`toJson` writes by key; of two equal keys the last wins).

Which of the three is the model: `FSharp.Wasm.Data.Json` is the wire and the parsed text, `JsonTree` is a held value of open shape (a setting, a payload of others, a document whose schema the program does not
know), `Graph.Doc` is the document of an application ([data-layer.md](data-layer.md)). A shape the program does know is a record with a codec ([api.md](api.md)). Not measured: time and memory of `JsonTree`.

`Map` of the base library is a binary search tree without rebalancing (found by reading `Collections/Map.fs`, 2026-12-17; not measured): ascending keys make it a chain, so it is not what a state of this size should be kept in.

### Measured (2026-12-17, .NET, 1 000 000 `int`s, Release)

| | `Vec` | `Array.copy` and write |
| --- | --- | --- |
| one write, allocated | 1 110 bytes | 4 000 024 bytes |
| one write, time | about 1.5 µs | about 2.3 ms |
| which indices differ after one write | about 2.9 µs (`Vec.changed`) | about 3.1 ms (element by element) |

The 1 110 bytes are the path (four arrays of at most 32 references plus the union wrappers); a bare array of 32 `int`s would be less, and the wrappers are the price of one type for leaves and branches.
**Not measured:** the allocation under WebAssembly GC (the suite runs there and passes, 214 of 214, but no byte count was taken), `get` against an array, and a vector of structs.

### Tests

`IntMap` is tested the same way (see below the vector's list): boundary keys (zero, the powers of two, negatives, both ends of `int`), a random history against a `Dictionary` with a snapshot every 200 steps,
that the shape does not depend on the order of insertion or on what was removed on the way, the sharing after one write to 200 000 ids, `diff` against the plain comparison for 30 random pairs, and that `diff` of one
change in 100 000 compares at most three values.

The vector's tests:

`tests/FSharp.Wasm.Libs.Tests/PersistTests.fs`: the lengths around the powers of 32, `ofArray`, that a `set` leaves the old version alone, `pop` and the shift of the root, a history of 3 000 random
`push`/`pop`/`set` steps in which every version keeps the elements it had, `fold`/`iter`, the sharing of a million elements, that a `push` copies only the right-hand edge, and `changed`. They run under .NET and as WebAssembly GC.

Found on the way and closed in the compiler (see its `docs/STATUS.md`, 2026-12-17): `fold` with a state of type `unit`, which `Vec.iter` is.
