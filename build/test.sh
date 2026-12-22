#!/usr/bin/env bash
# test.sh — the suites of the libraries of the core (Data, Ui, Edit, Icons, Frame, Formula, Graph, Live, Design, Actors, Persist, Sim, the number parser), twice: under .NET, and compiled to
# WebAssembly GC and run in Node: the shared one, tools/fw/test.sh.
#
#   bash build/test.sh            both
#   bash build/test.sh dotnet     only the .NET run
#   bash build/test.sh wasm       only the WasmGC run  (needs a compiler, wasm-tools and a checkout of fsharp-wasm for the runner)
HERE="$(cd "$(dirname "$0")" && pwd)"
FW_ROOT="$(cd "$HERE/.." && pwd)" exec bash "$HERE/../tools/fw/test.sh" tests/FSharp.Wasm.Libs.Tests tests/FSharp.Wasm.Libs.WasmTests "${1:-both}"
