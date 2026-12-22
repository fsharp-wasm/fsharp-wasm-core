#!/usr/bin/env bash
# test.sh <tests> <wasm-tests|-> [both|dotnet|wasm] — the suites of a repository, twice: under .NET, and compiled to WebAssembly GC and run in Node.
#
#   <tests>        the folder of the Wasmecto suites as a console program (run with `dotnet run`), relative to the repository
#   <wasm-tests>   the folder of the project that registers the same suites for the compiled run, relative to the repository; `-` for a repository whose suites are not compiled (yet): only the .NET run
#   dotnet         only the .NET run;  wasm: only the WasmGC run (needs a compiler, wasm-tools and a checkout of fsharp-wasm for the runner)
# FW_ROOT is the repository (set by the wrapper in its build/ folder; see env.sh); the module is built into dist/tests.
set -euo pipefail
HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
source "$HERE/env.sh"
ROOT="$FW_ROOT"
TESTS="$1"; WASM_TESTS="$2"; MODE="${3:-both}"
[[ $WASM_TESTS == - && $MODE == both ]] && MODE=dotnet
if [[ $WASM_TESTS == - && $MODE == wasm ]]; then echo "this repository has no suites compiled to WebAssembly GC (the second argument is -)" >&2; exit 2; fi
if [[ $MODE == both || $MODE == dotnet ]]; then
  echo "==> .NET"
  dotnet run --project "$ROOT/$TESTS/$(basename "$TESTS").fsproj" -c Release --nologo -v q
fi
if [[ $MODE == both || $MODE == wasm ]]; then
  echo "==> WebAssembly GC"
  bash "$HERE/compile.sh" "$ROOT/$WASM_TESTS" "$ROOT/dist/tests"
  RUNNER="${FSHARP_WASM_DIR:?FSHARP_WASM_DIR (a checkout of fsharp-wasm) provides tests/Wasm/run.mjs}/tests/Wasm/run.mjs"
  node "$RUNNER" "$ROOT/dist/tests/WasmTests.wasm"
fi
