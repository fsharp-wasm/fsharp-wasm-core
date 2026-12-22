# tools/fw: one set of build scripts for every repository

Every repository of the platform carries the core as the submodule `lib/fsharp-wasm-core`, so the scripts that build and test it live here, once, and a repository's `build/` folder has three
wrappers of a few lines each. Measured 2026-12-22 before this: `build/compile.sh` in 2 variants, `build/env.sh` in 6 and `build/test.sh` in 6 across 9 repositories, written by copying.

| script | what it does | the wrapper in a repository |
|---|---|---|
| `env.sh` | sources: `FSHARP_WASM_CORE_DIR`, `FSHARP_GRAPHICS_DIR`, `FSHARP_RUNTIME_DIR` for the layers the repository carries under `lib/` (a variable that is set stays) | `source "$(dirname "${BASH_SOURCE[0]}")/../lib/fsharp-wasm-core/tools/fw/env.sh"` |
| `compile.sh <project> <out>` | compiles a project to WebAssembly GC with `FSHARP_WASM_BIN` (a release) or `FSHARP_WASM_DIR` (a checkout of the compiler), and validates it with `wasm-tools` | `FW_ROOT=… exec bash …/tools/fw/compile.sh "$@"` |
| `test.sh <tests> <wasm-tests> [both\|dotnet\|wasm]` | the Wasmecto suites under .NET (`dotnet run`), then compiled and run in Node | `FW_ROOT=… exec bash …/tools/fw/test.sh tests/X.Tests tests/X.WasmTests "${1:-both}"` |

A repository pins the version of these scripts with the pin of the core. What a repository does beyond them (its site, its end-to-end tests, its packaging) stays in its own `build/`.
