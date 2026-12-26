# tools/fw: one set of build scripts for every repository

The repositories of the platform no longer carry each other as submodules: the layers are packages at one version, the compiler is a .NET tool, the glue is an npm package (AGENTS.md of the compiler repository,
sections 14 and 16). What is shared between repositories is the **build and test scripts** of this folder and the tools that change a repository (`to-packages.mjs`, `with-latest.mjs`), and `latest.sh`, which makes
a build use the latest state of the layers instead of their release: on a disk and in CI by the same script. Measured 2026-12-22 before the scripts were shared: `build/compile.sh` in 2 variants, `build/env.sh` in 6
and `build/test.sh` in 6 across 9 repositories, written by copying.

| script | what it does | the wrapper in a repository |
|---|---|---|
| `env.sh` | sources: `FSHARP_WASM_CORE_DIR`, `FSHARP_GRAPHICS_DIR`, `FSHARP_RUNTIME_DIR` for the layers the repository carries under `lib/` (a variable that is set stays) | `source "$(dirname "${BASH_SOURCE[0]}")/../lib/fsharp-wasm-core/tools/fw/env.sh"` |
| `compile.sh <project> <out>` | compiles a project to WebAssembly GC with `FSHARP_WASM_BIN` (a release) or `FSHARP_WASM_DIR` (a checkout of the compiler), and validates it with `wasm-tools` | `FW_ROOT=… exec bash …/tools/fw/compile.sh "$@"` |
| `test.sh <tests> <wasm-tests> [both\|dotnet\|wasm]` | the Wasmecto suites under .NET (`dotnet run`), then compiled and run in Node | `FW_ROOT=… exec bash …/tools/fw/test.sh tests/X.Tests tests/X.WasmTests "${1:-both}"` |
| `site.mjs <out> <source[=name]>…` | assembles an application's site: the files, a content security policy in the page (everything from its own origin), a service worker so that it opens without a server | called by the app's `build/build.sh` (first: the plan editor, 2026-12-25) |
| `latest.sh [env\|link] [--export] [--fetch]` | **the latest state, locally and in CI**: packs the layers that are checked out beside (or, with `--fetch`, cloned from their develop) into the feed through `feed.sh`, and prints the environment that makes a build use them (`FwVersion`, `RestoreAdditionalProjectSources`, and where a checkout of the compiler or the runtime is beside, `FW_WASM` and `FSHARP_RUNTIME_DIR`); `link` puts the runtime checkout's glue in place of the npm package. See AGENTS.md of the compiler repository, section 16 | an eval in a shell, a line in a CI job |
| `with-latest.mjs <repository> [--apply]` | gives the CI of a repository its second leg: every job is a matrix of `pinned` (main, releases) and `latest` (develop), the latest leg running `latest.sh` after `setup-dotnet` and linking the glue after each `npm install` | run once per repository |
| `feed.sh [version]` | packs the checkouts beside this one (graphics, gui, runtime, wasmecto, glyph-aura) into one local NuGet feed (`~/.fsharp-wasm/feed`), at a version that is new every time: the way to try a change of a layer in an application before it is released, `dotnet build -p:FwVersion=<version> -p:RestoreAdditionalProjectSources=<feed>` | none: run it from the checkout of the core |
| `to-packages.mjs <application> --version X [--apply]` | moves an application from submodules under `lib/` to packages: its `ProjectReference`s into a layer become `PackageReference`s (one version, `FwVersion`, in `Directory.Build.targets`), the page and the end-to-end tests take the glue and the test helper from `@fsharp-wasm/runtime`, the submodules go; it lists what is left for hand work (scripts, workflow, README) | none |

A repository pins the version of these scripts with the pin of the core. What a repository does beyond them (its site, its end-to-end tests, its packaging) stays in its own `build/`.

## doctor.mjs: how the repositories stand against each other

`node tools/fw/doctor.mjs <folder with the checkouts side by side> [--json]` says for every repository how far each pinned layer (core, graphics, gui, runtime, wasmecto) is behind the `develop` of that
layer's own checkout, which compiler its CI builds with and how far that is behind, and whether its three build scripts are wrappers of these or copies. A pin that is far behind is a repository that does not get
what the layer fixed; the output is what the maintainer reads before a release, and what to bump first. First run 2026-12-22: the backend's core pin was 67 commits behind, the widget editor's compiler 28.
