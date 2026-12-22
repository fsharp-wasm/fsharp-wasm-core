# source tools/fw/env.sh — the environment of a build in a repository of the platform: where the layers it stands on are.
#
# A repository carries the layers it builds on as submodules under `lib/` (the core as `lib/fsharp-wasm-core`, the scene graph as `lib/graphics`, the runtime as `lib/runtime`); the core itself is the
# checkout this file is in.  A project finds a layer through the variable of its layer, so that the same sources build in a repository, in a checkout of a layer, and next to a copy of another one:
#
#   FSHARP_WASM_CORE_DIR   the folder that holds FSharp.Wasm.Core/ (the base library every program compiled by fsharp-wasm is built with)
#   FSHARP_GRAPHICS_DIR    the checkout of fsharp-wasm-graphics, so that the layers above it use this one and the assembly names stay unique
#   FSHARP_RUNTIME_DIR     the checkout of fsharp-wasm-runtime
#
# A variable that is set stays as it is.  `FW_ROOT` is the repository (set by the caller, else the folder above the script that sourced this one).  The compiler is not a submodule: build with a
# release binary (FSHARP_WASM_BIN) or a checkout (FSHARP_WASM_DIR), see compile.sh.
FW_ROOT="${FW_ROOT:-$(cd "$(dirname "${BASH_SOURCE[1]:-$0}")/.." && pwd)}"
export FW_ROOT
if [ -d "$FW_ROOT/FSharp.Wasm.Core" ]; then
  export FSHARP_WASM_CORE_DIR="${FSHARP_WASM_CORE_DIR:-$FW_ROOT}"
elif [ -d "$FW_ROOT/lib/fsharp-wasm-core" ]; then
  export FSHARP_WASM_CORE_DIR="${FSHARP_WASM_CORE_DIR:-$FW_ROOT/lib/fsharp-wasm-core}"
fi
[ -d "$FW_ROOT/lib/graphics" ] && export FSHARP_GRAPHICS_DIR="${FSHARP_GRAPHICS_DIR:-$FW_ROOT/lib/graphics}"
[ -d "$FW_ROOT/lib/runtime" ] && export FSHARP_RUNTIME_DIR="${FSHARP_RUNTIME_DIR:-$FW_ROOT/lib/runtime}"
true
