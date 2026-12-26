#!/usr/bin/env bash
# latest.sh [env|link] [--export] [--fetch] — build against the LATEST state of the platform, not its released versions.
#
# main and the releases of a repository name what they build with by version (FwVersion, the tool of .config/dotnet-tools.json, @fsharp-wasm/runtime in package.json); a change of a layer
# reaches an application when the application raises that version.  develop is built against the latest instead, on a contributor's disk and in CI alike, so that the same errors show in
# both places the day a layer changes: the layers that are checked out beside this one are packed into a local feed at a version of their own (feed.sh), and the repository restores them
# from there.  The compiler is latest too where a checkout of fsharp-wasm sits beside (FW_WASM, which the build scripts use); in CI it stays the tool of the manifest, a build of the compiler
# being an hour of its own (its CI compiles the sibling programs of their develop).
#
#   eval "$(bash <fsharp-wasm-core>/tools/fw/latest.sh --export)"      # in a shell; then build and test as usual
#   bash <fsharp-wasm-core>/tools/fw/latest.sh --fetch >> "$GITHUB_ENV"  # in a CI job: NAME=value lines for the steps after it, the layers cloned (develop) where they are not beside
#   bash <fsharp-wasm-core>/tools/fw/latest.sh link                    # after `npm install`: the glue of the runtime checkout in place of the npm package
#
# FW_BESIDE names the folder with the checkouts (default: the folder this repository is in); the repository you stand in is not packed.
set -euo pipefail
HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
CORE="$(cd "$HERE/../.." && pwd)"
BESIDE="${FW_BESIDE:-$(dirname "$CORE")}"
RUNTIME="${FSHARP_RUNTIME_DIR:-$BESIDE/fsharp-wasm-runtime}"
COMPILER="${FSHARP_WASM_DIR:-$BESIDE/fsharp-wasm}"
FEED="${FW_FEED:-$HOME/.fsharp-wasm/feed}"
SELF="$(git rev-parse --show-toplevel 2>/dev/null || true)"
export=false; fetch=false; mode=env
for a in "$@"; do case $a in --export) export=true ;; --fetch) fetch=true ;; env|link) mode=$a ;; *) echo "unknown argument: $a" >&2; exit 1 ;; esac; done
emit() { if $export; then printf 'export %s=%q\n' "$1" "$2"; else printf '%s=%s\n' "$1" "$2"; fi; }

case $mode in
  link)
    [[ -d "$RUNTIME/runtime" ]] || { echo "no checkout of fsharp-wasm-runtime at $RUNTIME: the npm package stays" >&2; exit 0; }
    [[ -f package.json ]] || { echo "no package.json here" >&2; exit 0; }
    # the package as the runtime's release assembles it (.github/workflows/release.yml there): the checkout itself has not its exports, and the installed package is a directory that a
    # link would only be put into.  The glue is linked and stays live; the test helper is copied, so that it finds the Playwright of this repository.
    pkg=node_modules/@fsharp-wasm/runtime
    rm -rf "$pkg" && mkdir -p "$pkg/testing"
    cp "$RUNTIME"/tools/npm-package/{package.json,index.js,README.md} "$pkg/"
    cp "$RUNTIME/tests/e2e/lib.mjs" "$pkg/testing/lib.mjs"
    ln -s "$(cd "$RUNTIME" && pwd)/runtime" "$pkg/runtime"
    echo "$pkg: the glue of $RUNTIME" >&2 ;;
  env)
    if $fetch; then   # the layers that are not beside: their develop, shallow (a contributor who cloned one repository, and CI)
      for repo in fsharp-wasm-core fsharp-glyph-aura fsharp-wasm-graphics fsharp-wasm-gui fsharp-wasm-runtime fsharp-wasmecto; do
        [[ -d "$BESIDE/$repo" || "$SELF" -ef "$BESIDE/$repo" || "$(basename "$SELF")" == "$repo" ]] && continue
        git clone -q --depth 1 --branch "${FW_BRANCH:-develop}" "${FW_GIT_BASE:-https://github.com/fsharp-wasm}/$repo" "$BESIDE/$repo" >&2
      done
    fi
    VERSION="0.0.0-local.$(date +%Y%m%d%H%M%S)"
    FW_SELF="$SELF" FW_BESIDE="$BESIDE" FW_FEED="$FEED" bash "$HERE/feed.sh" "$VERSION" >&2
    emit FwVersion "$VERSION"
    emit RestoreAdditionalProjectSources "$FEED"
    emit FW_LATEST 1
    [[ -d "$RUNTIME/runtime" ]] && emit FSHARP_RUNTIME_DIR "$RUNTIME"
    if [[ -d "$COMPILER/tools/FSharp.Wasm.Cli" ]]; then
      emit FSHARP_WASM_DIR "$COMPILER"
      emit FW_WASM "dotnet run -c Release --project $COMPILER/tools/FSharp.Wasm.Cli --"
      fsc="$COMPILER/vendor/fsharp/artifacts/bin/fsc/Release/net10.0/fsc.dll"
      [[ -z "${FSHARP_COMPILER:-}" && -f "$fsc" ]] && emit FSHARP_COMPILER "$fsc"
    fi
    true ;;
esac
