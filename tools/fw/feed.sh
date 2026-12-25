#!/usr/bin/env bash
# feed.sh [version] — one local NuGet feed of the layers you have checked out, for the person who changes a layer and an application in one go.
#
#   bash tools/fw/feed.sh                       # packs the checkouts beside this one into ~/.fsharp-wasm/feed, as 0.0.0-local.<timestamp>
#   dotnet build -p:FwVersion=<what it printed> -p:RestoreAdditionalProjectSources=$HOME/.fsharp-wasm/feed
#
# An application restores the platform's libraries as packages (PackageReference, one version in FwVersion); nobody needs the layers as submodules.  What a contributor to a layer needs
# is the application built against the layer as it is on their disk, and that is a feed: the standard way a .NET library is tried before it is released.  The layers are the checkouts that
# sit beside this one (fsharp-wasm-graphics, fsharp-wasm-gui, fsharp-wasm-runtime, fsharp-wasmecto, fsharp-glyph-aura; the variables FSHARP_GRAPHICS_DIR ... name others); a layer
# that is not there is taken from nuget.org as the application would take it.  The version is new every time, so that NuGet's cache never serves an older pack of the same name.
# FW_FEED names another folder.  Nothing is published.
set -euo pipefail
CORE="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
BESIDE="$(dirname "$CORE")"
VERSION="${1:-0.0.0-local.$(date +%Y%m%d%H%M%S)}"
FEED="${FW_FEED:-$HOME/.fsharp-wasm/feed}"
mkdir -p "$FEED"
find "$FEED" -name '*.0.0.0-local.*.nupkg' -mmin +1440 -delete 2>/dev/null || true   # a day of old packs stays, for an application that still points at one

export FSHARP_WASM_CORE_DIR="$CORE"
export RestoreAdditionalProjectSources="$FEED"   # a layer that sits on others (the GUI on graphics and core) finds what was packed before it
export FSHARP_GRAPHICS_DIR="${FSHARP_GRAPHICS_DIR:-$BESIDE/fsharp-wasm-graphics}"
packed=()
pack() {   # <name> <checkout>: its own pack script, then what it made into the feed
  local name="$1" dir="$2"
  if [[ ! -f "$dir/build/pack.sh" ]]; then echo "  $name: no checkout at $dir (taken from nuget.org)"; return; fi
  echo "  $name: $dir"
  bash "$dir/build/pack.sh" "$VERSION" > /dev/null
  cp "$dir"/dist/nupkg/*.nupkg "$FEED/"
  packed+=("$name")
}
echo "packing at $VERSION into $FEED"
pack core      "$CORE"
pack glyph     "${FSHARP_GLYPHAURA_DIR:-$BESIDE/fsharp-glyph-aura}"
pack graphics  "$FSHARP_GRAPHICS_DIR"
pack gui       "${FSHARP_GUI_DIR:-$BESIDE/fsharp-wasm-gui}"
pack runtime   "${FSHARP_RUNTIME_DIR:-$BESIDE/fsharp-wasm-runtime}"
pack wasmecto  "${FSHARP_WASMECTO_DIR:-$BESIDE/fsharp-wasmecto}"
echo "ok: ${#packed[@]} layers, $(ls "$FEED"/*."$VERSION".nupkg | wc -l) packages"
echo "use it in an application:  dotnet build -p:FwVersion=$VERSION -p:RestoreAdditionalProjectSources=$FEED"
