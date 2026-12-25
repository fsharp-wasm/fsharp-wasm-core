#!/usr/bin/env bash
# pack.sh — NuGet packages of the libraries: dist/nupkg/<PackageId>.<version>.nupkg
#
#   bash build/pack.sh [version]        # default: 0.1.0-preview
#
# Nothing is published; a release (.github/workflows/release.yml) uploads what this makes.  A package that depends on another of this repository names it by id and version, so all of them
# carry the same version.
set -euo pipefail
# The libraries ask for the lowest FSharp.Core they work with (10.0.100), not the one of the SDK that packs them: the release of 0.2.0-preview was packed on a runner with SDK 11 and asked its
# consumers for FSharp.Core 11.0.102, which an application on SDK 10 does not have (a FileNotFoundException at run time, found 2026-12-25).  A property given on the command line reaches every
# project of the pack, the layers below included; it is not in Directory.Build.props because a build there would then mix projects of two FSharp.Core versions (the submodules' own).
FSCORE=(-p:FSharpCoreImplicitPackageVersion=10.0.100)
ROOT="$(cd "$(dirname "$0")/.." && pwd)"
source "$ROOT/build/env.sh"
OUT="$ROOT/dist/nupkg"
VERSION="${1:-0.1.0-preview}"
rm -rf "$OUT"; mkdir -p "$OUT"
# Every project that says IsPackable is packed: a list kept by hand here forgot Persist, Store, Store.Files and Sim for a month (found 2026-12-25, when the apps were measured against nuget.org).
for proj in $(grep -l '<IsPackable>true' "$ROOT"/FSharp.Wasm.*/FSharp.Wasm.*.fsproj | sort); do
  dotnet pack "$proj" -c Release -p:Version="$VERSION" "${FSCORE[@]}" -o "$OUT" --nologo -v q
done
ls -1 "$OUT"
