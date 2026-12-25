#!/usr/bin/env bash
# smoke-pack.sh — the packages as a consumer sees them: a new project that restores them from dist/nupkg (and nothing else of this repository) and runs.
#
#   bash build/smoke-pack.sh <version>      # after `bash build/pack.sh <version>`
#
# It checks what a unit test cannot: that the package restores with its dependencies (FSharp.Wasm.Live brings Core, Frame and Graph, FSharp.Wasm.Actors brings Core), that the dll loads, and that
# the sources are in the package where the compiler looks for them (fable/; for the base library also the props file under buildTransitive/).  The packages cache is the temporary folder's own, so a package of the same
# version from an earlier run cannot be what is tested.
set -euo pipefail
ROOT="$(cd "$(dirname "$0")/.." && pwd)"
VERSION="${1:?usage: smoke-pack.sh <version>}"
DIR="$(mktemp -d)"; trap 'rm -rf "$DIR"' EXIT
export NUGET_PACKAGES="$DIR/packages"
cd "$DIR"
cat > nuget.config <<XML
<configuration><packageSources><clear/><add key="local" value="$ROOT/dist/nupkg"/><add key="nuget.org" value="https://api.nuget.org/v3/index.json"/></packageSources></configuration>
XML
cat > Smoke.fsproj <<XML
<Project Sdk="Microsoft.NET.Sdk">
  <PropertyGroup><OutputType>Exe</OutputType><TargetFramework>net10.0</TargetFramework></PropertyGroup>
  <ItemGroup>
    <Compile Include="Program.fs" />
    <PackageReference Include="FSharp.Wasm.Data" Version="$VERSION" />
    <PackageReference Include="FSharp.Wasm.Live" Version="$VERSION" />
    <PackageReference Include="FSharp.Wasm.Interop" Version="$VERSION" />
    <PackageReference Include="FSharp.Wasm.Actors" Version="$VERSION" />
    <PackageReference Include="FSharp.Wasm.Store" Version="$VERSION" />
    <PackageReference Include="FSharp.Wasm.Persist" Version="$VERSION" />
  </ItemGroup>
</Project>
XML
cat > Program.fs <<'FS'
open FSharp.Wasm.Data
match Json.parse "{\"a\":[1,2,3]}" with
| Ok v -> printfn "%s" (Json.stringify v)
| Error e -> eprintfn "%s" e; exit 1
printfn "%s" (System.Reflection.Assembly.Load("FSharp.Wasm.Live").GetName().Version.ToString())
// the packages of the persistence layers restore and load too (they were not in the pack at all until 2026-12-25)
for name in [ "FSharp.Wasm.Store"; "FSharp.Wasm.Persist" ] do System.Reflection.Assembly.Load(name) |> ignore
FS
dotnet run -c Release --nologo -v q
# the base library gives a program its sources by a props file that NuGet imports (buildTransitive/: also for a program that only has it through another package),
# and carries them under fable/ without a project of their own; the others carry a project under fable/ that the front end reads.  FSharp.Wasm.Interop is a dll
# alone: the interop attributes of Fable.Core, for the libraries that declare imports but do not want the whole base library
core="$NUGET_PACKAGES/fsharp.wasm.core/$VERSION"
ls "$core/buildTransitive/FSharp.Wasm.Core.props" "$core/fable/Collections/System.Collections.Generic.fs" > /dev/null || { echo "FSharp.Wasm.Core: no props file under buildTransitive/ or no sources under fable/" >&2; exit 1; }
ls "$NUGET_PACKAGES/fsharp.wasm.interop/$VERSION/lib/net10.0/FSharp.Wasm.Interop.dll" > /dev/null || { echo "FSharp.Wasm.Interop: no dll" >&2; exit 1; }
for id in FSharp.Wasm.Frame FSharp.Wasm.Graph FSharp.Wasm.Live FSharp.Wasm.Actors; do
  lower="$(echo "$id" | tr '[:upper:]' '[:lower:]')"
  ls "$NUGET_PACKAGES/$lower/$VERSION/fable/"*.fsproj > /dev/null || { echo "$id: no sources under fable/" >&2; exit 1; }
done
echo "smoke: the packages restore, load and carry their sources"
