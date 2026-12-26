#!/usr/bin/env node
// to-packages.mjs <application folder> [--version X] [--apply] — an application that carries the platform's layers as submodules under lib/, moved to packages.
//
//   node lib/fsharp-wasm-core/tools/fw/to-packages.mjs . --version 0.2.0-preview            # says what it would do
//   node lib/fsharp-wasm-core/tools/fw/to-packages.mjs . --version 0.2.0-preview --apply    # does it
//
// What changes (the same thing in every application, so that a contributor who knows one knows all):
//   - every ProjectReference into lib/<layer>/ becomes `<PackageReference Include="<project name>" />`, with no version;
//   - Directory.Build.targets says the one version of the platform (FwVersion) for all of those packages, and nuget.config reads nuget.org;
//   - the page and the end-to-end tests take the glue and the test helper of the runtime from the npm package @fsharp-wasm/runtime instead of lib/runtime;
//   - the submodules under lib/ and their entries in .gitmodules go (the layers are packages now; a contributor who changes one makes a feed of it with tools/fw/feed.sh).
// What it does not touch, and lists at the end: scripts, workflows and documents that still say `lib/` (they differ from one application to the next, and a script that guessed would
// break them).  Run it on a clean tree, build and test, then fix the list.
import { readFileSync, writeFileSync, existsSync, readdirSync, statSync } from 'node:fs';
import { join, relative, basename } from 'node:path';
import { execFileSync, spawnSync } from 'node:child_process';

const args = process.argv.slice(2);
const flag = (name) => { const i = args.indexOf(name); return i < 0 ? undefined : (args.splice(i, 1), true); };
const option = (name) => { const i = args.indexOf(name); return i < 0 ? undefined : args.splice(i, 2)[1]; };
const apply = flag('--apply');
const version = option('--version') ?? '0.2.0-preview';
const root = args[0] ?? '.';


const layers = ['fsharp-wasm-core', 'graphics', 'gui', 'runtime', 'wasmecto', 'GlyphAura'];   // the backend is packable but not released: it stays a submodule until it is
const skip = new Set(['node_modules', 'obj', 'bin', 'lib', '.git', 'dist']);
const walk = (dir) => readdirSync(dir).flatMap((n) => skip.has(n) ? [] : statSync(join(dir, n)).isDirectory() ? walk(join(dir, n)) : [join(dir, n)]);
const files = walk(root);
const changed = [];
const pending = new Map();   // what a file will say after the edits: the list of what is left is read from it, so that a dry run tells the same as a run
const read = (path) => pending.get(path) ?? readFileSync(path, 'utf8');
const edit = (path, f) => { const before = read(path); const after = f(before); if (after !== before) { changed.push(path); pending.set(path, after); if (apply) writeFileSync(path, after); } };

// 1. project references into a layer become package references
const layerRef = new RegExp(`<ProjectReference\\s+Include="(?:[^"]*\\blib/(?:${layers.join('|')})/|\\$\\(FSharp(?:WasmCore|Graphics|Gui|Runtime)(?:Root|Dir)\\)/)[^"]*?([A-Za-z0-9_.]+)\\.fsproj"[^>]*?/>`, 'g');   // a path into lib/, or through the property that named a checkout of a layer
for (const p of files.filter((f) => f.endsWith('.fsproj'))) {
  edit(p, (s) => {
    const seen = new Set();
    return s.replace(layerRef, (_, name) => seen.has(name) ? '' : (seen.add(name), `<PackageReference Include="${name}" />`)).replace(/\n[ \t]*\n[ \t]*\n/g, '\n\n');
  });
}

// 2. the one version of the platform, and where packages come from
const targets = join(root, 'Directory.Build.targets');
const update = `  <!-- The platform's packages (the libraries of fsharp-wasm-core, -graphics, -gui, -runtime, GlyphAura and Wasmecto) come at one version, FwVersion: a project names a package and no version.
       To try a change of a layer before it is released: bash <fsharp-wasm-core>/tools/fw/feed.sh, then  dotnet build -p:FwVersion=<what it prints> -p:RestoreAdditionalProjectSources=<feed>. -->
  <PropertyGroup><FwVersion Condition="'$(FwVersion)' == ''">${version}</FwVersion></PropertyGroup>
  <ItemGroup>
    <PackageReference Update="FSharp.Wasm.*;FSharp.Graphics.*;FSharp.Gui;FSharp.Gui.*;FSharp.Math;FSharpWasmRuntime;FSharpWasmRuntime.*;GlyphAura;Wasmecto" Version="$(FwVersion)" />
  </ItemGroup>
`;
if (!existsSync(targets)) { changed.push(targets); if (apply) writeFileSync(targets, `<Project>\n${update}</Project>\n`); }
else edit(targets, (s) => s.includes('FwVersion') ? s : s.replace('</Project>', `${update}</Project>`));
const nuget = join(root, 'nuget.config');
if (!existsSync(nuget)) { changed.push(nuget); if (apply) writeFileSync(nuget, `<?xml version="1.0" encoding="utf-8"?>\n<configuration>\n  <packageSources>\n    <clear />\n    <add key="nuget.org" value="https://api.nuget.org/v3/index.json" />\n  </packageSources>\n</configuration>\n`); }

// 3. the glue and the test helper of the runtime come from npm
const glue = /(\.\.\/)*lib\/runtime\/runtime\//g;
const helper = /(['"])(\.\.\/)*lib\/runtime\/tests\/e2e\/lib\.mjs\1/g;
for (const p of files.filter((f) => /\.(html|mjs|js|sh)$/.test(f))) {
  edit(p, (s) => s.replace(glue, (m) => m.replace(/(\.\.\/)*lib\/runtime\/runtime\//, `${'../'.repeat((m.match(/\.\.\//g) ?? []).length)}node_modules/@fsharp-wasm/runtime/runtime/`)).replace(helper, "'@fsharp-wasm/runtime/testing'").replace(/\blib\/runtime\/runtime\//g, 'node_modules/@fsharp-wasm/runtime/runtime/'));
}
const pkg = join(root, 'package.json');
if (existsSync(pkg)) edit(pkg, (s) => { const j = JSON.parse(s); j.devDependencies = { ...j.devDependencies, '@fsharp-wasm/runtime': version }; return JSON.stringify(j, null, 2) + '\n'; });

// 4. the submodules
const found = spawnSync('git', ['config', '-f', join(root, '.gitmodules'), '--get-regexp', '^submodule\\..*\\.path$'], { encoding: 'utf8' }).stdout.trim();   // exit 1 and nothing when none is left (a second run)
const mods = (found ? found.split('\n') : [])
  .map((l) => l.split(/\s+/));
const isLayer = ([, path]) => layers.some((l) => path === `lib/${l}`);
// what is no layer of the platform (published nowhere) stays a submodule, and the CI still loads it
const kept = mods.filter((m) => !isLayer(m)).map(([, path]) => path);
for (const [, path] of mods.filter(isLayer)) {
  changed.push(`${path} (submodule)`);
  if (apply) execFileSync('git', ['-C', root, 'rm', '-f', '-q', path]);   // git takes the entry out of .gitmodules itself
}

// 4b. the build scripts, the compiler as a tool, and the CI: what every application needs in the same words (it replaces wrappers of the shared scripts of the core, which are gone with the submodule)
const compileScript = `#!/usr/bin/env bash
# compile.sh <project-dir> <out-dir> — compile one project to WebAssembly GC with fsharp-wasm (the .NET tool of .config/dotnet-tools.json), and validate the module.
# wasm-tools must be on the PATH.
set -euo pipefail
ROOT="$(cd "$(dirname "\${BASH_SOURCE[0]}")/.." && pwd)"
PROJECT="$(cd "$1" && pwd)"; mkdir -p "$2"; OUT="$(cd "$2" && pwd)"
command -v wasm-tools >/dev/null || { echo "wasm-tools not found (cargo install wasm-tools)" >&2; exit 1; }
cd "$ROOT"
[[ -n "\${FW_WASM:-}" ]] || dotnet tool restore > /dev/null   # FW_WASM: the compiler of a checkout, not the tool of the manifest
# the compiler wants the reference assemblies of the project references on disk: a build of the project under .NET makes them (a clean checkout has none)
dotnet build "$PROJECT" -c Release --nologo -v q > /dev/null
\${FW_WASM:-dotnet fsharp-wasm} "$PROJECT" --outDir "$OUT" --noCache
for f in "$OUT"/*.wasm; do wasm-tools validate "$f" --features all; echo "built: $f ($(wc -c < "$f") bytes)"; done
`;
const testScript = (what, suites) => `#!/usr/bin/env bash
# test.sh — the suites of ${what}, twice: under .NET, and compiled to WebAssembly GC and run in Node.
#
#   bash build/test.sh            both
#   bash build/test.sh dotnet     only the .NET run
#   bash build/test.sh wasm       only the WasmGC run  (the compiler is the tool of .config/dotnet-tools.json; wasm-tools on the PATH; the runner of the module is tests/Wasm/run.mjs of a checkout of
#                                 fsharp-wasm, named by FSHARP_WASM_DIR: the CI checks out the release tag of it)
set -euo pipefail
ROOT="$(cd "$(dirname "\${BASH_SOURCE[0]}")/.." && pwd)"
MODE="\${1:-both}"
cd "$ROOT"

# suite <tests> <wasm tests, or - for a suite that is not compiled>
suite() {
  if [[ $MODE == both || $MODE == dotnet ]]; then
    echo "==> .NET: $1"
    dotnet run --project "$1/$(basename "$1").fsproj" -c Release --nologo -v q
  fi
  if [[ $2 != - && ($MODE == both || $MODE == wasm) ]]; then
    echo "==> WebAssembly GC: $2"
    bash build/compile.sh "$2" dist/tests
    node "\${FSHARP_WASM_DIR:?FSHARP_WASM_DIR: a checkout of fsharp-wasm; its tests/Wasm/run.mjs runs the module}/tests/Wasm/run.mjs" dist/tests/WasmTests.wasm
  fi
}
${suites.map(([t, w]) => `suite ${t} ${w}`).join('\n')}
`;
const wrapperOf = (f) => existsSync(f) && /lib\/fsharp-wasm-core\/tools\/fw\//.test(read(f));
const bc = join(root, 'build/compile.sh'), bt = join(root, 'build/test.sh'), be = join(root, 'build/env.sh');
if (wrapperOf(bc)) edit(bc, () => compileScript);
if (wrapperOf(bt)) edit(bt, (s) => {
  const suites = [...s.matchAll(/tools\/fw\/test\.sh"\s+(\S+)\s+(\S+)/g)].map((m) => [m[1], m[2]]);
  const what = (s.match(/the suites of (.+?),? twice/) ?? [])[1] ?? 'this repository';
  return testScript(what, suites);
});
if (wrapperOf(be)) { changed.push(be); if (apply) execFileSync('git', ['-C', root, 'rm', '-f', '-q', 'build/env.sh']); }
for (const p of files.filter((f) => /(^|\/)build\/[^/]+\.sh$/.test(f) && f !== be)) edit(p, (s) => s.replace(/^source "\$ROOT\/build\/env\.sh"\n/m, ''));
// the compiler selection of a build script (FSHARP_WASM_BIN, FSHARP_WASM_DIR) becomes the tool
for (const p of files.filter((f) => /(^|\/)build\/build\.sh$/.test(f))) edit(p, (s) => s
  .replace(/# The compiler is not part of this repository; first hit wins:[\s\S]*?\n# `wasm-tools` must be on the PATH\./, '# The compiler is the .NET tool of .config/dotnet-tools.json (FSharp.Wasm.Cli, command `fsharp-wasm`), restored here; `wasm-tools` must be on the PATH.')
  .replace(/if \[\[ -n "\$\{FSHARP_WASM_BIN:-\}" \]\]; then[\s\S]*?\nfi\n/, 'cd "$ROOT"\n[[ -n "${FW_WASM:-}" ]] || dotnet tool restore > /dev/null\n${FW_WASM:-dotnet fsharp-wasm} "$PROJECT" --outDir "$OUT" --noCache\n'));
for (const p of files.filter((f) => f.endsWith('.fsproj'))) edit(p, (s) => s.replace(/^[ \t]*<!--[^\n]*checkout of the core[^\n]*-->\n(?=[ \t]*<FSharp(?:WasmCore|Graphics|Gui|Runtime)Root\b)/gm, '').replace(/^[ \t]*<(FSHARP_WASM_CORE_DIR|FSharp(?:WasmCore|Graphics|Gui|Runtime)Root)\b[^\n]*<\/\1>\n/gm, ''));
// a project reference of the application's own build targets that points into the core's checkout (it made the library's project the one reference), and the submodule option of a checkout step
for (const p of files.filter((f) => /Directory\.Build\.(targets|props)$/.test(f))) edit(p, (s) => s.replace(/^[ \t]*<ProjectReference Update="[^"]*lib\/fsharp-wasm-core[^\n]*\n/gm, '').replace(/\n[ \t]*<ItemGroup>\s*<\/ItemGroup>/g, ''));
const tools = join(root, '.config/dotnet-tools.json');
if (!existsSync(tools)) { changed.push(tools); if (apply) { execFileSync('mkdir', ['-p', join(root, '.config')]); writeFileSync(tools, JSON.stringify({ version: 1, isRoot: true, tools: { 'fsharp.wasm.cli': { version, commands: ['fsharp-wasm'] } } }, null, 2) + '\n'); } }

// the CI: no submodules, no compiler built from source: the tool is restored, and the runner of the WebAssembly suites is the tag of the compiler's release (a sparse checkout)
const ciFile = join(root, '.github/workflows/ci.yml');
if (existsSync(ciFile)) edit(ciFile, (text) => {
  const lines = text.split('\n'); const out = []; let i = 0;
  const stepAt = (k) => lines[k].startsWith('      - ');
  const stepEnd = (k) => { let e = k + 1; while (e < lines.length && !stepAt(e) && !(lines[e].trim() !== '' && /^ {0,5}\S/.test(lines[e])) && !/^      # /.test(lines[e])) e++; return e; };
  const dropNames = /^      - name: (Submodules|Compiler submodules|Patched F# compiler \((cache|build)\))\s*$/;
  while (i < lines.length) {
    const l = lines[i];
    if (/^      - name: Submodules\s*$/.test(l) && kept.length) { out.push(l, `        run: git submodule update --init ${kept.join(' ')}`); i = stepEnd(i); if (lines[i - 1].trim() === '') out.push(''); continue; }
    if (dropNames.test(l)) { i = stepEnd(i); continue; }
    if (/^      - name: Compiler checkout\s*$/.test(l)) {
      i = stepEnd(i);
      out.push('      # the runner of the suites compiled to WebAssembly (tests/Wasm of the compiler\'s release tag); the compiler itself is the tool of .config/dotnet-tools.json',
               '      - name: Runner of the WebAssembly suites',
               '        uses: actions/checkout@v6',
               '        with:',
               '          repository: fsharp-wasm/fsharp-wasm',
               `          ref: v${version}`,
               '          path: compiler',
               '          sparse-checkout: |',
               '            tests/Wasm',
               '            tests/HostInterop');
      continue;
    }
    out.push(l); i++;
  }
  let t = out.join('\n');
  t = t.replace(/^( *)- uses: actions\/setup-dotnet@v5\n\1  with:\n\1    dotnet-version: \|\n\1      10\.0\.303\n\1      10\.0\.x\n/gm, "$1- uses: actions/setup-dotnet@v5\n$1  with:\n$1    dotnet-version: '10.0.x'\n");
  t = t.replace(/^ *FSHARP_COMPILER: [^\n]*\n/gm, '');
  if (!kept.length) t = t.replace(/^ *git submodule update --init[^\n]*\n/gm, '');
  t = t.replace(/^( *)submodules: (true|recursive)\n/gm, '');
  // a `with:` that has nothing under it any more
  t = t.replace(/^( *)with:\n(?=(?:[ \t]*\n)*( *)\S)/gm, (m, a, b) => (b.length <= a.length ? '' : m));
  t = t.replace(/source build\/env\.sh && /g, '');
  t = t.replace(/^ *# vendor\/fsharp pins the 10\.0\.3xx SDK band[^\n]*\n(?: *#[^\n]*\n)*/gm, '');
  t = t.replace(/\n  # the compiler the [^\n]*\n  COMPILER_REF: [0-9a-f]+\n/, '\n');
  t = t.replace(/^env:\s*\n(?=\njobs:)/m, '');
  return t;
});

console.log(`${apply ? 'changed' : 'would change'} (${changed.length}):\n${changed.map((c) => '  ' + relative(root, c)).join('\n')}`);

// 5. what is left to do by hand
const left = walk(root).filter((f) => /\.(sh|yml|yaml|md|mjs|js|json|fsproj|props|targets|html|slnx)$/.test(f) || basename(f) === 'Dockerfile')
  .flatMap((f) => read(f).split('\n').map((l, i) => [f, i + 1, l]).filter(([, , l]) => /\blib\/(fsharp-wasm-core|graphics|gui|runtime|wasmecto|GlyphAura)\b|submodules?:|submodule update/.test(l)))
  .filter(([f]) => !/CHANGELOG|docs\/internal/.test(f));
console.log(`\nstill mentions a layer under lib/ or a submodule (${left.length}; by hand):`);
for (const [f, n, l] of left.slice(0, 60)) console.log(`  ${relative(root, f)}:${n}: ${l.trim().slice(0, 110)}`);
if (left.length > 60) console.log(`  … and ${left.length - 60} more`);
