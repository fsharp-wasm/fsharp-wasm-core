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
import { execFileSync } from 'node:child_process';

const args = process.argv.slice(2);
const flag = (name) => { const i = args.indexOf(name); return i < 0 ? undefined : (args.splice(i, 1), true); };
const option = (name) => { const i = args.indexOf(name); return i < 0 ? undefined : args.splice(i, 2)[1]; };
const apply = flag('--apply');
const version = option('--version') ?? '0.2.0-preview';
const root = args[0] ?? '.';
if (!existsSync(join(root, '.gitmodules'))) { console.error(`${root}: no .gitmodules, nothing to move`); process.exit(1); }

const layers = ['fsharp-wasm-core', 'graphics', 'gui', 'runtime', 'wasmecto', 'GlyphAura'];
const skip = new Set(['node_modules', 'obj', 'bin', 'lib', '.git', 'dist']);
const walk = (dir) => readdirSync(dir).flatMap((n) => skip.has(n) ? [] : statSync(join(dir, n)).isDirectory() ? walk(join(dir, n)) : [join(dir, n)]);
const files = walk(root);
const changed = [];
const pending = new Map();   // what a file will say after the edits: the list of what is left is read from it, so that a dry run tells the same as a run
const read = (path) => pending.get(path) ?? readFileSync(path, 'utf8');
const edit = (path, f) => { const before = read(path); const after = f(before); if (after !== before) { changed.push(path); pending.set(path, after); if (apply) writeFileSync(path, after); } };

// 1. project references into a layer become package references
const layerRef = new RegExp(`<ProjectReference\\s+Include="[^"]*\\blib/(?:${layers.join('|')})/[^"]*?([A-Za-z0-9_.]+)\\.fsproj"[^>]*?/>`, 'g');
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
for (const p of files.filter((f) => /\.(html|mjs|js)$/.test(f))) {
  edit(p, (s) => s.replace(glue, (m) => m.replace(/(\.\.\/)*lib\/runtime\/runtime\//, `${'../'.repeat((m.match(/\.\.\//g) ?? []).length)}node_modules/@fsharp-wasm/runtime/runtime/`)).replace(helper, "'@fsharp-wasm/runtime/testing'"));
}
const pkg = join(root, 'package.json');
if (existsSync(pkg)) edit(pkg, (s) => { const j = JSON.parse(s); j.devDependencies = { ...j.devDependencies, '@fsharp-wasm/runtime': version }; return JSON.stringify(j, null, 2) + '\n'; });

// 4. the submodules
const mods = execFileSync('git', ['config', '-f', join(root, '.gitmodules'), '--get-regexp', '^submodule\\..*\\.path$'], { encoding: 'utf8' }).trim().split('\n')
  .map((l) => l.split(/\s+/)).filter(([, path]) => layers.some((l) => path === `lib/${l}`));
for (const [, path] of mods) {
  changed.push(`${path} (submodule)`);
  if (apply) execFileSync('git', ['-C', root, 'rm', '-f', '-q', path]);   // git takes the entry out of .gitmodules itself
}

console.log(`${apply ? 'changed' : 'would change'} (${changed.length}):\n${changed.map((c) => '  ' + relative(root, c)).join('\n')}`);

// 5. what is left to do by hand
const left = walk(root).filter((f) => /\.(sh|yml|yaml|md|mjs|js|json|fsproj|props|targets|html|slnx)$/.test(f) || basename(f) === 'Dockerfile')
  .flatMap((f) => read(f).split('\n').map((l, i) => [f, i + 1, l]).filter(([, , l]) => /\blib\/(fsharp-wasm-core|graphics|gui|runtime|wasmecto|GlyphAura)\b|submodules?:|submodule update/.test(l)))
  .filter(([f]) => !/CHANGELOG|docs\/internal/.test(f));
console.log(`\nstill mentions a layer under lib/ or a submodule (${left.length}; by hand):`);
for (const [f, n, l] of left.slice(0, 60)) console.log(`  ${relative(root, f)}:${n}: ${l.trim().slice(0, 110)}`);
if (left.length > 60) console.log(`  … and ${left.length - 60} more`);
