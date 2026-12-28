#!/usr/bin/env node
// with-latest.mjs <repository folder> [--apply] — gives the CI of a repository the second leg: its jobs run pinned (main, releases) and latest (develop).
//
//   node <fsharp-wasm-core>/tools/fw/with-latest.mjs .            # says what it would do
//   node <fsharp-wasm-core>/tools/fw/with-latest.mjs . --apply    # does it (idempotent)
//
// Every job of .github/workflows/ci.yml that builds (it has `actions/setup-dotnet`; a deploy job is left alone) becomes a matrix of `fw: [pinned, latest]` (only `pinned` for a push to main and a pull request into main), and the `latest` leg
//   - clones fsharp-wasm-core and runs tools/fw/latest.sh --fetch right after `actions/setup-dotnet`: the layers of develop are packed into a local feed and named by the environment
//     (FwVersion, RestoreAdditionalProjectSources), which is all a repository on packages needs;
//   - links the glue of the runtime checkout right after each `npm install` / `npm ci` of the job;
// and an artifact is uploaded by the `pinned` leg only (two legs with one name would collide).  What `main` takes is decided by the pinned legs; a red latest leg is the early signal
// that a layer changed in a way this repository has to follow before it raises its version (AGENTS.md, section 16).
import { readFileSync, writeFileSync, existsSync } from 'node:fs';
import { join } from 'node:path';

const args = process.argv.slice(2);
const apply = args.includes('--apply');
const root = args.find((a) => !a.startsWith('--')) ?? '.';
const file = join(root, '.github/workflows/ci.yml');
if (!existsSync(file)) { console.error(`no ${file}`); process.exit(1); }
const text = readFileSync(file, 'utf8');
if (text.includes('tools/fw/latest.sh')) { console.log(`${file}: has a latest leg already`); process.exit(0); }

const FW = '$RUNNER_TEMP/fw/fsharp-wasm-core';
const matrix = [
  '    strategy:',
  '      fail-fast: false',
  '      matrix:',
  "        # main and a pull request into main: the versions the repository names; everything else also against the latest layers (tools/fw/latest.sh)",
  `        fw: \${{ fromJSON(github.ref_name != 'main' && github.base_ref != 'main' && '["pinned","latest"]' || '["pinned"]') }}`,
];
const latestStep = [
  '      - name: The latest layers',
  "        if: matrix.fw == 'latest'",
  '        run: |',
  `          git clone -q --depth 1 --branch develop https://github.com/fsharp-wasm/fsharp-wasm-core "${FW}"`,
  `          bash "${FW}/tools/fw/latest.sh" --fetch >> "$GITHUB_ENV"`,
];
const linkStep = [
  '      - name: The glue of the latest runtime',
  "        if: matrix.fw == 'latest'",
  `        run: bash "${FW}/tools/fw/latest.sh" link`,
];

const lines = text.split('\n');
const out = [];
const jobsAt = lines.findIndex((l) => l === 'jobs:');
let i = 0, jobs = 0, links = 0, uploads = 0;
const isStepStart = (l) => /^      - /.test(l);
// a step is the lines from its "      - " to the line before the next one (or the end of the job)
const stepEnd = (from, limit) => { let j = from + 1; while (j < limit && !isStepStart(lines[j]) && !/^  \S/.test(lines[j])) j++; return j; };
const jobEnd = (from) => { let j = from + 1; while (j < lines.length && !/^  [A-Za-z0-9_-]+:\s*$/.test(lines[j]) && !/^\S/.test(lines[j])) j++; return j; };

for (; i <= jobsAt; i++) out.push(lines[i]);
while (i < lines.length) {
  if (!/^  [A-Za-z0-9_-]+:\s*$/.test(lines[i])) { out.push(lines[i++]); continue; }
  const end = jobEnd(i);
  let latestDone = false;
  if (!lines.slice(i, end).some((l) => /actions\/setup-dotnet/.test(l))) { out.push(...lines.slice(i, end)); i = end; continue; }
  jobs++;
  out.push(lines[i++]);
  while (i < end) {
    if (/^    runs-on:/.test(lines[i]) && !lines.slice(i, end).some((l) => /^    strategy:/.test(l))) { out.push(lines[i++], ...matrix); continue; }
    if (isStepStart(lines[i])) {
      const e = Math.min(stepEnd(i, end), end);
      let step = lines.slice(i, e);
      const body = step.join('\n');
      if (/actions\/(upload-artifact|upload-pages-artifact)/.test(body)) {
        uploads++;
        // the condition of a step may stand on its first line ("      - if:"); a second `if` would make GitHub refuse the whole file
        const k = step.findIndex((l) => /^(      - |        )if:/.test(l));
        if (k >= 0) step[k] = step[k].replace(/^(\s+(?:- )?if:\s*)(.*)$/, (_, a, c) => `${a}matrix.fw == 'pinned' && ${c.replace(/^\$\{\{\s*|\s*\}\}$/g, '')}`);
        else { const w = step.findIndex((l, n) => n > 0 && /^        (uses|name|with):/.test(l)); step.splice(w < 0 ? 1 : w, 0, "        if: matrix.fw == 'pinned'"); }
      }
      out.push(...step);
      if (!latestDone && /actions\/setup-dotnet/.test(body)) { out.push(...latestStep); latestDone = true; }
      if (/npm (install|ci)\b/.test(body) && !/--prefix/.test(body)) { out.push(...linkStep); links++; }
      i = e; continue;
    }
    out.push(lines[i++]);
  }
}
const result = out.join('\n');
console.log(`${file}: ${jobs} job(s) become pinned + latest, ${links} link step(s), ${uploads} upload(s) left to the pinned leg${apply ? '' : '  (dry run)'}`);
if (apply) writeFileSync(file, result);
