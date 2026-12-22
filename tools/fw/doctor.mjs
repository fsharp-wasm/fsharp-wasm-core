#!/usr/bin/env node
// doctor.mjs [root=..] [--json] — how the repositories of the platform stand against each other, read from the checkouts side by side (nothing is fetched; fetch first for the newest heads).
//
// For every repository: how far each pinned layer (`lib/fsharp-wasm-core`, `lib/graphics`, `lib/gui`, `lib/runtime`, `lib/wasmecto`) is behind the `develop` of that layer's own checkout, which compiler its CI
// builds with (`COMPILER_REF` in .github/workflows/ci.yml) and how far that is behind the compiler's `develop`, and whether its `build/env.sh`, `compile.sh` and `test.sh` are the wrappers of the shared scripts
// (tools/fw) or copies.  A pin that is far behind is a repository that does not get what the layer fixed; a copy is a script nobody keeps in step.
import { execFileSync } from "node:child_process";
import { existsSync, readFileSync, readdirSync } from "node:fs";
import { join, resolve } from "node:path";

const args = process.argv.slice(2);
const json = args.includes("--json");
const root = resolve(args.find((a) => !a.startsWith("--")) ?? "..");
const git = (dir, ...a) => { try { return execFileSync("git", ["-C", dir, ...a], { encoding: "utf8", stdio: ["ignore", "pipe", "ignore"] }).trim(); } catch { return ""; } };
const LAYERS = { "lib/fsharp-wasm-core": "fsharp-wasm-core", "lib/graphics": "fsharp-wasm-graphics", "lib/gui": "fsharp-wasm-gui", "lib/runtime": "fsharp-wasm-runtime", "lib/wasmecto": "fsharp-wasmecto" };
const compiler = join(root, "fsharp-wasm");
const head = (dir) => git(dir, "rev-parse", "refs/remotes/origin/develop") || git(dir, "rev-parse", "develop");
const behind = (dir, pin) => { const h = head(dir); if (!pin || !h) return null; const n = git(dir, "rev-list", "--count", `${pin}..${h}`); return n === "" ? null : Number(n); };

const rows = [];
for (const name of readdirSync(root).sort()) {
  const dir = join(root, name);
  if (!existsSync(join(dir, ".git")) || !(name.startsWith("fsharp-wasm") || name === "amano.tui" || name === "fsharp-glyph-aura") || name === "fsharp-wasm") continue;
  const pins = {};
  for (const [path, layerRepo] of Object.entries(LAYERS)) {
    const line = git(dir, "ls-tree", "HEAD", path);                       // "160000 commit <sha>\tlib/…"
    const pin = line.split(/\s+/)[2];
    if (pin) pins[path.slice(4)] = { pin: pin.slice(0, 7), behind: behind(join(root, layerRepo), pin) };
  }
  const ci = join(dir, ".github/workflows/ci.yml");
  const ref = existsSync(ci) ? readFileSync(ci, "utf8").match(/COMPILER_REF:\s*([0-9a-f]{7,40})/)?.[1] : undefined;
  const script = (f) => { const p = join(dir, "build", f); return existsSync(p) ? (/tools\/fw\//.test(readFileSync(p, "utf8")) ? "shared" : "copy") : "-"; };
  rows.push({ repo: name, pins, compiler: ref ? { ref: ref.slice(0, 7), behind: behind(compiler, ref) } : null, env: script("env.sh"), compile: script("compile.sh"), test: script("test.sh") });
}
if (json) { console.log(JSON.stringify({ generatedOn: new Date().toISOString().slice(0, 10), rows }, null, 1)); process.exit(0); }
const n = (b) => (b === null ? "?" : b === 0 ? "current" : `${b} behind`);
console.log(`the platform, ${new Date().toISOString().slice(0, 10)} (heads are the develop of each layer's checkout under ${root})\n`);
for (const r of rows) {
  const pins = Object.entries(r.pins).map(([l, p]) => `${l} ${p.pin} ${n(p.behind)}`).join(" · ") || "no layers";
  console.log(`${r.repo.padEnd(26)} ${pins}${r.compiler ? ` · compiler ${r.compiler.ref} ${n(r.compiler.behind)}` : ""} · scripts: env ${r.env}, compile ${r.compile}, test ${r.test}`);
}
const copies = rows.filter((r) => [r.env, r.compile, r.test].includes("copy")).map((r) => r.repo);
console.log(`\n${rows.length - copies.length} of ${rows.length} repositories have no copied build script${copies.length ? `; copies in: ${copies.join(", ")}` : ""}`);
