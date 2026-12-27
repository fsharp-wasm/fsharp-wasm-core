#!/usr/bin/env node
// doctor.mjs [root=..] [--json] — how the repositories of the platform stand against the last release, read from the checkouts side by side (nothing is fetched; fetch first, with the tags, for the newest state).
//
// AGENTS.md section 16: a repository names what it builds with by version.  For every repository this says which versions it names (the platform's libraries `FwVersion`, the test framework `WasmectoVersion`, the
// compiler tool of .config/dotnet-tools.json, @fsharp-wasm/runtime of package.json, the release tag of the runner of the suites in ci.yml) against the newest release tag of the base library, whether it still carries
// submodules (a layer of ours as a submodule is a finding; the compiler's own host is not), whether its CI has the second leg (`latest`), and whether its build scripts call the compiler as ${FW_WASM:-...}.
// A version behind the release is a repository that does not get what the layers fixed; a repository without the latest leg does not see the errors of the layers' develop.
import { execFileSync } from "node:child_process";
import { existsSync, readFileSync, readdirSync } from "node:fs";
import { join, resolve } from "node:path";

const args = process.argv.slice(2);
const json = args.includes("--json");
const root = resolve(args.find((a) => !a.startsWith("--")) ?? "..");
const git = (dir, ...a) => { try { return execFileSync("git", ["-C", dir, ...a], { encoding: "utf8", stdio: ["ignore", "pipe", "ignore"] }).trim(); } catch { return ""; } };
const read = (p) => (existsSync(p) ? readFileSync(p, "utf8") : "");
const semver = (v) => v.replace(/^v/, "").split(/[.-]/).map((x) => (/^\d+$/.test(x) ? Number(x) : 0));
const newest = (dir) => git(dir, "tag", "--list", "v*").split("\n").filter(Boolean).map((t) => t.replace(/^v/, "")).sort((a, b) => { const x = semver(a), y = semver(b); for (let i = 0; i < 3; i++) if (x[i] !== y[i]) return y[i] - x[i]; return 0; })[0];
const release = newest(join(root, "fsharp-wasm-core")) ?? newest(join(root, "fsharp-wasm")) ?? "?";
const prop = (text, name) => text.match(new RegExp(`<${name}[^>]*>([^<]*)</${name}>`))?.[1];

const rows = [];
for (const name of readdirSync(root).sort()) {
  const dir = join(root, name);
  if (!existsSync(join(dir, ".git")) || !(name.startsWith("fsharp-wasm") || name === "amano.tui" || name === "fsharp-glyph-aura")) continue;
  const targets = read(join(dir, "Directory.Build.targets"));
  const ci = read(join(dir, ".github/workflows/ci.yml"));
  const tool = name === "fsharp-wasm" ? undefined : read(join(dir, ".config/dotnet-tools.json")).match(/"version":\s*"([^"]+)"/)?.[1];   // the compiler's own manifest names other tools
  const runtime = read(join(dir, "package.json")).match(/"@fsharp-wasm\/runtime":\s*"([^"]+)"/)?.[1];
  const modules = [...read(join(dir, ".gitmodules")).matchAll(/path = (\S+)/g)].map((m) => m[1]);
  const scripts = existsSync(join(dir, "build")) ? readdirSync(join(dir, "build")).filter((f) => f.endsWith(".sh")).map((f) => read(join(dir, "build", f))) : [];
  rows.push({
    repo: name,
    fw: prop(targets, "FwVersion"), wasmecto: prop(targets, "WasmectoVersion"), tool, runtime,
    runner: ci.match(/ref:\s*v(0\.\d+\.\d+[^\s]*)/)?.[1],
    submodules: name === "fsharp-wasm" ? [] : modules,         // the compiler's own host (the F# fork, Fable, core) is pinned by commit by design
    latestLeg: ci && (prop(targets, "FwVersion") || tool || runtime) ? ci.includes("latest.sh") : null,   // only a repository that names versions has a latest to see
    fwWasm: scripts.some((s) => s.includes("dotnet fsharp-wasm")) ? scripts.some((s) => s.includes("FW_WASM")) : null,
  });
}
if (json) { console.log(JSON.stringify({ generatedOn: new Date().toISOString().slice(0, 10), release, rows }, null, 1)); process.exit(0); }
const v = (x) => (x === undefined ? "" : x === release ? `${x} ✓` : `${x} (≠ ${release})`);
console.log(`the platform, ${new Date().toISOString().slice(0, 10)}: newest release tag of the base library ${release} (checkouts under ${root})\n`);
for (const r of rows) {
  const named = [["FwVersion", r.fw], ["Wasmecto", r.wasmecto], ["tool", r.tool], ["npm runtime", r.runtime], ["runner", r.runner]].filter(([, x]) => x !== undefined).map(([k, x]) => `${k} ${v(x)}`).join(" · ");
  const flags = [r.submodules.length ? `SUBMODULES ${r.submodules.join(",")}` : null, r.latestLeg === false ? "no latest leg" : null, r.fwWasm === false ? "scripts without FW_WASM" : null].filter(Boolean).join(" · ");
  console.log(`${r.repo.padEnd(26)} ${named || "names no versions"}${flags ? `  !! ${flags}` : ""}`);
}
const stale = rows.filter((r) => [r.fw, r.wasmecto, r.tool, r.runtime, r.runner].some((x) => x !== undefined && x !== release));
const modules = rows.filter((r) => r.submodules.length).map((r) => r.repo);
console.log(`\n${rows.length - stale.length} of ${rows.length} repositories name the release only${stale.length ? `; behind: ${stale.map((r) => r.repo).join(", ")}` : ""}`);
console.log(modules.length ? `submodules left in: ${modules.join(", ")}` : "no repository carries a submodule");
