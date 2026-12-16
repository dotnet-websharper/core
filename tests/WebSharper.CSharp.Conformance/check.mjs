// $begin{copyright}
//
// This file is part of WebSharper
//
// Copyright (c) 2008-2026 IntelliFactory
//
// Licensed under the Apache License, Version 2.0 (the "License"); you
// may not use this file except in compliance with the License.  You may
// obtain a copy of the License at
//
//     http://www.apache.org/licenses/LICENSE-2.0
//
// Unless required by applicable law or agreed to in writing, software
// distributed under the License is distributed on an "AS IS" BASIS,
// WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or
// implied.  See the License for the specific language governing
// permissions and limitations under the License.
//
// $end{copyright}

// C# conformance check: runs the cases on .NET (Net/) and as WebSharper JavaScript (Js/, under Node),
// compares the two, and checks the result against baseline.json.
//
//   node check.mjs            compare; fail on regressions and on cases missing from the baseline
//   node check.mjs --update   rewrite baseline.json from this run (commit it with the fix)
//
// Build Net/ and Js/ first (Release), see README.md.

import { execFileSync } from "node:child_process";
import { readFileSync, writeFileSync, existsSync } from "node:fs";
import { dirname, join } from "node:path";
import { fileURLToPath } from "node:url";

// dates are compared in UTC on both sides
process.env.TZ = "UTC";

const here = dirname(fileURLToPath(import.meta.url));
const update = process.argv.includes("--update");

function parse(text) {
  const res = new Map();
  for (const line of text.split(/\r?\n/)) {
    const i = line.indexOf(" = ");
    if (i > 0) res.set(line.slice(0, i), line.slice(i + 3));
  }
  return res;
}

const netDll = join(here, "Net", "bin", "Release", "WebSharper.CSharp.Conformance.Net.dll");
if (!existsSync(netDll)) throw new Error(`${netDll} not found: build Net/ in Release first`);
const net = parse(execFileSync("dotnet", [netDll], { encoding: "utf8", env: { ...process.env, TZ: "UTC" } }));

const { Run } = await import("./Js/build/Scripts/WebSharper/Conformance/Conformance.Runner.js");
const js = parse(Run().join("\n"));

// JS failures carry " :: <message>" for diagnosis; it is not part of the comparison
const results = {};
for (const [name, expected] of net) {
  const actual = js.has(name) ? js.get(name) : "<missing>";
  const status =
    actual.split(" :: ")[0] === expected ? "pass" :
    actual.startsWith("WS-COMPILE-ERROR") ? "unsupported" : "mismatch";
  results[name] = status === "pass" ? { status } : { status, net: expected, js: actual };
}

// Accepted differences (known.json: case name -> reason): the JavaScript result differs by design, so the case is
// reported as "known" instead of "mismatch"/"unsupported". A known case that passes is reported as a stale entry.
const knownPath = join(here, "known.json");
const known = existsSync(knownPath) ? JSON.parse(readFileSync(knownPath, "utf8")) : {};
const staleKnown = [];
for (const [name, reason] of Object.entries(known)) {
  const r = results[name];
  if (!r) staleKnown.push(`${name}: not a case`);
  else if (r.status === "pass") staleKnown.push(`${name}: passes, remove it from known.json`);
  else results[name] = { status: "known", reason, net: r.net, js: r.js };
}

const count = s => Object.values(results).filter(r => r.status === s).length;
console.log(`${net.size} cases: ${count("pass")} pass, ${count("unsupported")} unsupported (fenced), ${count("mismatch")} mismatch, ${count("known")} known differences`);

// The TypeScript declarations of the cases: dts-check.ts must type-check with `strict`, without skipLibCheck
let dtsErrors = [];
{
  let ts = null;
  try { ts = (await import("typescript")).default; } catch { }
  if (!ts) {
    console.log("TypeScript declarations: not checked (run `npm install` in the repository root)");
  } else {
    const file = join(here, "dts-check.ts");
    const program = ts.createProgram([file], {
      strict: true, noEmit: true, skipLibCheck: false,
      module: ts.ModuleKind.NodeNext, moduleResolution: ts.ModuleResolutionKind.NodeNext, target: ts.ScriptTarget.ES2022,
    });
    dtsErrors = ts.getPreEmitDiagnostics(program).map(d => {
      const where = d.file ? `${d.file.fileName.replace(here + "/", "")}(${d.file.getLineAndCharacterOfPosition(d.start).line + 1})` : "";
      return `${where} TS${d.code}: ${ts.flattenDiagnosticMessageText(d.messageText, " ")}`;
    });
    console.log(`TypeScript declarations: ${dtsErrors.length === 0 ? "ok" : dtsErrors.length + " error(s)"}`);
  }
}

// Modules that import each other must load whichever is imported first (#1731)
const moduleErrors = [];
for (const name of ["System.Threading.Tasks.Task.js", "System.Threading.Tasks.Task`1.js"]) {
  const url = new URL(`./Js/build/Scripts/WebSharper/WebSharper.StdLib/${name}`, import.meta.url).href;
  const script = `import(${JSON.stringify(url)}).catch(e => console.log(e.message))`;
  const error = execFileSync(process.execPath, ["--no-warnings", "--input-type=module", "-e", script], { encoding: "utf8" }).trim();
  if (error) moduleErrors.push(`${name}: ${error}`);
}
console.log(`Modules loaded first: ${moduleErrors.length === 0 ? "ok" : moduleErrors.length + " error(s)"}`);

const baselinePath = join(here, "baseline.json");
if (update) {
  writeFileSync(baselinePath, JSON.stringify(results, null, 2) + "\n");
  console.log(`Wrote ${baselinePath}`);
  process.exit(0);
}

const baseline = existsSync(baselinePath) ? JSON.parse(readFileSync(baselinePath, "utf8")) : {};
const rank = { pass: 2, known: 1, mismatch: 1, unsupported: 0 };
const regressions = [], unknown = [], improved = [], changed = [];
for (const [name, r] of Object.entries(results)) {
  const b = baseline[name];
  if (!b) unknown.push(name);
  else if (rank[r.status] < rank[b.status]) regressions.push(`${name}: ${b.status} -> ${r.status}\n    .NET: ${r.net}\n    JS:   ${r.js}`);
  else if (rank[r.status] > rank[b.status]) improved.push(`${name}: ${b.status} -> ${r.status}`);
  else if (r.status === b.status && r.status !== "pass" && r.js.split(" :: ")[0] !== b.js.split(" :: ")[0]) changed.push(`${name}: JS was ${b.js}, now ${r.js}`);
}
const removed = Object.keys(baseline).filter(n => !(n in results));

const report = (title, xs) => { if (xs.length) console.log(`\n${title} (${xs.length}):\n  ` + xs.join("\n  ")); };
report("Improved — run `node check.mjs --update` and commit baseline.json", improved);
report("Mismatch output changed", changed);
report("Removed from the cases", removed);
report("Not in baseline.json — run `node check.mjs --update`", unknown);
report("Stale entries in known.json", staleKnown);
report("REGRESSIONS", regressions);
report("TypeScript declaration errors", dtsErrors);
report("Modules failing when loaded first", moduleErrors);

process.exit(regressions.length || unknown.length || staleKnown.length || dtsErrors.length || moduleErrors.length ? 1 : 0);
