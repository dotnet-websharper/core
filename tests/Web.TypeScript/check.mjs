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

// TypeScript output check: type-checks what WebSharper generates for the test assemblies and compares the number of
// errors per file with baseline.json. The counts may only go down.
//
//   ts   the .ts output of this project (wwwroot/Scripts/WebSharper), default compiler settings
//   dts  the .d.ts output of ../Web.TypeScript.Declarations (same assemblies), `strict`, as a consumer would use them
//   consumer  ../Web.TypeScript.Declarations/consumer: TypeScript using those declarations, `strict`, must have no errors
//
//   node check.mjs            compare; fail when a file has more errors than in the baseline, or a new file has errors
//   node check.mjs --update   rewrite baseline.json from this run (commit it with the fix)
//   node check.mjs --list     also print every error
//
// Build Web.TypeScript and Web.TypeScript.Declarations first (Release, part of WebSharper.sln), and run
// `npm install` in the repository root for `typescript`. See README.md.

import { readdirSync, statSync, readFileSync, writeFileSync, existsSync } from "node:fs";
import { dirname, join, relative } from "node:path";
import { fileURLToPath } from "node:url";

const here = dirname(fileURLToPath(import.meta.url));
const update = process.argv.includes("--update");
const list = process.argv.includes("--list");

const ts = (await import("typescript")).default;

const corpora = {
  ts: { root: join(here, "wwwroot", "Scripts", "WebSharper"), dts: false, strict: false },
  dts: { root: join(here, "..", "Web.TypeScript.Declarations", "wwwroot", "Scripts", "WebSharper"), dts: true, strict: true },
  // errors in the imported declarations are counted by dts, here only the consumer code counts
  consumer: { root: join(here, "..", "Web.TypeScript.Declarations", "consumer"), dts: false, strict: true, ownOnly: true },
};

function collect(dir, dts, files = []) {
  for (const f of readdirSync(dir)) {
    const p = join(dir, f);
    if (statSync(p).isDirectory()) {
      // Source/ holds copies of the .NET sources for source maps
      if (f !== "Source" && f !== "node_modules") collect(p, dts, files);
    }
    // the .ts output also has the declaration files of bindings (no generated .d.ts there), with the global types
    else if (dts ? f.endsWith(".d.ts") : f.endsWith(".ts")) files.push(p);
  }
  return files;
}

const slash = p => p.split("\\").join("/");

function check(name, { root, dts, strict, ownOnly }) {
  if (!existsSync(root)) throw new Error(`${root} not found: build the project in Release first (see README.md)`);
  const files = collect(root, dts);
  const program = ts.createProgram(files, {
    noEmit: true, strict, skipLibCheck: false, types: [],
    target: ts.ScriptTarget.ES2022, module: ts.ModuleKind.ESNext, moduleResolution: ts.ModuleResolutionKind.Bundler,
    lib: ["lib.es2023.d.ts", "lib.dom.d.ts", "lib.dom.iterable.d.ts"], allowImportingTsExtensions: true,
  });
  const perFile = {};
  const errors = [];
  for (const d of ts.getPreEmitDiagnostics(program)) {
    const file = d.file ? slash(relative(root, d.file.fileName)) : "<global>";
    if (ownOnly && file.startsWith("../")) continue;
    perFile[file] = (perFile[file] ?? 0) + 1;
    // the column helps on the long lines of generated code
    const pos = d.file ? d.file.getLineAndCharacterOfPosition(d.start ?? 0) : { line: -1, character: -1 };
    errors.push(`${file}(${pos.line + 1},${pos.character + 1}) TS${d.code}: ${ts.flattenDiagnosticMessageText(d.messageText, " ").slice(0, 300)}`);
  }
  const total = errors.length;
  console.log(`${name}: ${files.length} files, ${total} errors in ${Object.keys(perFile).length} files (strict: ${strict})`);
  if (list) console.log("  " + errors.join("\n  "));
  // sorted keys keep baseline.json diffs stable
  return Object.fromEntries(Object.entries(perFile).sort(([a], [b]) => a < b ? -1 : a > b ? 1 : 0));
}

const results = {};
for (const [name, c] of Object.entries(corpora)) results[name] = check(name, c);

const baselinePath = join(here, "baseline.json");
if (update) {
  writeFileSync(baselinePath, JSON.stringify(results, null, 2) + "\n");
  console.log(`Wrote ${baselinePath}`);
  process.exit(0);
}

const baseline = existsSync(baselinePath) ? JSON.parse(readFileSync(baselinePath, "utf8")) : {};
const regressions = [], improved = [];
for (const [name, perFile] of Object.entries(results)) {
  const base = baseline[name] ?? {};
  for (const [file, n] of Object.entries(perFile)) {
    const b = base[file] ?? 0;
    if (n > b) regressions.push(`${name} ${file}: ${b} -> ${n}`);
    else if (n < b) improved.push(`${name} ${file}: ${b} -> ${n}`);
  }
  for (const [file, b] of Object.entries(base))
    if (!(file in perFile)) improved.push(`${name} ${file}: ${b} -> 0`);
}

const report = (title, xs) => { if (xs.length) console.log(`\n${title} (${xs.length}):\n  ` + xs.join("\n  ")); };
report("Improved — run `node check.mjs --update` and commit baseline.json", improved);
report("REGRESSIONS — `node check.mjs --list` prints the errors", regressions);

process.exit(regressions.length ? 1 : 0);
