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

// TypeScript output check: type-checks what WebSharper generates for the test assemblies, fails on any error.
// The compiler settings and files of each check are in its tsconfig.json:
//
//   ts        tsconfig.json: the .ts output of this project (wwwroot/Scripts/WebSharper)
//   dts       ../Web.TypeScript.Declarations/tsconfig.json: the .d.ts output of the same assemblies, `strict`, as a
//             consumer would use them
//   consumer  ../Web.TypeScript.Declarations/consumer/tsconfig.json: TypeScript using those declarations, `strict`
//   library   ../Web.TypeScript.Library/tsconfig.json: the .ts output of a javascriptExport library (build/), with
//             TypeScript using it through index.ts
//   bundle    ../WebSharper.SPA.Tests/tsconfig.json: the .ts output of a bundle (SPA) project (build/)
//   smallbundle  ../Web.TypeScript.Bundle/tsconfig.json: the same for a bundle with a small part of the standard library
//   fsconformance, csconformance  ../WebSharper.FSharp.Conformance/Js/tsconfig.json and
//             ../WebSharper.CSharp.Conformance/Ts/tsconfig.json: the .ts output of the conformance cases
//   librarydts ../WebSharper.Library.Tests/tsconfig.json: the .d.ts output of a javascriptExport library, `strict`
//
//   node check.mjs            print the number of errors per file, fail when there are any
//   node check.mjs --list     also print every error
//
// Build Web.TypeScript, Web.TypeScript.Declarations, Web.TypeScript.Library, Web.TypeScript.Bundle, WebSharper.SPA.Tests,
// WebSharper.Library.Tests and the two conformance projects first (Release, part of WebSharper.sln), and run
// `npm install` in the repository root for `typescript`. See README.md.

import { existsSync } from "node:fs";
import { dirname, join, relative } from "node:path";
import { fileURLToPath } from "node:url";

const here = dirname(fileURLToPath(import.meta.url));
const list = process.argv.includes("--list");

const ts = (await import("typescript")).default;

const decls = join(here, "..", "Web.TypeScript.Declarations");
const corpora = {
  ts: { config: join(here, "tsconfig.json"), root: join(here, "wwwroot", "Scripts", "WebSharper") },
  dts: { config: join(decls, "tsconfig.json"), root: join(decls, "wwwroot", "Scripts", "WebSharper") },
  // errors in the imported declarations are counted by dts, here only the consumer code counts
  consumer: { config: join(decls, "consumer", "tsconfig.json"), root: join(decls, "consumer"), ownOnly: true },
  library: { config: join(here, "..", "Web.TypeScript.Library", "tsconfig.json"), root: join(here, "..", "Web.TypeScript.Library", "build") },
  bundle: { config: join(here, "..", "WebSharper.SPA.Tests", "tsconfig.json"), root: join(here, "..", "WebSharper.SPA.Tests", "build") },
  smallbundle: { config: join(here, "..", "Web.TypeScript.Bundle", "tsconfig.json"), root: join(here, "..", "Web.TypeScript.Bundle", "build") },
  fsconformance: { config: join(here, "..", "WebSharper.FSharp.Conformance", "Js", "tsconfig.json"), root: join(here, "..", "WebSharper.FSharp.Conformance", "Js", "build") },
  csconformance: { config: join(here, "..", "WebSharper.CSharp.Conformance", "Ts", "tsconfig.json"), root: join(here, "..", "WebSharper.CSharp.Conformance", "Ts", "build") },
  librarydts: { config: join(here, "..", "WebSharper.Library.Tests", "tsconfig.json"), root: join(here, "..", "WebSharper.Library.Tests", "build") },
};

const slash = p => p.split("\\").join("/");
const message = d => ts.flattenDiagnosticMessageText(d.messageText, " ");

function check(name, { config, root, ownOnly }) {
  if (!existsSync(root)) throw new Error(`${root} not found: build the project in Release first (see README.md)`);
  const host = { ...ts.sys, onUnRecoverableConfigFileDiagnostic: d => { throw new Error(message(d)); } };
  const parsed = ts.getParsedCommandLineOfConfigFile(config, {}, host);
  if (parsed.errors.length) throw new Error(parsed.errors.map(message).join("\n"));
  const files = parsed.fileNames;
  const program = ts.createProgram(files, parsed.options);
  const perFile = {};
  const errors = [];
  for (const d of ts.getPreEmitDiagnostics(program)) {
    const file = d.file ? slash(relative(root, d.file.fileName)) : "<global>";
    if (ownOnly && file.startsWith("../")) continue;
    perFile[file] = (perFile[file] ?? 0) + 1;
    // the column helps on the long lines of generated code
    const pos = d.file ? d.file.getLineAndCharacterOfPosition(d.start ?? 0) : { line: -1, character: -1 };
    errors.push(`${file}(${pos.line + 1},${pos.character + 1}) TS${d.code}: ${message(d).slice(0, 300)}`);
  }
  const total = errors.length;
  console.log(`${name}: ${files.length} files, ${total} errors in ${Object.keys(perFile).length} files (strict: ${!!parsed.options.strict})`);
  if (list) console.log("  " + errors.join("\n  "));
  return Object.fromEntries(Object.entries(perFile).sort(([a], [b]) => a < b ? -1 : a > b ? 1 : 0));
}

let failed = false;
for (const [name, c] of Object.entries(corpora)) {
  const perFile = check(name, c);
  for (const [file, n] of Object.entries(perFile)) {
    console.log(`  ${file}: ${n}`);
    failed = true;
  }
}
if (failed) console.log("\nThe generated TypeScript has errors, `node check.mjs --list` prints them.");
process.exit(failed ? 1 : 0);
