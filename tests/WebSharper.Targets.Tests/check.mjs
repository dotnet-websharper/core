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

// Tests of the clean and rebuild steps of WebSharper.FSharp.targets and WebSharper.CSharp.targets (msbuild/):
// builds small projects with the Release compiler of this repository, and checks the files on disk.
//
//   node check.mjs              all tests, several at a time
//   node check.mjs web          tests with "web" in their name
//   node check.mjs --booster    compile F# with the booster service instead of standalone
//   node check.mjs --keep       keep the projects in ./work
//
// Needs the output of `build.cmd WS-BuildRelease`.

import { execFile } from "node:child_process";
import * as fs from "node:fs";
import * as os from "node:os";
import * as path from "node:path";
import { fileURLToPath } from "node:url";
import * as http from "node:http";
import assert from "node:assert/strict";

const here = path.dirname(fileURLToPath(import.meta.url));
const root = path.resolve(here, "../..");
const release = path.join(root, "build/Release");
const work = path.join(here, "work");
const args = process.argv.slice(2);
const filters = args.filter(a => !a.startsWith("--"));
const booster = args.includes("--booster");
const parallel = Math.max(2, Math.min(8, os.availableParallelism() >> 1));

const langs = {
  fs: { proj: "fsproj", targets: "FSharp", tool: "FSharp/net11.0/wsfsc.dll", task: "FSharp/netstandard2.0/WebSharper.MSBuild.FSharp.dll" },
  cs: { proj: "csproj", targets: "CSharp", tool: "CSharp/net11.0/wscsc.dll", task: "CSharp/netstandard2.0/WebSharper.MSBuild.CSharp.dll" },
};

const references =
  ["Core", "Core.JavaScript", "JavaScript", "StdLib", "Web", "Sitelets", "InterfaceGenerator"]
    .map(n => `    <Reference Include="${release}/netstandard2.0/WebSharper.${n}.dll" />`).join("\n");

function projectFile(lang, { sdk = "Microsoft.NET.Sdk", frameworks = "net11.0", props = "", items = "", sources, defaultTask = false }) {
  const l = langs[lang];
  const multi = frameworks.includes(";") ? "s" : "";
  return `<Project Sdk="${sdk}">
  <Import Project="${root}/msbuild/WebSharper.${l.targets}.props" />
  <PropertyGroup>
    <TargetFramework${multi}>${frameworks}</TargetFramework${multi}>
    <EnableDefaultCompileItems>false</EnableDefaultCompileItems>
    <WebSharperToolPath>${release}/${l.tool}</WebSharperToolPath>
    ${defaultTask ? "" : `<WebSharperTaskAssembly>${release}/${l.task}</WebSharperTaskAssembly>`}
    <WebSharperStandalone>${booster ? "False" : "True"}</WebSharperStandalone>
    <LangVersion>latest</LangVersion>
    <GenerateDocumentationFile>false</GenerateDocumentationFile>
    ${props}
  </PropertyGroup>
  <ItemGroup>
${sources.map(s => `    <Compile Include="${s}" />`).join("\n")}
${references}
    ${items}
  </ItemGroup>
  <Import Project="${root}/msbuild/WebSharper.${l.targets}.targets" />
</Project>
`;
}

const client = {
  fs: `namespace App
open WebSharper
open WebSharper.JavaScript
[<JavaScript>]
module Client =
    let Hello (name: string) = Console.Log("Hello " + name)
`,
  cs: `using WebSharper;
using WebSharper.JavaScript;
namespace App;
[JavaScript, JavaScriptExport]
public static class Client { public static void Hello(string name) => Console.Log("Hello " + name); }
`,
};

const spa = {
  fs: `module App.Main
open WebSharper
[<SPAEntryPoint; JavaScript>]
let Main () = App.Client.Hello "SPA"
`,
  cs: `using WebSharper;
namespace App;
[JavaScript]
public static class Program { [SPAEntryPoint] public static void Main() => Client.Hello("SPA"); }
`,
};

// an entry point without code: its bundle has no source positions, so no source map
const emptySpa = {
  fs: `module App.Main
open WebSharper
[<SPAEntryPoint; JavaScript>]
let Main () = ()
`,
  cs: `using WebSharper;
namespace App;
[JavaScript]
public static class Program { [SPAEntryPoint] public static void Main() { } }
`,
};

const site = {
  fs: `module App.Site
open WebSharper
open WebSharper.Sitelets
type Site() =
    interface IWebsite<string> with
        member this.Sitelet = Sitelet.Content "/home" "home" (fun _ -> Content.Text "home")
        member this.Actions = [ "home" ]
[<assembly: Website(typeof<Site>)>]
do ()
[<EntryPoint>]
let main _ = 0
`,
  cs: `using System.Collections.Generic;
using WebSharper.Sitelets;
[assembly: Website(typeof(App.Site))]
namespace App;
public class Site : IWebsite<object>
{
    public IEnumerable<object> Actions => new object[] { "/home" };
    public Sitelet<object> Sitelet => new SiteletBuilder().With("/home", ctx => Content.Text("home")).Install();
}
public static class Program { public static int Main() => 0; }
`,
};

/** All files under a folder, as relative paths with forward slashes. */
function files(dir, prefix = "") {
  if (!fs.existsSync(dir)) return [];
  return fs.readdirSync(dir, { withFileTypes: true }).flatMap(e =>
    e.isDirectory() ? files(path.join(dir, e.name), prefix + e.name + "/") : [prefix + e.name]).sort();
}

function folders(dir, prefix = "") {
  return fs.readdirSync(dir, { withFileTypes: true }).filter(e => e.isDirectory())
    .flatMap(e => [prefix + e.name, ...folders(path.join(dir, e.name), prefix + e.name + "/")]).sort();
}

class Project {
  constructor(name, lang, contents, project) {
    this.lang = lang;
    this.dir = path.join(work, name);
    for (const [f, text] of Object.entries(contents)) this.write(f, text);
    this.configure(project);
    // keeps the settings of this repository out
    for (const f of ["Directory.Build.props", "Directory.Build.targets", "Directory.Packages.props"]) this.write(f, "<Project />\n");
    this.initial = files(this.dir);
    this.initialFolders = folders(this.dir);
  }
  path(f) { return path.join(this.dir, f); }
  exists(f) { return fs.existsSync(this.path(f)); }
  read(f) { return fs.readFileSync(this.path(f), "utf8"); }
  write(f, text) { fs.mkdirSync(path.dirname(this.path(f)), { recursive: true }); fs.writeFileSync(this.path(f), text); }
  configure(project) { this.project = project; this.write(`App.${langs[this.lang].proj}`, projectFile(this.lang, project)); }
  /** Runs dotnet in the project folder. */
  dotnet(...args) {
    return new Promise((resolve, reject) =>
      execFile("dotnet", [...args, "-nologo", "-v:n"], { cwd: this.dir, maxBuffer: 1 << 28, env: { ...process.env, MSBUILDDISABLENODEREUSE: "1" } }, (err, stdout, stderr) =>
        err ? reject(new Error(`dotnet ${args.join(" ")} failed\n${(stdout + stderr).split("\n").filter(l => /error/i.test(l)).slice(0, 10).join("\n") || stdout.slice(-3000)}`)) : resolve(stdout)));
  }
  build(config = "Debug", ...args) { return this.dotnet("build", "-c", config, ...args); }
  clean(config = "Debug", ...args) { return this.dotnet("clean", "-c", config, ...args); }
  /** Output files outside obj and bin/<Configuration>. */
  outputs() {
    return files(this.dir).filter(f => !this.initial.includes(f) && !/^(obj\/|bin\/(Debug|Release)\/)/.test(f));
  }
  /** Nothing is left that WebSharper wrote. */
  assertClean() {
    assert.deepEqual(this.outputs(), [], "files left by clean");
    assert.deepEqual(files(this.dir).filter(f => /^(obj|bin)\//.test(f) && /websharper|\.failed$/i.test(f)), [], "files left in obj and bin");
    assert.deepEqual(folders(this.dir).filter(f => !this.initialFolders.includes(f) && !/^(obj|bin)(\/|$)/.test(f)), [], "folders left by clean");
    assert.deepEqual(this.initial.filter(f => !this.exists(f)), [], "deleted source files");
  }
}

function clientSources(lang, ...more) {
  return [`Client.${lang}`, ...more];
}

async function emptySourceMap(name, lang, main, config, bundle) {
  const p = new Project(name, lang, {
    [`Main.${lang}`]: main[lang], "wsconfig.json": JSON.stringify({ ...config, sourceMap: true }),
  }, { sdk: config.project === "web" ? "Microsoft.NET.Sdk.Web" : undefined, sources: [`Main.${lang}`] });
  await p.build();
  const outputs = p.outputs();
  assert(outputs.length > 0, "outputs");
  if (bundle) assert(outputs.includes(bundle) && !outputs.includes(bundle + ".map"), `${bundle} without a source map: ${outputs}`);
  for (const f of outputs.filter(f => /\.jsx?$/.test(f))) {
    const map = /^\/\/# sourceMappingURL=(.*?)\r?$/m.exec(p.read(f));
    if (map) assert(p.exists(path.join(path.dirname(f), map[1])), `${map[1]}, the source map of ${f}`);
  }
  await p.clean();
  p.assertClean();
}

const tests = {
  // the outputs of both configurations are in wwwroot, next to the static files of the project
  async web(name, lang) {
    const p = new Project(name, lang, {
      [`Client.${lang}`]: client[lang], [`Site.${lang}`]: site[lang],
      "wsconfig.json": `{ "project": "web", "outputDir": "wwwroot", "sourceMap": true }`,
      "wwwroot/user.js": "// by the user", "wwwroot/Scripts/user.js": "// by the user",
      "assets/copied.css": "a {}", "extra.files": "assets/*.css\n",
      // newer than the file of the same name that extra.files would copy there
      "assets/edited.css": "a {}", "wwwroot/assets/edited.css": "b {}",
    }, { sdk: "Microsoft.NET.Sdk.Web", sources: clientSources(lang, `Site.${lang}`) });
    fs.utimesSync(p.path("assets/edited.css"), new Date(2020, 1, 1), new Date(2020, 1, 1));
    await p.build();
    // the log is not published
    const outputs = p.outputs().filter(f => f !== "websharper.log");
    assert(outputs.includes("wwwroot/assets/copied.css"), "extra.files copy");
    assert(outputs.some(f => f.startsWith("wwwroot/Scripts/WebSharper/App/")), "scripts of the project");
    await p.clean();
    p.assertClean();

    // rebuild has the deleted files among its items
    await p.build();
    await p.build("Debug", "-t:Rebuild");
    assert.deepEqual(p.outputs().filter(f => f !== "websharper.log"), outputs, "outputs after a rebuild");
    await p.build("Release", "-t:Rebuild");
    await p.clean("Debug");
    await p.clean("Release");
    p.assertClean();

    await p.dotnet("publish", "-c", "Release", "-o", "obj/published");
    const published = files(p.path("obj/published/wwwroot"));
    for (const f of [...outputs, "wwwroot/user.js"].map(f => f.replace("wwwroot/", "")))
      assert(published.includes(f), `${f} is published after a clean`);
    // deleted and written again in one MSBuild call
    fs.rmSync(p.path("obj/published"), { recursive: true });
    await p.build("Release", "-t:Rebuild;Publish", "-p:PublishDir=obj/published/");
    for (const f of outputs.map(f => f.replace("wwwroot/", "")))
      assert(files(p.path("obj/published/wwwroot")).includes(f), `${f} is published after a rebuild`);
  },

  // "sourceMap" with nothing to map: no client code on the pages, or an empty entry point
  async "empty-source-map-web"(name, lang) {
    await emptySourceMap(name, lang, site, { project: "web", outputDir: "wwwroot", preBundle: true }, "wwwroot/Scripts/WebSharper/App/all.js");
  },
  async "empty-source-map-html"(name, lang) {
    await emptySourceMap(name, lang, site, { project: "html", outputDir: "bin/html" });
  },
  async "empty-source-map-spa"(name, lang) {
    await emptySourceMap(name, lang, emptySpa, { project: "bundleonly", outputDir: "build" }, "build/App.js");
  },

  // files that another tool writes from the output of WebSharper
  async "clean-folder"(name, lang) {
    const p = new Project(name, lang, {
      [`Client.${lang}`]: client[lang], [`Main.${lang}`]: spa[lang],
      "wsconfig.json": `{ "project": "bundleonly", "outputDir": "build" }`, "wwwroot/user.js": "// by the user",
    }, {
      sdk: "Microsoft.NET.Sdk.Web", sources: clientSources(lang, `Main.${lang}`),
      items: `<WebSharperCleanFolder Include="wwwroot/Scripts;." />`,
    });
    await p.build();
    const bundle = () => { p.write("wwwroot/Scripts/App.js", "// bundle"); p.write("wwwroot/Scripts/workers/worker.js", "// bundle"); };
    bundle();
    await p.build("Debug", "-t:Rebuild");
    assert(!p.exists("wwwroot/Scripts") && p.exists("build/App.js"), "bundles after a rebuild");
    bundle();
    assert.match(await p.clean(), /contains the project/);
    p.assertClean();
  },

  async spa(name, lang) {
    const p = new Project(name, lang, {
      [`Client.${lang}`]: client[lang], [`Main.${lang}`]: spa[lang],
      "wsconfig.json": `{ "project": "bundleonly", "outputDir": "build", "jsOutput": "dist/app.js", "minJsOutput": "dist/app.min.js", "sourceMap": true }`,
    }, { sources: clientSources(lang, `Main.${lang}`) });
    await p.build();
    const outputs = p.outputs();
    for (const f of ["build/App.js", "build/App.js.map", "dist/app.js", "dist/app.min.js"]) assert(outputs.includes(f), f);
    assert(outputs.some(f => f.startsWith("build/Source/")), "sources for the source map");
    await p.clean();
    p.assertClean();
    await p.build();
    await p.build("Debug", "-t:Rebuild");
    assert.deepEqual(p.outputs(), outputs, "outputs after a rebuild");
  },

  // #1774 F# embeds its signature data in a resource that ends with the assembly name, here with the extension of a script
  async "assembly-named-ts"(name, lang) {
    const p = new Project(name, lang, {
      [`Client.${lang}`]: client[lang], [`Site.${lang}`]: site[lang],
      "wsconfig.json": `{ "project": "web", "outputDir": "wwwroot", "ts": true }`,
    }, { sdk: "Microsoft.NET.Sdk.Web", sources: clientSources(lang, `Site.${lang}`), props: "<AssemblyName>ts</AssemblyName>" });
    await p.build();
    assert(p.outputs().some(f => /^wwwroot\/Scripts\/WebSharper\/ts\/.*\.ts$/.test(f)), `TypeScript output: ${p.outputs()}`);
    await p.clean();
    p.assertClean();
  },

  // #1560 an SPA project that references another one gets the extra.files that the other's code imports
  async "spa-reference"(name, lang) {
    const png = Buffer.from([0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a, 0xff, 0xfe, 0x00, 0x80]);
    const other = new Project(name + "-other", lang, {
      [`Main.${lang}`]: {
        fs: `module Other.Program
open WebSharper
open WebSharper.JavaScript
[<JavaScript>]
let Hello () = JS.Import<string -> string>("hello", "./js/hello.mjs") "SPA"
[<SPAEntryPoint; JavaScript>]
let Main () = Console.Log("other")
`,
        cs: `using WebSharper;
using WebSharper.JavaScript;
namespace Other;
[JavaScript]
public static class Program {
  public static string Hello() => JS.Import<System.Func<string, string>>("hello", "./js/hello.mjs")("SPA");
  [SPAEntryPoint] public static void Main() => Console.Log("other");
}
`,
      }[lang],
      "js/hello.mjs": `export const hello = name => "Hello " + name;\n`,
      "extra.files": "js/*.mjs\n{img/*.png}\n",
      "wsconfig.json": `{ "project": "spa", "outputDir": "build" }`,
    }, { sources: [`Main.${lang}`], props: "<AssemblyName>Other</AssemblyName>" });
    fs.mkdirSync(other.path("img"));
    fs.writeFileSync(other.path("img/logo.png"), png);
    await other.build();
    for (const f of ["build/js/hello.mjs", "build/img/logo.png"]) assert(other.exists(f), `${f} of the referenced project`);
    const p = new Project(name, lang, {
      [`Main.${lang}`]: {
        fs: `module App.Main
open WebSharper
open WebSharper.JavaScript
[<SPAEntryPoint; JavaScript>]
let Main () = Console.Log(Other.Program.Hello())
`,
        cs: `using WebSharper;
using WebSharper.JavaScript;
namespace App;
[JavaScript]
public static class Program { [SPAEntryPoint] public static void Main() => Console.Log(Other.Program.Hello()); }
`,
      }[lang],
      "package.json": `{ "type": "module" }`,
      "wsconfig.json": `{ "project": "bundleonly", "outputDir": "build" }`,
    }, { sources: [`Main.${lang}`], items: `<Reference Include="${other.path("bin/Debug/net11.0/Other.dll")}" />` });
    await p.build();
    assert.deepEqual(await runNode(p, "build/App.js"), ["Hello SPA"]);
    assert(fs.readFileSync(p.path("build/Other/img/logo.png")).equals(png), "contents of the image");
    await p.clean();
    p.assertClean();
  },

  // .ts output next to the TypeScript code of the project, type-checked by the TypeScript package: the generated files are
  // among the TypeScriptCompile items of a rebuild
  async typescript(name, lang) {
    const p = new Project(name, lang, {
      [`Client.${lang}`]: client[lang], [`Site.${lang}`]: site[lang],
      "wsconfig.json": `{ "project": "web", "outputDir": "wwwroot", "ts": true, "preBundle": true, "sourceMap": true }`,
      "tsconfig.json": `{ "compilerOptions": { "incremental": true, "noEmit": true, "strict": false, "target": "ES2023", "module": "ESNext", "moduleResolution": "Bundler", "skipLibCheck": true } }`,
      "wwwroot/user.ts": "export const user: string = 'user';\n",
    }, {
      sdk: "Microsoft.NET.Sdk.Web", sources: clientSources(lang, `Site.${lang}`),
      items: `<PackageReference Include="Microsoft.TypeScript.MSBuild" Version="7.0.1" PrivateAssets="all" />`,
    });
    const outputs = () => p.outputs().filter(f => f !== "websharper.log");
    await p.build();
    const first = outputs();
    for (const f of ["App/all.ts", "WebSharper.Core.JavaScript/Runtime.ts"])
      assert(first.includes(`wwwroot/Scripts/WebSharper/${f}`), `${f}: ${first}`);
    assert(p.exists("obj/Debug/net11.0/App.websharper.tsconfig.json"), "type-checked");
    await p.clean();
    p.assertClean();
    await p.build();
    await p.build("Debug", "-t:Rebuild");
    assert.deepEqual(outputs(), first, "outputs after a rebuild");
    await p.build("Release");
    await p.clean("Debug");
    await p.clean("Release");
    p.assertClean();
  },

  // a bundle written as TypeScript
  async "typescript-spa"(name, lang) {
    const p = new Project(name, lang, {
      [`Client.${lang}`]: client[lang], [`Main.${lang}`]: spa[lang],
      "wsconfig.json": `{ "project": "bundleonly", "outputDir": "build", "ts": true }`,
    }, { sources: clientSources(lang, `Main.${lang}`) });
    await p.build();
    assert(p.outputs().includes("build/App.ts"), `bundle: ${p.outputs()}`);
    await p.clean();
    p.assertClean();
  },

  async html(name, lang) {
    const p = new Project(name, lang, {
      [`Client.${lang}`]: client[lang], [`Site.${lang}`]: site[lang],
      "wsconfig.json": `{ "project": "html", "outputDir": "bin/html" }`,
    }, { sources: clientSources(lang, `Site.${lang}`) });
    await p.build();
    assert(p.outputs().some(f => /^bin\/html\/.*home/.test(f)), "page");
    await p.clean();
    p.assertClean();
    assert(!p.exists("bin/html"), "bin/html is deleted");
  },

  // #1068 links without the .html extension
  async "html-link-extension"(name, lang) {
    const pages = {
      fs: site.fs.replace(`Sitelet.Content "/home" "home" (fun _ -> Content.Text "home")`,
        `Sitelet.Sum [ for url, page in [ "/", "root"; "/docs/index", "docs"; "/docs/page", "page" ] -> Sitelet.Content url page (fun ctx -> Content.Text(ctx.Link "root" + " " + ctx.Link "docs" + " " + ctx.Link "page") |> Content.WithContentType "text/html") ]`)
        .replace(`[ "home" ]`, `[ "root"; "docs"; "page" ]`),
      cs: site.cs.replace(`{ "/home" }`, `{ "/", "/docs/index", "/docs/page" }`)
        .replace(`.With("/home", ctx => Content.Text("home"))`, ["/", "/docs/index", "/docs/page"]
          .map(url => `.With("${url}", ctx => Content.Text(ctx.Link("/") + " " + ctx.Link("/docs/index") + " " + ctx.Link("/docs/page")).WithContentType("text/html"))`).join("")),
    };
    const p = new Project(name, lang, {
      [`Client.${lang}`]: client[lang], [`Site.${lang}`]: pages[lang],
      "wsconfig.json": `{ "project": "html", "outputDir": "bin/html", "release": { "staticLinkExtension": "" } }`,
    }, { sources: clientSources(lang, `Site.${lang}`) });
    await p.build();
    const read = f => fs.readFileSync(p.path(f), "utf8").trim();
    assert.equal(read("bin/html/index.html"), "./index.html ./docs/index.html ./docs/page.html");
    assert.equal(read("bin/html/docs/page.html"), "../index.html ../docs/index.html ../docs/page.html");
    await p.build("Release");
    assert.equal(read("bin/html/index.html"), "./ ./docs/ ./docs/page");
    assert.equal(read("bin/html/docs/page.html"), "../ ../docs/ ../docs/page");
  },

  async "library-multi-target"(name, lang) {
    const p = new Project(name, lang, {
      [`Client.${lang}`]: client[lang],
      "wsconfig.json": `{ "project": "library", "jsOutput": "out/js" }`,
    }, { frameworks: "netstandard2.0;net11.0", sources: clientSources(lang) });
    await p.build();
    assert(p.outputs().some(f => f.startsWith("out/js/")), "jsOutput");
    assert(p.exists("obj/Debug/netstandard2.0/App.websharper") && p.exists("bin/Debug/net11.0/App.websharper"), "sidecar files");
    await p.clean("Debug", "-f", "net11.0");
    assert(p.exists("obj/Debug/netstandard2.0/App.websharper") && !p.exists("obj/Debug/net11.0/App.websharper"), "clean of one framework");
    await p.clean();
    p.assertClean();
    await p.build();
    assert(p.exists("bin/Debug/net11.0/App.websharper"), "sidecar after clean and build");
  },

  // resources downloaded from the web: a local server here
  async download(name, lang) {
    const server = http.createServer((_, res) => res.end("// downloaded")).listen(0, "127.0.0.1");
    await new Promise(resolve => server.once("listening", resolve));
    const url = `http://127.0.0.1:${server.address().port}/lib.js`;
    const resource = {
      fs: `namespace App\ntype Lib() =\n    inherit WebSharper.Core.Resources.BaseResource("${url}")\n`,
      cs: `namespace App;\npublic class Lib : WebSharper.Core.Resources.BaseResource { public Lib() : base("${url}") { } }\n`,
    };
    try {
      const p = new Project(name, lang, {
        [`Client.${lang}`]: client[lang], [`Lib.${lang}`]: resource[lang], [`Site.${lang}`]: site[lang],
        "wsconfig.json": `{ "project": "web", "outputDir": "wwwroot", "downloadResources": true }`,
      }, { sdk: "Microsoft.NET.Sdk.Web", sources: clientSources(lang, `Lib.${lang}`, `Site.${lang}`) });
      await p.build();
      assert(p.outputs().some(f => f.endsWith("/lib.js")), `downloaded file: ${p.outputs()}`);
      await p.clean();
      p.assertClean();
    } finally {
      server.close();
    }
  },

  // with "changeTracking", the output folder has changes made by the user
  async "change-tracking"(name, lang) {
    const p = new Project(name, lang, {
      [`Client.${lang}`]: client[lang],
      "wsconfig.json": `{ "project": "library", "javascriptExport": true, "dce": true, "outputDir": "build", "changeTracking": true }`,
    }, { sources: clientSources(lang) });
    await p.build();
    const file = p.outputs().find(f => /^build\/.*Client\.js$/.test(f));
    assert(file, `output: ${p.outputs()}`);
    p.write(file, "// by the user\n" + p.read(file));
    await p.clean();
    assert(p.read(file).startsWith("// by the user"), "change of the user after a clean");
    await p.build();
    assert(p.read(file).startsWith("// by the user"), "change of the user after a build");
  },

  // the files in obj are from a WebSharper version with another metadata format
  async "library-version-update"(name, lang) {
    const source = {
      fs: `module App.Lib
open WebSharper
open WebSharper.JavaScript
[<Import("addTen", "./helpers/lib.js")>]
let addTen (x: int) = X<int>
[<JavaScript>]
let Run x = addTen x + 1
`,
      cs: `using WebSharper;
namespace App;
[JavaScript]
public static class Lib {
  [Import("addTen", "./helpers/lib.js")] public static extern int AddTen(int x);
  public static int Run(int x) => AddTen(x) + 1;
}
`,
    };
    const p = new Project(name, lang, {
      [`Lib.${lang}`]: source[lang],
      "helpers/lib.js": "export function addTen(x) { return x + 10; }\n", "extra.files": "helpers/lib.js\n",
      "wsconfig.json": `{ "project": "library", "javascriptExport": true, "dce": true, "outputDir": "build" }`,
    }, { sources: [`Lib.${lang}`] });
    await p.build();
    const sidecar = p.path("obj/Debug/net11.0/App.websharper");
    const data = fs.readFileSync(sidecar);
    data[4 + data[4]] ^= 1; // the last character of the version, after a magic number and the length
    fs.writeFileSync(sidecar, data);
    p.write(`Lib.${lang}`, source[lang].replace("+ 1", "+ 2"));
    await p.build();
    assert(p.outputs().some(f => /^build\/.*Lib\.js$/.test(f) && / ?\+ ?2/.test(p.read(f))), `output: ${p.outputs()}`);
  },

  // System.Object is the base class of all classes: what it imports is added to every bundle that has a class
  async "library-base-class"(name, lang) {
    const source = {
      fs: `module App.Lib
open WebSharper
[<JavaScript>]
type Item() =
    member this.Name = "item"
`,
      cs: `using WebSharper;
namespace App;
[JavaScript]
public class Item { public string Name => "item"; }
`,
    };
    const p = new Project(name, lang, {
      [`Lib.${lang}`]: source[lang],
      "wsconfig.json": `{ "project": "library", "javascriptExport": true, "outputDir": "build" }`,
    }, { sources: [`Lib.${lang}`] });
    await p.build();
    const modules = new Set();
    const visit = f => {
      if (modules.has(f)) return;
      modules.add(f);
      for (const m of p.read(f).matchAll(/^import .* from "(\.[^"]*)"/gm)) visit(path.posix.join(path.posix.dirname(f), m[1]));
    };
    visit(p.outputs().find(f => /^build\/.*Item\.js$/.test(f)));
    assert([...modules].some(f => /System\.Object\.js$/.test(f)), `no base class: ${[...modules]}`);
    assert(modules.size <= 5, `${modules.size} modules imported: ${[...modules]}`);
  },

  // files the clean must not delete, and files of earlier compilations
  async "user-files"(name, lang) {
    const other = `Other.${lang}`;
    const text = client[lang].replace(/Client/g, "Other");
    const project = { sources: clientSources(lang, other) };
    const p = new Project(name, lang, {
      [`Client.${lang}`]: client[lang], [other]: text,
      "wsconfig.json": `{ "project": "library", "jsOutput": "out", "outputDir": "." , "dce": false }`,
      // the source of the copy is its destination too
      "keep.css": "a {}", "extra.files": "keep.css\n",
    }, project);
    await p.build();
    const first = p.outputs();
    const written = first.filter(f => /Other/.test(f) && f.startsWith("out/"));
    assert(written.length > 0, `output for ${other}: ${first}`);
    // the outputs of a removed source file are not written anymore
    p.configure({ sources: clientSources(lang) });
    await p.build();
    assert(p.exists(written[0]), "output of the earlier compilation");
    assert(p.read("obj/Debug/net11.0/App.websharper.oldfiles").includes(path.basename(written[0])));
    const copy = path.join(work, name + "-copy");
    fs.cpSync(p.dir, copy, { recursive: true });
    await p.clean();
    p.assertClean();

    // the user has their own file at a path that WebSharper wrote earlier
    p.configure(project);
    await p.build();
    p.configure({ sources: clientSources(lang) });
    p.write(written[0], "// by the user");
    fs.rmSync(p.path("out/App/App.Client.js"), { force: true }); // missing, so the project is compiled again
    await p.build();
    await p.clean();
    assert.equal(p.read(written[0]), "// by the user");
    fs.rmSync(p.path("out"), { recursive: true });

    // a copied project has the list of files of the original
    p.configure(project);
    await p.build();
    const outputs = files(p.dir);
    await new Promise((resolve, reject) => execFile("dotnet", ["clean", "-nologo"], { cwd: copy, env: { ...process.env, MSBUILDDISABLENODEREUSE: "1" } }, (e, out) => e ? reject(new Error(out)) : resolve()));
    assert.deepEqual(files(p.dir), outputs, "files of the original after a clean of its copy");

    // the list is missing; and WebSharper is turned off
    fs.rmSync(p.path("obj/Debug/net11.0/App.websharper.files"));
    await p.clean();
    await p.clean();
    await p.build();
    const all = p.outputs();
    await p.dotnet("build", "-t:Compile", "-p:DesignTimeBuild=true", "-p:SkipCompilerExecution=true", "-p:ProvideCommandLineArgs=true");
    assert.deepEqual(p.outputs(), all, "outputs after a design-time build");
    await p.clean("Debug", "-p:WebSharperRunCompiler=False");
    p.assertClean();
  },

  // Visual Studio loads projects with design-time builds: the targets have to be valid when WebSharper does not run
  async "design-time"(name, lang) {
    const p = new Project(name, lang, { [`Client.${lang}`]: client[lang] }, { sources: clientSources(lang), defaultTask: true });
    await p.dotnet("restore");
    await p.dotnet("msbuild", "-t:GetTargetPath", "-p:DesignTimeBuild=true");
    await p.dotnet("msbuild", "-t:GetTargetPath", "-p:WebSharperRunCompiler=False");
  },

  // the files written by a compilation that failed: the second page throws
  async failed(name, lang) {
    const second = {
      fs: site.fs.replace(`Sitelet.Content "/home" "home" (fun _ -> Content.Text "home")`,
        `Sitelet.Sum [ Sitelet.Content "/home" "home" (fun _ -> Content.Text "home"); Sitelet.Content "/second" "second" (fun _ -> failwith "no page") ]`)
        .replace(`[ "home" ]`, `[ "home"; "second" ]`),
      cs: site.cs.replace(`{ "/home" }`, `{ "/home", "/second" }`)
        .replace(`.Install()`, `.With("/second", ctx => Fail()).Install()`)
        .replace(`    public Sitelet`, `    static System.Threading.Tasks.Task<Content> Fail() => throw new System.Exception("no page");\n    public Sitelet`),
    };
    const p = new Project(name, lang, {
      [`Client.${lang}`]: client[lang], [`Site.${lang}`]: second[lang],
      "wsconfig.json": `{ "project": "html", "outputDir": "bin/html" }`,
    }, { sources: clientSources(lang, `Site.${lang}`) });
    await assert.rejects(p.build(), /no page/);
    assert(p.outputs().some(f => /home/.test(f)), `the first page is written: ${p.outputs()}`);
    await p.clean();
    p.assertClean();
  },
};

/** Runs a file of a project in Node: the lines that it logs. */
function runNode(p, f) {
  return new Promise((resolve, reject) =>
    execFile(process.execPath, [p.path(f)], { cwd: p.dir }, (err, stdout, stderr) =>
      err ? reject(new Error(`${f} failed\n${stderr.slice(0, 2000)}`)) : resolve(stdout.trim().split(/\r?\n/))));
}

/** Builds a single-file SPA from an entry point and runs it in Node: the lines that it logs. */
async function runSpa(name, lang, main, project = {}) {
  const p = new Project(name, lang, {
    [`Main.${lang}`]: main, "package.json": `{ "type": "module" }`,
    "wsconfig.json": `{ "project": "bundleonly", "outputDir": "build" }`,
  }, { sources: [`Main.${lang}`], ...project });
  await p.build();
  const lines = await runNode(p, "build/App.js");
  assert.deepEqual(await runNode(p, "build/App.min.js"), lines, "the minified bundle does the same");
  return lines;
}

/** Tests of the generated code that need a bundle of their own, to see what dead code elimination leaves out */
const bundleTests = {
  // #1561 #1564 the schema of wsconfig.json
  async "wsconfig-schema"() {
    const schema = JSON.parse(fs.readFileSync(path.join(root, "tools/wsconfig.schema.json"), "utf8"));
    const optional = schema.oneOf.filter(s => !(s.required ?? []).includes("project"));
    assert.deepEqual(optional.map(s => s.properties.project), [{ enum: ["library", "binding"] }],
      "without a project setting, only the library settings are valid");
    for (const { properties } of schema.oneOf) {
      const { project, $schema, debug, release, ...settings } = properties;
      for (const [name, section] of Object.entries({ debug, release })) {
        assert.deepEqual(section.properties, settings, `the settings of ${JSON.stringify(project)} can be set for ${name}`);
      }
      for (const setting of Object.keys(settings)) assert(schema.$defs[setting], `no definition of ${setting}`);
    }
  },
  // #1700 the list is only enumerated by comprehensions, which use an untyped runtime helper
  async "bundle-enumerate-fs"(name) {
    assert.deepEqual(await runSpa(name, "fs", `module App.Main
open WebSharper
open WebSharper.JavaScript
[<JavaScript>]
let show (xs: seq<int>) = [| for x in xs -> x + 1 |]
[<SPAEntryPoint; JavaScript>]
let Main () =
    Console.Log(show ([ 1; 2 ] @ [ 3 ]))
    Console.Log(show (System.Collections.Generic.HashSet [ 5 ]))
`), ["[ 2, 3, 4 ]", "[ 6 ]"]);
  },
  // #1279 the collections are only enumerated by JavaScript code, which the compiler does not know about
  async "bundle-enumerate-js-fs"(name) {
    assert.deepEqual(await runSpa(name, "fs", `module App.Main
open WebSharper
open WebSharper.JavaScript
[<JavaScript>]
type Numbers() =
    interface System.Collections.Generic.IEnumerable<int> with
        member this.GetEnumerator() = (seq { yield 7; yield 8 }).GetEnumerator()
        member this.GetEnumerator() = (seq { yield 7; yield 8 }).GetEnumerator() :> System.Collections.IEnumerator
[<Inline "Array.from($x)">]
let items (x: obj) = X<int[]>
[<SPAEntryPoint; JavaScript>]
let Main () =
    Console.Log(items [ 1; 2 ])
    Console.Log(items (Set.ofArray [| 4; 3 |]))
    Console.Log(items (System.Collections.Generic.HashSet<int>()))
    Console.Log(items (Numbers()))
`), ["[ 1, 2 ]", "[ 3, 4 ]", "[]", "[ 7, 8 ]"]);
  },
  // #1279 the items of a ParamArray argument are only read from JSON if the page calls the method with an array of the server
  async "inline-control-paramarray-fs"(name) {
    const p = new Project(name, "fs", {
      "Site.fs": `module App.Site
open System
open WebSharper
open WebSharper.Sitelets
[<JavaScript>]
type Item(text: string) =
    member this.Text = text
[<JavaScript>]
type Items(items: Item[]) =
    interface IControlBody with
        member this.ReplaceInDom node = node.TextContent <- items |> Array.map (fun i -> i.Text) |> String.concat ", "
[<JavaScript>]
type Widgets =
    static member Show([<ParamArray>] items: Item[]) = Items(Array.map id items)
type Site() =
    interface IWebsite<string> with
        member this.Sitelet =
            Sitelet.Sum [
                Sitelet.Content "/server" "server" (fun _ ->
                    let items = [| Item "a"; Item "b" |]
                    Content.Page(Bundle = "server", Body = [ new Web.InlineControl<_>(Widgets.Show items) ]))
                Sitelet.Content "/client" "client" (fun _ ->
                    Content.Page(Bundle = "client", Body = [ new Web.InlineControl<_>(Widgets.Show(Item "a", Item "b")) ]))
            ]
        member this.Actions = [ "server"; "client" ]
[<assembly: Website(typeof<Site>)>]
do ()
[<EntryPoint>]
let main _ = 0
`,
      "wsconfig.json": `{ "project": "web", "outputDir": "wwwroot", "preBundle": true }`,
    }, { sdk: "Microsoft.NET.Sdk.Web", sources: ["Site.fs"] });
    await p.build();
    const bundle = n => p.read(p.outputs().find(f => f.endsWith(`/${n}.js`)));
    assert.match(bundle("server"), /DecodeJson_Item/, "items of the server");
    assert.match(bundle("client"), /Show/, "the control is in the bundle");
    assert.doesNotMatch(bundle("client"), /DecodeJson/, "nothing is read from JSON");
  },
};

/** The names of the members of a proxy that the compiler warns about */
async function proxyWarnings(name, lang, main) {
  const p = new Project(name, lang, { [`Main.${lang}`]: main, "wsconfig.json": `{ "project": "library" }` }, { sources: [`Main.${lang}`] });
  const warnings = (await p.build()).matchAll(/Proxy member do not match any member signatures of target class .*? Current: \((\w+) :/g);
  return [...new Set([...warnings].map(m => m[1]))];
}

/** Tests of what the compiler reports */
Object.assign(bundleTests, {
  // #1775 no name conflicts for overriding and hiding a property
  async "override-auto-property-cs"(name) {
    const p = new Project(name, "cs", {
      "Main.cs": `using WebSharper;
namespace App;
[JavaScript] public class Base { public virtual int Value { get; set; } = 1; public int Hidden { get; set; } = 1; }
[JavaScript] public class Derived : Base { public override int Value { get; set; } = 2; }
[JavaScript] public class Hiding : Base { public new int Hidden { get; set; } = 2; }
`,
      "wsconfig.json": `{ "project": "library" }`,
    }, { sources: ["Main.cs"] });
    assert.doesNotMatch(await p.build(), /Instance member name conflict/);
  },

  async "import-ignored-cs"(name) {
    const p = new Project(name, "cs", {
      "Main.cs": `using WebSharper;
namespace App;
[JavaScript] public static class Main {
  [JavaScript, Import("translated", "./lib.js")] public static int Translated(int x) => x;
  [Import("imported", "./lib.js")] public static extern int Imported(int x);
}
`,
      "wsconfig.json": `{ "project": "library" }`,
    }, { sources: ["Main.cs"] });
    assert.deepEqual([...new Set([...(await p.build()).matchAll(/Main\.cs\((\d+),.*The Import attribute has no effect/g)].map(m => m[1]))], ["4"]);
  },

  async "import-ignored-fs"(name) {
    const p = new Project(name, "fs", {
      "Main.fs": `module App.Main
open WebSharper
open WebSharper.JavaScript
[<JavaScript; Import("translated", "./lib.js")>]
let translated (x: int) = x
[<Import("imported", "./lib.js")>]
let imported (x: int) = X<int>
[<JavaScript>]
let sum x = translated x + imported x
`,
      "wsconfig.json": `{ "project": "library" }`,
    }, { sources: ["Main.fs"] });
    assert.deepEqual([...new Set([...(await p.build()).matchAll(/Main\.fs\((\d+),.*The Import attribute has no effect/g)].map(m => m[1]))], ["5"]);
  },

  // #962 decimal and Complex are only supported by WebSharper.MathJS
  async "decimal-fs"(name) {
    const p = new Project(name, "fs", {
      "Main.fs": `module App.Main
open WebSharper
[<JavaScript>]
let sum (x: decimal) = x + 1M
[<JavaScript>]
let round (x: decimal) = System.Math.Round x
[<JavaScript>]
let complex () = System.Numerics.Complex(1., 2.)
`,
      "wsconfig.json": `{ "project": "library" }`,
    }, { sources: ["Main.fs"] });
    const errors = await p.build().then(() => "", e => e.message);
    for (const type of ["System.Decimal", "System.Numerics.Complex"]) {
      assert(errors.includes(`Reference the WebSharper.MathJS package to use ${type} in client-side code`), errors);
    }
  },

  // #1572 a bundleOnly project has no symbols and no documentation file, but only compiles again after changes
  async "bundleonly-incremental-fs"(name) {
    const config = project => `{ "project": "${project}", "outputDir": "build" }`;
    const p = new Project(name, "fs", { "Client.fs": client.fs, "Main.fs": spa.fs, "wsconfig.json": config("bundleonly") },
      { sources: clientSources("fs", "Main.fs"), props: "<GenerateDocumentationFile>true</GenerateDocumentationFile>" });
    const compiledAt = () => fs.statSync(p.path("obj/Debug/net11.0/App.websharper.files")).mtimeMs;
    await p.build();
    const first = compiledAt();
    await p.build();
    assert.equal(compiledAt(), first, "not compiled again without changes");
    p.write("Client.fs", client.fs + "\n");
    await p.build();
    assert.notEqual(compiledAt(), first, "compiled again after a change");
    p.write("wsconfig.json", config("spa"));
    await p.build();
    for (const f of ["App.pdb", "App.xml"]) assert(p.exists(`bin/Debug/net11.0/${f}`), `${f} of an spa project`);
    const spaTime = compiledAt();
    await p.build();
    assert.equal(compiledAt(), spaTime, "the spa project is not compiled again without changes");
  },

  // #1515 what an interface generator prints, also when the booster runs it (--booster)
  async "interface-generator-output"(name) {
    const p = new Project(name, "fs", {
      "Main.fs": `module App.Definition
open WebSharper.InterfaceGenerator
let Library =
    printfn "Generating %s" "App"
    printf "Without line end"
    Assembly [ Namespace "App" [ Class "Library" |+> Static [ "run" => T<unit> ^-> T<unit> ] ] ]
[<Sealed>]
type Extension() =
    interface IExtension with
        member this.Assembly = Library
[<assembly: Extension(typeof<Extension>)>]
do ()
`,
      "wsconfig.json": `{ "project": "extension" }`,
    }, { sources: ["Main.fs"], props: "<WebSharperLogImportance>High</WebSharperLogImportance>" });
    const output = (await p.build()).split(/\r?\n/).map(l => l.trim());
    for (const line of ["Generating App", "Without line end"]) assert(output.some(l => l.startsWith(line)), `no "${line}" in the output`);
  },

  // #774 a private member of a proxy can have the name of a public one of the proxied type
  async "warning-private-proxy-fs"(name) {
    assert.deepEqual(await proxyWarnings(name, "fs", `module App.Main
open WebSharper
[<Proxy(typeof<System.Version>); JavaScript>]
type internal VersionProxy() =
    member private this.Equals(x: int, y: int) = x = y
    member this.ToString(x: string) = x
[<Proxy(typeof<System.Random>); JavaScript>]
type RandomProxy() =
    member internal this.Next(x: string) = x
`), ["ToString"]);
  },

  async "warning-private-proxy-cs"(name) {
    assert.deepEqual(await proxyWarnings(name, "cs", `using WebSharper;
namespace App;
[Proxy(typeof(System.Version)), JavaScript]
class VersionProxy
{
    bool Equals(int x, int y) => x == y;
    internal int CompareTo(int x, int y) => x - y;
    public string ToString(string x) => x;
}
`), ["ToString"]);
  },
});

fs.rmSync(work, { recursive: true, force: true });
const runs = Object.entries(tests).flatMap(([name, test]) => Object.keys(langs).map(lang => ({ name: `${name}-${lang}`, lang, test })))
  .concat(Object.entries(bundleTests).map(([name, test]) => ({ name, test })))
  .filter(r => filters.length === 0 || filters.some(f => r.name.includes(f)));
let failed = 0;
async function worker() {
  for (let r; (r = runs.shift());) {
    const start = Date.now();
    try {
      await r.test(r.name, r.lang);
      console.log(`ok      ${r.name} (${Math.round((Date.now() - start) / 1000)} s)`);
    } catch (e) {
      failed++;
      console.log(`FAILED  ${r.name}: ${e.message}`);
    }
  }
}
await Promise.all(Array.from({ length: parallel }, worker));
if (failed === 0 && !args.includes("--keep")) {
  try {
    fs.rmSync(work, { recursive: true, force: true });
  } catch (e) {
    // the current folder of a running booster is the last project that it compiled
    console.log(`${work} is not deleted: ${e.message}`);
  }
}
console.log(failed === 0 ? "all targets tests passed" : `${failed} targets test(s) failed, see the projects in ${work}`);
process.exit(failed === 0 ? 0 : 1);
