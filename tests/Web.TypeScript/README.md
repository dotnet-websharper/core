# TypeScript output check

`Web.TypeScript` unpacks the WebSharper output of the core libraries and test assemblies as TypeScript (`.ts`, next
to the `.js`) into `wwwroot/Scripts/WebSharper`. `../Web.TypeScript.Declarations` unpacks the same assemblies as
JavaScript with TypeScript declarations (`.d.ts`). `../Web.TypeScript.Library` is a library for npm
(`javascriptExport`) with TypeScript output, written to its `build` folder. `check.mjs` type-checks them, and fails on
any error:

- `ts`: the `.ts` modules, not yet `strict`: the generated code compiles. With `preBundle` in `wsconfig.json`, they include the `.ts` prebundles of the site (`Web.TypeScript/*.ts`).
- `dts`: the `.d.ts` files, with `strict`, as a TypeScript consumer of a WebSharper library would use them.
- `consumer`: `../Web.TypeScript.Declarations/consumer/*.ts`, TypeScript code using the declarations of
  `tests/WebSharper.Tests/TypeScriptDeclarations.fs`, with `strict`. Each misuse that the declarations have to reject
  is marked with `// @ts-expect-error`.
- `library`: the `.ts` modules and `index.ts` of `../Web.TypeScript.Library/build`, and
  `../Web.TypeScript.Library/consumer.ts` importing from `index.ts`, not `strict` as `ts`.
- `bundle`: the `.ts` of the bundle (SPA) project `../WebSharper.SPA.Tests`, which runs most of the test assemblies,
  not `strict` as `ts`.
- `smallbundle`: the `.ts` of `../Web.TypeScript.Bundle`, a bundle with only a small part of the standard library.
- `fsconformance`, `csconformance`: the `.ts` modules of the cases of `../WebSharper.FSharp.Conformance` and
  `../WebSharper.CSharp.Conformance`, not `strict`.
- `librarydts`: the `.d.ts` files and `index.d.ts` of the npm package built by `../WebSharper.Library.Tests`, with
  `strict`.

The settings and files of each check are in a `tsconfig.json`: `tsconfig.json` here,
`../Web.TypeScript.Declarations/tsconfig.json`, `../Web.TypeScript.Declarations/consumer/tsconfig.json`,
`../Web.TypeScript.Library/tsconfig.json`, `../Web.TypeScript.Bundle/tsconfig.json`,
`../WebSharper.SPA.Tests/tsconfig.json` and `../WebSharper.Library.Tests/tsconfig.json`, which
extend the first one: ES2022, bundler module resolution, no `skipLibCheck`. Editors use them for the generated files
too, and `npx tsc -p <tsconfig.json>` from the repository root gives the same errors.

`external.d.ts` declares the modules that the tests import from npm or as assets.

All of them use TypeScript from the repository root (`npm install` there).

```sh
dotnet build tests/Web.TypeScript -c Release
dotnet build tests/Web.TypeScript.Declarations -c Release
dotnet build tests/Web.TypeScript.Library -c Release
dotnet build tests/Web.TypeScript.Bundle -c Release
dotnet build tests/WebSharper.Library.Tests -c Release
dotnet build tests/WebSharper.SPA.Tests -c Release
dotnet build tests/WebSharper.FSharp.Conformance/Js -c Release
dotnet build tests/WebSharper.CSharp.Conformance/Ts -c Release
cd tests/Web.TypeScript
node check.mjs            # the number of errors per file
node check.mjs --list     # also print every error
```

When a test needs code that TypeScript rejects, write it so that the generated code type-checks (for example a cast
with `As<'T>` or an `as` in inline JavaScript) rather than leaving an error.

`build.cmd RunTypeScriptCheckRelease` runs the check (part of `CI-Release`; skipped with `SKIP_CORE_TESTING`).
