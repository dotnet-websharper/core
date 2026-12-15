# TypeScript output check

`Web.TypeScript` unpacks the WebSharper output of the core libraries and test assemblies as TypeScript (`.ts`) into
`wwwroot/Scripts/WebSharper`. `../Web.TypeScript.Declarations` unpacks the same assemblies as JavaScript with
TypeScript declarations (`.d.ts`). `check.mjs` type-checks both, and fails on any error:

- `ts`: the `.ts` modules, not yet `strict`: the generated code compiles.
- `dts`: the `.d.ts` files, with `strict`, as a TypeScript consumer of a WebSharper library would use them.
- `consumer`: `../Web.TypeScript.Declarations/consumer/*.ts`, TypeScript code using the declarations of
  `tests/WebSharper.Tests/TypeScriptDeclarations.fs`, with `strict`. Each misuse that the declarations have to reject
  is marked with `// @ts-expect-error`.

The settings and files of each check are in a `tsconfig.json`: `tsconfig.json` here,
`../Web.TypeScript.Declarations/tsconfig.json` and `../Web.TypeScript.Declarations/consumer/tsconfig.json`, which
extend the first one: ES2022, bundler module resolution, no `skipLibCheck`. Editors use them for the generated files
too, and `npx tsc -p <tsconfig.json>` from the repository root gives the same errors.

`external.d.ts` declares the modules that the tests import from npm or as assets.

All three use TypeScript from the repository root (`npm install` there).

```sh
dotnet build tests/Web.TypeScript -c Release
dotnet build tests/Web.TypeScript.Declarations -c Release
cd tests/Web.TypeScript
node check.mjs            # the number of errors per file
node check.mjs --list     # also print every error
```

When a test needs code that TypeScript rejects, write it so that the generated code type-checks (for example a cast
with `As<'T>` or an `as` in inline JavaScript) rather than leaving an error.

`build.cmd RunTypeScriptCheckRelease` runs the check (part of `CI-Release`; skipped with `SKIP_CORE_TESTING`).
