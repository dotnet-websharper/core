# TypeScript output check

`Web.TypeScript` unpacks the WebSharper output of the core libraries and test assemblies as TypeScript (`.ts`) into
`wwwroot/Scripts/WebSharper`. `../Web.TypeScript.Declarations` unpacks the same assemblies as JavaScript with
TypeScript declarations (`.d.ts`). `check.mjs` type-checks both and compares the number of errors per file with
`baseline.json`:

- `ts`: the `.ts` modules, with default compiler settings. Goal: the generated code compiles.
- `dts`: the `.d.ts` files, with `strict`, as a TypeScript consumer of a WebSharper library would use them.
- `consumer`: `../Web.TypeScript.Declarations/consumer/*.ts`, TypeScript code using the declarations of
  `tests/WebSharper.Tests/TypeScriptDeclarations.fs`, with `strict`. It must have no errors: each misuse that the
  declarations have to reject is marked with `// @ts-expect-error`.

All three use TypeScript from the repository root (`npm install` there), ES2022, bundler module resolution and no
`skipLibCheck`.

```sh
dotnet build tests/Web.TypeScript -c Release
dotnet build tests/Web.TypeScript.Declarations -c Release
cd tests/Web.TypeScript
node check.mjs            # compare with baseline.json
node check.mjs --list     # also print every error
node check.mjs --update   # after a fix: rewrite baseline.json, commit it with the fix
```

`check.mjs` fails when a file has more errors than in the baseline, or when a file not in the baseline has errors.
Fewer errors only print a reminder to update the baseline, so it shows in the PR diff which files got better.

`build.cmd RunTypeScriptCheckRelease` runs the check (part of `CI-Release`; skipped with `SKIP_CORE_TESTING`).
