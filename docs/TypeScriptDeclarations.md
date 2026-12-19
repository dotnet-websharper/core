# WebSharper type declarations

WebSharper 9.1+ generates .d.ts type declaration files next to its .js output except for `html` project type, and `web` if `prebundle` is true.

## Create npm packages with TypeScript definitions included

This is how you can upgrade a WebSharper library project to produce code output for npm use.

* To `wsconfig.json`, add:
  ```json
  "javascriptExport": true,
  "dce": true,
  "outputDir": "build"
  ```
* Note: `.d.ts` file generation is now on by default, no need to specify it.
* Create an `assets` folder and run `npm init` there to set up a `package.json` file. Leave entry point on the default setting (`index.js`). We do this so that the `build` folder can be wiped on a clean safely.
* Add to your project file:
  ```xml
  <Target Name="CleanBuildDir" BeforeTargets="CoreCompile">
    <RemoveDir Directories="build" />
  </Target>
  
  <Target Name="CopyPackageJsonAndPack" AfterTargets="WebSharperCompile">
    <Copy SourceFiles="assets/package.json" DestinationFolder="build" />
    <Exec Command="npm pack" WorkingDirectory="build" />
  </Target>
  ```
* Build your project which now writes dead code eliminated output to `build` folder, then packages it into a `tgz` package with `npm`. You can test locally with `npm install PathToTgz`, and run `npm publish PathToTgz` when ready to push to the public registry.

## TypeScript modules

With the [`ts`](CompilerSettings.md#ts) setting (or the `WebSharperTypeScriptOutput` MSBuild property), WebSharper also writes each generated module as TypeScript (`.ts`), next to the `.js`, so that TypeScript code can import WebSharper code and a TypeScript build or bundler can type-check it. The `.ts` modules take the place of the generated `.d.ts` files. A `javascriptExport` library also gets an `index.ts` next to `index.js`.

The prebundles of a site (the [`preBundle`](CompilerSettings.md#prebundle) setting) are also written as `.ts` next to the `.js` prebundles, which the bundling step and the runtime use.

A `bundle` or `bundleOnly` project also gets its code as a single `.ts` file next to the `.js` bundle, and the declaration files of the bindings it uses in the folders next to it. It is for type-checking the project; the `.js` bundle is the one to run or to pass to a bundler.

The generated `.ts` compiles without errors with TypeScript's default settings, not yet with `strict`. As TypeScript also checks `.ts` files in `node_modules` (`skipLibCheck` only skips `.d.ts` files), an npm package for TypeScript users should ship the `.d.ts` declarations rather than the `.ts` modules.

### Types of bindings

A type of a WebSharper Interface Generator binding is written with the JavaScript name given to it in its definition. For TypeScript to know these types, embed a `.d.ts` file that declares them as global types in the binding project (`<EmbeddedResource Include="MyLibrary.d.ts" />`). It is unpacked next to the scripts of the binding. To refer to a type by another name, use `WithTSType` in its definition. A type with `Import` is imported from its module, which has to export a type of that name.

In a binding with no `.d.ts` file, types with no `WithTSType` or `Import` are written as `any`, except those named as a type of the JavaScript or DOM typings, for example `Promise` or `HTMLElement`.

## Type translations

- Numeric values except `int64` and `uint64` are translated to type `number`. Also `DateTime` and `TimeSpan` are translated to type `number`.
- The large numeric types as well as `bigint` is translated to type `bigint`.
- `string`, `char`, and `Guid`s are translated to type `string`.
- Both delegates and F# functions are translated to JavaScript functions.
- For `decimal` support, install the `WebSharper.MathJS` NuGet package as they are handled by `mathjs`. (No .d.ts support yet.)
- `System.Exception` is translated to type `Error`.
- Arrays and `System.Collections.Generic.List` as well as `Queue` and `Stack` are translated to a JavaScript type `T[]`.

### Structured types

- F# tuples and .NET `ValueTuple`s both get translated to TypeScript tuple (for example `[string, number]`).
- F# unions are translated to types with a `$` property for the union case tag, and `$0`, `$1` properties for the union fields. If the union type has no members, it will be translated to a plain object, typed as a union of an interface for each case. Functions are also created for constructing the union cases. If the union type has a member, then there will be a class also for the type and a combined type for the intersection of the cases and this class.
  F# code:
  ```fsharp
  [<JavaScript>]
  type PlainUnion = 
      | A of int 
      | B of string
  
  [<JavaScript>]
  type UnionWithMember = 
      | C of int 
      | D of string
      
      member this.Text = 
          match this with 
          | C x -> string x
          | D x -> x  
  ```
  TypeScript declaration output:
  ```typescript
  // File: WebSharper.Tests.PlainUnion.d.ts
  export function B(Item:string):PlainUnion
  export function A(Item:number):PlainUnion
  export interface A {
    readonly $:0;
    readonly $0:number;
  }
  export interface B {
    readonly $:1;
    readonly $0:string;
  }
  export type PlainUnion = (A | B)
  
  // File: WebSharper.Tests.UnionWithMember.d.ts
  export interface C {
    readonly $:0;
    readonly $0:number;
  }
  export interface D {
    readonly $:1;
    readonly $0:string;
  }
  export type UnionWithMember_T = (UnionWithMember & (C | D))
  export default class UnionWithMember {
    static D(Item:string):UnionWithMember_T
    static C(Item:number):UnionWithMember_T
    get Text():string
  }
  ```
- F# records are similarly translated to plain objects or classes. A record constructor function or static member `New` is emitted. Fields that are not `mutable` are `readonly`.
  F# code:
  ```fsharp
  [<JavaScript>]
  type PlainRecord = 
      {
          A: int
          B: int
      }
  
  [<JavaScript>]
  type RecordWithMember = 
      {
          C: int
          D: int
      }
    
      member this.Total = 
          this.C + this.D
  ```
  TypeScript declaration output:
  ```typescript
  // File: WebSharper.Tests.PlainRecord.d.ts
  export function New(A:number, B:number):PlainRecord
  export default interface PlainRecord {
    readonly A:number;
    readonly B:number;
  }
  
  // File: WebSharper.Tests.RecordWithMember.d.ts
  export default class RecordWithMember {
    readonly C:number;
    readonly D:number;
    get Total():number
    static New(C:number, D:number):RecordWithMember
  }
  ```

### Objects

Classes are translated to JavaScript classes. If there are multiple constructors in .NET, the JavaScript constructor takes the name of the constructor as a first string argument to disambiguate. For TypeScript, such a class has a static factory method for each public constructor, named `New`, `New_1`, ... in declaration order, or by the `Name` attribute on the constructor. The constructor signatures taking the name are `protected`: subclasses call them, TypeScript code creates objects with the factories.

F# code:
```fsharp
[<JavaScript>]
type BaseClass(x) =
    let mutable x = x
    new() = BaseClass(0)
    member this.X = x
    [<Name "Incr_i">]
    member this.Incr(i) = x <- x + i
    abstract Incr: unit -> unit
    default this.Incr() = this.Incr(1)

[<JavaScript>]
type SubClass(x) =
    inherit BaseClass(x)
    override this.Incr() = base.Incr(2)
```
TypeScript declaration output:
```typescript
// File: WebSharper.Tests.BaseClass.d.ts
import Object from "../WebSharper.StdLib/System.Object"
export default class BaseClass extends Object {
  private x;
  Incr_i(i:number):void
  get X():number
  Incr():void
  static New(x:number):BaseClass
  static New_1():BaseClass
  protected constructor(i:"New", x:number)
  protected constructor(i:"New_1")
}

// File: WebSharper.Tests.SubClass.d.ts
import BaseClass from "./WebSharper.Tests.BaseClass"
export default class SubClass extends BaseClass {
  Incr():void
  constructor(x:number)
}
```

No factory is generated for an abstract class, or when it would take more arguments than a factory of the same name in a base class: TypeScript requires the static members of a subclass to be compatible with those of its base class. In these cases the constructor signatures stay public.

### Accessibility

Declarations follow the .NET accessibility of members, so that TypeScript code can use what .NET code in another assembly can:

- Private and internal fields and static members are `private`. Private fields are declared without their type.
- Private and internal instance methods and properties are `protected`, so that overriding members type-check, and so are protected members.
- Constructors that are not public are `protected`: TypeScript code cannot call them, but can extend the class.
- A member implementing an interface member stays public.
- Module functions that are not public are left out, as are the printers and JSON encoders and decoders WebSharper generates.

Fields that cannot change in .NET (not `mutable` in F#, `readonly` in C#) are `readonly`.

The `.ts` output and the JavaScript do not have these restrictions, as code in other modules of the same assembly uses internal members.

### Interfaces

Interfaces are translated to TypeScript interfaces.

F# code:
```fsharp
type MyInterface =
    abstract Incr: int -> int
    [<Name "IncrTwo">]
    abstract IncrTwo: int -> int

[<JavaScript>]
module Inst =
    let getIntfObj() =
        { new MyInterface with 
            member this.Incr x = x + 1 
            member this.IncrTwo x = x + 2 
        }
```
TypeScript declaration output:
```typescript
// File: WebSharper.Tests.MyInterface.d.ts
export function isMyInterface(x):x is MyInterface
export default interface MyInterface {
  IncrTwo(a:number):number
  WebSharper_Tests_MyInterface$Incr(a:number):number
}

// File: WebSharper.Tests.Inst.d.ts
import MyInterface from "./WebSharper.Tests.MyInterface"
export function getIntfObj():MyInterface
```


## Stating TypeScript types

The TypeScript output (`.ts`) and the declarations (`.d.ts`) take their types from the .NET types. Where the .NET type says too little, for example for `obj`, an erased union or a JavaScript value used in several ways, you can state the TypeScript type yourself. These annotations only affect TypeScript output, the `.js` output is the same with or without them.

### Which tool to use

- To type the result of an expression, cast it: `As<'T>`, `unbox`, `:?>` and C# casts are written as TypeScript casts.
- To type values inside inline JavaScript, use TypeScript syntax in the `Inline` or `Direct` template.
- To type the parameters or the return value of a member translated to JavaScript, put a `Type` attribute on them.
- To type all occurrences of a proxied or stub type, put a `Type` attribute on the type. This also works on an F# union that inlined code represents by another JavaScript value, see below.

### Casts

`As<'T> x`, `unbox<'T> x`, `x :?> 'T` and C# explicit casts such as `(Action)d` are written as `((x as any) as T)` in `.ts` output, as they state a type that TypeScript cannot check. Casts that convert a value, for example between numeric types, are unchanged.

### TypeScript syntax in inline JavaScript

`Inline` and `Direct` templates accept these TypeScript forms:

- `expr as T`, a type assertion, with the precedence of a relational operator: `a + b as number` casts the sum.
- Parameter annotations in arrow functions and `function`s: `(x: number, y?: string, ...rest: number[]) => ...`.
- Variable annotations: `const n: number = $x`.

```fsharp
[<Inline "($x as any as number[]).length">]
let count (x: obj) = X<int>

[<Inline "$x as T[]">]
let asArray<'T> (x: obj) = X<'T[]>
```

A type in a template can name the generic parameters of the member, class generics first: `T` above is replaced with the type argument at each call. Return type annotations of functions (`(): T =>`) and explicit type arguments of calls (`f<T>(x)`) are not supported.

### Type attribute on parameters and return values

On a member translated to JavaScript, `[<Type "...">]` on a parameter sets its TypeScript type, and on the return value (`[<return: Type "...">]` in F#, `[return: Type("...")]` in C#) or on the member, the return type:

```fsharp
[<JavaScript>]
let length ([<Type "string | unknown[]">] x: obj) : [<return: Type "number">] obj =
    x?length
```

```typescript
export function length(x: string | unknown[]): number
```

### Type attribute on unions

An F# union that inlines erase, so that its values are other JavaScript values, can state the TypeScript type of those values. WebSharper.UI's `View<'T>` is a single case union of a function, which the `V` inlines unwrap, so its values are the functions:

```fsharp
[<JavaScript; Type "() => $wstype(WebSharper.UI/WebSharper.UI.Snap`1)<$0>">]
type View<'T> =
    | View of (unit -> Snap<'T>)
```

### TypeScript type syntax

The `Type` attribute and the templates accept the following subset of TypeScript type syntax. Anything else is reported as an error in templates. In a `Type` attribute on a type, text that cannot be parsed is written to the output as it is.

- Primitive and named types: `number`, `string`, `boolean`, `void`, `any`, `unknown`, `never`, `null`, `undefined`, `Dom.Element`, string and number literal types such as `'a'` or `1`.
- Generic types `Map<string, number>`, arrays `number[]`, tuples `[number, string]`, unions `A | B` and intersections `A & B`, in parentheses where needed: `(number | string)[]`.
- Function types `(a: number, b?: string, ...r: number[]) => void`, with an optional `this: T` parameter, and constructor types `new (a: number) => T`.
- Object types `{ a: number; b?: string; f(x: number): void }` and index signatures `{ [key: string]: number }`.
- Generic parameters by name, or by position as `$0`, `$1`, class generics first.
- `$wstype(Assembly/Full.TypeName)` for the TypeScript type WebSharper generates for a .NET type, with type arguments as `$wstype(...)<T>`, `$import(Name, module)` for an export of a JavaScript module, and `$wsruntime.Name` for a type exported by the WebSharper runtime, such as `$wsruntime.Delegate<(x: number) => void>` for a delegate. In inline JavaScript, write the arguments as string literals: `$wstype("WebSharper.StdLib/System.Collections.Generic.IEnumerable`1")<T>`.
