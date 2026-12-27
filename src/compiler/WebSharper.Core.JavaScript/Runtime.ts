// const U: union case tags stay literal types ($: 1), so the result is assignable to the case
export function Create<T extends object, const U>(ctor: { prototype: T }, copyFrom: U) : T & U {
  return Object.assign(Object.create(ctor.prototype), copyFrom);
}

export function Clone<T>(obj: T): T {
  return obj && Object.assign(Object.create(Object.getPrototypeOf(obj)), obj);
}

const forceSymbol = Symbol("force")
export function Force(obj: any) { obj[forceSymbol] }

export function Lazy<I, C>(factory: (setter: (i: I) => I) => C) : C {
  var instance: any;
  function getInstance() {
    if (!instance) {
      instance = factory(i => instance = i);
    }
    return instance;
  }
  let res = new Proxy(function () { }, {
    get(_, key) {
      if (key == forceSymbol) {
        getInstance();
      }
      return getInstance()[key];
    },
    set(_, key, value) {
      getInstance()[key] = value;
      return true;
    },
    construct(_, args, newTarget) {
      return Reflect.construct(getInstance(), args, newTarget);
    }
  });
  return <any>res;
}

export function PrintObject(obj: any) {
  let res = "{ ";
  let empty = true;
  for (var field of Object.getOwnPropertyNames(obj)) {
    if (empty) {
      empty = false;
    } else {
      res += ", ";
    }
    res += field + " = " + obj[field];
  }
  if (empty) {
    res += "}";
  } else {
    res += " }";
  }
  return res;
}

export function DeleteEmptyFields(obj: any, fields: any) {
  for (var i = 0; i < fields.length; i++) {
    var f = fields[i];
    if (obj[f] === void 0) { delete obj[f]; }
  }
  return obj;
}

// the value of an F# option field stored unwrapped: Some or None (null)
export function GetOptional<T>(value: T | undefined): { $: 1, $0: T } | null {
  return (value === void 0) ? null : { $: 1, $0: value };
}

export function GetValueOptional<T>(value: T | undefined): { $: 0 } | { $: 1, $0: T } {
  return (value === void 0) ? { $: 0 } : { $: 1, $0: value };
}

export function SetOptional(obj: any, field: any, value: any) {
  if (value && value.$) {
    obj[field] = value.$0;
  } else {
    delete obj[field];
  }
}

export function SetOrDelete(obj: any, field: any, value: any) {
  if (value === void 0) {
    delete obj[field];
  } else {
    obj[field] = value;
  }
}

export function Apply(f: any, obj: any, args: any) {
  return f.apply(obj, args);
}

export function Bind(f: any, obj: any) {
  return function (this: any, ...args: any[]) { return f.apply(obj, args) };
}

export function CreateFuncWithArgs(f: any) {
  return function (this: any, ...args: any[]) { return f(args) };
}

export function CreateFuncWithOnlyThis(f: any) {
  return function (this: any) { return f(this) };
}

export function CreateFuncWithThis(f: any) {
  return function (this: any, ...args: any[]) { return f(this)(...args) };
}

export function CreateFuncWithThisArgs(f: any) {
  return function (this: any, ...args: any[]) { return f(this)(args) };
}

export function CreateFuncWithRest(length: any, f: any) {
  return function (this: any, ...args: any[]) { return f([...(args.slice(0, length)), args.slice(length)]) };
}

export function CreateFuncWithArgsRest(length: any, f: any) {
  return function (this: any, ...args: any[]) { return f([args.slice(0, length), args.slice(length)]) };
}

/// A .NET delegate: a function, with the invocation list when combined,
/// or the function and target when bound to an object
export interface Delegate<F extends (...a: any[]) => any = (...a: any[]) => any> {
  (...args: Parameters<F>): ReturnType<F>
  readonly $Invokes?: F[]
  readonly $Func?: F
  readonly $Target?: unknown
}

// For a function with a rest parameter at the given index, a function that takes the items as an array.
// It is always the same object for the same function, so that delegates made from it are equal.
export function ArrayAsRest(func: any, index: number) {
  return func.$ArrayAsRest ??= function (this: any, ...args: any[]) {
    return func.apply(this, args.slice(0, index).concat(args[index] ?? []));
  };
}

export function BindDelegate(func: any, obj: any) {
  var res = func.bind(obj);
  res.$Func = func;
  res.$Target = obj;
  return res;
}

export function CreateDelegate(invokes: any) {
  if (invokes.length == 0) return null;
  if (invokes.length == 1) return invokes[0];
  var del = function (this: any) {
    var res;
    for (var i = 0; i < invokes.length; i++) {
      res = invokes[i].apply(null, arguments);
    }
    return res;
  };
  (<any>del).$Invokes = invokes;
  return del;
}

export function CombineDelegates(dels: any) {
  var invokes: any[] = [];
  for (var i = 0; i < dels.length; i++) {
    var del = dels[i];
    if (del) {
      if ("$Invokes" in del)
        invokes = invokes.concat(del.$Invokes);
      else
        invokes.push(del);
    }
  }
  return CreateDelegate(invokes);
}

export function DelegateEqual(d1: any, d2: any) {
  if (d1 === d2) return true;
  if (d1 == null || d2 == null) return false;
  var i1 = d1.$Invokes || [d1];
  var i2 = d2.$Invokes || [d2];
  if (i1.length != i2.length) return false;
  for (var i = 0; i < i1.length; i++) {
    var e1 = i1[i];
    var e2 = i2[i];
    if (!(e1 === e2 || ("$Func" in e1 && "$Func" in e2 && e1.$Func === e2.$Func && e1.$Target == e2.$Target)))
      return false;
  }
  return true;
}

export function CompileError(msg: string): any {
  throw new Error("WebSharper compile error: " + msg);
}

// IEnumerator over a JavaScript generator object, Dispose runs pending finally blocks
class GeneratorEnumerator {
  g: any; s: number; c: any;
  constructor(g: any) {
    this.g = g;
    this.s = 0;
    this.c = void 0;
  }
  MoveNext() {
    if (this.s === 2) return false;
    const r = this.g.next();
    if (r.done) {
      this.s = 2;
      this.c = void 0;
      return false;
    }
    this.c = r.value;
    this.s = 1;
    return true;
  }
  get Current() {
    if (this.s === 1) return this.c;
    throw new Error(this.s === 0 ? "Enumeration has not started. Call MoveNext." : "Enumeration already finished.");
  }
  get Current0() {
    return this.Current;
  }
  Dispose() {
    this.s = 2;
    this.g.return();
  }
}

// IEnumerable from a generator function, each enumeration calls it again
class GeneratorEnumerable {
  f: () => any;
  constructor(f: () => any) {
    this.f = f;
  }
  GetEnumerator() {
    return new GeneratorEnumerator(this.f());
  }
  GetEnumerator0() {
    return new GeneratorEnumerator(this.f());
  }
  [Symbol.iterator]() {
    return this.f();
  }
}

export function Iterate(f: () => any) {
  return new GeneratorEnumerable(f);
}

function* IterChars(s: string) {
  for (let i = 0; i < s.length; i++) yield s[i];
}

// The JavaScript iterator for a .NET enumerator
class SequenceIterator {
  e: any;
  constructor(e: any) {
    this.e = e;
  }
  [Symbol.iterator](): any {
    return this;
  }
  next(): any {
    try {
      if (this.e && this.e.MoveNext()) return { done: false, value: this.e.Current };
    } catch (err) {
      this.return();
      throw err;
    }
    return this.return();
  }
  return(value?: any): any {
    const e = this.e;
    this.e = null;
    if (e && "Dispose" in e) e.Dispose();
    return { done: true, value };
  }
}

export function IteratorOf(e: any): Iterator<any> {
  return new SequenceIterator(e);
}

// IEnumerable from a function returning an enumerator
class FunctionEnumerable {
  GetEnumerator: () => any;
  constructor(f: () => any) {
    this.GetEnumerator = f;
  }
  [Symbol.iterator]() {
    return new SequenceIterator(this.GetEnumerator());
  }
}

export function EnumerableOf(f: () => any): any {
  return new FunctionEnumerable(f);
}

// Adds the JavaScript iterator to an object literal implementing IEnumerable
export function AsIterable(s: any): any {
  s[Symbol.iterator] = function (this: any) {
    return new SequenceIterator(this.GetEnumerator());
  };
  return s;
}

// The rest of an object in a destructuring pattern `{ a, ...rest }`
export function ObjectRest(obj: any, keys: any[]): any {
  const res = Object.assign({}, obj);
  keys.forEach(k => { delete res[k]; });
  return res;
}

// Items of an iterable in a destructuring pattern `[a, b]`, reads no more than `count`
export function ArrayItems(items: any, count?: number): any[] {
  if (Array.isArray(items)) return items;
  const res: any[] = [];
  for (const x of items) {
    if (res.push(x) === count) break;
  }
  return res;
}

// Like `SequenceIterator`, but the result object is reused: only for the head of a `for...of`.
class EnumeratorIterator {
  e: any; done: boolean; value: any;
  constructor(e: any) {
    this.e = e;
    this.done = false;
    this.value = void 0;
  }
  [Symbol.iterator](): any {
    return this;
  }
  next() {
    try {
      if (this.e.MoveNext()) {
        this.value = this.e.Current;
        return this;
      }
    } catch (err) {
      this.return();
      throw err;
    }
    this.done = true;
    this.value = void 0;
    this.return();
    return this;
  }
  return() {
    if ("Dispose" in this.e) this.e.Dispose();
    return this;
  }
}

// What a `for...of` loop goes through for a .NET sequence or enumerator
export function Each(s: any): Iterable<any> {
  if (Array.isArray(s) || s instanceof GeneratorEnumerable) return s;
  if (typeof s == "string") return s.split("");
  return new EnumeratorIterator("GetEnumerator" in s ? s.GetEnumerator() : s);
}

// A JavaScript iterable for a .NET sequence
export function Iter(s: any): Iterable<any> {
  if (Array.isArray(s) || s instanceof GeneratorEnumerable) return s;
  if (typeof s == "string") return IterChars(s);
  return new SequenceIterator(s.GetEnumerator());
}

export function ThisFunc(d: any) {
  return function (this: any, ...args: any[]) {
    args.unshift(this);
    return d.apply(null, args);
  };
}

export function ThisFuncOut(f: any) {
  return function (this: any, ...args: any[]) {
    return f.apply(args.shift(), args);
  };
}

export function ParamsFunc(length: any, d: any) {
  return function (this: any, ...args: any[]) {
    return d.apply(null, args.slice(0, length).concat([args.slice(length)]));
  };
}

export function ParamsFuncOut(length: any, f: any) {
  return function (this: any, ...args: any[]) {
    return f.apply(null, args.slice(0, length).concat(args[length]));
  };
}

export function ThisParamsFunc(length: any, d: any) {
  return function (this: any, ...args: any[]) {
    args.unshift(this);
    return d.apply(null, args.slice(0, length + 1).concat([args.slice(length + 1)]));
  };
}

export function ThisParamsFuncOut(length: any, f: any) {
  return function (this: any, ...args: any[]) {
    return f.apply(args.shift(), args.slice(0, length).concat(args[length]));
  };
}

export function Curried(f: any, n: any, args: any) {
  args = args || [];
  return (a: any) => {
    var allArgs = args.concat([a === void 0 ? null : a]);
    if (n == 1)
      return f(...allArgs);
    if (n == 2)
      return (a: any) => f(...allArgs, a === void 0 ? null : a);
    return Curried(f, n - 1, allArgs);
  }
}

export function Curried2(f: any) {
  return (a: any) => (b: any) => f(a, b);
}

export function Curried3(f: any) {
  return (a: any) => (b: any) => (c: any) => f(a, b, c);
}

export function UnionByType(types: any, value: any, optional: any) {
  var vt = typeof value;
  for (var i = 0; i < types.length; i++) {
    var t = types[i];
    if (typeof t == "number") {
      if (Array.isArray(value) && (t == 0 || value.length == t)) {
        return { $: i, $0: value };
      }
    } else {
      if (t == vt) {
        return { $: i, $0: value };
      }
    }
  }
  if (!optional) {
    throw new Error("Type not expected for creating Choice value.");
  }
}

export function MarkResizable(arr: any) {
  Object.defineProperty(arr, "resizable", { enumerable: false, writable: false, configurable: false, value: true });
  return arr;
}

export function MarkReadOnly(arr: any) {
  Object.defineProperty(arr, "readonly", { enumerable: false, writable: false, configurable: false, value: true });
  return arr;
}

let identityHashes: WeakMap<any, number> | null = null;
let lastIdentityHash = 0;

// a number for an object or function, different for each of them
export function IdentityHash(obj: any): number {
  identityHashes = identityHashes || new WeakMap();
  let hash = identityHashes.get(obj);
  if (!hash) {
    hash = ++lastIdentityHash;
    identityHashes.set(obj, hash);
  }
  return hash;
}

const Runtime = (globalThis as any).WebSharperRuntime || {
  ScriptBasePath: "./",
  ScriptSkipAssemblyDir: false,
  ScriptVersion: ""
};

(globalThis as any).WebSharperRuntime = Runtime;
export default Runtime;

export function ScriptPath(a: any, f: any) {
  return Runtime.ScriptBasePath + (Runtime.ScriptSkipAssemblyDir ? "" : a + "/") + f + (Runtime.ScriptVersion || "");
}

export function GetterOf(o: any, n: any) {
  return Object.getOwnPropertyDescriptor(o, n)!.get;
}

export function SetterOf(o: any, n: any) {
  return Object.getOwnPropertyDescriptor(o, n)!.set;
}

let scriptsLoaded: string[] = [];

export function LoadScript(u: any) {
  if (!scriptsLoaded.some(s => s == u.toLowerCase())) {
    if (!u.startsWith("http")) {
      u = Runtime.ScriptBasePath + u;
    }
    let xhr = new XMLHttpRequest();
    xhr.open("GET", u, false);
    xhr.send(null);
    scriptsLoaded.push(u.toLowerCase());
    if (xhr.status == 200) {
      (globalThis as any).eval(xhr.responseText);
    } else {
      console.error("LoadScript failed:", u, xhr.statusText)
    }
  }
}

export function ignore() { }
export function id<T>(x : T) : T { return x }
export function fst<T>(x: { [0]: T }) : T { return x[0] }
export function snd<T>(x: { [1]: T }): T { return x[1] }
export function trd<T>(x: { [2]: T }): T { return x[2] }
