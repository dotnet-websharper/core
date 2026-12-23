// TypeScript declarations of the global types that the WIGtest*.js test scripts work with,
// as a binding author ships them next to a binding, so that TypeScript output using the binding type-checks.
// The type names are the names of the WIG classes, or set with WithTSType.

interface JustX {
  x: number;
}

interface ConfigObj {
  firstReq: number;
  secondReq: (a: [number, number]) => string;
  firstOpt?: number;
  secondOpt?: (a: [number, number]) => string;
}

interface IMixinTest {
  callMixin(message: string): string;
  x: number;
  readonly y: number;
}

interface IPropertyTest {
  readonly propReadOnly: number;
  propWriteOnly: number;
  propReadWrite: number;
}

interface WIGtestInstance extends IMixinTest, IPropertyTest {
  add(x: number, y: number): number;
  adderFunc: (a: number, b: number) => number;
  adderFuncWithThis: (this: WIGtestInstance, a: number, b: number) => number;
  stringOrInt: string | number;
  optionalInt?: number;
  optionalStringOrFunction?: string | ((a: number, b: number) => number);
}

interface WIGtestGeneric<T, U> {
  NonGenericMethod(a: T, b: U): void;
  GenericMethod<T1, U1>(a: T, b: U, c: T1, d: U1): void;
}

/** Indexed from 1 in .NET, from 0 in JavaScript. */
interface OneBasedArr {
  [index: number]: string;
}

interface ObjWithOptionalFields {
  [key: string]: string | undefined;
}

interface AbsCls {
  absMeth(): string;
  virtMeth(): string;
  concMeth(): string;
}

interface OverridingCls extends AbsCls {}

interface NonOverridingCls extends AbsCls {}

interface ConcCls {
  virtMeth(): string;
  concMeth(): string;
}

// the constructors, for classes inheriting from them (`extends globalThis.AbsCls`)
declare var AbsCls: { new (arg: string): AbsCls; prototype: AbsCls };
declare var OverridingCls: { new (): OverridingCls; prototype: OverridingCls };
declare var NonOverridingCls: { new (): NonOverridingCls; prototype: NonOverridingCls };
declare var ConcCls: { new (arg: string): ConcCls; prototype: ConcCls };

interface Regression1010A {
  m(): number;
}

declare var Regression1010: {
  A: { new (): Regression1010A; prototype: Regression1010A };
  B: { new (): Regression1010A; prototype: Regression1010A };
};
