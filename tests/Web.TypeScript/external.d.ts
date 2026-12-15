// TypeScript declarations of the npm packages and assets that the test assemblies import, which come without
// types of their own. A project importing such modules needs the same (or the @types package of the module).

declare module "is-sorted" {
  const isSorted: <T>(xs: ArrayLike<T>, compare?: (a: T, b: T) => number) => boolean;
  export default isSorted;
}

declare module "*.module.css" {
  const classes: { readonly [key: string]: string };
  export default classes;
}

declare module "NPMTest" {
  const NPMTest: { sayHiStatic(name: string): string };
  export default NPMTest;
}
