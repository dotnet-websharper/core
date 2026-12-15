// TypeScript using the library through its index.ts
import { Add, Concat, DictAddAndLookup } from "./build/index";

const sum: number = Add(1, 2);
const greeting: string = Concat("Hello ", "World");
const found: number = DictAddAndLookup("x");
// @ts-expect-error Add takes numbers
Add("1", 2);
