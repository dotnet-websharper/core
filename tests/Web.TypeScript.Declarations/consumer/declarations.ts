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

// A TypeScript consumer of the .d.ts declarations of tests/WebSharper.Tests/TypeScriptDeclarations.fs, checked with
// `strict` by tests/Web.TypeScript/check.mjs. It must compile without errors: every `@ts-expect-error` line is a
// misuse that the declarations have to reject (an unused `@ts-expect-error` is an error itself).

import { PA, PB, PC, Plain } from "../wwwroot/Scripts/WebSharper/WebSharper.Tests/WebSharper.Tests.TypeScriptDeclarations.Plain";
import WithMemberClass, { WithMember, WB } from "../wwwroot/Scripts/WebSharper/WebSharper.Tests/WebSharper.Tests.TypeScriptDeclarations.WithMember";
import TreeClass, { Tree } from "../wwwroot/Scripts/WebSharper/WebSharper.Tests/WebSharper.Tests.TypeScriptDeclarations.Tree`1";
import { Just, OrDefault, Maybe } from "../wwwroot/Scripts/WebSharper/WebSharper.Tests/WebSharper.Tests.TypeScriptDeclarations.Maybe`1";
import { Message, Message_Error } from "../wwwroot/Scripts/WebSharper/WebSharper.Tests/WebSharper.Tests.TypeScriptDeclarations.Message";
import Point, { New as NewPoint } from "../wwwroot/Scripts/WebSharper/WebSharper.Tests/WebSharper.Tests.TypeScriptDeclarations.Point";
import Box from "../wwwroot/Scripts/WebSharper/WebSharper.Tests/WebSharper.Tests.TypeScriptDeclarations.Box`1";
import OptRec from "../wwwroot/Scripts/WebSharper/WebSharper.Tests/WebSharper.Tests.TypeScriptDeclarations.OptRec";
import MutRec from "../wwwroot/Scripts/WebSharper/WebSharper.Tests/WebSharper.Tests.TypeScriptDeclarations.MutRec";
import Spot from "../wwwroot/Scripts/WebSharper/WebSharper.Tests/WebSharper.Tests.TypeScriptDeclarations.Spot";
import Shape from "../wwwroot/Scripts/WebSharper/WebSharper.Tests/WebSharper.Tests.TypeScriptDeclarations.Shape";
import Counter from "../wwwroot/Scripts/WebSharper/WebSharper.Tests/WebSharper.Tests.TypeScriptDeclarations.Counter";
import * as Api from "../wwwroot/Scripts/WebSharper/WebSharper.Tests/WebSharper.Tests.TypeScriptDeclarations.Api";

// A union without members: a union of case interfaces, narrowed on the `$` tag

const plain: Plain = Api.plain();
if (plain.$ === 1) {
  const s: string = plain.$0;
  const b: boolean = plain.$1;
}
if (plain.$ === 0) {
  // @ts-expect-error the field of case PA is a number
  const s: string = plain.$0;
}
const values: Plain[] = [PA(1), PB("b", true), PC];
// @ts-expect-error PB takes a string and a boolean
PB(1, true);

// A union with members: its class intersected with the case interfaces, under the union's own name

declare const w: WithMember;
const described: string = w.Describe();
if (w.$ === 1) {
  const count: number = w.$1;
  // @ts-expect-error the second field of case WB is a number
  const wrong: boolean = w.$1;
}
// @ts-expect-error not narrowed: a string or a number
const notNarrowed: boolean = w.$0;
// @ts-expect-error there are only two cases
if (w.$ === 2) { }
const made: WithMember = WithMemberClass.WB("a", 1);
const wb: WB = { $: 1, $0: "a", $1: 1 };

// A generic union with members, and its nullary case shared by all instantiations

const tree: Tree<number> = Api.tree();
const count: number = tree.Count;
if (tree.$ === 1) {
  const value: number = tree.$1;
  const left: Tree<number> = tree.$0;
  // @ts-expect-error the value is a number
  const wrong: string = tree.$1;
}
const emptyNumbers: Tree<number> = TreeClass.Leaf;
const emptyStrings: Tree<string> = TreeClass.Leaf;

// A union represented by null: instance members take the value as first argument

declare const maybe: Maybe<number>;
const value: number = OrDefault(maybe, 0);
// @ts-expect-error the default has the type of the value
const wrongDefault: string = OrDefault(maybe, "x");
// @ts-expect-error called without the value
OrDefault(0);
if (maybe !== null) {
  const x: number = maybe.$0;
}
const just: Maybe<string> = Just("x");

// Case names that would collide with the union name or a JavaScript global get the union name as a prefix

declare const message: Message;
if (message.$ === 0) {
  const text: string = message.$0;
}
const error: Message_Error = { $: 1, $0: 404 };
const globalError: Error = new Error("the global Error type is not shadowed");

// Records

const point: Point = NewPoint(1, 2);
// @ts-expect-error the coordinates are numbers
NewPoint("1", 2);
const box: Box<string> = Api.box("x");
// @ts-expect-error a Box<string>
const box2: Box<number> = Api.box("x");

// A function taking a single generic argument: no overload without the argument

const same: number = Api.identity(1);
// @ts-expect-error the argument is required
Api.identity();
// the unit instantiation: unit is undefined in JavaScript
Api.identity<void>(undefined);

// a typed function for a generic F# function parameter (`(a: T) => R`, not `(a?: T) => R`)
const applied: number = Api.apply((x: number) => x + 1, 2);
const unitApplied: string = Api.apply(() => "unit", undefined);
// @ts-expect-error the argument does not match the function
Api.apply((x: number) => x + 1, "2");
Api.unitIdentity();

// Abstract classes

const area: number = Api.circle().Area();
// @ts-expect-error Shape is abstract
new Shape("shape");
// @ts-expect-error a subclass has to implement Area
class NoArea extends Shape { }

// Constructor overloads are static factories

const origin: Spot = Spot.New_1();
const onX: Spot = Spot.OnXAxis(3);
const xy: number = Spot.New(1, 2).X + onX.Y + origin.Y;
// @ts-expect-error the overloads take a tag, the factories are the API
new Spot("New", 1, 2);
// @ts-expect-error a private constructor has no factory
Spot.New_2("1");

// Fields that cannot change in .NET are readonly

const mutRec: MutRec = Api.mutRec();
mutRec.Count = 1;
// @ts-expect-error an immutable record field
mutRec.Name = "n";
// @ts-expect-error the tag of a union
plain.$ = 0;

// Members that are not public in .NET

const counter = new Counter(1);
const next: number = counter.Next();
// @ts-expect-error a private member
counter.Bump();
// @ts-expect-error an internal member
counter.Reset();
const visible: number = Api.visible();
// @ts-expect-error a private module function is not declared
Api.hidden();
// @ts-expect-error an internal module function is not declared
Api.hiddenToo();

// Enums are numbers, anonymous records are object types

const active: boolean = Api.status(1);
const anon: { A: number, B: string } = Api.anon();
// @ts-expect-error A is a number
const anon2: { A: string } = Api.anon();

// Fields of option type in anonymous records and with [<OptionalField>] hold the value, and are left out when None

const anonOption: { A: number, B?: string } = Api.anonOption();
const withoutB: typeof anonOption = { A: 1 };
// @ts-expect-error the value itself, not an option
const optionB: typeof anonOption = { A: 1, B: { $: 1, $0: "b" } };
const optRec: OptRec = Api.optRec();
const req: OptRec = { Req: 1 };
const opt: string | undefined = optRec.Opt;

// A union with [<Type>] is that type

const thunk: () => number = Api.thunk();
const run: number = Api.runThunk(() => 2);
// @ts-expect-error a function returning a number
Api.runThunk(() => "2");

// A union named like a standard library type is declared with a _T suffix

const animated: number = Api.animation({ $: 1, $0: "work" });
// @ts-expect-error Work holds a string
Api.animation({ $: 1, $0: 1 });
