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

/// Modern syntax in inline JavaScript, up to ES2022
module WebSharper.Tests.InlineSyntax

open WebSharper
open WebSharper.JavaScript
open WebSharper.Testing

[<Inline "`a${$x}b${$y + 1}c`">]
let template (x: string) (y: int) = X<string>

[<Inline "String.raw`a${$x}\\n`">]
let taggedTemplate (x: int) = X<string>

[<Inline "((a, b = 10, ...rest) => a + b + rest.length)(...$xs)">]
let spreadAndDefaults (xs: int[]) = X<int>

[<Inline "[0, ...$xs, 4]">]
let arraySpread (xs: int[]) = X<int[]>

[<Inline "$o?.a?.b ?? 'none'">]
let optional (o: obj) = X<string>

[<Inline "$o?.f?.(2)">]
let optionalCall (o: obj) = X<obj>

[<Inline "{ v: 10, m(x) { return this.v + x } }">]
let objWithMethod () = X<obj>

[<Inline "($o as any).m?.(1)">]
let optionalMethodCall (o: obj) = X<int>

[<Inline "const r = []; for (const x of $xs) r.push(x * 2); return r">]
let forOf (xs: int[]) = X<int[]>

[<Inline "let x = $a; x ??= 5; let y = $b; y ||= 7; let z = 2; z **= 3; let w = $b; w &&= 9; return [x, y, z, w]">]
let assignOps (a: obj) (b: int) = X<obj[]>

[<Inline "const o = { n: null, c: 3 }; o.n ??= 1; o.c ||= 8; o['c'] **= 2; return [o.n, o.c]">]
let memberAssignOps () = X<int[]>

[<Inline "{ get v() { return this.x * 2 }, x: $x, [$k]: 1, ...$extra, after: 2 }">]
let objectLiteral (x: int) (k: string) (extra: obj) = X<obj>

[<Inline "[...(function* () { yield 1; yield* [2, 3]; })()]">]
let generator () = X<int[]>

[<Inline "function* g(n) { for (let i = 0; i < n; i++) yield i; } return [...g($n)]">]
let generatorDeclaration (n: int) = X<int[]>

[<Inline "(async (x) => await x + 1)($p)">]
let asyncArrow (p: Promise<int>) = X<Promise<int>>

[<Inline "outer: for (const a of [1, 2, 3]) { for (const b of [1, 2, 3]) { if (b == 2) continue outer; if (a == 3) break outer; $r.push(a * 10 + b); } }">]
let labels (r: int[]) = X<unit>

[<Inline "function f(x = 2, y = x * 3) { return x + y } return [f(), f(1), f(1, 1)]">]
let functionDefaults () = X<int[]>

// Destructuring

[<Inline "const { a, b: c, d = 3, 'x y': e, [$k]: f, ...rest } = $o; return JSON.stringify([a, c, d, e, f, rest])">]
let objectPattern (o: obj) (k: string) = X<string>

[<Inline "const [a, , b = 5, [c] = [6], ...rest] = $xs; return JSON.stringify([a, b, c, rest])">]
let arrayPattern (xs: seq<obj>) = X<string>

[<Direct "let n = 0; function* g() { try { while (true) yield n++ } finally { n = 100 } } const [a, b] = g(); return [a, b, n]">]
let arrayPatternOfIterator () = X<int[]>

[<Inline "let a = $x, b = $y, c = 3; [a, b, c] = [c, a, b]; return [a, b, c]">]
let rotate (x: int) (y: int) = X<int[]>

[<Inline "[$xs[$i], $xs[$j]] = [$xs[$j], $xs[$i]]">]
let swapItems (xs: int[]) (i: int) (j: int) = X<unit>

[<Inline "const o = {}; const v = ({ a: o.x, b: o['y'], ...o.rest } = $v); return JSON.stringify([o, v === $v])">]
let assignMembers (v: obj) = X<string>

[<Direct "const f = ({ a, b = 2 }, [c, d] = [3, 4], { e } = { e: a }, ...[g]) => [a, b, c, d, e, g]; return JSON.stringify([f($o), f($o, [1, 1], { e: 1 }, 7)])">]
let parameterPatterns (o: obj) = X<string>

[<Inline "const r = []; for (const [k, { v = 0 }] of $m) r.push(k + v); let a, b; for ([a, b] of $m) r.push(a); for (let [i, j] = [0, 3]; i < j; i++, j--) r.push(i * j); return r">]
let loopPatterns (m: obj) = X<int[]>

[<Inline "try { throw { message: 'm', code: $c } } catch ({ message, code }) { return message + code }">]
let catchPattern (c: int) = X<string>

// Scopes

[<Inline "let x = $x; const r = [x]; { let x = 2; x++; r.push(x); } for (let x = 5; x < 7; x++) r.push(x); for (const x of [8]) r.push(x); try { throw 9 } catch (x) { r.push(x) } r.push(x); return r">]
let blockScopes (x: int) = X<int[]>

[<Inline "const r = [f($x)]; { r.push(g()); function g() { return h() + 1 } function h() { return 10 } } function f(x) { return x < 1 ? 0 : x + f(x - 1) } return r">]
let functionsBeforeDeclaration (x: int) = X<int[]>

[<Inline "var fs = []; for (var i = 0; i < $n; i++) { fs.push(() => i); if (i == 1) { var last = i } } return [...fs.map(f => f()), i, last]">]
let varScopes (n: int) = X<int[]>

[<Inline "const f = () => x + 1; let x = $x; return f()">]
let closureBeforeDeclaration (x: int) = X<int>

[<Inline "for (const x of $xs) { if ($f(x)) return x; } return 0">]
let returnFromLoop (f: int -> bool) (xs: int[]) = X<int>

[<Inline "if ($x > 5) return 'big'; const y = $x * 2; if (y > 5) { return 'mid' } return 'small'">]
let earlyReturns (x: int) = X<string>

[<Inline "return (function fact(n) { return n < 2 ? 1 : n * fact(n - 1) })($n)">]
let namedFunction (n: int) = X<int>

// Classes

[<Inline "class A { constructor(x) { this.x = x } m() { return 'A' + this.x } static s() { return 's' } } class B extends A { constructor({ x, y = 2 }) { super(x); this.y = y } m() { return (() => super.m() + 'B' + this.y)() } static s() { return super.s() + 't' } } return [new B({ x: $x }).m(), B.s(), String(new B({ }) instanceof A)]">]
let classInheritance (x: int) = X<string[]>

[<Inline "class A { x = $x; y = this.x + 1; f = () => this.y; z; static n = 1; static { A.n = 10 } static m = A.n + 1; 'q r' = [1, 2].map(n => { const m = n * 2; return m }) } const a = new A(); return JSON.stringify([a.f(), a['q r'], 'z' in a, A.m])">]
let classFields (x: int) = X<string>

[<Inline "class A { #v = $x; static #count = 5; #inc() { this.#v++; return this } get #p() { return this.#v } set #p(x) { this.#v = x * 2 } static has(o) { return #v in o } run(o) { this.#inc().#inc(); this.#p += 1; this.#v ||= 3; [this.#v] = [this.#v + 1]; return [this.#v, A.#count, o['#v']] } } const a = new A(); return JSON.stringify([a.run({ '#v': 7 }), A.has(a), A.has({ })])">]
let privateMembers (x: int) = X<string>

[<Inline "class A { get v() { return this.w * 2 } set v(x) { this.w = x } *[Symbol.iterator]() { yield* this.g(); yield 3 } *g() { yield 1; yield 2 } delete() { return 4 } static get = 5 } const a = new A(); a.v = $x; return [...a, a.v, a.delete(), A.get]">]
let classMembers (x: int) = X<int[]>

[<Inline "const mix = B => class extends B { m() { return 'm' + super.m() } }; return new (mix(mix($b)))().m()">]
let mixins (b: obj) = X<string>

[<Inline "class { m() { return 'b' } }">]
let baseClass () = X<obj>

[<Inline "class A { async m() { return await this.n() + 1 } async n() { return $x } async *g() { yield* [1, 2] } } return (async () => { const r = [await new A().m()]; for await (const x of new A().g()) r.push(x); let y; for await (y of [Promise.resolve(5)]) r.push(y); return r })()">]
let asyncClass (x: int) = X<Promise<int[]>>

[<JavaScript>]
type InlineThis(n: int) =
    member this.N = n

    [<Inline "class A { x = $x; self() { return [this.x, $this] } } return new A().self()">]
    member this.InClass(x: int) = X<int * InlineThis>

// Other syntax

[<Direct "function F() { return new.target === undefined ? 'call' : 'new' } function G() { this.t = new.target === G } return [F(), String(new G().t)]">]
let newTarget () = X<string[]>

[<Inline "typeof import.meta">]
let importMeta () = X<string>

[<Inline "(function () { return arguments.length + arguments[0] })(...$xs)">]
let functionArguments (xs: int[]) = X<int>

[<Inline "[$s.replace(/b/gi, '_'), /x/gim.flags, /x/.flags]">]
let regExpFlags (s: string) = X<string[]>

[<Inline "/** splits **/ $s.split(/=/)">]
let regExpStartingWithEquals (s: string) = X<string[]>

[<Inline "($f || (() => 1))() + ($f ?? ((x = 2) => x))()">]
let arrowOperands (f: obj) = X<int>

[<Inline "const r = []; const add = x => { r.push(x) }\n[$x, 2].forEach(add); return r">]
let arrowAtLineEnd (x: int) = X<int[]>

[<Inline "(function () { var self = this; self.x = $x; return self })">]
let localNamedSelf (x: int) = X<obj>

[<Inline "const o = { ...{ a: $x }, get b() { return this.a + 1 }, set b(x) { this.a = x }, get ['c' + 1]() { return 3 } }; const r = [o.b]; o.b = 5; return [...r, o.a, o.b, o.c1, Object.keys(o).length]">]
let accessorsAfterSpread (x: int) = X<int[]>

[<Inline "String.raw`\\d+\\u${$x}\\\\`">]
let rawTemplate (x: int) = X<string>

[<Inline "'\\u{41}\\u{1F600}' + `\\u{42}`">]
let codePointEscapes () = X<string>

[<Direct "$o.f($x).v ??= $x">]
let directAssignment (o: obj) (x: int) = X<int>

// TypeScript annotations: types are only written to TypeScript output

[<Inline "($x as any as number[]).length">]
let tsCast (x: obj) = X<int>

[<Inline "((a: number, b?: number) => a + (b ?? 1))($x)">]
let tsArrowParameters (x: int) = X<int>

[<Inline "function f(x: number, ...r: number[]) { const y: number = x * 2; return y + r.length } return f($x, 1, 2)">]
let tsFunctionParameters (x: int) = X<int>

[<Inline "$x as T[]">]
let tsGenericCast<'T> (x: obj) = X<'T[]>

[<Inline "$x as Map<string, Array<number>> | null">]
let tsGenericTypeCast (x: obj) = X<obj>

[<Inline "$x as $wstype(\"WebSharper.StdLib/System.Collections.Generic.IEnumerable`1\")<number>">]
let tsWSTypeCast (x: obj) = X<seq<int>>

// Type attributes on parameters and return values

[<JavaScript>]
let typedLength ([<Type "string | unknown[]">] x: obj) : [<return: Type "number">] obj =
    x?length

[<JavaScript>]
let typedFirst<'T> ([<Type "T[]">] xs: obj) : [<return: Type "T">] obj =
    (As<obj[]> xs).[0]

[<JavaScript>]
let Tests =
    TestCategory "Inline JavaScript syntax" {

        Test "Template literals" {
            equal (template "x" 1) "axb2c"
            equal (taggedTemplate 1) "a1\\n"
        }

        Test "Spread, rest and default parameters" {
            equal (spreadAndDefaults [| 1 |]) 11
            equal (spreadAndDefaults [| 1; 2; 3; 4 |]) 5
            equal (arraySpread [| 1; 2; 3 |]) [| 0; 1; 2; 3; 4 |]
            equal (functionDefaults ()) [| 8; 4; 2 |]
        }

        Test "Optional chaining and nullish coalescing" {
            equal (optional null) "none"
            equal (optional (New [ "a" => New [ "b" => "B" ] ])) "B"
            equal (optional (New [ "a" => null ])) "none"
            isTrue (JS.TypeOf (optionalCall null) = JS.Kind.Undefined)
            equal (optionalCall (New [ "f" => (fun (x: int) -> x + 1) ])) (box 3)
            equal (optionalMethodCall (objWithMethod ())) 11
            isTrue (JS.TypeOf (optionalMethodCall (New [])) = JS.Kind.Undefined)
        }

        Test "Logical and exponent assignment" {
            equal (assignOps null 0) [| box 5; box 7; box 8; box 0 |]
            equal (assignOps 1 4) [| box 1; box 4; box 8; box 9 |]
            equal (memberAssignOps ()) [| 1; 9 |]
        }

        Test "Object literals" {
            let o = objectLiteral 3 "k" (New [ "e" => 4 ])
            equal o?v 6
            equal o?x 3
            equal o?k 1
            equal o?e 4
            equal o?after 2
        }

        Test "for...of and labels" {
            equal (forOf [| 1; 2 |]) [| 2; 4 |]
            let r = [||]
            labels r
            equal r [| 11; 21 |]
        }

        Test "Generators" {
            equal (generator ()) [| 1; 2; 3 |]
            equal (generatorDeclaration 3) [| 0; 1; 2 |]
        }

        Test "Destructuring" {
            let o = New [ "a" => 1; "b" => 2; "x y" => 4; "k1" => 5; "z" => 6 ]
            equal (objectPattern o "k1") """[1,2,3,4,5,{"z":6}]"""
            equal (arrayPattern [| box 1; box 2 |]) "[1,5,6,[]]"
            equal (arrayPattern (Seq.init 6 (fun i -> if i = 3 then box [| 8 |] else box i))) "[0,2,8,[4,5]]"
            equal (arrayPatternOfIterator ()) [| 0; 1; 100 |]
            equal (rotate 1 2) [| 3; 1; 2 |]
            let xs = [| 1; 2; 3 |]
            swapItems xs 0 2
            equal xs [| 3; 2; 1 |]
            equal (assignMembers (New [ "a" => 1; "b" => 2; "c" => 3 ])) """[{"x":1,"y":2,"rest":{"c":3}},true]"""
            equal (parameterPatterns (New [ "a" => 9 ])) "[[9,2,3,4,9,null],[9,2,1,1,1,7]]"
            equal (loopPatterns (JS.Inline "new Map([[1, { v: 2 }], [3, {}]])")) [| 3; 3; 1; 3; 0; 2 |]
            equal (catchPattern 4) "m4"
        }

        Test "Scopes of variables and functions" {
            equal (blockScopes 1) [| 1; 3; 5; 6; 8; 9; 1 |]
            equal (functionsBeforeDeclaration 3) [| 6; 11 |]
            equal (varScopes 3) [| 3; 3; 3; 3; 1 |]
            equal (closureBeforeDeclaration 1 + closureBeforeDeclaration 2) 5
            equal (namedFunction 3 + namedFunction 4) 30
        }

        Test "Return inside branches and loops" {
            equal (returnFromLoop (fun x -> x > 1) [| 1; 2; 3 |] + returnFromLoop (fun x -> x > 5) [| 1; 2 |]) 2
            equal [| earlyReturns 6; earlyReturns 3; earlyReturns 1 |] [| "big"; "mid"; "small" |]
        }

        Test "Classes" {
            equal (classInheritance 1) [| "A1B2"; "st"; "true" |]
            equal (classFields 1) "[2,[2,4],true,11]"
            equal (privateMembers 1) "[[9,5,7],true,false]"
            equal (classMembers 4) [| 1; 2; 3; 8; 4; 5 |]
            equal (mixins (baseClass ())) "mmb"
            let t = InlineThis(5)
            let x, self = t.InClass 1
            equal (x + self.N + fst (t.InClass 2)) 8
        }

        Test "Async classes and loops" {
            let! res = asyncClass 3 |> Promise.AsAsync
            equal res [| 4; 1; 2; 5 |]
        }

        Test "Meta properties and arguments" {
            equal (newTarget ()) [| "call"; "true" |]
            equal (importMeta ()) "object"
            equal (functionArguments [| 5; 6 |]) 7
            equal (JS.Inline("$0.call({ }).x", localNamedSelf 4)) 4
        }

        Test "Arrow functions" {
            equal (arrowOperands null) 3
            equal (arrowOperands (fun () -> 5)) 10
            equal (arrowAtLineEnd 1) [| 1; 2 |]
        }

        Test "Regular expression literals" {
            equal (regExpFlags "aBb") [| "a__"; "gim"; "" |]
            equal (regExpStartingWithEquals "a=b") [| "a"; "b" |]
        }

        Test "Accessors after a spread" {
            equal (accessorsAfterSpread 1) [| 2; 5; 6; 3; 3 |]
        }

        Test "Escape sequences" {
            equal (rawTemplate 1) @"\d+\u1\\"
            equal (codePointEscapes ()) "A\U0001F600B"
        }

        Test "Assignment to a computed target in a direct member" {
            let calls = ref 0
            let target = New []
            let o = New [ "f" => (fun (_: int) -> incr calls; target) ]
            equal (directAssignment o 3) 3
            equal (directAssignment o 4) 3
            equal calls.Value 2
        }

        Test "TypeScript annotations" {
            equal (tsCast [| 1; 2 |]) 2
            equal (tsArrowParameters 2) 3
            equal (tsFunctionParameters 3) 8
            equal (tsGenericCast<string> [| "a" |]) [| "a" |]
            isTrue (tsGenericTypeCast null = null)
            equal (Array.ofSeq (tsWSTypeCast [| 1; 2 |])) [| 1; 2 |]
        }

        Test "Type attributes" {
            equal (typedLength "abc") (box 3)
            equal (typedLength [| 1; 2 |]) (box 2)
            equal (typedFirst<int> [| box 5 |]) (box 5)
        }

        Test "Async functions" {
            let! res = asyncArrow (Promise.Resolve 41) |> Promise.AsAsync
            equal res 42
        }
    }
