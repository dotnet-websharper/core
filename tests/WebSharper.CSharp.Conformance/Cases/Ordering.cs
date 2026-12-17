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
using System;
using System.Collections.Generic;
using System.Linq;
using System.Text;
using WebSharper;
using static Conformance.H;

namespace Conformance
{
    [JavaScript]
    public class Cell
    {
        public int N;
        static int made;
        public Cell(int start) { N = start; }
        public static int Made => made;
        public static int Make() => ++made;
        public int Value => N;
        public int Auto { get; set; }
        public int Peek() => N;
        public int Next() => ++N;
        public int Ten() { var a = Value; N = 10; return a; }
    }

    /// <summary>
    /// Evaluation order: a value read from mutable state is the value at the time of the read, whatever is assigned
    /// later, and a value bound outside a loop is computed once.
    /// </summary>
    [JavaScript]
    public static class Ordering
    {
        static int total;
        static int GetTotal() => total;
        static int NextTotal() => ++total;
        static int First(int[] xs) => xs[0];
        static int BumpFirst(int[] xs) => ++xs[0];
        static int[] NewArray() => new[] { 0 };
        static string Pair(int a, int b) => a + "," + b;
        static string ReadAfter(Cell c) { var a = c.Next(); return Pair(c.N, a); }
        [Inline] static string ReadThen(Cell c, int a) => c.N + "," + a;
        static int StaticAuto { get; set; }
        static int Swap(int[] xs) { var t = xs[0]; xs[0] = xs[1]; xs[1] = t; return xs[0] * 10 + xs[1]; }

        public static (string, Func<string>)[] Cases() => new (string, Func<string>)[]
        {
            C("order.field", () => { var c = new Cell(1); var a = c.N; c.N = 2; return Pair(a, c.N); }),
            C("order.property", () => { var c = new Cell(1); var a = c.Value; c.N = 2; return Pair(a, c.Value); }),
            C("order.auto.property", () => { var c = new Cell(1); var a = c.Auto; c.Auto = 2; return Pair(a, c.Auto); }),
            C("order.method", () => { var c = new Cell(1); var a = c.Peek(); c.Next(); return Pair(a, c.Peek()); }),
            C("order.property.in.method", () => $"{new Cell(1).Ten()}"),
            C("order.call.before.field", () => { var c = new Cell(0); var a = c.Next(); return Pair(c.N, a); }),
            C("order.call.before.field.in.method", () => ReadAfter(new Cell(0))),
            C("order.call.before.property", () => { var c = new Cell(0); var a = c.Next(); return Pair(c.Value, a); }),
            C("order.call.before.field.tuple", () => { var c = new Cell(0); var a = c.Next(); var t = (c.N, a); return $"{t}"; }),
            C("order.call.before.field.operator", () => { var c = new Cell(0); var a = c.Next() * 10; return $"{c.N + a}"; }),
            C("order.static.field", () => { total = 1; var a = total; total = 2; return Pair(a, total); }),
            C("order.static.method", () => { total = 1; var a = GetTotal(); NextTotal(); return Pair(a, GetTotal()); }),
            C("order.static.property", () => { var a = Cell.Made; var b = Cell.Make(); return Pair(b - a, Cell.Made - a); }),
            C("order.call.before.static.read", () => { total = 0; var a = NextTotal(); return Pair(total, a); }),
            C("order.array.item", () => { var xs = new[] { 5 }; var a = xs[0]; var b = First(xs); xs[0] = 6; return J(new[] { a, b, First(xs) }); }),
            C("order.array.swap", () => $"{Swap(new[] { 1, 2 })}"),
            C("order.call.before.array.item", () => { var xs = new[] { 5 }; var a = BumpFirst(xs); return Pair(xs[0], a); }),
            C("order.array.to.array", () => { var xs = new[] { 5 }; var a = xs.ToArray(); xs[0] = 6; return J(a); }),
            C("order.array.range", () => { var xs = new[] { 5, 6 }; var a = xs[1..]; xs[1] = 7; return J(a); }),
            C("order.list.count", () => { var xs = new List<int>(); var a = xs.Count; xs.Add(1); return Pair(a, xs.Count); }),
            C("order.list.item", () => { var xs = new List<int> { 1 }; var a = xs[0]; xs[0] = 2; return Pair(a, xs[0]); }),
            C("order.list.add.before.count", () => { var xs = new List<int>(); Func<int> add = () => { xs.Add(1); return 7; }; var a = add(); return Pair(xs.Count, a); }),
            C("order.list.to.array", () => { var xs = new List<int> { 1 }; var a = xs.ToArray(); xs[0] = 2; return J(a); }),
            C("order.dictionary", () => { var d = new Dictionary<int, int>(); var a = d.Count; var k = d.ContainsKey(1); d[1] = 1; var b = d[1]; d[1] = 2; return B(k) + J(new[] { a, b, d.Count, d[1] }); }),
            C("order.queue", () => { var q = new Queue<int>(); var a = q.Count; q.Enqueue(4); var p = q.Peek(); q.Dequeue(); q.Enqueue(5); return J(new[] { a, p, q.Peek(), q.Count }); }),
            C("order.hashset", () => { var h = new HashSet<int>(); var a = h.Count; var b = h.Contains(1); h.Add(1); return B(b) + Pair(a, h.Count); }),
            C("order.stringbuilder", () => { var sb = new StringBuilder(); var a = sb.Length; var t = sb.ToString(); sb.Append("abc"); return a + "," + t + "," + sb.Length; }),
            C("order.loop.array", () => { var xs = new[] { 0 }; var s = 0; for (var i = 0; i < 3; i++) s = s * 10 + BumpFirst(xs); return $"{s}"; }),
            C("order.loop.array.method", () => { var xs = NewArray(); var s = 0; for (var i = 0; i < 3; i++) s = s * 10 + BumpFirst(xs); return $"{s}"; }),
            C("order.loop.array.while", () => { var xs = NewArray(); var s = 0; var i = 0; while (s < 3 && i < 9) { s = BumpFirst(xs); i++; } return Pair(s, i); }),
            C("order.loop.array.foreach", () => { var xs = NewArray(); var s = 0; foreach (var i in new[] { 1, 2, 3 }) s = s * 10 + BumpFirst(xs); return $"{s}"; }),
            C("order.loop.object", () => { var c = new Cell(0); var s = 0; for (var i = 0; i < 3; i++) s = s * 10 + c.Next(); return $"{s}"; }),
            C("order.loop.reads.once", () => { var c = new Cell(1); var a = c.Value; var s = 0; for (var i = 0; i < 3; i++) { s = s * 10 + a; c.N = 5; } return $"{s}"; }),
            C("order.lambda.captures.value", () => { var c = new Cell(1); var a = c.Value; Func<int> f = () => a; c.N = 2; return $"{f()}"; }),
            C("order.inline.argument", () => { var c = new Cell(0); return ReadThen(c, c.Next()); }),
            C("order.static.auto.property", () => { StaticAuto = 1; var a = StaticAuto; StaticAuto = 2; return Pair(a, StaticAuto); }),
            C("order.same.expression", () => { var c = new Cell(1); var s = Pair(c.N, c.Next()); return s + Pair(c.Next(), c.N) + (c.N * 10 + c.Next()); }),
            C("order.deconstruct", () => { var c = new Cell(1); var (a, b) = (c.N, c.Next()); return Pair(a, b); }),
            C("order.pattern.list", () => { var xs = new[] { 5, 6 }; if (xs is [var a, var b]) { xs[0] = 7; xs[1] = 8; return Pair(a, b); } return ""; }),
            C("order.pattern.property", () => { var c = new Cell(1); if (c is { N: var a }) { c.N = 2; return Pair(a, c.N); } return ""; }),
            C("order.switch.expression", () => { var c = new Cell(1); var a = c.N switch { 1 => c.Value, _ => 0 }; c.N = 2; return Pair(a, c.N); }),
            C("order.list.foreach.count", () => { var xs = new List<int> { 1, 2 }; var n = xs.Count; foreach (var x in xs.ToArray()) xs.Add(x); return Pair(n, xs.Count); }),
            C("order.string.join", () => { var xs = new[] { "a", "b" }; var s = string.Join(",", xs); xs[0] = "c"; return s; }),
            C("order.linq.to.list", () => { var xs = new[] { 1, 2 }; var l = xs.Select(x => x * 2).ToList(); xs[0] = 9; return J(l); }),
        };
    }
}
