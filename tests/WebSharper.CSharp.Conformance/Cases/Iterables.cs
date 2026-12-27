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
using System;
using System.Collections;
using System.Collections.Generic;
using System.Linq;
using WebSharper;
using static Conformance.H;

namespace Conformance
{
    [JavaScript]
    public static class Js
    {
        /// <summary>The items as JavaScript sees them</summary>
        [Inline("Array.from($s)")]
        public static T[] Items<T>(IEnumerable<T> s) => s.ToArray();
        [Inline("Math.max(...$s)")]
        public static int Max(IEnumerable<int> s) => s.Max();
        /// <summary>Takes only the first item, the enumerator is disposed</summary>
        [Inline("(function(s) { for (const x of s) return x; })($s)")]
        public static T First<T>(IEnumerable<T> s) => s.First();
    }

    [JavaScript] public class Range(int from, int to) : IEnumerable<int> { public IEnumerator<int> GetEnumerator() { for (int i = from; i <= to; i++) yield return i; } IEnumerator IEnumerable.GetEnumerator() => GetEnumerator(); }
    [JavaScript] public class RangeExplicit : IEnumerable<string> { IEnumerator<string> IEnumerable<string>.GetEnumerator() { yield return "a"; yield return "b"; } IEnumerator IEnumerable.GetEnumerator() => null; }
    [JavaScript] public class RangeDer() : Range(5, 6) { public string Name = "der"; }
    [JavaScript] public struct Pair3 : IEnumerable<int> { public int A; public IEnumerator<int> GetEnumerator() { yield return A; yield return A * 3; } IEnumerator IEnumerable.GetEnumerator() => GetEnumerator(); }
    [JavaScript] public record Tags(params string[] Names) : IEnumerable<string> { public IEnumerator<string> GetEnumerator() => ((IEnumerable<string>)Names).GetEnumerator(); IEnumerator IEnumerable.GetEnumerator() => GetEnumerator(); }
    [JavaScript] public class Bag<T> : IReadOnlyList<T> { readonly List<T> items = new(); public void Add(T x) => items.Add(x); public int Count => items.Count; public T this[int i] => items[i]; public IEnumerator<T> GetEnumerator() => items.GetEnumerator(); IEnumerator IEnumerable.GetEnumerator() => GetEnumerator(); }

    [JavaScript]
    public static class Iterables
    {
        static IEnumerable<int> Gen(List<string> log) { try { yield return 1; yield return 2; } finally { log.Add("done"); } }
        static IEnumerable<int> Goto(int n) { again: yield return n; if (--n > 0) goto again; }
        static string Attempt(Func<string> f) { try { return f(); } catch (InvalidOperationException e) { return "InvalidOperation:" + e.Message; } catch (Exception e) { return e.Message; } }
        static string S<T>(IEnumerable<T> s) => string.Join(",", s);

        public static List<(string, Func<string>)> Cases() => [
            C("iterable.list", () => S(Js.Items(new List<int> { 1, 2 })) + Js.Max([4, 7, 5])),
            C("iterable.dictionary", () => { var d = new Dictionary<string, int> { ["b"] = 1, ["a"] = 2 }; return S(Js.Items(d).Select(p => p.Key + p.Value)) + S(Js.Items(d.Keys)) + Js.Max(d.Values); }),
            C("iterable.hashset", () => S(Js.Items(new HashSet<int> { 3, 1, 3 })) + Js.Max(new HashSet<int> { 3, 1, 3 })),
            C("iterable.sorted", () => S(Js.Items(new SortedSet<int> { 3, 1, 2 })) + S(Js.Items(new SortedDictionary<int, string> { [2] = "b", [1] = "a" }).Select(p => p.Value))),
            C("iterable.linkedlist.queue.stack", () => S(Js.Items(new LinkedList<int>([1, 2]))) + S(Js.Items(new Queue<int>([1, 2]))) + S(Js.Items(new Stack<int>([1, 2])))),
            C("iterable.linq", () => S(Js.Items(new[] { 3, 1, 2 }.Where(x => x > 1).OrderBy(x => x))) + Js.Max(Enumerable.Range(1, 5)) + S(Js.Items(from x in new[] { 1, 2, 3 } group x by x % 2 into g select g.Key + ":" + Js.Max(g)))),
            C("iterable.iterator.method", () => { var log = new List<string>(); return S(Js.Items(Gen(log))) + S(log) + Js.First(Gen(log)) + S(log); }),
            C("iterable.iterator.goto", () => S(Js.Items(Goto(3))) + Js.First(Goto(5)) + S(Goto(2))),
            C("iterable.class", () => S(Js.Items(new Range(1, 3))) + S(Js.Items(new Range(1, 0))) + Js.First(new Range(4, 1000000000))),
            C("iterable.class.explicit", () => S(Js.Items(new RangeExplicit()))),
            C("iterable.class.inherited", () => { var r = new RangeDer(); return r.Name + S(Js.Items(r)); }),
            C("iterable.struct", () => S(Js.Items(new Pair3 { A = 2 }))),
            C("iterable.record", () => S(Js.Items(new Tags("x", "y")))),
            C("iterable.generic", () => S(Js.Items(new Bag<string> { "p", "q" })) + Js.Max(new Bag<int> { 5, 9 })),
            C("enumerate.dictionary.add", () => { var d = new Dictionary<int, int> { [1] = 1, [2] = 2 }; return Attempt(() => { foreach (var p in d) d[p.Key + 10] = 0; return "added"; }); }),
            C("enumerate.dictionary.remove", () => { var d = new Dictionary<int, int> { [1] = 1, [2] = 2, [3] = 3 }; return Attempt(() => { var s = ""; foreach (var (k, v) in d) { s += k; d.Remove(k); if (k == 1) d.Remove(2); } return s + d.Count; }); }),
            C("enumerate.dictionary.set", () => { var d = new Dictionary<int, int> { [1] = 1, [2] = 2 }; return Attempt(() => { foreach (var k in d.Keys) d[k] *= 10; return S(d.Values); }); }),
            C("enumerate.hashset.add", () => { var h = new HashSet<int> { 1, 2 }; return Attempt(() => { foreach (var x in h) h.Add(x + 2); return "added"; }); }),
            C("enumerate.hashset.remove", () => { var h = new HashSet<int> { 1, 2, 3 }; return Attempt(() => { foreach (var x in h) if (x != 2) h.Remove(x); return S(h); }); }),
        ];
    }
}
