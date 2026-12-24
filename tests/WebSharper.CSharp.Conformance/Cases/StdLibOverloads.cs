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
using WebSharper;
using static Conformance.H;

namespace Conformance
{
    [JavaScript]
    public class ArgMessage : ArgumentException
    {
        public ArgMessage(string message) : base(message) { }
        public ArgMessage(int code) : base(StdLibOverloads.Log("code " + code), StdLibOverloads.Log("param " + code)) { }
    }

    [JavaScript]
    public class ArgDefault : ArgumentException { }

    [JavaScript]
    public class NullParam : ArgumentNullException
    {
        public NullParam(string param) : base(param) { }
        public NullParam(string param, string message) : base(param, message) { }
    }

    [JavaScript]
    public class InvalidOpInner : InvalidOperationException
    {
        public InvalidOpInner() : base() { }
        public InvalidOpInner(string message, Exception inner) : base(message, inner) { }
    }

    [JavaScript]
    public class NoCaseDictionary : Dictionary<string, int>
    {
        public NoCaseDictionary() : base(StringComparer.OrdinalIgnoreCase) { }
    }

    [JavaScript]
    public class NoCaseCopy : Dictionary<string, int>
    {
        public NoCaseCopy(IDictionary<string, int> d) : base(d, StringComparer.OrdinalIgnoreCase) { }
    }

    [JavaScript]
    public class SizedDictionary : Dictionary<string, int>
    {
        public SizedDictionary() : base(10) { }
    }

    [JavaScript]
    public class LoggedDictionary : Dictionary<string, int>
    {
        public LoggedDictionary(int size) : base(StdLibOverloads.Log(size), StringComparer.OrdinalIgnoreCase) { }
    }

    [JavaScript]
    public class NoCaseSet : HashSet<string>
    {
        public NoCaseSet(IEnumerable<string> items) : base(items, StringComparer.OrdinalIgnoreCase) { }
    }

    [JavaScript]
    public class Descending : Comparer<int>
    {
        public override int Compare(int x, int y) => y.CompareTo(x);
    }

    [JavaScript]
    public class Parity : EqualityComparer<int>
    {
        public override bool Equals(int x, int y) => x % 2 == y % 2;
        public override int GetHashCode(int x) => x % 2;
    }

    /// <summary>[Name] on constructors names the static factory functions of the JavaScript class.</summary>
    [JavaScript]
    public class NamedPoint
    {
        public int X, Y;
        [Name("FromXY")]
        public NamedPoint(int x, int y) { X = x; Y = y; }
        [Name("FromBoth")]
        public NamedPoint(int xy) : this(xy, xy) { }
    }

    /// <summary>Classes of the standard library through each constructor overload, also as base classes.</summary>
    // several constructors, and a base class that has several too: TypeScript checks the static factories of the two
    [JavaScript]
    public class NumberNames : Dictionary<int, string>
    {
        public NumberNames() { }
        public NumberNames(int first) : base(4) { this[first] = "first"; }
        public NumberNames(IDictionary<int, string> d, string last) : base(d) { this[99] = last; }
    }

    [JavaScript]
    public class PairMap<K, V> : Dictionary<K, V>
    {
        public PairMap() { }
        public PairMap(K key, V value) { Add(key, value); }
        public PairMap(V value, params K[] keys) { foreach (var k in keys) Add(k, value); }
    }

    [JavaScript]
    public class TextShape { public string Text; public TextShape() { Text = "s"; } public TextShape(string s) { Text = s; } }

    [JavaScript]
    public class SizedShape : TextShape { public SizedShape() { } public SizedShape(int size) : base(size + "") { } }

    [JavaScript]
    public class TaggedShape<T> : TextShape { public T Tag; public TaggedShape() : base("t") { } public TaggedShape(string s) : base(s) { } public TaggedShape(string s, T tag) : base(s) { Tag = tag; } }

    [JavaScript]
    public class IntShape : TaggedShape<int> { public IntShape() : base("i", 1) { } public IntShape(string s) : base(s, 5) { } }

    [JavaScript]
    public class WordCount { public string W; public int N; public void Deconstruct(out string w, out int n) { w = W; n = N; } }

    [JavaScript]
    public class LongWords : WordCount { public LongWords(string w, int n) { W = w; N = n; } }

    [JavaScript]
    public static class TimeParts { public static void Deconstruct(this TimeSpan t, out int hours, out int minutes) { hours = t.Hours; minutes = t.Minutes; } }

    [JavaScript]
    public class Words : HashSet<string> { public Words() { } public Words(string text) : base(text.Split(' ')) { } }

    [JavaScript]
    public static class StdLibOverloads
    {
        static readonly List<string> log = new List<string>();

        public static T Log<T>(T x) { log.Add(x.ToString()); return x; }

        static string Pairs(IEnumerable<KeyValuePair<string, int>> d) => J(d.Select(x => x.Key.ToLower() + x.Value));

        public static List<(string, Func<string>)> Cases() => new List<(string, Func<string>)>
        {
            C("overload.inherit.argument", () => $"{new ArgMessage("m").Message},{new ArgDefault().Message},{new NullParam("p").Message},{new NullParam("p", "m").Message},{new NullParam("p").ParamName}"),
            C("overload.inherit.arguments", () => { log.Clear(); var e = new ArgMessage(5); var d = new LoggedDictionary(7) { ["a"] = 1 }; d["A"] = 2; return $"{e.Message},{e.ParamName},{Pairs(d)},{J(log)}"; }),
            C("overload.inherit.inner", () => $"{new InvalidOpInner().Message},{new InvalidOpInner("m", new Exception("i")).InnerException.Message}"),
            C("overload.inherit.catch", () => { try { throw new NullParam("x"); } catch (ArgumentOutOfRangeException) { return "range"; } catch (ArgumentNullException e) { return "null:" + e.ParamName; } }),
            C("overload.dictionary.inherit", () => { var d = new NoCaseDictionary(); d["a"] = 1; d["A"] = 2; var e = new NoCaseCopy(d); e["B"] = 3; e["b"] = 4; var s = new SizedDictionary { ["x"] = 1 }; return Pairs(d) + Pairs(e) + Pairs(s); }),
            C("overload.dictionary.capacity", () => { var i = 0; var d = new Dictionary<string, int>(i++) { ["a"] = 1 }; return Pairs(d) + i; }),
            C("overload.dictionary.pairs", () => Pairs(new Dictionary<string, int>(new[] { new KeyValuePair<string, int>("a", 1), new KeyValuePair<string, int>("b", 2) }))),
            C("overload.hashset.inherit", () => J(new NoCaseSet(new[] { "a", "A", "b" }))),
            C("overload.comparer.inherit", () => { var l = new List<int> { 1, 3, 2 }; l.Sort(new Descending()); IComparer<int> c = new Descending(); return $"{J(l)},{c.Compare(1, 2)}"; }),
            C("overload.equalitycomparer.inherit", () => { IEqualityComparer<int> c = new Parity(); return $"{c.Equals(1, 3)},{J(new[] { 1, 2, 3 }.Distinct(c))}"; }),
            C("overload.name.constructor", () => { var a = new NamedPoint(1, 2); var b = new NamedPoint(3); return $"{a.X}{a.Y}{b.X}{b.Y}"; }),
            C("overload.linq", () => { var l = new[] { 5, 6, 7 }; return $"{J(l.Select((x, i) => x * i))},{J(l.Where((x, i) => i != 1))},{l.FirstOrDefault(x => x > 9, 1)},{l.Last(x => x < 7)},{J(l.Take(1..))}"; }),
            C("overload.linq.grouping", () => J(new[] { 1, 2, 3 }.GroupBy(x => x % 2).Select(g => g.Key + ":" + g.Count())) + new[] { 1, 2, 3 }.ToLookup(x => x % 2)[1].Sum()),
            C("overload.linq.nullable", () => { var l = new int?[] { 1, null, 4 }; return $"{l.Sum()},{l.Max()},{l.Min()},{l.Average()}"; }),
            C("overload.dictionary.getvalueordefault", () => { var d = new Dictionary<string, int> { ["a"] = 1 }; return $"{d.GetValueOrDefault("a")},{d.GetValueOrDefault("b")},{d.GetValueOrDefault("b", 7)}"; }),
            C("overload.datetime.tryparse", () => { var ok = DateTime.TryParse("x", out var d); return $"{ok},{d.Year}"; }),
            C("member.deconstruct.nested", () => { var p = KeyValuePair.Create("a", (1, KeyValuePair.Create(2L, "b"))); var (k, (n, (l, s))) = p; string k2; (k2, _) = p; foreach (var ((x, y), z) in new[] { (KeyValuePair.Create(5, 'c'), true) }) k += $"{x + 1}{y}{z}"; return $"{k},{n + 1},{l + 1},{s},{k2}"; }),
            C("member.deconstruct.extension", () => { var (h, m) = TimeSpan.FromMinutes(125); var r = $"{h},{m}"; foreach (var (a, (b, c)) in new[] { ("x", TimeSpan.FromMinutes(61)) }) r += $";{a},{b},{c}"; return r; }),
            C("member.deconstruct.inherited", () => { var (w, n) = new LongWords("ab", 3); return new LongWords("cd", 4) is var (x, y) ? $"{w},{n},{x},{y}" : ""; }),
            C("member.deconstruct.null", () => { string s; int n; object o; (s, n) = (null, 1); var r = $"{s == null},{n}"; (o, (s, n)) = (null, KeyValuePair.Create("a", 2)); return $"{r},{o == null},{s},{n}"; }),
            C("member.deconstruct.pattern", () => { var t = TimeSpan.FromMinutes(125); var r = t is (2, var m) ? $"{m}" : "no"; if (t is var (h, n)) r += $",{h},{n}"; if ((t, new LongWords("ab", 3)) is var ((a, b), (w, l))) r += $",{a},{b},{w},{l}"; return r + (KeyValuePair.Create(1, t) is (1, (2, _)) ? ",yes" : ",no"); }),
            C("member.keyvaluepair", () => { var p = KeyValuePair.Create("a", 1); var (k, v) = p; var r = k + v; foreach (var (a, b) in new Dictionary<string, int> { ["x"] = 2 }) r += a + b; return r; }),
            C("member.math.divrem", () => { var (q, r) = Math.DivRem(17, 5); var (s, t) = Math.DivRem(-17L, 5L); return $"{q},{r},{s},{t}"; }),
            C("member.sorted.collections", () => { var d = new SortedDictionary<int, string> { [2] = "b", [1] = "a" }; var r = ""; foreach (var k in d.Keys) r += k; foreach (var v in d.Values) r += v; IDictionary<int, string> i = d; i.Add(0, "z"); ICollection<int> s = new SortedSet<int> { 3, 1, 3 }; s.Add(2); return $"{r},{i[0]},{J(i.Keys)},{i.Remove(5)},{J(s)},{new SortedSet<int>().Max},{new SortedSet<int>(s).Min}"; }),
            C("member.sequenceequal", () => $"{new[] { 1, 2 }.SequenceEqual(new[] { 3, 4 })},{new[] { 1, 2 }.SequenceEqual(new List<int> { 1, 2 })}"),
            C("member.exception.inner", () => { var e = new ArgumentException("m", new Exception("i")); var a = new AggregateException(); return $"{e.Message},{e.InnerException.Message},{a.InnerExceptions.Count},{Convert.ToString(5)},{Convert.ToString((object)null)}"; }),
            C("member.params.split", () => J("a b,c".Split(' ', ',')) + J("a--b".Split("--")) + J("a,,b".Split(',', StringSplitOptions.RemoveEmptyEntries)) + J("a b\tc".Split()) + J("a b".Split((char[])null)) + J("a b".Split("")) + J("a b,c".Split(new[] { "", "," }, StringSplitOptions.None))),
            C("member.params.join", () => string.Join("-", 1, 2, 3) + string.Join('-', "a", "b") + string.Join('-', 1, "b", null) + string.Join(',', new[] { 1, 2 }) + string.Join(',', new List<string> { "a", "b" })),
            C("member.params.concat", () => string.Concat("a", "b", "c", "d", "e") + string.Concat(1, 2, 3, 4, 5) + string.Format("{0}{1}{2}{3}", 1, 2, 3, 4)),
            C("member.params.delegate", () => { var r = ""; Action a = () => r += "a"; Action b = () => r += "b"; ((Action)Delegate.Combine(a, b, a))(); return r; }),
            C("member.params.cancellationtoken", () => { var s = new System.Threading.CancellationTokenSource(); var t = new System.Threading.CancellationTokenSource(); var l = System.Threading.CancellationTokenSource.CreateLinkedTokenSource(default, s.Token, t.Token); var m = System.Threading.CancellationTokenSource.CreateLinkedTokenSource(s.Token); t.Cancel(); return $"{l.IsCancellationRequested},{m.IsCancellationRequested}"; }),
            C("member.params.console", () => { Console.WriteLine("{0}{1}{2}{3}", 1, 2, 3, 4); Console.Out.WriteLine("{0}{1}{2}{3}", 1, 2, 3, 4); return ""; }),
            C("member.stringbuilder.appendformat", () => new System.Text.StringBuilder().AppendFormat("{0}", 0).AppendFormat("{0}{1}", 1, 2).AppendFormat("{0}{1}{2}", 1, 2, 3).AppendFormat("{0}{1}{2}{3}", 1, 2, 3, 4).AppendFormat("{0}", new object[] { "x" }).ToString()),
            C("member.stringbuilder.appendjoin", () => new System.Text.StringBuilder().AppendJoin(",", 1, 2, 3).AppendJoin(';', "a", "b").AppendJoin("+", new[] { "c", "d" }).AppendJoin('-', new List<int> { 4, 5 }).ToString()),
            C("member.cancellationtoken.default", () => { string M(int a, System.Threading.CancellationToken ct = default) { ct.Register(() => { }); return ct.IsCancellationRequested.ToString(); } System.Threading.CancellationToken t = default; var r = ""; new System.Threading.CancellationToken(true).Register(() => r += "r"); return r + M(1) + t.CanBeCanceled + (t != new System.Threading.CancellationToken(true)) + t.IsCancellationRequested + new System.Threading.CancellationToken().IsCancellationRequested + new System.Threading.CancellationToken(true).IsCancellationRequested + (t == System.Threading.CancellationToken.None); }),
            C("member.inherit.constructors", () => J(new NumberNames().Keys) + J(new NumberNames(3).Keys) + J(new NumberNames(new NumberNames(4), "l").Values)
                + J(new PairMap<int, string>().Keys) + J(new PairMap<int, string>(1, "a").Keys) + J(new PairMap<int, string>("b", 1, 2).Keys)
                + new SizedShape().Text + new SizedShape(4).Text + new TaggedShape<int>().Text + new TaggedShape<int>("x", 3).Tag + new IntShape().Tag + new IntShape("y").Tag
                + J(new Words()) + J(new Words("a b a"))),
            C("member.task.when", () => { var t = System.Threading.Tasks.Task.FromResult(1); var u = System.Threading.Tasks.Task.FromResult(2); return $"{J(System.Threading.Tasks.Task.WhenAll(t, u).Result)},{System.Threading.Tasks.Task.WhenAny(t, u).Result.Result},{System.Threading.Tasks.Task.WhenAny(t, u, u).Result.Result},{System.Threading.Tasks.Task.WhenAll().IsCompleted}"; }),
            C("overload.interlocked", () => { var x = 5; var a = System.Threading.Interlocked.CompareExchange(ref x, 7, 5); var b = System.Threading.Interlocked.CompareExchange(ref x, 9, 5); return $"{a},{b},{x}"; }),
        };
    }
}
