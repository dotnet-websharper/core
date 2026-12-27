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
using System.Collections.Generic;
using System.Linq;
using System.Threading.Tasks;
using WebSharper;
using static Conformance.H;

namespace Conformance
{
    public delegate int SumOf(params int[] xs);
    [JavaScript] public interface ILog { string Log(string a, params object[] xs); }
    [JavaScript] public class Logger : ILog { public string Prefix = "p"; public string Log(string a, params object[] xs) => Prefix + a + xs.Length + string.Join("", xs); }
    [JavaScript] public class ExplicitLogger : ILog { string ILog.Log(string a, params object[] xs) => "x" + a + xs.Length; }
    [JavaScript] public class Virt { public virtual int F(params int[] xs) => xs.Length; public int Call() => F(1, 2); }
    [JavaScript] public class VirtDer : Virt { public override int F(params int[] xs) => base.F(xs) * 10 + xs.Sum(); }
    [JavaScript] public class Holder<T> { public T[] Items; public Holder(params T[] xs) { Items = xs; } public Holder<T> With(params T[] xs) => new Holder<T>(Items.Concat(xs).ToArray()); }

    [JavaScript] public class HolderPrimary(int x) : Holder<int>(x, x + 1);
    [JavaScript] public class HolderBase : Holder<string> { public HolderBase(params string[] xs) : base(xs) { } public HolderBase(int n) : this("n", n.ToString()) { } public HolderBase(char c) : base("c") { } }
    [JavaScript] public class Totals { public int Total; public int Add(params int[] xs) { foreach (var x in xs) Total += x; return Total; } }
    [JavaScript] public class Kept { public int[] Items; public int[] Prop { get; set; } public void Set(params int[] xs) { Items = xs; Prop = xs; } public (int, int[]) Pair(params int[] xs) => (xs.Length, xs); }

    [JavaScript]
    public static class ParamsExt
    {
        public static bool OneOf(this string s, params string[] options) => options.Contains(s);
    }

    [JavaScript]
    public static class Params
    {
        static int Sum(params int[] xs) { var s = 0; foreach (var x in xs) s += x; return s; }
        static int Count(params object[] xs) => xs.Length;
        static string Head(string first, params string[] rest) => first + ":" + string.Join(",", rest);
        static string Opt(int a, int b = 7, params int[] xs) => $"{a}{b}{xs.Length}";
        static string Join<T>(params T[] xs) => string.Join("|", xs);
        static T[] Arr<T>(params T[] xs) => xs;
        static void SetFirst(params int[] xs) => xs[0] = 9;
        static void Bump(params int[] xs) { for (var i = 0; i < xs.Length; i++) xs[i] += 1; }
        static void SortAll(params int[] xs) => Array.Sort(xs);
        static void Change(int[] xs) { xs[0] += 100; }
        static void ViaChange(params int[] xs) => Change(xs);
        static IEnumerable<int> Tens(params int[] xs) => xs.Select(x => x * 10);
        static int SumTens(params int[] xs) => xs.Select(x => x * 10).Where(x => x > 10).Sum();
        static string NullCheck(params string[] xs) => xs == null ? "null" : xs.Length.ToString();
        static string NullPattern(params string[] xs) => xs is null ? "null" : xs.Length.ToString();
        static int NullOr(params int[] xs) => xs?.Length ?? -1;
        static int Reassign(params int[] xs) { if (xs.Length == 0) xs = new[] { 5 }; return xs[0]; }
        static int Pass(params int[] xs) => Sum(xs) * 100 + Sum(xs.Length, xs[0]);
        static int Rec(int acc, params int[] xs) => xs.Length == 0 ? acc : Rec(acc * 10 + xs[0], xs.Skip(1).ToArray());
        static IEnumerable<int> Twice(params int[] xs) { foreach (var x in xs) { yield return x; yield return x; } }
        static Func<int> Later(params int[] xs) => () => xs.Length + xs[0];
        static string Funcs(params Func<int, int>[] fs) => string.Join(",", fs.Select((f, i) => f(i)));
        static string Nested(params int[][] xs) => string.Join(";", xs.Select(x => string.Join(",", x)));
        static int Apply(Func<int[], int> f) => f(new[] { 4, 5 });
        static string OutFirst(out int a, params int[] xs) { a = xs.Length; return "o" + a; }
        static int CountList(params List<int> xs) { xs.Add(1); return xs.Count; }
        static int SumSeq(params IEnumerable<int> xs) => xs.Sum();
        static int CountSeqs(params IEnumerable<int>[] xs) => xs.Length;
        static bool Same(int[] a, params int[] xs) => (object)a == (object)xs;
        static int Local(params int[] xs) { var ys = xs; ys[0] = 8; return ys.Length; }
        static string log = "";
        static int L(int x) { log += x; return x; }
        [Inline] static int InlineSum(params int[] xs) => Sum(xs) + xs.Length;

        public static List<(string, Func<string>)> Cases() => new()
        {
            C("params.expanded", () => $"{Sum()} {Sum(1)} {Sum(1, 2, 3)}"),
            C("params.array", () => { var a = new[] { 1, 2, 3 }; return $"{Sum(a)} {Sum(new[] { 4, 5 })} {Sum(new int[0])} {Sum(a.Where(x => x > 1).ToArray())}"; }),
            C("params.object", () => $"{Count(1, "a", null)} {Count(new object[] { 1, 2 })} {Count(new[] { 1, 2 })} {Count((object)new object[] { 1, 2 })} {Count(new[] { "a", "b" })}"),
            C("params.after.others", () => $"{Head("a")} {Head("a", "b", "c")} {Head("a", new[] { "x" })}"),
            C("params.optional", () => $"{Opt(1)} {Opt(1, 2)} {Opt(1, 2, 3, 4)}"),
            C("params.named", () => $"{Head(rest: new[] { "x", "y" }, first: "f")} {Opt(xs: new[] { 1, 2 }, a: 3)}"),
            C("params.generic", () => $"{Join(1, 2)} {Join("a", "b", "c")} {Join<object>(1, "b")}"),
            C("params.returned", () => { var a = Arr(1, 2, 3); a[0] = 5; return $"{a.Length} {a[0]} {a.Sum()}"; }),
            C("params.item.set", () => { var a = new[] { 1, 2 }; SetFirst(a); SetFirst(3); return $"{a[0]}"; }),
            C("params.item.bump", () => { var a = new[] { 1, 2 }; Bump(a); return Join(a); }),
            C("params.sorted", () => { var a = new[] { 3, 1, 2 }; SortAll(a); return Join(a); }),
            C("params.changed.by.method", () => { var a = new[] { 1, 2 }; ViaChange(a); ViaChange(3); return Join(a); }),
            C("params.read.later", () => { var a = new[] { 1, 2 }; var f = Later(a); var s = Tens(a); var t = Twice(a); a[0] = 7; return $"{f()} {Join(s.ToArray())} {Join(t.ToArray())}"; }),
            C("params.lazy.methods", () => $"{SumTens(1, 2, 3)} {SumTens(new[] { 4 })}"),
            C("params.null", () => $"{NullCheck(null)} {NullCheck((string)null)} {NullCheck()} {NullPattern(null)} {NullOr(null)} {NullOr(1, 2)}"),
            C("params.reassigned", () => { var a = new[] { 1 }; return $"{Reassign()} {Reassign(a)} {a.Length}"; }),
            C("params.passed.on", () => $"{Pass(1, 2, 3)}"),
            C("params.recursive", () => $"{Rec(0, 1, 2, 3)}"),
            C("params.iterator", () => Join(Twice(1, 2).ToArray())),
            C("params.closure", () => { var a = new[] { 7, 8 }; return $"{Later(1, 2)()} {Later(a)()}"; }),
            C("params.functions", () => Funcs(x => x + 1, x => x * 5)),
            C("params.nested.arrays", () => $"{Nested(new[] { 1, 2 }, new[] { 3 })} {Nested(new[] { new[] { 1 } })}"),
            C("params.method.group", () => { Func<int[], int> f = Sum; SumOf g = Sum; return $"{f(new[] { 1, 2 })} {g(1, 2, 3)} {g()} {Apply(Sum)}"; }),
            C("params.lambda", () => { var f = (params int[] xs) => xs.Length; SumOf g = xs => xs.Length * 2; return $"{f(1, 2)} {f()} {g(1, 2, 3)}"; }),
            C("params.local", () => { int F(string a, params int[] xs) => a.Length + xs.Length; return $"{F("ab", 1, 2)} {F("ab", new[] { 1 })} {F("")}"; }),
            C("params.instance", () => { var l = new Logger(); l.Prefix = "q"; ILog i = l, e = new ExplicitLogger(); return $"{l.Log("a", 1, 2)} {i.Log("b", 3)} {i.Log("c")} {e.Log("d", 1, 2, 3)} {i.Log("e", new object[] { 4, 5 })}"; }),
            C("params.virtual", () => { Virt a = new Virt(), b = new VirtDer(); return $"{a.F(1, 2, 3)} {b.F(1, 2, 3)} {b.Call()} {b.F(new[] { 4 })}"; }),
            C("params.constructor", () => $"{new Holder<int>(1, 2).With(3, 4).Items.Sum()} {new Holder<string>().With("a").Items.Length}"),
            C("params.extension", () => $"{"a".OneOf("b", "a")} {"a".OneOf()} {"x".OneOf(new[] { "x" })}"),
            C("params.out", () => { var s = OutFirst(out var a, 1, 2); return s + a; }),
            C("params.inline", () => $"{InlineSum(1, 2)} {InlineSum(new[] { 3 })}"),
            C("params.order", () => { log = ""; Sum(L(1), L(2), Sum(L(3), L(4))); return log; }),
            C("params.constructor.chained", () => $"{Join(new HolderPrimary(3).Items)} {Join(new HolderBase(5).Items)} {Join(new HolderBase('x').Items)} {Join(new HolderBase("a", "b").Items)}"),
            C("params.collection.list", () => $"{CountList()} {CountList(5)} {CountList(5, 6)} {CountList(new List<int> { 1, 2, 3 })}"),
            C("params.collection.enumerable", () => $"{SumSeq()} {SumSeq(5)} {SumSeq(5, 6)} {SumSeq(new[] { 1, 2, 3 })} {SumSeq(new List<int> { 1, 2 })}"),
            C("params.of.enumerables", () => $"{CountSeqs(new[] { 1, 2 })} {CountSeqs(new[] { 1 }, new List<int>())} {CountSeqs()}"),
            C("params.same.array", () => { var a = new[] { 1 }; return $"{Same(a, a)} {Same(a, 2)}"; }),
            C("params.other.name", () => { var a = new[] { 1, 2 }; return $"{Local(a)} {a[0]}"; }),
            C("params.kept", () => { var a = new[] { 1, 2 }; var k = new Kept(); k.Set(a); a[0] = 5; var (n, p) = k.Pair(a); p[1] = 7; return $"{k.Items[0]} {k.Prop[0]} {n} {a[1]}"; }),
            C("params.delegate.instance", () => { var c = new Totals(); SumOf g = c.Add; SumOf h = c.Add, s = Sum, t = Sum; return $"{g(1, 2)} {g()} {h(new[] { 3 })} {c.Total} {g == h} {s == t} {s == g}"; }),
            C("params.delegate.combined", () => { var c = new Totals(); SumOf g = c.Add; g += Sum; g += c.Add; g(1, 2); g -= c.Add; g(5); return $"{c.Total}"; }),
            C("params.many", () => $"{Sum(Enumerable.Range(1, 50000).ToArray())}"),
        };
    }
}
