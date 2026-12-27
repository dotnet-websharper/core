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
    public class Counter
    {
        public static int Instances;
        public int Value { get; private set; }
        public Counter() { Instances++; }
        public event Action<int> Changed;
        public void Inc() { Value++; Changed?.Invoke(Value); }
        public int this[int i] => Value * i;
        public static Counter operator +(Counter c, int n) { for (var i = 0; i < n; i++) c.Inc(); return c; }
        public static implicit operator int(Counter c) => c.Value;
    }

    [JavaScript]
    public class CustomException : Exception
    {
        public int Code { get; }
        public CustomException(string message, int code) : base(message) { Code = code; }
    }

    [JavaScript]
    public class Defaults { public (int X, int Y) T; public Guid G; public KeyValuePair<int, string> K; public bool F; public char C; }

    [JavaScript]
    public struct MutPoint { public int X; public void Move() { X++; } }

    [JavaScript]
    public static class Language
    {
        static string DefaultArgs(MutPoint p = default, (int, int) t = default, Guid g = default) => $"{p.X},{t.Item2},{B(g == Guid.Empty)}";
        static string Opt(int a, int b = 2, string c = "c") => $"{a},{b},{c}";
        static int Sum(params int[] xs) => xs.Sum();
        static void Out(out int a, ref int b) { a = 5; b *= 2; }
        static string Names(string first = "f", string last = "l") => first + last;
        static IEnumerable<int> Fib() { int a = 0, b = 1; while (true) { yield return a; (a, b) = (b, a + b); } }
        static IEnumerable<string> WithFinally(List<string> log) { try { yield return "a"; yield return "b"; } finally { log.Add("finally"); } }
        static IEnumerable<int> YieldBreak(int n) { for (int i = 0; ; i++) { if (i >= n) yield break; yield return i; } }
        static IEnumerable<int> WithLocalIterator() { IEnumerable<int> G(int n) { yield return n; if (n > 1) yield break; yield return n + 1; } yield return 0; foreach (var x in G(1)) yield return x; foreach (var x in G(5)) yield return x; }
        class LocalIterator { int n; public LocalIterator(int n) { this.n = n; } public List<int> Items() { IEnumerable<int> F() { for (int i = 0; i < n; i++) yield return i * this.n; } return F().ToList(); } }
        static IEnumerable<int> Down(int n) { while (n > 0) yield return n--; }
        static IEnumerable<int> DownGoto(int n) { again: yield return n--; if (n > 0) goto again; }
        static IEnumerable<string> Steps(string s, int n = 2) { for (; n > 0; n--) { s += "+"; yield return s; } }
        static IEnumerable<int> CountUp(int n, List<Func<int>> fs) { fs.Add(() => n); for (var i = 0; i < 2; i++) yield return ++n; }
        static IEnumerator<int> Two(List<string> log) { log.Add("start"); yield return 1; yield return 2; }
        static System.Collections.IEnumerable Mixed() { yield return 1; yield return "a"; yield return true; }
        static System.Collections.IEnumerable MixedGoto(int n) { again: yield return n; n--; if (n > 0) goto again; yield return "end"; }
        static System.Collections.IEnumerator MixedEnumerator() { yield return 'c'; yield return 2.5; }
        static IEnumerator<int> TwoGoto() { int i = 0; again: yield return i; i++; if (i < 2) goto again; }
        static string Drain(System.Collections.IEnumerator e) { var r = ""; while (e.MoveNext()) r += e.Current + ";"; return r; }
        class Bag : IEnumerable<int>
        {
            readonly int[] items;
            public Bag(params int[] items) { this.items = items; }
            public IEnumerator<int> GetEnumerator() { foreach (var x in items) yield return x * 10; }
            System.Collections.IEnumerator System.Collections.IEnumerable.GetEnumerator() => GetEnumerator();
        }
        static string OuterGeneric<U>(U u, List<U> log) { string Inner<T>(T t) { log.Add(u); return $"{u}{t}"; } Func<U, string> f = x => { V Id<V>(V v) => v; return Id(x) + Inner(Id(2)); }; return Inner(1) + Inner("x") + f(u); }
        static IEnumerable<string> Upper(string s) { foreach (var c in s) { if (c == ' ') continue; yield return char.ToUpper(c).ToString(); } }
        // the argument is read twice, around a call that may assign the variable passed in
        [Inline] static string ReadAround(int x, Action f) { var before = x; f(); return $"{before},{x}"; }
        [Inline] static int ReadTwice(int x, Func<int> f) => x + f() + x;
        class InlineMembers
        {
            string log = "";
            public InlineMembers Log(string s) { log += s; return this; }
            public string Text() => log;
            [Inline] public string Get() => Text();
            [Inline] public object GetCast() => (string)Text() + (log == "" ? "empty" : "");
            [Inline] public string Twice() => log + log;
            [Inline] public string Add(string s) => Log(s).Text();
            [Inline] public string AddTwo(string a, string b) => Log(b + a).Text() + a;
            [Inline] public string Block(int n) { var r = ""; for (int i = 0; i < n; i++) r += log + i; return r; }
            [Inline] public void Clear() { log = ""; }
            [Inline] public Func<string, string> Later() => x => Log(x).Text();
            [Inline] public string AddAll(params string[] xs) => Log(string.Concat(xs)).Text();
            public string Prop { [Inline] get => log + "!"; [Inline] set { log = value + value; } }
            public string this[int i] { [Inline] get => log.Substring(i, 1); }
            public string Nested() { var f = Later(); return f("n") + Add("m") + Twice(); }
        }

        public static List<(string, Func<string>)> Cases() => new List<(string, Func<string>)>
        {
            C("closure.loop.capture.for", () => { var fs = new List<Func<int>>(); for (int i = 0; i < 3; i++) fs.Add(() => i); return J(fs.Select(f => f())); }),
            C("closure.loop.capture.foreach", () => { var fs = new List<Func<int>>(); foreach (var i in new[] { 0, 1, 2 }) fs.Add(() => i); return J(fs.Select(f => f())); }),
            C("closure.mutation", () => { int x = 1; Action inc = () => x++; inc(); inc(); return $"{x}"; }),
            C("closure.mutation.read.before.call", () => { int n = 0; Action f = () => n++; var before = n; f(); return $"{before},{n}"; }),
            C("closure.mutation.local.function", () => { int n = 0; void Inc() => n++; var before = n; Inc(); return $"{before},{n}"; }),
            C("closure.mutation.inline.arg.statements", () => { int n = 0; return ReadAround(n, () => n++); }),
            C("closure.mutation.inline.arg.expression", () => { int n = 0; var r = ReadTwice(n, () => { n++; return 0; }); return $"{r},{n}"; }),
            C("closure.mutation.inline.arg.earlier.closure", () => { int n = 0; Action f = () => n++; return ReadAround(n, f); }),
            C("closure.mutation.inline.arg.earlier.func", () => { int n = 0; Func<int> f = () => { n++; return 0; }; var r = ReadTwice(n, f); return $"{r},{n}"; }),
            C("inline.instance.no.arguments", () => { var m = new InlineMembers(); return $"{m.Log("a").Get()},{m.Get()},{m.GetCast()},{new InlineMembers().GetCast()},{m.Log("b").Twice()}"; }),
            C("inline.instance.arguments", () => { var m = new InlineMembers(); return $"{m.Add("a")},{m.AddTwo("b", "c")},{new InlineMembers().Log("x").AddTwo("y", "z")},{m.Block(2)},{m.AddAll("p", "q")}"; }),
            C("inline.instance.void", () => { var m = new InlineMembers().Log("a"); m.Clear(); return m.Log("b").Get(); }),
            C("inline.instance.closure", () => { var m = new InlineMembers(); var f = m.Log("a").Later(); return $"{f("b")},{f("c")},{m.Nested()}"; }),
            C("inline.instance.properties", () => { var m = new InlineMembers(); m.Prop = "ab"; return $"{m.Prop},{m[1]},{m.Log("c").Prop}"; }),
            C("inline.instance.evaluation.order", () => { var r = ""; InlineMembers M() { r += "m"; return new InlineMembers(); } string S(string s) { r += s; return s; } return M().AddTwo(S("a"), S("b")) + "," + M().Twice() + "," + r; }),
            C("inline.instance.in.lambda", () => J(new[] { "a", "b" }.Select(x => new InlineMembers().Log(x).Twice() + new InlineMembers().Add(x)))),
            C("local.function.recursive", () => { int Fact(int n) => n <= 1 ? 1 : n * Fact(n - 1); return $"{Fact(10)}"; }),
            C("static.local.function", () => { static int Sq(int n) => n * n; return $"{Sq(7)}"; }),
            C("local.function.default.params", () => { int F(int a = 5) { a++; return a; } static string G(string s = "d", bool b = true, char c = 'x', DayOfWeek d = DayOfWeek.Friday) => s + B(b) + c + (int)d; return $"{F()},{F(1)},{G()},{G("a", false)}"; }),
            C("local.function.default.params.named", () => { string F(string first = "f", string last = "l", int n = 2) => first + last + n; return $"{F(last: "L")},{F(n: 3)},{F(n: 4, first: "F")}"; }),
            C("local.function.default.params.null", () => { string F(string s = "d", int? n = 1) => (s ?? "null") + (n.HasValue ? n.Value.ToString() : "null"); return $"{F()},{F(null)},{F("a", null)}"; }),
            C("local.function.default.params.struct", () => { string F(MutPoint p = default, (int, int) t = default, string s = null) => $"{p.X},{t.Item2},{B(s == null)}"; return F(); }),
            C("local.function.default.params.recursive", () => { int Fact(int n, int acc = 1) => n <= 1 ? acc : Fact(n - 1, acc * n); return $"{Fact(5)}"; }),
            C("local.function.params.array", () => { int F(int a = 1, params int[] r) => a * 10 + r.Length; return $"{F()},{F(2)},{F(1, 2, 3)}"; }),
            C("local.function.iterator", () => { IEnumerable<int> F(int from, int count = 3) { for (int i = 0; i < count; i++) yield return from + i; } var e = F(5); return J(e) + J(e) + J(F(1, 2)); }),
            C("local.function.iterator.foreach", () => { static IEnumerable<int> Twice(IEnumerable<int> xs) { foreach (var x in xs) { yield return x; yield return x; } } return J(Twice(new[] { 1, 2 })) + J(Twice(new List<int> { 3 })); }),
            C("local.function.iterator.lazy", () => { var log = new List<string>(); IEnumerable<int> F() { try { for (int i = 0; ; i++) { log.Add($"y{i}"); yield return i; } } finally { log.Add("finally"); } } var e = F(); log.Add("start"); foreach (var x in e) if (x == 1) break; return J(log); }),
            C("local.function.iterator.yield.break", () => { IEnumerable<int> F(int n) { yield return 1; if (n == 0) yield break; yield return 2; } return J(F(0)) + J(F(1)); }),
            C("local.function.iterator.recursive", () => { IEnumerable<int> F(int n) { if (n == 0) yield break; foreach (var x in F(n - 1)) yield return x; yield return n; } return J(F(4)); }),
            C("local.function.iterator.goto", () => { IEnumerable<int> F() { int i = 0; again: yield return i; i++; if (i < 3) goto again; } return J(F()); }),
            C("local.function.iterator.capture", () => { var fs = new List<Func<int>>(); IEnumerable<int> F() { for (int i = 0; i < 3; i++) { int j = i * 2; fs.Add(() => j); yield return j; } } var r = J(F()); return r + J(fs.Select(f => f())); }),
            C("local.function.iterator.nested", () => { IEnumerable<int> F() { IEnumerable<int> G(int n) { yield return n; yield return n + 1; } foreach (var x in G(1)) yield return x; foreach (var x in G(5)) yield return x; } return J(F()); }),
            C("local.function.iterator.in.iterator", () => J(WithLocalIterator())),
            C("local.function.iterator.this", () => J(new LocalIterator(3).Items())),
            C("local.function.generic", () => { static T Id<T>(T x) => x; static string Pair<A, B>(A a, B b) => $"{a}:{b}"; return Id(1) + Id("a") + Pair(2, true) + Pair("x", 'y'); }),
            C("local.function.generic.constraint", () => { static T Max<T>(T a, T b) where T : IComparable<T> => a.CompareTo(b) >= 0 ? a : b; return $"{Max(3, 7)},{Max("b", "a")}"; }),
            C("local.function.generic.recursive", () => { static List<T> Rev<T>(List<T> xs) => xs.Count == 0 ? new List<T>() : Rev(xs.Skip(1).ToList()).Concat(new[] { xs[0] }).ToList(); return J(Rev(new List<int> { 1, 2, 3 })) + J(Rev(new List<string> { "a", "b" })); }),
            C("local.function.generic.capture", () => { var log = new List<string>(); void Add<T>(T x) => log.Add($"{x}"); Add(1); Add("b"); Add(2.5); return J(log); }),
            C("local.function.generic.in.generic", () => { var log = new List<string>(); return OuterGeneric("u", log) + J(log); }),
            C("local.function.generic.iterator", () => { static IEnumerable<T> Twice<T>(IEnumerable<T> xs) { foreach (var x in xs) { yield return x; yield return x; } } return J(Twice(new[] { 1, 2 })) + J(Twice(new List<string> { "a" })); }),
            C("iterator.reenumerate.changed.param", () => { var d = Down(3); return J(d) + J(d); }),
            C("iterator.reenumerate.changed.param.goto", () => { var d = DownGoto(2); return J(d) + J(d); }),
            C("iterator.reenumerate.changed.default.param", () => { var e = Steps("a"); return J(e) + J(e) + J(Steps("b", 1)); }),
            C("iterator.reenumerate.changed.param.captured", () => { var fs = new List<Func<int>>(); var e = CountUp(5, fs); var r = J(e) + J(e); return r + J(fs.Select(f => f())); }),
            C("iterator.reenumerate.changed.param.enumerators", () => { var d = Down(2); var a = d.GetEnumerator(); var b = d.GetEnumerator(); a.MoveNext(); a.MoveNext(); b.MoveNext(); return $"{a.Current},{b.Current}"; }),
            C("local.function.iterator.reenumerate.changed.param", () => { IEnumerable<int> F(int n, int step = 1) { while (n > 0) { yield return n; n -= step; } } var e = F(4, 2); var f = F(2); return J(e) + J(e) + J(f) + J(f); }),
            C("iterator.enumerator", () => { var log = new List<string>(); var e = Two(log); log.Add("got"); var r = Drain(e); return r + J(log); }),
            C("iterator.enumerator.goto", () => Drain(TwoGoto())),
            C("iterator.enumerator.nongeneric", () => Drain(MixedEnumerator())),
            C("iterator.enumerable.nongeneric", () => { var r = ""; foreach (var x in Mixed()) r += x + ";"; return r + Drain(Mixed().GetEnumerator()); }),
            C("iterator.enumerable.nongeneric.goto", () => { var r = ""; var e = MixedGoto(2); foreach (var x in e) r += x + ";"; return r + Drain(e.GetEnumerator()); }),
            C("iterator.enumerable.nongeneric.linq", () => J(Mixed().Cast<object>().Select(x => x.ToString()))),
            C("iterator.get.enumerator.class", () => { var b = new Bag(1, 2, 3); var r = ""; foreach (var x in b) r += x + ";"; return r + J(b.Where(x => x > 10)) + b.Sum() + Drain(((System.Collections.IEnumerable)b).GetEnumerator()); }),
            C("local.function.iterator.enumerator", () => { IEnumerator<string> F(string s) { foreach (var c in s.ToCharArray()) yield return c + "!"; } return Drain(F("ab")); }),
            C("foreach.string", () => { var r = ""; foreach (var c in "abc") r += c + ";"; return r; }),
            C("foreach.string.break.continue", () => { var r = ""; foreach (var c in "ab-cd.ef") { if (c == '-') continue; if (c == '.') break; r += c; } return r; }),
            C("foreach.string.labeled.jump", () => { var r = ""; foreach (var w in new[] { "ab", "cd" }) { foreach (var c in w) { if (c == 'b') goto next; r += c; } next: r += "|"; } return r; }),
            C("foreach.string.surrogates", () => { var n = 0; foreach (var c in "a\U0001F600b") if (c >= 0xD800 && c <= 0xDFFF) n++; return $"{n}"; }),
            C("foreach.string.iterator", () => J(Upper("a b c"))),
            C("foreach.string.empty", () => { var n = 0; foreach (var c in "") n++; return $"{n}"; }),
            C("string.get.enumerator", () => { var e = "xy".GetEnumerator(); var r = ""; while (e.MoveNext()) r += e.Current; e.Dispose(); return r; }),
            C("optional.named.args", () => Opt(1) + "|" + Opt(1, c: "z") + "|" + Names(last: "L")),
            C("params", () => $"{Sum()},{Sum(1, 2, 3)},{Sum(new[] { 4, 5 })}"),
            C("out.ref", () => { int b = 3; Out(out var a, ref b); return $"{a},{b}"; }),
            C("ref.local", () => { var arr = new[] { 1, 2 }; ref int r = ref arr[1]; r = 9; return J(arr); }),
            C("iterator.lazy.infinite", () => J(Fib().Skip(10).Take(3))),
            C("iterator.finally.on.dispose", () => { var log = new List<string>(); foreach (var s in WithFinally(log)) { log.Add(s); break; } return J(log); }),
            C("iterator.yield.break", () => J(YieldBreak(3))),
            C("iterator.reenumerate", () => { var e = YieldBreak(2); return J(e) + J(e); }),
            C("exception.custom", () => { try { throw new CustomException("boom", 42); } catch (CustomException e) { return $"{e.Message},{e.Code}"; } }),
            C("exception.message", () => { try { throw new InvalidOperationException("bad op"); } catch (Exception e) { return e.Message; } }),
            C("exception.filter", () => { try { throw new CustomException("x", 2); } catch (CustomException e) when (e.Code == 1) { return "one"; } catch (CustomException e) when (e.Code == 2) { return "two"; } }),
            C("exception.finally.order", () => { var log = new List<string>(); try { try { log.Add("try"); throw new Exception("e"); } finally { log.Add("finally"); } } catch { log.Add("catch"); } return J(log); }),
            C("exception.rethrow", () => { try { try { throw new ArgumentException("inner"); } catch (Exception) { throw; } } catch (ArgumentException e) { return e.Message; } }),
            C("exception.unmatched", () => { var log = ""; try { try { throw new FormatException("f"); } catch (ArgumentException) { log += "wrong"; } log += "after"; } catch (FormatException e) { log += e.Message; } return log; }),
            C("exception.unmatched.filter", () => { try { try { throw new CustomException("x", 3); } catch (CustomException e) when (e.Code == 1) { return "one"; } catch (ArgumentException) { return "wrong"; } } catch (Exception e) { return "outer " + e.Message; } }),
            C("exception.unmatched.finally", () => { var log = ""; try { try { throw new FormatException("f"); } catch (ArgumentException) { log += "wrong"; } finally { log += "finally "; } } catch (Exception e) { log += e.Message; } return log; }),
            C("exception.rethrow.bare", () => { try { try { throw new ArgumentException("inner"); } catch { throw; } } catch (ArgumentException e) { return e.Message; } }),
            C("exception.filter.general", () => { var log = ""; try { throw new FormatException("f"); } catch (Exception e) when (e.Message == "x") { log += "x"; } catch (Exception) when (log == "") { log += "second"; } catch { log += "last"; } return log; }),
            C("exception.canceled", () => { try { throw new System.Threading.Tasks.TaskCanceledException(); } catch (OperationCanceledException e) { return e.Message; } }),
            C("exception.arithmetic", () => { try { throw new DivideByZeroException(); } catch (ArithmeticException e) { return e.Message; } }),
            C("exception.inner", () => { var e = new Exception("outer", new Exception("inner")); return e.InnerException.Message; }),
            C("exception.null.deref", () => { string s = null; return $"{s.Length}"; }),
            C("exception.tostring.prefix", () => new InvalidOperationException("m").Message),
            C("using.dispose.order", () => { var log = new List<string>(); using (var a = new Disp(log, "a")) using (var b = new Disp(log, "b")) { log.Add("body"); } return J(log); }),
            C("using.declaration", () => { var log = new List<string>(); void Run() { using var a = new Disp(log, "a"); log.Add("body"); } Run(); return J(log); }),
            C("events", () => { var c = new Counter(); var log = new List<int>(); Action<int> h = v => log.Add(v); c.Changed += h; c.Inc(); c.Changed -= h; c.Inc(); return J(log) + c.Value; }),
            C("operator.overload.implicit", () => { var c = new Counter(); c += 3; int v = c; return $"{v},{c[2]}"; }),
            C("static.field", () => { Counter.Instances = 0; new Counter(); new Counter(); return $"{Counter.Instances}"; }),
            C("delegate.multicast", () => { var log = new List<string>(); Action a = () => log.Add("1"); a += () => log.Add("2"); a(); return J(log); }),
            C("delegate.multicast.return", () => { Func<int> f = () => 1; f += () => 2; return $"{f()}"; }),
            C("func.compose", () => { Func<int, int> inc = x => x + 1; Func<int, int> dbl = x => x * 2; Func<int, int> both = x => dbl(inc(x)); return $"{both(3)}"; }),
            C("struct.copy.semantics", () => { var a = new MutPoint(); var b = a; b.Move(); var arr = new[] { a }; arr[0].Move(); var list = new List<MutPoint> { a }; var l0 = list[0]; l0.Move(); return $"{a.X},{b.X},{arr[0].X},{list[0].X}"; }),
            C("struct.default.equality", () => B(new MutPoint().Equals(new MutPoint())) + "," + B(new MutPoint { X = 1 }.Equals(new MutPoint()))),
            C("null.conditional", () => { Counter c = null; int? v = c?.Value; string s = null; return $"{v?.ToString() ?? "none"},{s?.Length ?? -1}"; }),
            C("null.coalescing.lambda", () => { Func<int> f = null, g = () => 2; return $"{(f ?? (() => 5))()},{(g ?? (() => 5))()}"; }),
            C("null.coalescing.assign", () => { List<int> l = null; l ??= new List<int>(); l.Add(1); string s = null; s ??= "d"; return $"{l.Count},{s}"; }),
            C("conditional.chain", () => { int x = 5; return x > 3 ? x > 4 ? "big" : "mid" : "small"; }),
            C("goto.labels", () => { int i = 0; again: i++; if (i < 3) goto again; return $"{i}"; }),
            C("while.dowhile.continue", () => { var r = ""; int i = 0; do { i++; if (i == 2) continue; r += i; } while (i < 4); while (i > 0) { i--; if (i == 1) break; } return r + i; }),
            C("lazy", () => { var n = 0; var l = new Lazy<int>(() => ++n); var a = l.Value; var b = l.Value; return $"{a},{b},{n},{B(l.IsValueCreated)}"; }),
            C("default.literal.struct", () => { MutPoint p = default; p.X++; return $"{p.X},{((MutPoint)default).X}"; }),
            C("default.literal.guid", () => { Guid g = default; return B(g == Guid.Empty) + B(g == new Guid()) + g; }),
            C("default.literal.bool.char", () => { bool b = default; var d = default(bool); return B(b == false) + B(d == false) + B(default(char) == '\0'); }),
            C("default.literal.nullable", () => { int? n = default; MutPoint? p = default; return B(n == null) + B(p == null) + B(n.HasValue); }),
            C("default.literal.keyvaluepair", () => { KeyValuePair<int, string> k = default; return $"{k.Key},{B(k.Value == null)}"; }),
            C("default.tuple", () => { (int, string) t = default; var u = default((int A, (bool, double) B)); return $"{t.Item1},{B(t.Item2 == null)},{u.A},{B(u.B.Item1)},{u.B.Item2}"; }),
            C("default.tuple.field", () => { var h = new Defaults(); h.T.X += 2; return $"{h.T.X},{h.T.Y},{B(h.G == Guid.Empty)},{h.K.Key},{B(h.F == false)},{B(h.C == '\0')}"; }),
            C("default.tuple.array", () => { var a = new (int X, int Y)[2]; a[0].X = 5; return $"{a[0].X},{a[0].Y},{a[1].X}"; }),
            C("default.tuple.array.2d", () => { var a = new (int X, int Y)[2, 2]; a[0, 1].X = 5; return $"{a[0, 1].X},{a[0, 0].X},{a[1, 1].X}"; }),
            C("default.tuple.local", () => { (int X, int Y) t; t.X = 1; t.Y = 2; return $"{t.X},{t.Y}"; }),
            C("default.parameter", () => DefaultArgs() + "|" + DefaultArgs(new MutPoint { X = 3 })),
            C("default.literal", () => { int i = default; string s = default; return $"{i},{s ?? "null"}"; }),
            C("nameof", () => nameof(Counter.Value) + nameof(Language)),
            C("checked.unchecked.block", () => { int m = int.MaxValue; int r = unchecked(m + 1); return $"{r}"; }),
            C("discard.assign", () => { _ = int.TryParse("5", out var v); return $"{v}"; }),
            C("lambda.static.default.params", () => { var f = (int a, int b = 10) => a + b; return $"{f(1)},{f(1, 2)}"; }),
        };
    }

    [JavaScript]
    public class Disp : IDisposable
    {
        readonly List<string> log; readonly string name;
        public Disp(List<string> log, string name) { this.log = log; this.name = name; }
        public void Dispose() => log.Add("dispose " + name);
    }
}
