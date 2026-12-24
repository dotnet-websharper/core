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
            C("overload.interlocked", () => { var x = 5; var a = System.Threading.Interlocked.CompareExchange(ref x, 7, 5); var b = System.Threading.Interlocked.CompareExchange(ref x, 9, 5); return $"{a},{b},{x}"; }),
        };
    }
}
