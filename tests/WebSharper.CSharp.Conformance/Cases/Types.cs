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
    [JavaScript] public interface IGreeter { string Name { get; } string Greet() => $"Hello {Name}"; }
    [JavaScript] public class Plain : IGreeter { public string Name => "plain"; }
    [JavaScript] public class Custom : IGreeter { public string Name => "custom"; public string Greet() => "Yo"; }
    [JavaScript] public class NameBase { public string Name => "inherited"; public virtual string Greet() => "Hey " + Name; }
    [JavaScript] public class NameDerived : NameBase, IGreeter { }
    [JavaScript] public class NameDerived2 : NameDerived { public override string Greet() => base.Greet() + "!"; }
    [JavaScript] public abstract class AbstractGreeter : IGreeter { public abstract string Name { get; } public abstract string Greet(); }
    [JavaScript] public class ConcreteGreeter : AbstractGreeter { public override string Name => "concrete"; public override string Greet() => "Hi " + Name; }
    [JavaScript] public interface IHolder<T> { T Item { get; set; } U Map<U>(Func<T, U> f); }
    [JavaScript] public class HolderBase<T> { public T Item { get; set; } public U Map<U>(Func<T, U> f) => f(Item); }
    [JavaScript] public class IntHolder : HolderBase<int>, IHolder<int> { }

    [JavaScript] public class NoHash { public int X; }
    [JavaScript] public class WithEq { public int X; public override bool Equals(object o) => o is WithEq w && w.X == X; public override int GetHashCode() => X; }
    [JavaScript] public struct St { public int X; public St(int x) { X = x; } }
    [JavaScript] public record Rec(int A, string B);
    [JavaScript] public class InitBase { public string Seen; public InitBase() { Seen = Read(); } public virtual string Read() => "base"; }
    [JavaScript] public class InitDerived : InitBase { int n = 5; public override string Read() => $"n = {n}"; }

    [JavaScript] public class AutoBase { public virtual int Value { get; set; } = 1; public int Read() => Value; }
    [JavaScript] public class AutoDerived : AutoBase { public override int Value { get; set; } = 2; }
    [JavaScript] public abstract class Animal { public virtual string Sound() => "..."; public string Describe() => $"{GetName()} says {Sound()}"; protected abstract string GetName(); }
    [JavaScript] public class Dog : Animal { public override string Sound() => "woof"; protected override string GetName() => "dog"; }
    [JavaScript] public class Puppy : Dog { public override string Sound() => base.Sound() + "!"; protected override string GetName() => "puppy"; }
    [JavaScript] public class Hider : Dog { public new string Sound() => "hidden"; }

    [JavaScript]
    public class Box<T> where T : IComparable<T>
    {
        public T Value;
        public Box(T v) { Value = v; }
        public bool Bigger(T other) => Value.CompareTo(other) > 0;
#if !JS
        public static T Default() => default;
#else
        public static T Default() => (T)(object)null;
#endif
    }

    [JavaScript]
    public class Ctor
    {
        public static List<string> Log = new List<string>();
        public string A = Init("field");
        public Ctor() : this(1) { Log.Add("ctor()"); }
        public Ctor(int x) { Log.Add($"ctor({x})"); }
        static string Init(string s) { Log.Add(s); return s; }
    }

    [JavaScript]
    public class Required { public required string Name { get; init; } public int Age { get; init; } = 18; }

    [JavaScript]
    public class PrimaryCtor(string name, int age)
    {
        public string Describe() => $"{name}/{age}";
        public void Birthday() => age++;
    }

    [JavaScript]
    public class Eq
    {
        public int Id;
        public override bool Equals(object o) => o is Eq e && e.Id == Id;
        public override int GetHashCode() => Id;
    }

    [JavaScript]
    public class WithToString { public override string ToString() => "custom!"; }

    [JavaScript]
    public class PrimaryBase(string message)
    {
        public string Message { get; } = message;
        public int Length = message.Length;
    }

    // parameters: only for the base class, base class and body, only the body, only an initializer, none
    [JavaScript]
    public class PrimaryOnlyBase(string message) : PrimaryBase(message) { }

    [JavaScript]
    public class PrimaryUsed(string message, int count, int start, int unused = 5) : PrimaryBase(message + count)
    {
        readonly int first = start * 2;
        public string Text => message + first;
        public int Next() => ++count;
    }

    [JavaScript]
    public class PrimaryGeneric<T>(T item, string message) : PrimaryBase(message)
    {
        public PrimaryGeneric(T item) : this(item, "default") { }
        public T Item { get; set; } = item;
    }

    // functions in initializers see the changes that members make
    [JavaScript]
    public class PrimaryCounter(int n)
    {
        public Func<int> Get = () => n;
        public int Start = n;
        public void Next() => n++;
    }

    [JavaScript]
    public class PrimaryDerivedCounter(int n, string message) : PrimaryBase(message + n)
    {
        public int[] Items = new[] { 1, 2 }.Select(x => x + n).ToArray();
        public Func<string> Get = () => message + n;
        public Func<int> Size = () => message.Length;
        public int Next() => ++n;
    }

    [JavaScript]
    public class PlainBase { public string Tag = "plain"; }

    [JavaScript]
    public class PrimaryPlainBase(int x) : PlainBase
    {
        public int Twice { get; } = x + x;
        public string Fixed { get; set; } = "f";
    }

    [JavaScript]
    public record PrimaryRecordInit(int X) { public string Label { get; init; } = "none"; public int Next = X + 1; }

    [JavaScript]
    public struct PrimaryStruct(int x, int y)
    {
        public int X = x;
        public readonly int Sum() => X + y;
    }

    [JavaScript]
    public record PrimaryRecordBase(string Name);

    [JavaScript]
    public record PrimaryRecord(string Name, int Age, string Note) : PrimaryRecordBase(Name.ToUpper())
    {
        public int Age { get; } = Age + 1;
        public string Info => Name + Age;
    }

    [JavaScript]
    public static class Types
    {
        static string Generic<T>(T x) => x?.ToString() ?? "null";
        static T Max<T>(T a, T b) where T : IComparable<T> => a.CompareTo(b) >= 0 ? a : b;

        public static List<(string, Func<string>)> Cases() => new List<(string, Func<string>)>
        {
            C("primary.base.only", () => { var p = new PrimaryOnlyBase("ab"); return $"{p.Message},{p.Length}"; }),
            C("primary.base.used", () => { var p = new PrimaryUsed("ab", 1, 3); return $"{p.Message},{p.Text},{p.Next()},{p.Next()},{p.Message}"; }),
            C("primary.base.plain", () => { var p = new PrimaryPlainBase(4); return $"{p.Tag},{p.Twice},{p.Fixed}"; }),
            C("primary.record.init", () => { var p = new PrimaryRecordInit(4); var q = p with { Label = "q" }; return $"{p},{q},{q.Next}"; }),
            C("primary.function", () => { var a = new PrimaryCounter(3); a.Next(); a.Next(); var b = new PrimaryDerivedCounter(1, "ab"); b.Next(); return $"{a.Get()},{a.Start},{b.Get()},{b.Size()},{b.Message},{b.Items[0]}{b.Items[1]}"; }),
            C("primary.generic", () => { var p = new PrimaryGeneric<int>(4); var q = new PrimaryGeneric<string>("x", "m"); return $"{p.Item},{p.Message},{q.Item},{q.Message}"; }),
            C("primary.struct", () => { var p = new PrimaryStruct(1, 2); var q = p; q.X = 5; return $"{p.Sum()},{q.Sum()},{default(PrimaryStruct).Sum()}"; }),
            C("primary.record", () => { var p = new PrimaryRecord("a", 1, "n"); var q = p with { Note = "o" }; return $"{p.Name},{p.Age},{p.Note},{p.Info},{q.Age},{q.Note},{((PrimaryRecordBase)p).Name},{p == q}"; }),
            C("interface.default.method", () => { IGreeter a = new Plain(), b = new Custom(); return a.Greet() + "|" + b.Greet(); }),
            C("interface.inherited.member", () => { IGreeter a = new NameDerived(), b = new NameDerived2(); return a.Name + "|" + a.Greet() + "|" + b.Greet(); }),
            C("interface.abstract.member", () => { IGreeter a = new ConcreteGreeter(); return a.Name + "|" + a.Greet(); }),
            C("interface.inherited.generic", () => { IHolder<int> a = new IntHolder(); a.Item = 4; return $"{a.Item}" + "|" + a.Map(x => "m" + x); }),
            C("virtual.dispatch", () => new Dog().Describe() + "|" + new Puppy().Describe()),
            C("property.override.auto", () => { var d = new AutoDerived(); AutoBase b = d; var before = b.Value; b.Value = 5; return $"{before},{d.Value},{b.Read()},{new AutoBase().Value}"; }),
            C("new.hiding", () => { var h = new Hider(); Dog d = h; return h.Sound() + "|" + d.Sound(); }),
            C("generic.constraint", () => B(new Box<int>(5).Bigger(3)) + "," + B(new Box<string>("a").Bigger("b"))),
            C("generic.default", () => $"{Box<int>.Default()}|{Box<string>.Default() ?? "null"}"),
            C("generic.method.max", () => $"{Max(3, 9)},{Max("b", "a")}"),
            C("generic.tostring", () => $"{Generic(1)},{Generic<string>(null)},{Generic(1.5)}"),
            C("ctor.chaining.order", () => { Ctor.Log.Clear(); new Ctor(); return J(Ctor.Log); }),
            C("required.init", () => { var r = new Required { Name = "n" }; return $"{r.Name},{r.Age}"; }),
            C("primary.ctor", () => { var p = new PrimaryCtor("x", 1); p.Birthday(); return p.Describe(); }),
            C("override.equals", () => B(new Eq { Id = 1 }.Equals(new Eq { Id = 1 })) + "," + B(new Eq { Id = 1 } == new Eq { Id = 1 }) + "," + $"{new[] { new Eq { Id = 1 }, new Eq { Id = 1 } }.Distinct().Count()}"),
            C("override.equals.dictionary", () => { var d = new Dictionary<Eq, int> { [new Eq { Id = 3 }] = 7 }; return $"{d[new Eq { Id = 3 }]}"; }),
            C("override.tostring", () => $"{new WithToString()}|{string.Concat(new WithToString(), "")}"),
            C("object.tostring.default", () => new Plain().ToString()),
#if !JS
            C("gettype.name", () => new Dog().GetType().Name),
            C("typeof.name", () => typeof(Dog).Name + "|" + typeof(List<int>).Name),
            C("typeof.fullname", () => typeof(Dog).FullName + "|" + typeof(Dog).Namespace + "|" + typeof(string).FullName + "|" + typeof(Dictionary<string, int>).Name),
#else
            C("gettype.name", () => "WS-COMPILE-ERROR"),
            C("typeof.name", () => "WS-COMPILE-ERROR"),
            C("typeof.fullname", () => "WS-COMPILE-ERROR"),
#endif
            C("is.base.interface", () => { object d = new Puppy(); return B(d is Animal) + B(d is IGreeter) + B(d is Dog); }),
            C("boxing.equality", () => { object a = 1, b = 1; return B(a == b) + "," + B(a.Equals(b)) + "," + B(Equals(a, b)); }),
            C("boxing.int.long", () => { object a = 1, b = 1L; return B(a.Equals(b)); }),
            C("anonymous.type", () => { var a = new { X = 1, Y = "y" }; var b = new { X = 1, Y = "y" }; return a.ToString() + "|" + B(a.Equals(b)); }),
            C("datetime.basic", () => { var d = new DateTime(2024, 2, 29, 13, 5, 9); return $"{d.Year}-{d.Month}-{d.Day} {d.Hour}:{d.Minute}:{d.Second} {d.DayOfWeek} {d.DayOfYear}"; }),
            C("datetime.arith", () => { var d = new DateTime(2024, 1, 31); return $"{d.AddMonths(1):yyyy-MM-dd}|{d.AddDays(1):yyyy-MM-dd}|{(new DateTime(2024, 3, 1) - d).TotalDays}"; }),
            C("datetime.format", () => new DateTime(2024, 7, 4, 9, 3, 0).ToString("yyyy-MM-dd HH:mm:ss") + "|" + new DateTime(2024, 7, 4).ToString("ddd, dd MMM yyyy")),
            C("datetime.iso", () => new DateTime(2024, 7, 4, 9, 3, 0, DateTimeKind.Utc).ToString("o")),
            C("datetime.parse", () => DateTime.Parse("2024-07-04T09:03:00").ToString("yyyy/MM/dd HH:mm")),
            C("timespan", () => { var t = TimeSpan.FromMinutes(90) + TimeSpan.FromSeconds(30); return $"{t}|{t.TotalHours}|{t.Hours}|{t.Minutes}"; }),
            C("timespan.format", () => TimeSpan.FromMilliseconds(3723004).ToString(@"hh\:mm\:ss\.fff")),
            C("timespan.format.standard", () => { var t = new TimeSpan(1, 2, 3, 4, 50); return t.ToString("c") + "|" + t.ToString("g") + "|" + t.ToString("G") + "|" + TimeSpan.FromMinutes(5).ToString("g"); }),
            C("timespan.format.custom", () => { var t = new TimeSpan(3, 4, 5, 6, 70); return t.ToString(@"d\.hh\:mm") + "|" + t.ToString("%d") + "|" + t.ToString(@"dd' days' h' h'") + "|" + t.ToString(@"ss\.FFF"); }),
            C("anonymous.type.nested", () => { var a = new { Name = (string)null, Flag = true, Inner = new { V = 1.5 } }; return $"{a}|{new { }}"; }),
            C("dateonly", () => new DateOnly(2024, 2, 28).AddDays(2).ToString("yyyy-MM-dd")),
            C("dateonly.ops", () => { var d = new DateOnly(2024, 1, 31); var e = d.AddMonths(1); return $"{e.Year}-{e.Month}-{e.Day},{e.DayOfWeek},{B(d < e)},{B(new DateOnly(2024, 3, 1) == d.AddDays(30))},{d.AddYears(1):yyyy/MM/dd}"; }),
            C("dateonly.parse", () => { var ok = DateOnly.TryParse("2024-02-29", out var d); var bad = DateOnly.TryParse("x", out var e); return $"{B(ok)}{d:yyyy-MM-dd}{B(bad)}{e.Year}|" + DateOnly.Parse("2023-12-31").AddDays(1).ToString("o"); }),
            C("dateonly.daynumber", () => { var d = new DateOnly(2024, 2, 29); return $"{d.DayNumber}|{DateOnly.FromDayNumber(d.DayNumber + 1):yyyy-MM-dd}|{DateOnly.MinValue.DayNumber}|{DateOnly.MaxValue.DayNumber}"; }),
            C("dateonly.todatetime", () => new DateOnly(2024, 2, 29).ToDateTime(new TimeOnly(13, 5, 9)).ToString("yyyy-MM-dd HH:mm:ss")),
            C("dateonly.invalid", () => { try { return new DateOnly(2023, 2, 29).ToString(); } catch (ArgumentOutOfRangeException) { return "out of range"; } }),
            C("timeonly", () => { var t = new TimeOnly(13, 5, 9, 67); return $"{t.Hour},{t.Minute},{t.Second},{t.Millisecond},{t.Ticks}|{t}|" + t.ToString() + "|" + t.ToLongTimeString() + "|" + new TimeOnly(8, 30).ToShortTimeString(); }),
            C("timeonly.format", () => { var t = new TimeOnly(13, 5, 9, 67); return $"{t:HH:mm:ss.fff}|{t:h:mm tt}|" + t.ToString("o") + "|" + t.ToString("T") + "|" + t.ToString("r"); }),
            C("timeonly.add", () => { var t = new TimeOnly(23, 30); return $"{t.AddHours(1)}|{t.AddMinutes(-0.5):HH:mm:ss}|{t.Add(TimeSpan.FromDays(1.5))}|{t.Add(TimeSpan.FromHours(-30))}"; }),
            C("timeonly.ops", () => { var a = new TimeOnly(22, 0); var b = new TimeOnly(6, 0); return $"{B(a > b)}{B(a == new TimeOnly(22, 0, 0))}{B(a.Equals(b))}|{a - b}|{b - a}|{Math.Sign(a.CompareTo(b))}|{B(new TimeOnly(23, 0).IsBetween(a, b))}{B(new TimeOnly(6, 0).IsBetween(a, b))}{B(new TimeOnly(7, 0).IsBetween(b, a))}"; }),
            C("timeonly.convert", () => $"{TimeOnly.FromTimeSpan(new TimeSpan(1, 2, 3)):HH:mm:ss}|{TimeOnly.FromDateTime(new DateTime(2024, 2, 29, 4, 5, 6)):HH:mm:ss}|{new TimeOnly(7, 8, 9).ToTimeSpan()}|{TimeOnly.MaxValue:HH:mm:ss}|{TimeOnly.MinValue}|{default(TimeOnly)}"),
            C("timeonly.parse", () => { var ok = TimeOnly.TryParse("13:05:09.067", out var t); var bad = TimeOnly.TryParse("25:00", out var u); return $"{B(ok)}{t:HH:mm:ss.fff}{B(bad)}{u}|{TimeOnly.Parse("1:30 PM")}|{TimeOnly.Parse("12:15 am")}|{TimeOnly.Parse("07:45")}"; }),
            C("timeonly.invalid", () => { try { return new TimeOnly(24, 0).ToString(); } catch (ArgumentOutOfRangeException) { return "out of range"; } }),
            C("dateonly.tostring", () => $"{new DateOnly(2024, 7, 4)}|" + new DateOnly(2024, 7, 4).ToString()),
            C("guid.parse.format", () => { var g = Guid.Parse("0f8fad5b-d9cb-469f-a165-70867728950e"); return g.ToString() + "|" + g.ToString("N") + "|" + B(g == new Guid("0F8FAD5B-D9CB-469F-A165-70867728950E")); }),
            C("guid.empty", () => Guid.Empty.ToString()),
            C("random.seeded.range", () => { var r = new Random(1); var x = r.Next(10); return B(x >= 0 && x < 10); }),
            C("nullable.struct.getvalueordefault", () => { int? a = null; return $"{a.GetValueOrDefault()},{a.GetValueOrDefault(4)}"; }),
            C("nullable.value.null", () => { int? a = null; return $"{a.Value}"; }),
            C("convert.tostring.bool", () => true.ToString() + "|" + bool.Parse("TRUE")),
            C("string.gethashcode.stable", () => B("abc".GetHashCode() == "abc".GetHashCode())),
            C("valuetuple.compare", () => $"{Math.Sign((1, 2).CompareTo((1, 3)))}"),
            C("comparer.default", () => $"{Math.Sign(Comparer<string>.Default.Compare("a", "B"))},{Math.Sign(Comparer<int>.Default.Compare(2, 1))}"),
            C("equalitycomparer.default", () => B(EqualityComparer<Point>.Default.Equals(new Point(1, 1), new Point(1, 1)))),
            C("hashcode.object", () => { var a = new NoHash { X = 1 }; var b = new NoHash { X = 1 }; return $"{a.GetHashCode() == a.GetHashCode()} {a.GetHashCode() == b.GetHashCode()} {a.Equals(b)}"; }),
            C("hashcode.override", () => { var a = new WithEq { X = 1 }; var b = new WithEq { X = 1 }; return $"{a.GetHashCode() == b.GetHashCode()} {a.Equals(b)} {new HashSet<WithEq> { a, b }.Count}"; }),
            C("hashcode.struct", () => { var a = new St(1); var b = new St(1); return $"{a.GetHashCode() == b.GetHashCode()} {a.Equals(b)} {new HashSet<St> { a, b, new St(2) }.Count}"; }),
            C("hashcode.record", () => { var a = new Rec(1, "x"); var b = new Rec(1, "x"); return $"{a.GetHashCode() == b.GetHashCode()} {a.Equals(b)} {new HashSet<Rec> { a, b, new Rec(2, "x") }.Count}"; }),
            C("hashcode.anonymous", () => { var a = new { X = 1 }; var b = new { X = 1 }; return $"{a.GetHashCode() == b.GetHashCode()} {a.Equals(b)}"; }),
            C("hashcode.tuple", () => { var a = (1, "x"); var b = (1, "x"); return $"{a.GetHashCode() == b.GetHashCode()} {a.Equals(b)} {Tuple.Create(1, 2).GetHashCode() == Tuple.Create(1, 2).GetHashCode()}"; }),
            C("hashcode.systemobject", () => { var a = new object(); var b = new object(); return $"{a.GetHashCode() == a.GetHashCode()} {a.GetHashCode() == b.GetHashCode()} {a.Equals(b)}"; }),
            C("hashcode.dictionary", () => { var a = new Dictionary<int,int> { [1] = 1 }; var b = new Dictionary<int,int> { [1] = 1 }; return $"{a.GetHashCode() == a.GetHashCode()} {a.GetHashCode() == b.GetHashCode()} {a.Equals(b)}"; }),
            C("hashcode.dictionarykey", () => { var a = new NoHash { X = 1 }; var d = new Dictionary<NoHash, string> { [a] = "a", [new NoHash { X = 1 }] = "b" }; a.X = 5; return $"{d.Count} {d[a]} {d.ContainsKey(new NoHash { X = 5 })}"; }),
            C("hashcode.delegate", () => { Func<int> a = () => 1; Func<int> b = () => 2; return $"{a.GetHashCode() == a.GetHashCode()} {a.Equals(b)}"; }),
            C("exception.equals", () => { var a = new Exception("a"); return $"{a.Equals(a)} {a.Equals(new Exception("a"))} {a.Equals(new Exception("b"))} {new InvalidOperationException("a").Equals(new InvalidOperationException("b"))}"; }),
            C("field.initializer.order", () => new InitDerived().Seen),
        };
    }
}
