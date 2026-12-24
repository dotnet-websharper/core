using System;
using System.Linq;
using WebSharper.JavaScript;
using WebSharper.Testing;
using static WebSharper.JavaScript.Pervasives;

namespace WebSharper.CSharp.Tests
{
    /// Decimals are implemented by WebSharper.MathJS.Extensions, which is not available here.
    /// This stand-in has what the tests below use, on a JavaScript number: the constructors and operators
    /// that the compiler calls, and the functions of decimal.js that the standard library calls.
    /// Those are fields, as methods that are not called from .NET code are not in the output.
    [Proxy(typeof(decimal)), JavaScript, Name("DecimalStandIn")]
    internal class DecimalStandIn
    {
        [Name("n")]
        private double N;
        [Name("plus")]
        private Func<DecimalStandIn, DecimalStandIn> Plus;
        [Name("dividedBy")]
        private Func<double, DecimalStandIn> DividedBy;
        [Name("comparedTo")]
        private Func<DecimalStandIn, int> ComparedTo;
        [Name("trunc")]
        private Func<DecimalStandIn> Trunc;
        [Name("toString")]
        private Func<string> Str;

        public DecimalStandIn(double n)
        {
            N = n;
            Plus = d => new DecimalStandIn(n + d.N);
            DividedBy = d => new DecimalStandIn(n / d);
            ComparedTo = d => n < d.N ? -1 : n > d.N ? 1 : 0;
            Trunc = () => new DecimalStandIn(System.Math.Truncate(n));
            Str = () => n.ToString();
        }

        public DecimalStandIn(int n) : this((double)n) { }

        public DecimalStandIn(long n) : this((double)n) { }

        /// the low 32 bits, the scale and the sign are enough for the tests
        public DecimalStandIn(int[] bits)
            : this((bits[3] < 0 ? -1 : 1) * bits[0] / System.Math.Pow(10, (bits[3] >> 16) & 0x7F)) { }

        public override bool Equals(object o) => As<DecimalStandIn>(o).N == N;
        public override int GetHashCode() => (int)N;

        public static DecimalStandIn Zero => new(0.0);

        public static DecimalStandIn operator +(DecimalStandIn a, DecimalStandIn b) => new(a.N + b.N);
        public static DecimalStandIn operator -(DecimalStandIn a, DecimalStandIn b) => new(a.N - b.N);
        public static DecimalStandIn operator *(DecimalStandIn a, DecimalStandIn b) => new(a.N * b.N);
        public static DecimalStandIn operator -(DecimalStandIn a) => new(-a.N);
        public static bool operator <(DecimalStandIn a, DecimalStandIn b) => a.N < b.N;
        public static bool operator >(DecimalStandIn a, DecimalStandIn b) => a.N > b.N;
    }

    [JavaScript, Test("Decimals")]
    class Decimal : TestCategory
    {
        class Item
        {
            public decimal D;
            public byte B;
            public decimal? N { get; set; }
        }

        static double Num(decimal d) => (double)d;

        static decimal Optional(decimal x = 1.5m) => x;

        delegate decimal WithDefault(decimal x = 1.5m);

        const decimal Const = 2.5m;

        [Test("Literals and constants")]
        public void Literals()
        {
            Equal(Num(1.5m), 1.5);
            Equal(Num(-0.25m), -0.25);
            Equal(Num(Const), 2.5);
            decimal d = 3;
            Equal(Num(d), 3);
            Equal(Num(d + 1), 4);
            Equal(Num(Optional()), 1.5, "optional parameter");
            WithDefault f = x => x * 2;
            Equal(Num(f()), 3, "optional parameter of a delegate");
        }

        [Test("Increment and decrement")]
        public void Increment()
        {
            var d = 1.5m;
            d++;
            ++d;
            var e = d--;
            Equal(Num(d), 2.5);
            Equal(Num(e), 3.5);
            var o = new Item { D = 1.5m };
            Equal(Num(o.D++), 1.5);
            Equal(Num(++o.D), 3.5);
            var a = new[] { 1m, 5m };
            var calls = 0;
            int index() { calls++; return 1; }
            Equal(Num(a[index()]++), 5);
            Equal(Num(a[1]), 6);
            Equal(calls, 1);
        }

        [Test("Increment of fields and array items as a value")]
        public void IncrementValue()
        {
            var bytes = new byte[] { 255 };
            Equal(bytes[0]++, 255);
            Equal(bytes[0], 0);
            var chars = new[] { 'a' };
            Equal(++chars[0], 'b');
            var o = new Item { B = 255 };
            Equal(o.B++, 255);
            Equal(o.B, 0);
        }

        static string Switch(decimal d)
        {
            switch (d) { case 1.5m: return "a"; case -2: return "b"; default: return "c"; }
        }

        static string SwitchObj(object o) => o switch { 1.5m => "a", > 10m => "big", "s" => "s", null => "null", _ => "c" };

        [Test("Patterns")]
        public void Patterns()
        {
            Equal(Switch(1.5m) + Switch(-2m) + Switch(0m), "abc");
            Equal(SwitchObj(1.5m) + SwitchObj(11m) + SwitchObj(2m), "abigc");
            Equal(SwitchObj("s") + SwitchObj("x") + SwitchObj(null) + SwitchObj(20), "scnullc");
            var d = 2m;
            IsFalse(d is > 10m);
            IsTrue(d is >= 2 and < 3.5m);
            decimal? n = null;
            IsFalse(n is < 2m);
        }

        static string TypeSwitch(object o) => o switch { decimal d => "d" + Num(d), int i => "i" + i, string s => s, null => "null", _ => "other" };

        [Test("Type tests")]
        public void TypeTests()
        {
            Equal(TypeSwitch(1.5m), "d1.5");
            Equal(TypeSwitch(2) + TypeSwitch("s") + TypeSwitch(null) + TypeSwitch(1.5) + TypeSwitch(new Item()), "i2snullotherother");
            object o = 1.5m;
            IsTrue(o is decimal);
            IsFalse(o is int);
            Equal(Num((o as decimal?).Value), 1.5);
            IsFalse((o as int?).HasValue);
            o = 5;
            Equal(o as int?, 5);
            IsFalse((o as decimal?).HasValue);
            decimal? n = 2.5m;
            IsTrue(n is decimal d && Num(d) == 2.5);
        }

        [Inline]
        static bool TryDecimal(string s, out decimal d)
        {
            try
            {
                if (s == "") throw new Exception();
                d = new decimal(double.Parse(s));
                return true;
            }
            catch (Exception)
            {
                d = 0m;
                return false;
            }
        }

        [Test("Out variables of an inlined method with try")]
        public void OutVarInlined()
        {
            if (TryDecimal("1.5", out var a)) Equal(Num(a), 1.5); else IsTrue(false);
            var ok = TryDecimal("", out var b);
            IsFalse(ok);
            Equal(Num(b), 0);
            Equal(TryDecimal("2.5", out var c) ? Num(c) : -1, 2.5);
            IsTrue(TryDecimal("1", out var d) && TryDecimal("2", out var e) && Num(d + e) == 3);
        }

        [Test("Default of a missing value in TryGetValue")]
        public void TryGetValueDefault()
        {
            var dict = new System.Collections.Generic.Dictionary<string, decimal> { ["a"] = 1.5m };
            IsFalse(dict.TryGetValue("b", out var b));
            Equal(Num(b + 1m), 1);
            IsTrue(dict.TryGetValue("a", out var a));
            Equal(Num(a), 1.5);
        }

        [Test("Nullable operators")]
        public void Nullable()
        {
            decimal? a = 1.5m, n = null;
            Equal(Num((a + 1m).Value), 2.5);
            IsFalse((n + a).HasValue);
            IsFalse((-n).HasValue);
            IsTrue(a == 1.5m);
            IsFalse(n == a);
            IsTrue(n == null);
            IsTrue(a < 2m);
            IsFalse(n < 2m);
            a += 1m;
            n += 1m;
            Equal(Num(a.Value), 2.5);
            IsFalse(n.HasValue);
            a++;
            n++;
            Equal(Num(a.Value), 3.5);
            IsFalse(n.HasValue);
            var o = new Item { N = 2m };
            o.N -= 0.5m;
            Equal(Num(o.N.Value), 1.5);
        }

        [Test("Conversions")]
        public void Conversions()
        {
            Equal((int)4.7m, 4);
            Equal((long)Optional(4.7m), 4L);
            Equal((long)Optional(-4.7m), -4L);
            Equal((short)Optional(-4.7m), (short)-4);
            var l = 5L;
            Equal(Num((decimal)l), 5);
            decimal? a = Optional(4.7m), n = null;
            Equal((int?)a, 4);
            Equal((long?)a, 4L);
            IsFalse(((int?)n).HasValue);
            double d = -4.7;
            double? nd = 4.7;
            Equal((short)d, (short)-4, "double to short truncates");
            Equal((int?)nd, 4, "double? to int?");
        }

        [Test("LINQ Sum, Max, Min and Average")]
        public void Linq()
        {
            var a = new[] { 2m, 1.5m, 10m, -3m };
            var n = new decimal?[] { 2m, null, 1.5m };
            var none = new decimal?[] { null };
            var empty = new decimal[] { };
            var ints = new[] { 1, 2 };
            Equal(Num(a.Sum()), 10.5);
            Equal(Num(empty.Sum()), 0);
            Equal(Num(n.Sum().Value), 3.5);
            Equal(Num(none.Sum().Value), 0);
            Equal(Num(ints.Sum(x => x * 1.5m)), 4.5);
            Equal(Num(ints.Sum(x => x == 1 ? null : (decimal?)2.5m).Value), 2.5);
            Equal(Num(a.Max()), 10);
            Equal(Num(a.Min()), -3);
            Equal(Num(n.Max().Value), 2);
            Equal(Num(n.Min().Value), 1.5);
            IsFalse(none.Max().HasValue);
            IsFalse(none.Min().HasValue);
            Equal(Num(ints.Max(x => x * 1.5m)), 3);
            Equal(Num(ints.Min(x => x * 1.5m)), 1.5);
            Equal(Num(ints.Max(x => x == 1 ? null : (decimal?)2.5m).Value), 2.5);
            Raises(() => empty.Max());
            Raises(() => empty.Min());
            Equal(Num(a.Average()), 2.625);
            Equal(Num(n.Average().Value), 1.75);
        }
    }
}
