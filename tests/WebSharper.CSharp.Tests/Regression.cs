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
using Microsoft.FSharp.Core;
using System;
using System.Collections.Generic;
using System.Linq;
using System.Text;
using System.Threading.Tasks;
using WebSharper.Testing;
using static WebSharper.JavaScript.Pervasives;
using static WebSharper.JavaScript.Interop;

namespace WebSharper.CSharp.Tests
{
    [JavaScript, Test("C# regression tests")]
    public class Regression : TestCategory
    {
        // just compiling is enough to pass
        public static class CctorOptimizerBug
        {
            static int x = 1;

            [Inline("parseInt($s)")]
            public static int ParseInt(string s) => 0;

            public static int parse() => ParseInt("12345");
        }

        public class BaseClass
        {
            public string Message { get; protected set; }

            protected virtual void InitMessage() =>
                this.Message = "Hi from base class!";

            public BaseClass() => InitMessage();
        }

        public class SubClass : BaseClass
        {
            protected override void InitMessage() =>
                this.Message = "Hi from subclass!";

            public SubClass() { }
        }

        public class SubClass2 : BaseClass
        {
            protected override void InitMessage() =>
                this.Message = "Hi from subclass!";
        }

        [Test]
        public void ImplicitBaseCall()
        {
            Equal(new SubClass().Message, "Hi from subclass!");
            Equal(new SubClass2().Message, "Hi from subclass!");
        }

        private class ReverseIntComparer : IComparer<int>
        {
            public int Compare(int x, int y) => y.CompareTo(x);
        }

        [Test]
        public void MemoryExtensionsMinMax()
        {
            int[] values = [3, 1, 4, 2];
            Equal(MemoryExtensions.Max<int>(values), 4);
            Equal(MemoryExtensions.Min<int>(values), 1);
            Equal(MemoryExtensions.Max<int>(values, new ReverseIntComparer()), 1);
            Equal(MemoryExtensions.Min<int>(values, new ReverseIntComparer()), 4);
            Equal(MemoryExtensions.Max<int>(values, null), 4);
            Equal(MemoryExtensions.Min<int>(values, null), 1);
            Raises(() => MemoryExtensions.Max<int>(Array.Empty<int>()));
            Raises(() => MemoryExtensions.Min<int>(Array.Empty<int>()));

            int?[] nullable = [null, 3, null, 1];
            Equal(MemoryExtensions.Max<int?>(nullable), 3);
            Equal(MemoryExtensions.Min<int?>(nullable), 1);
            Equal(MemoryExtensions.Max<int?>(Array.Empty<int?>()), null);
            Equal(MemoryExtensions.Min<int?>(Array.Empty<int?>()), null);
            Equal(MemoryExtensions.Max<int?>(new int?[] { null, null }), null);
            Equal(MemoryExtensions.Min<int?>(new int?[] { null, null }), null);

            string[] strings = [null, "a", "c", "b"];
            Equal(MemoryExtensions.Max<string>(strings), "c");
            Equal(MemoryExtensions.Min<string>(strings), "a");
            Equal(MemoryExtensions.Max<string>(Array.Empty<string>()), null);
            Equal(MemoryExtensions.Min<string>(Array.Empty<string>()), null);

            double[] doubles = [double.NaN, 3, 1];
            Equal(MemoryExtensions.Max<double>(doubles), 3);
            IsTrue(double.IsNaN(MemoryExtensions.Min<double>(doubles)));
        }

        // look in compiled code that `f` is on top level
        public void LocalFunctionStrictMode()
        {
            if (1 < 2)
            {
                void f() { }
                f();
            }
        }

        class GenericBox<T>
        {
            public T Value;
            public T Other { get; }
            public GenericBox(T v) { Value = v; }
        }

        [Inline("(() => { throw 'text'; })()")]
        static extern void ThrowText();

        [Test("catch (Exception) for JavaScript values that are not an Error #1749")]
        public void CatchNonError()
        {
            var res = "";
            try { ThrowText(); } catch (System.Exception) { res += "exception "; }
            try { ThrowText(); } catch { res += "general "; }
            try
            {
                try { ThrowText(); } catch (System.ArgumentException) { res += "wrong "; }
            }
            catch (System.Exception) { res += "unmatched"; }
            Equal(res, "exception general unmatched");
        }

        static class ImportWithStaticField
        {
            static int calls = 5;
            static int last;

            [Import("double", "./importTest.js")]
            public static extern int Double(int x);

            // #1523 the body is not used
            [Import("double", "./importTest.js")]
            public static int DoubleWithBody(int x) { return x; }

            public static int DoubleAndCount(int x)
            {
                calls++;
                last = Double(x);
                return last + calls;
            }
        }

        [Stub, Name("Math")]
        static class MathStub1519
        {
            [Stub] public static extern int max(params int[] values);
        }

        [Stub, Name("Array")]
        class ArrayStub1519<T>
        {
            [Stub] public extern ArrayStub1519(params T[] items);
            [Stub] public extern int push(params T[] items);
            [Stub] public extern string join(string separator);
        }

        [Test("params of stub methods #1519")]
        public void StubParams()
        {
            Equal(MathStub1519.max(1, 5, 3), 5);
            var xs = new[] { 7, 8 };
            Equal(MathStub1519.max(xs), 8);
            var a = new ArrayStub1519<string>("a", "b");
            Equal(a.push("c", "d"), 4);
            Equal(a.push(), 4);
            Equal(a.join(""), "abcd");
        }

        [Test("static fields of a class with an Import method #1753")]
        public void StaticFieldsWithImport()
        {
            Equal(ImportWithStaticField.Double(4), 8);
            Equal(ImportWithStaticField.DoubleAndCount(4), 14);
            Equal(ImportWithStaticField.DoubleAndCount(4), 15);
            Equal(ImportWithStaticField.DoubleWithBody(4), 8);
        }

        [Test("Compiler errors and gaps from the C# conformance sweep (#1648)")]
        public void ConformanceCompilerErrors()
        {
            // list pattern with a slice sub-pattern
            int[] xs = [1, 2, 3, 4, 5];
            Equal(xs is [_, .. var mid, _] ? mid.Length : -1, 3);
            Equal("hello" is [_, .. var inner, _] ? inner : "", "ell");

            // backward goto in a lambda
            System.Func<int> loop = () => { int i = 0; again: i++; if (i < 3) goto again; return i; };
            Equal(loop(), 3);

            // uninitialized fields and get-only auto-properties of a type parameter type
            var b = new GenericBox<int>(5);
            Equal(b.Value, 5);

            // type pattern on an array type
            object o = new[] { 7, 8, 9 };
            Equal(o is int[] { Length: > 2 } a ? a[0] : -1, 7);

            // exception types that had no proxy
            IsTrue(Catches(() => throw new System.DivideByZeroException()) is System.DivideByZeroException);
            IsTrue(Catches(() => throw new System.NotSupportedException()) is System.NotSupportedException);
            IsTrue(Catches(() => throw new System.NotImplementedException("x")) is System.NotImplementedException);
            IsTrue(Catches(() => throw new System.NullReferenceException()) is System.NullReferenceException);
        }

        static System.Exception Catches(System.Action f)
        {
            try { f(); return null; }
            catch (System.Exception e) { return e; }
        }

        interface INamed1668 { string Name { get; } string Describe(string prefix); T Echo<T>(T value); }

        class Base1668
        {
            public string Name => "base";
            public virtual string Describe(string prefix) => prefix + Name;
            public T Echo<T>(T value) => value;
        }

        class Inherits1668 : Base1668, INamed1668 { }

        class Overrides1668 : Inherits1668
        {
            public override string Describe(string prefix) => "overridden " + base.Describe(prefix);
        }

        interface IBox1668<T> { T Value { get; set; } }

        class BoxBase1668<T> { public T Value { get; set; } }

        class IntBox1668 : BoxBase1668<int>, IBox1668<int> { }

        abstract class Shape1668 : INamed1668
        {
            public abstract string Name { get; }
            public abstract string Describe(string prefix);
            public abstract T Echo<T>(T value);
        }

        class Square1668 : Shape1668
        {
            public override string Name => "square";
            public override string Describe(string prefix) => prefix + Name;
            public override T Echo<T>(T value) => value;
        }

        [Test("Interface members implemented by an inherited or an abstract member (#1668)")]
        public void InheritedImplementations()
        {
            INamed1668 i = new Inherits1668();
            Equal(i.Name, "base");
            Equal(i.Describe("a "), "a base");
            Equal(i.Echo(3), 3);
            INamed1668 o = new Overrides1668();
            Equal(o.Describe("a "), "overridden a base");
            IBox1668<int> b = new IntBox1668();
            b.Value = 4;
            Equal(b.Value, 4);
            Equal(((IntBox1668)b).Value, 4);
            INamed1668 s = new Square1668();
            Equal(s.Name, "square");
            Equal(s.Describe("a "), "a square");
            Equal(s.Echo("x"), "x");
        }
    }
}
