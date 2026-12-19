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
global using System;
using System.Collections.Generic;
using System.Linq;
using System.Text;
using System.Threading.Tasks;
using WebSharper.Testing;

namespace WebSharper.CSharp.Tests
{
    [JavaScript, Test("C# classes")]
    class ObjectTests : TestCategory
    {
        public static bool StaticConstructorRan = false;

        class CctorTest
        {
            public static int TestStatic = 0;

            static CctorTest()
            {
                TestStatic = 1;
                StaticConstructorRan = true;
            }

            public static void RunCctor() { }
        }

        [Test]
        public void StaticConstructor()
        {
            CctorTest.RunCctor();
            IsTrue(StaticConstructorRan);
            Equal(CctorTest.TestStatic, 1);
        }

        class CtorTest
        {
            public int OriginalValue;
            public int Value = 1;

            public CtorTest()
            {
                OriginalValue = Value;
                Value = 2;
            }

            public CtorTest(int value) : this()
            {
                Value = value;
            }

            public CtorTest(bool bvalue) : this(bvalue ? 1 : 0)
            {
            }
        }

        [Test]
        public void Constructor()
        {
            var o1 = new CtorTest();
            Equal(o1.OriginalValue, 1);
            Equal(o1.Value, 2);
            var o2 = new CtorTest(3);
            Equal(o2.OriginalValue, 1);
            Equal(o2.Value, 3);
            var o3 = new CtorTest() { Value = 4 };
            Equal(o3.OriginalValue, 1);
            Equal(o3.Value, 4);
        }

        class GenericClass<T>
        {
            public U GenericMethod<U>(U x)
            {
                return x;
            }
        }

        [Test]
        public void Generics()
        {
            Equal(new GenericClass<int>().GenericMethod<string>("test"), "test");
        }

        // a nested class has the type parameters of the class containing it
        class Shelf<T>
        {
            public class Slot
            {
                public T Item;
                public Shelf<T> Owner { get; set; }
                public Slot(T item) { Item = item; }
                public (T, U) With<U>(U other) => (Item, other);
            }

            public class Labeled<L>
            {
                public T Item;
                public L Label;
                public Labeled(T item, L label) { Item = item; Label = label; }
            }

            public Slot Put(T item) => new Slot(item) { Owner = this };
            public Labeled<L> PutLabeled<L>(T item, L label) => new Labeled<L>(item, label);
        }

        [Test]
        public void NestedInGenericClass()
        {
            var shelf = new Shelf<int>();
            var slot = shelf.Put(3);
            Equal(slot.Item, 3);
            Equal(slot.Owner, shelf);
            Equal(slot.With("a").Item2, "a");
            var labeled = shelf.PutLabeled(4, "four");
            Equal(labeled.Item, 4);
            Equal(labeled.Label, "four");
        }

        class SubClass : BaseClass
        {
            public SubClass() : base(2) { }

            public override int VirtualMethod() { return 2; }

            public override SubClass CovariantVirtualMethod() { return this; }

            public int BaseCall() { return base.VirtualMethod(); }

            public SubClass(int v) : this() { Value += v; }

            public int ValueAlias => this.Value;
        }

        class BaseClass : AbstractBaseClass
        {
            public virtual int VirtualMethod() { return 1; }

            public override int AbstractMethod() { return 2; }

            public virtual BaseClass CovariantVirtualMethod() { return this; }

            public BaseClass() { }

            public BaseClass(int v) { Value = v; }

            public int Value = 1;
        }

        abstract class AbstractBaseClass
        {
            public abstract int AbstractMethod();
        }

        [Test]
        public void Inheritance()
        {
            Equal(new BaseClass().Value, 1, "Field initialization");
            Equal(new BaseClass().VirtualMethod(), 1, "Virtual method");
            Equal(new BaseClass().AbstractMethod(), 2, "Abstract method");
            Equal((new BaseClass() as AbstractBaseClass).AbstractMethod(), 2, "Abstract method called on base class");
            Equal(new BaseClass(3).Value, 3, "Overloaded constructor");
            Equal(new SubClass().Value, 2, "Base call on constructor");
            Equal(new SubClass().VirtualMethod(), 2, "Overridden method");
            Equal(new SubClass().BaseCall(), 1, "Base method call");
            Equal(new SubClass(3).Value, 5, "Chained constructor");
        }

        [Test("C# covariant inheritance")]
        public void CovariantInheritance()
        {
            Equal(new BaseClass().CovariantVirtualMethod().Value, 1, "Covariant virtual method");
            Equal(new SubClass().CovariantVirtualMethod().ValueAlias, 2, "Covariant override method");
        }

        interface ISomething
        {
            int Foo();

            string Bar { get; }
        }

        class Something : ISomething
        {
            public string Bar => "Bar";

            public int Foo() => 42;
        }

        [Test]
        public void InterfaceImplementations()
        {
            var o = new Something();
            Equal(o.Bar, "Bar");
            Equal(((ISomething)o).Bar, "Bar");
            Equal(o.Foo(), 42);
            Equal(((ISomething)o).Foo(), 42);
        }

        interface ITestDefaultImpl
        {
            int Foo() => 42;
            int Bar() => this.Foo();
        }
        
        class TestDefaultImpl : ITestDefaultImpl
        {
        }
        
        class TestDefaultImpl2 : ITestDefaultImpl
        {
            int ITestDefaultImpl.Foo() => 2;
        }
        
        [Test("C# interface default implementations")]
        public void InterfaceDefaultImplementations()
        {
            var o = new TestDefaultImpl();
            Equal(((ITestDefaultImpl)o).Foo(), 42);
            Equal(((ITestDefaultImpl)o).Bar(), 42);
            var o2 = new TestDefaultImpl2();
            Equal(((ITestDefaultImpl)o2).Foo(), 2);
            Equal(((ITestDefaultImpl)o2).Bar(), 2);
        }

        interface ITestIntfInline
        {
            [Inline("$0 + $1")]
            int Foo(int x);
        }

        [Test("C# interface with inline")]
        public void InterfaceWithInline()
        {
            var o = 40;
            Equal(JavaScript.Pervasives.As<ITestIntfInline>(o).Foo(2), 42);
        }

        struct StructTest
        {
            public readonly int X;
            public readonly string Y;

            public StructTest(int x, string y)
            {
                X = x;
                Y = y;
            }

            public int X2 => X + 1;
        }

        StructTest DefStruct;

        [Test]
        public void Struct()
        {
            Equal(new StructTest().X, 0);
            Equal(new StructTest().Y, null);
            Equal(DefStruct.X, 0);
            Equal(DefStruct.Y, null);
            Equal(new StructTest(1, "").X, 1);
            Equal(new StructTest(1, "").X2, 2);
        }

        [Test("C# 14 partial classes")]
        public void PartialClasses()
        {
            var o = new PartialClass();
            Equal(o.Field1, 1);
            Equal(o.Field2, 2);
            Equal(o.Value, 0);
            o.SetValueTo3ByPartialMethod();
            Equal(o.GetValueByPartialMethod(), 3);
            o.SetValueTo4();
            Equal(o.Value, 4);
            o.Name = "John";
            Equal(o.Name, "John");
        }

        [Test("C# 14 partial events and constructors")]
        public void MorePartialClasses()
        {
            // partial constructor
            var o = new PartialClass("John");
            Equal(o.Name, "John");

            // partial event
            var nameChange = "";
            o.OnNameChanged += (_, args) => nameChange = $"{args.OldName} to {args.NewName}";
            o.Name = "Jane";
            Equal(nameChange, "John to Jane");

            // partial event remove accessor
            EventHandler<NameChangeEventArgs> handler = (_, args) => nameChange = "handler called";
            o.OnNameChanged += handler;
            o.Name = "Joe";
            Equal(nameChange, "handler called");
            o.OnNameChanged -= handler;
            o.Name = "Jim";
            Equal(nameChange, "Joe to Jim", "removed handler not called");
        }

        class Renamings
        {
            [Name("x")]
            public int y = 1;

            [Name("X")]
            public int RNValue { get { return y; } set { y = value; } }

            [Name("GetX")]
            public int RNMethod() => y;

            [Name("xx")]
            public int yy { get; set; } = 2;
        }

        [Test]
        public void Renaming()
        {
            var r = new Renamings();
            Equal(r.y, 1);
            r.y = 2;
            Equal(r.y, 2);
            Equal(r.RNValue, 2);
            r.RNValue = 3;
            Equal(r.RNValue, 3);
            Equal(r.RNMethod(), 3);

            Equal(r.yy, 2);
            r.yy = 3;
            Equal(r.yy, 3);

            dynamic o = r;
            Equal(o.x, 3);
            Equal(o.X, 3);
            Equal(o.GetX(), 3);
            o.X = 4;
            Equal(o.x, 4);

            Equal(o.xx, 3);
            o.xx = 4;
            Equal(r.yy, 4);
        }

        [JavaScript]
        public struct MyStruct
        {
            public readonly int X;
            public readonly int Y;

            public MyStruct()
            {
                this.X = 1;
                this.Y = 0;
            }

            public MyStruct(int x, int y)
            {
                this.X = x;
                this.Y = y;
            }

            public int Sum => X + Y;
        }

        [Test]
        public void Structs()
        {
            var s1 = new MyStruct(1, 2);
            var s2 = new MyStruct(1, 2);
            var s3 = new MyStruct(1, 3);
            IsTrue(s1.Equals(s2));
            IsTrue((object)s1 == (object)s2);
            IsTrue((System.ValueType)s1 == (System.ValueType)s2);
            IsFalse(s1.Equals(s3));
            IsTrue(s1.GetHashCode() != -1);
            Equal(s1.Sum, 3);
        }

        [Test("struct default with custom parameterless constructor")]
        public void StructDefaults()
        {
            var s1 = new MyStruct();
            var s2 = default(MyStruct);
            Equal($"{s1.X}, {s1.Y}", "1, 0");
            Equal($"{s2.X}, {s2.Y}", "0, 0");
            var arr = new MyStruct[2];
            Equal(arr[1].X, 0);
        }

        public struct MutPoint
        {
            public int X;
            public int Y;
            public MutPoint(int x, int y) { X = x; Y = y; }
            public void Move(int dx) { X += dx; }
        }

        public struct MutLine
        {
            public MutPoint A;
            public MutPoint B;
        }

        public class PointHolder
        {
            public MutPoint P;
        }

        static void SetXOfCopy(MutPoint p) { p.X = 100; }
        static void SetXByRef(ref MutPoint p) { p.X = 100; }
        static MutPoint Same(MutPoint p) => p;

        static T MaxOf<T>(T a, T b) where T : IComparable<T> => a.CompareTo(b) >= 0 ? a : b;

        class Version : IComparable<Version>
        {
            public int N;
            public Version(int n) { N = n; }
            public int CompareTo(Version other) => N.CompareTo(other.N);
        }

        class Holder<T>(T value) where T : IComparable<T>
        {
            public bool Bigger(T other) => value.CompareTo(other) > 0;
        }

        [Test("IComparable<T>.CompareTo in generic code (#1649)")]
        public void GenericCompareTo()
        {
            Equal(MaxOf(3, 9), 9);
            Equal(MaxOf("b", "a"), "b");
            Equal(MaxOf(2.5, -1.0), 2.5);
            Equal(MaxOf(new Version(2), new Version(5)).N, 5);
            IsTrue(new Holder<int>(5).Bigger(3));
            IsFalse(new Holder<string>("a").Bigger("b"));
            IComparable<int> c = 4;
            Equal(c.CompareTo(7), -1);
        }

        [Test("Mutable structs are copied")]
        public void MutableStructs()
        {
            var p1 = new MutPoint(1, 2);
            var p2 = p1;
            p2.X = 10;
            Equal(p1.X, 1, "assignment");
            Equal(p2.X, 10);
            p2 = p1;
            p2.Move(5);
            Equal(p1.X, 1, "mutating method on copy");
            Equal(p2.X, 6);
            SetXOfCopy(p1);
            Equal(p1.X, 1, "argument");
            SetXByRef(ref p1);
            Equal(p1.X, 100, "ref argument");
            var p3 = Same(p1);
            p3.X = 0;
            Equal(p1.X, 100, "return value");
            object boxed = p1;
            p1.X = 7;
            Equal(((MutPoint)boxed).X, 100, "boxing");
            var unboxed = (MutPoint)boxed;
            unboxed.X = 8;
            Equal(((MutPoint)boxed).X, 100, "unboxing");

            var l1 = new MutLine { A = new MutPoint(1, 1), B = new MutPoint(2, 2) };
            var l2 = l1;
            l2.A.X = 5;
            Equal(l1.A.X, 1, "nested struct field");
            Equal(l2.A.X, 5);

            var h = new PointHolder();
            h.P.X = 3;
            Equal(h.P.X, 3, "struct field of a class");
            var hp = h.P;
            hp.X = 4;
            Equal(h.P.X, 3);

            var arr = new MutPoint[3];
            arr[0].X = 1;
            Equal(arr[1].X, 0, "array elements are separate values");
            var e = arr[0];
            e.X = 2;
            Equal(arr[0].X, 1, "array element");

            MutPoint s;
            s.X = 1;
            s.Y = 2;
            Equal(s.X + s.Y, 3, "uninitialized local");

            var list = new List<MutPoint> { p1 };
            p1.X = 9;
            Equal(list[0].X, 7, "collection initializer");

            var q = new MutPoint(1, 1);
            var one = new[] { q };
            one[0].Move(1);
            Equal(q.X, 1, "array initializer (#1647)");
            Equal(one[0].X, 2);
            var two = new MutPoint[] { q, q };
            two[1].X = 5;
            Equal(q.X, 1, "array initializer, explicit type");
            Equal(two[0].X, 1, "array initializer elements are separate values");
            MutPoint[] coll = [q];
            coll[0].X = 6;
            Equal(q.X, 1, "collection expression");
        }

        [JavaScript]
        public struct MyStructProps
        {
            public int X { get; init; }
            public int Y { get; init; }

            public MyStructProps(int x, int y)
            {
                this.X = x;
                this.Y = y;
            }
        }

        [Test]
        public void StructWith()
        {
            var s1 = new MyStructProps(1, 2);
            var s2 = s1 with { Y = 3 };
            IsTrue(s2.X == 1 && s2.Y == 3);
        }

        public class MyException : Exception
        {
            public bool IsThisMyException => true;

            public MyException() : base("This is my exception") { }
        }

        [Test]
        public void Exception()
        {
            var res = "";
            try
            {
                throw new MyException();
            }
            catch (MyException e)
            {
                if (e.IsThisMyException)
                {
                    if (e.Message == "This is my exception")
                        res = "ok";
                    else
                        res = "wrong message on exception";
                }
                else
                    res = "wrong method value on exception";
            }
            catch (ArgumentException)
            {
                res = "wrong type of exception";
            }
            catch
            {
                res = "wrong type of exception";
            }
            Equal(res, "ok");
        }

        [Test]
        public void StaticClasses()
        {
            Equal(StaticClass.StaticProp, 1);
            Equal(StaticClass.StaticInitProp, 2);
            StaticClass.StaticProp = 3;
            Equal(StaticClass.StaticProp, 3);
            StaticClass.IncrStaticProp();
            Equal(StaticClass.StaticProp, 4);
        }

        [Test("C# field initialization order")]
        public void InitializationOrder()
        {
            _initializationOrder = "";
            var o = new InitializationOrderSub();
            Equal(_initializationOrder, "AGCBDEF");
        }

        private static string _initializationOrder = "";

        public class InitializationOrderBase
        {
            public string C = _initializationOrder += "C";

            public string B = _initializationOrder += "B";

            public InitializationOrderBase()
            {
                _initializationOrder += "E";
            }

            public string D = _initializationOrder += "D";
        }

        public class InitializationOrderSub : InitializationOrderBase
        {
            public string A = _initializationOrder += "A";

            public InitializationOrderSub() : base()
            {
                _initializationOrder += "F";
            }

            public string G = _initializationOrder += "G";
        }

        public class ClassWithPrimaryConstructor(int x)
        {
            public int X => x;
            public ClassWithPrimaryConstructor(int x, int y) : this(x + y) { }
        }

        [Test]
        public void ClassesWithPrimaryConstructor()
        {
            Equal(new ClassWithPrimaryConstructor(4).X, 4);
            Equal(new ClassWithPrimaryConstructor(2, 3).X, 5);
        }
    }

    [JavaScript]
    public static class StaticClass
    {
        public static int StaticProp { get; set; } = 1;

        public static int StaticInitProp { get; }

        public static void IncrStaticProp()
        {
            StaticProp++;
        }

        static StaticClass()
        {
            StaticInitProp = 2;
        }
    }

    [JavaScript]
    public partial class PartialClass
    {
        public int Field1 = 1;

        public int Value { get; set; }

        public partial string Name { get; set; }

        partial void PartialMethod();

        partial void PartialMethodNotImpl();

        private partial int PartialMethodRelaxed();

        public void SetValueTo3ByPartialMethod()
        {
            PartialMethod();
            PartialMethodNotImpl();
        }

        public int GetValueByPartialMethod()
        {
            return PartialMethodRelaxed();
        }

        public PartialClass() { }

        public partial PartialClass(string name);

        public partial event EventHandler<NameChangeEventArgs> OnNameChanged;   
    }

    [JavaScript]
    public interface IFoo {
        public int Bar => 0;
    }
}
