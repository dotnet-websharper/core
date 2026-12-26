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
using WebSharper;
using static Conformance.H;

namespace Conformance
{
    [JavaScript] public abstract class AShape { public abstract string Name { get; } public string D() => "I am " + Name; }
    [JavaScript] public class ASq : AShape { public override string Name { get; } = "sq"; }
    [JavaScript] public abstract class AMut { public abstract int N { get; set; } public int Twice() { N++; return N * 2; } }
    [JavaScript] public class AMutImpl : AMut { public override int N { get; set; } = 5; }
    [JavaScript] public class AMutBody : AMut { int n = 1; public override int N { get => n; set => n = value + 10; } }
    [JavaScript] public interface IProp { int P { get; set; } int Q { get; } }
    [JavaScript] public class PropImpl : IProp { public int P { get; set; } = 1; public virtual int Q { get; set; } = 2; }
    [JavaScript] public class PropImpl2 : PropImpl { public override int Q { get; set; } = 3; }
    [JavaScript] public class FBase { public virtual int A { get; set => field = value * 2; } = 1; public virtual string B { get => field ?? "none"; set; } public int NV { get; set => field = value + 1; } = 5; }
    [JavaScript] public class FDer : FBase { public override int A { get; set; } = 7; public override string B { get => base.B + "!"; } }
    [JavaScript] public class GBase<T> { public virtual T V { get; set; } public T Read() => V; }
    [JavaScript] public class GDer : GBase<string> { public override string V { get => base.V + "?"; set => base.V = value; } }
    [JavaScript] public class GDer2<T> : GBase<T> { public override T V { get; set; } }
    [JavaScript] public class RoCtor { public virtual int X { get; } public virtual int Y { get; protected set; } public RoCtor(int x) { X = x; Y = x + 1; } public int Sum() => X + Y; }
    [JavaScript] public class RoCtorDer : RoCtor { public override int X { get; } public override int Y { get => base.Y * 2; } public RoCtorDer(int x) : base(x) { X = x * 100; } }
    [JavaScript] public abstract record ARec { public abstract int X { get; init; } public int Dbl() => X * 2; }
    [JavaScript] public record BRec(int X) : ARec;
    [JavaScript] public class NBase { [Name("nm")] public virtual int N { get; set; } = 1; [Name("nab")] public virtual int Nab { get; set; } = 2; }
    [JavaScript] public class NDer : NBase { public override int N { get => base.N + 5; } public override int Nab { get; set; } = 3; }
    [JavaScript] public class Sealed : AShape { public sealed override string Name { get; } = "sealed"; }
    [JavaScript] public interface IHasV { int V { get; set; } }
    [JavaScript] public class HasV : IHasV { public virtual int V { get; set; } = 1; }
    [JavaScript] public class HasVDer : HasV { public override int V { get => base.V + 1; set => base.V = value * 2; } }
    [JavaScript] public class VBase { public virtual int Value { get; set; } = 1; public virtual string RO { get; } = "ro"; public int Read() => Value; public void Inc() => Value++; }
    [JavaScript] public class VDer : VBase { public override int Value { get => base.Value * 10; set => base.Value = value + 1; } public override string RO => "der+" + base.RO; }
    [JavaScript] public class VDer2 : VDer { public override int Value { get => base.Value + 1; set => base.Value = value; } }
    [JavaScript] public class VPlain : VBase { }
    [JavaScript] public class ASq2 : ASq { public override string Name => "big " + base.Name; }
    [JavaScript] public class VCtorBase { public VCtorBase() { Log = "base:" + V; V = 5; } public string Log; public virtual int V { get; set; } = 3; }
    [JavaScript] public class VCtorDer : VCtorBase { public override int V { get { return 42 + base.V; } set { Log += ";set" + value; base.V = value; } } }
    [JavaScript] public class BodyBase { int v = 7; public virtual int V { get => v; set => v = value; } public int Read() => V; }
    [JavaScript] public class BodyAuto : BodyBase { public override int V { get; set; } = 3; public int BaseV => base.V; }
    [JavaScript] public class HBase { public int Hidden { get; set; } = 1; public int F = 10; public string M() => "m"; public int ReadBase() => Hidden; }
    [JavaScript] public class Hiding : HBase { public new int Hidden { get; set; } = 2; public new int F = 20; public new int M => 5; public int Sum() => Hidden * 100 + base.Hidden; }
    [JavaScript] public class GetSet { int v = 1; public virtual int V { get => v; set => v = value; } }
    [JavaScript] public class GetOnly : GetSet { public override int V { get => base.V + 100; } }
    [JavaScript] public class SetOnly : GetOnly { public override int V { set => base.V = value * 2; } }
    [JavaScript] public class SetOnly2 : SetOnly { public override int V { get => base.V + 1000; } }
    [JavaScript] public class BaseF { protected int f = 1; public int P { get; set; } = 2; protected virtual int VP { get; set; } = 3; }
    [JavaScript] public class DerF : BaseF { public int R() { base.f++; base.P += 5; base.VP *= 2; Func<int> l = () => base.f + base.P; int Loc() => base.VP; return base.f * 10000 + base.P * 100 + base.VP + l() + Loc(); } }

    /// Properties and fields with inheritance
    [JavaScript]
    public static class Properties
    {
        public static (string, Func<string>)[] Cases() => new[]
        {
            C("property.virtual.derived", () => { var d = new VDer(); d.Value = 4; d.Inc(); VBase b = d; return $"{d.Value} {b.Value} {b.Read()} {d.RO} {b.RO}"; }),
            C("property.virtual.derived2", () => { var d = new VDer2(); d.Value = 4; VBase b = d; return $"{d.Value} {b.Value} {b.Read()}"; }),
            C("property.virtual.plain", () => { var d = new VPlain(); d.Value = 4; d.Inc(); VBase b = d; return $"{d.Value} {b.Value} {b.Read()} {new VBase().Value} {d.RO}"; }),
            C("property.virtual.init", () => $"{new VDer { Value = 1 }.Value} {new VBase { Value = 7 }.Value}"),
            C("property.virtual.abstract.body", () => $"{new ASq().D()} {new ASq2().D()} {new ASq2().Name}"),
            C("property.virtual.field", () => { var b = new FBase(); b.A = 4; b.NV = 3; var d = new FDer(); FBase db = d; db.A += 1; db.B = "x"; return $"{b.A} {b.B} {b.NV} {d.A} {db.A} {d.B} {db.B}"; }),
            C("property.virtual.generic", () => { var d = new GDer { V = "a" }; GBase<string> b = d; b.V += "b"; var e = new GDer2<int> { V = 3 }; GBase<int> eb = e; eb.V++; return $"{d.V} {b.Read()} {e.V} {eb.Read()}"; }),
            C("property.virtual.roctor", () => { var a = new RoCtor(3); RoCtor b = new RoCtorDer(3); return $"{a.X} {a.Y} {a.Sum()} {b.X} {b.Y} {b.Sum()}"; }),
            C("property.virtual.record", () => { ARec r = new BRec(4); var r2 = (BRec)r with { X = 6 }; return $"{r.X} {r.Dbl()} {r2.Dbl()} {r}"; }),
            C("property.virtual.name", () => { NBase d = new NDer(); d.N = 4; d.Nab++; return $"{d.N} {d.Nab} {new NBase().N}"; }),
            C("property.virtual.sealed", () => new Sealed().D()),
            C("property.virtual.intf", () => { IHasV a = new HasV(); a.V++; IHasV b = new HasVDer(); b.V += 3; return $"{a.V} {b.V}"; }),
            C("property.virtual.ctor", () => { var d = new VCtorDer(); return $"{d.Log} {d.V}"; }),
            C("property.abstract.auto", () => $"{new ASq().D()} {new ASq().Name} {new AMutImpl().Twice()} {new AMutBody().Twice()}"),
            C("property.interface.auto", () => { IProp a = new PropImpl(); a.P++; IProp b = new PropImpl2(); b.P += 2; return $"{a.P} {a.Q} {b.P} {b.Q}"; }),
            C("property.override.oneaccessor", () => { GetSet a = new GetOnly(), b = new SetOnly(), c = new SetOnly2(); a.V = 5; b.V = 5; c.V += 1; return $"{a.V} {b.V} {c.V}"; }),
            C("property.base.field", () => $"{new DerF().R()}"),
            C("property.body.overridden.by.auto", () => { var d = new BodyAuto(); d.V = 4; BodyBase b = d; b.V++; return $"{d.V} {b.V} {b.Read()} {d.BaseV}"; }),
            C("property.hiding", () => { var d = new Hiding(); d.Hidden = 4; d.F++; HBase b = d; b.Hidden += 2; b.F--; return $"{d.Hidden} {b.Hidden} {b.ReadBase()} {d.Sum()} {d.F} {b.F} {d.M} {b.M()}"; }),
        };
    }
}
