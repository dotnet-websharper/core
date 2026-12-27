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

namespace WebSharper

#nowarn "864"
open WebSharper.JavaScript

[<JavaScript>]
module private IdentityHash =
    /// Hash code by the identity of an object. The base class of all classes uses it: calling other modules from here
    /// would add them to the bundle of every program that has a class, and make them circular imports.
    [<Inline "$wsruntime.IdentityHash($o)">]
    let Get (o: obj) = X<int>

[<Proxy(typeof<System.Object>)>]
[<Name "WebSharper.Obj">]
[<Type "any">]
type private ObjectProxy() =

    [<Inline>]
    override this.GetHashCode() = Unchecked.hash this

    [<Inline>]
    override this.Equals(obj: obj) = Unchecked.equals (this :> obj) obj

    [<Name "GetHashCode">]
    member this.GetHashCodeImpl() =
        IdentityHash.Get this

    [<Name "Equals">]
    member this.EqualsImpl(obj: obj) = this ===. obj

    [<Inline>]
    static member Equals(a: obj, b: obj) = Unchecked.equals a b

    [<Inline>]
    static member ReferenceEquals(a: obj, b: obj) = a ===. b

    [<Inline>]
    static member op_Equality(a: obj, b: obj) = Unchecked.equals a b

    [<Inline>]
    static member op_Inequality(a: obj, b: obj) = not (Unchecked.equals a b)

    [<Inline>]
    override this.ToString() = string this

[<Proxy(typeof<System.Runtime.CompilerServices.RuntimeHelpers>)>]
type private CompilerRuntimeHelpersProxy =
    static member GetHashCode(o: obj) : int =
        match JS.TypeOf o with
        | JS.Object | JS.Function when not (isNull o) -> IdentityHash.Get o
        | _ -> Unchecked.hash o

[<Proxy(typeof<System.ValueType>)>]
[<Type "any">]
type private ValueTypeProxy =

    [<Inline>]
    override this.GetHashCode() = Unchecked.hash this

    [<Inline>]
    override this.Equals(obj: obj) = Unchecked.equals (this :> obj) obj

    [<Inline>]
    override this.ToString() = string this

/// A span is an array. C# passes `params` arguments as a ReadOnlySpan where .NET has such an overload.
[<Proxy "System.ReadOnlySpan`1, netstandard">]
[<Prototype(false)>]
[<Type("$0[]")>]
type internal ReadOnlySpanProxy<'T> =
    [<Inline "$this.slice()">]
    member this.ToArray() = X<'T[]>
