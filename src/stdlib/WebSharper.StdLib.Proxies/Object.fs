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

[<Proxy(typeof<System.Object>)>]
[<Name "WebSharper.Obj">]
[<Type "any">]
type private ObjectProxy() =

    //let mutable hash = JS.Undefined<int>

    [<Inline>]
    override this.GetHashCode() = Unchecked.hash this

    [<Inline>]
    override this.Equals(obj: obj) = Unchecked.equals (this :> obj) obj

    [<Name "GetHashCode">]
    member this.GetHashCodeImpl() =
        -1
        //if (hash ==. null) then
        //    hash <- System.Random().Next(67108864)
        //Object.DefineProperty(this, "GetHashCode", {| value = fun () -> hash |}) |> ignore
        //hash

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

/// Hash codes by the identity of objects
[<JavaScript>]
module private IdentityHash =
    let private hashes : obj = JS.Inline "new WeakMap()"

    let mutable private last = 0

    let Get (o: obj) : int =
        match JS.TypeOf o with
        | JS.Object | JS.Function when not (isNull o) ->
            if hashes?has(o) then
                hashes?get(o)
            else
                last <- last + 1
                JS.Inline("$0.set($1, $2)", hashes, o, last)
                last
        | _ -> Unchecked.hash o

[<Proxy(typeof<System.Runtime.CompilerServices.RuntimeHelpers>)>]
type private CompilerRuntimeHelpersProxy =
    [<Inline>]
    static member GetHashCode(o: obj) = IdentityHash.Get o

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
