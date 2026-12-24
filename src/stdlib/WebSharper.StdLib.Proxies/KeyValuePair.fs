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

open WebSharper.JavaScript

[<Proxy(typeof<System.Collections.Generic.KeyValuePair<_,_>>)>]
[<Prototype false>]
[<Type "{K: $0, V: $1}">]
type private KeyValuePairProxy<'K,'V> =
    [<Inline "{K: $key, V: $value}">]
    new (key: 'K, value: 'V) = {}
    member this.Key     with [<Inline "$this.K">] get () = X<'K>
    member this.Value   with [<Inline "$this.V">] get () = X<'V>
    [<Inline>]
    member this.Deconstruct([<System.Runtime.InteropServices.Out>] key: byref<'K>, [<System.Runtime.InteropServices.Out>] value: byref<'V>) =
        key <- this.Key
        value <- this.Value

[<Proxy "System.Collections.Generic.KeyValuePair, netstandard">]
type private KeyValuePairFactoryProxy =
    [<Inline>]
    static member Create<'K, 'V>(key: 'K, value: 'V) = System.Collections.Generic.KeyValuePair<'K, 'V>(key, value)
