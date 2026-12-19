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
namespace WebSharper.InterfaceGenerator.Tests.NoTypes

open WebSharper

/// A binding with no TypeScript declarations: its types are `any` in TypeScript output, except for JavaScript globals.
module Definition =
    open WebSharper.InterfaceGenerator

    let IListener =
        Interface "IListener"
        |+> [
            "onChange" => T<string> ^-> T<unit>
        ]

    let Options =
        Pattern.Config "LibraryOptions" {
            Required = [ "name", T<string> ]
            Optional = [ "listener", IListener.Type ]
        }

    let Box =
        Generic - fun t ->
            Class "NoTypes.Box"
            |+> Static [ Constructor t?value ]
            |+> Instance [
                "value" =@ t
            ]

    /// Not a type of the DOM typings, only its root is
    let ObserverOptions =
        Class "PerformanceObserver.Options"
        |+> Instance [
            "buffered" =@ T<bool>
        ]

    /// The name of a value, not of a type
    let Performance =
        Class "performance"
        |+> Instance [
            "now" => T<unit> ^-> T<float>
        ]

    let Library =
        Class "NoTypes.Library"
        |=> Nested [ IListener; Options ]
        |+> Static [
            Constructor Options?options
            "Default" =? TSelf
        ]
        |+> Instance [
            "options" =? Options
            "box" => T<unit> ^-> Box.[T<int>]
            "log" => T<string> * T<int> *+ T<int> ^-> T<unit>
            "target" =? T<JavaScript.Dom.EventTarget>
            "observerOptions" =? ObserverOptions
            "performance" =? Performance
        ]

    let Assembly =
        Assembly [
            Namespace "WebSharper.InterfaceGenerator.Tests.NoTypes" [
                Box
                ObserverOptions
                Performance
                Library
            ]
        ]

open WebSharper.InterfaceGenerator

[<Sealed>]
type Extension() =
    interface IExtension with
        member ext.Assembly =
            Definition.Assembly

[<assembly: Extension(typeof<Extension>)>]
do ()
