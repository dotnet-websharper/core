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

/// Opens pages of the test site rendering classes deriving from Web.Control, each with its own bundle.
module WebSharper.Web.Tests.WebControls

open WebSharper
open WebSharper.JavaScript
open WebSharper.Testing

/// Loads a page in a frame, and waits until its body contains the given text, for at most 10 seconds.
[<JavaScript>]
let private loadUntil (url: string) (text: string) =
    async {
        let frame = JS.Document.CreateElement("iframe")
        frame.SetAttribute("src", url)
        JS.Document.Body.AppendChild(frame) |> ignore
        let bodyText () =
            let doc = frame?contentDocument : Dom.Document
            if isNull doc || isNull doc.Body then "" else doc.Body.TextContent
        let mutable tries = 100
        while tries > 0 && not (bodyText().Contains text) do
            do! Async.Sleep 100
            tries <- tries - 1
        let res = bodyText()
        JS.Document.Body.RemoveChild(frame) |> ignore
        return res
    }

[<JavaScript>]
let Tests =
    TestCategory "Web controls" {

        Test "F# web control" {
            let! body = loadUntil "/sitelet-tests/Contact" "SIGNUP-SEQUENCE"
            isTrue (body.Contains "SIGNUP-SEQUENCE")
        }

        Test "F# web control with an argument" {
            let! body = loadUntil "/sitelet-tests/Login" "LOGIN: /sitelet-tests/"
            isTrue (body.Contains "LOGIN: /sitelet-tests/")
        }

        Test "C# web control" {
            let! body = loadUntil "/csharp-tests" "Hello from a web control class!"
            isTrue (body.Contains "Hello from a web control class!")
        }
    }
