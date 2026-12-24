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
module WebSharper.Tests.Console

open System
open WebSharper
open WebSharper.JavaScript
open WebSharper.Testing

/// Collects the text, overrides only the overloads that the others call
[<JavaScript>]
type TextLog() =
    inherit IO.TextWriter()
    let lines = ResizeArray<string>()
    member this.Lines = lines.ToArray()
    override this.Encoding = null
    override this.Write(text: string) = lines.Add("W " + text)
    override this.WriteLine(text: string) = lines.Add("L " + text)

/// Runs a function while console.log or console.error collects the values
[<JavaScript>]
let private Capture (name: string) (f: unit -> unit) =
    let logged = ResizeArray<obj>()
    let console = JS.Global?console
    let original = console?(name)
    console?(name) <- fun (x: obj) -> logged.Add x
    try f () finally console?(name) <- original
    logged.ToArray()

[<JavaScript>]
let Tests =
    TestCategory "Console" {
        Test "Out and Error" {
            let write (w: IO.TextWriter) () =
                w.WriteLine "a"
                w.WriteLine("{0}-{1}", 1, 2)
                w.WriteLine("{0}-{1}-{2}", 1, 2, "x")
                w.WriteLine("{0}{1}{2}{3}", [| box 1; box 2; box 3; box 4 |])
                w.Write("{0}+{1}", "a", 5)
                w.Write 'c'
                w.WriteLine()
            let expected = [| "a"; "1-2"; "1-2-x"; "1234"; "a+5"; "c"; "" |] |> Array.map box
            equal (Capture "log" (write System.Console.Out)) expected
            equal (Capture "error" (write System.Console.Error)) expected
        }

        Test "TextWriter overloads" {
            let log = new TextLog()
            let w = log :> IO.TextWriter
            w.Write 1
            w.Write 2L
            w.Write 1.5
            w.Write true
            w.Write [| 'a'; 'b' |]
            w.Write([| 'a'; 'b'; 'c' |], 1, 2)
            w.Write(box "o")
            w.WriteLine 3u
            w.WriteLine 'x'
            w.WriteLine("{0}", 7)
            equal log.Lines [| "W 1"; "W 2"; "W 1.5"; "W True"; "W ab"; "W bc"; "W o"; "L 3"; "L x"; "L 7" |]
        }
    }
