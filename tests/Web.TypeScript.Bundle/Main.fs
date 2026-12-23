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
/// A bundle with a small part of the standard library: WebSharper.SPA.Tests has nearly all of it, which hides what is wrong
/// with the types in a bundle when the members that nothing uses are left out.
module Web.TypeScript.Bundle.Main

open WebSharper
open WebSharper.JavaScript

type Test = { Name: string; Run: unit -> bool }

/// arrays, lists and sequence expressions as sequences
let countAll (xs: seq<'T>) = Seq.length xs

let tests = [
    { Name = "array"; Run = fun () -> countAll [| 1; 2 |] = 2 }
    { Name = "list"; Run = fun () -> countAll [ "a"; "b" ] = 2 }
    { Name = "seq"; Run = fun () -> countAll (seq { for i in 1 .. 3 do if i <> 2 then yield i }) = 2 }
]

[<SPAEntryPoint>]
let Main () =
    for t in Array.ofList tests do
        Console.Log(t.Name, t.Run())

[<assembly: JavaScript>]
do ()
