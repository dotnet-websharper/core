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
namespace Conformance

open WebSharper
open Conformance.H

[<JavaScript>]
module Signature =
    [<Inline>]
    let zeroOf (x: 'T when 'T :> System.IComparable) (y: 'a) = J [ string (box Unchecked.defaultof<'T>); string (box Unchecked.defaultof<'a>) ]

    let rec collect acc xss =
        match xss with
        | [] -> List.rev acc
        | xs :: rest -> collect (Seq.head xs :: acc) rest

    let firstOf (xs: seq<#seq<'a>>) = collect [] (List.ofSeq xs)

    let Cases () = [
        C "signature.typeparams.default" (fun () -> zeroOf 1 "a" + zeroOf "a" 1 + zeroOf true 1.5)
        C "signature.typeparams.flexible" (fun () -> Ji (firstOf [ [| 1; 2 |]; [| 3 |] ]))
    ]
