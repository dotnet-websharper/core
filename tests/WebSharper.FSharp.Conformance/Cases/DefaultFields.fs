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

// Fields with the DefaultValue attribute

[<JavaScript>]
type DFEnum = Zero = 0 | One = 1

[<JavaScript>]
type DFLongEnum = Zero = 0L | One = 1L

[<JavaScript; Struct>]
type DFStruct = { mutable V: int; Text: string }

[<JavaScript>]
type DFCounter() =
    [<DefaultValue>] val mutable Count: int
    [<DefaultValue>] val mutable Ratio: float
    [<DefaultValue>] val mutable Flag: bool
    [<DefaultValue>] val mutable Big: int64
    [<DefaultValue>] val mutable Letter: char
    [<DefaultValue>] val mutable Kind: DFEnum
    [<DefaultValue>] val mutable S: DFStruct
    [<DefaultValue>] val mutable Pair: struct (int * bool)
    [<DefaultValue>] val mutable VOpt: int voption
    [<DefaultValue>] val mutable Text: string
    [<DefaultValue>] val mutable Opt: int option
    let mutable k = 3
    member this.K = k
    member this.Add x = this.Count <- this.Count + x; this.Count

[<JavaScript>]
type DFSelf(x: int) as this =
    [<DefaultValue>] val mutable I: int
    do this.I <- this.I + x
    member val Auto = x with get, set

[<JavaScript>]
type DFExplicit =
    val mutable A: int
    [<DefaultValue>] val mutable B: int
    val Items: ResizeArray<int>
    new(a) = { A = a; Items = ResizeArray() }
    new() = DFExplicit 5
    new(a, b) as this = { A = a; Items = ResizeArray [ b ] } then this.B <- this.B + b

[<JavaScript>]
type DFDerived(x: int) =
    inherit DFCounter()
    [<DefaultValue>] val mutable D: int
    member this.Sum = this.D + this.Count + x

[<JavaScript>]
type DFExplicitDerived =
    inherit DFSelf
    [<DefaultValue>] val mutable E: int
    val F: int
    new(x) = { inherit DFSelf(x); F = x + 1 }

[<JavaScript>]
type DFGeneric<'T>() =
    [<DefaultValue(false)>] val mutable Item: 'T
    [<DefaultValue>] val mutable N: int

[<JavaScript>]
type DFStatic() =
    [<DefaultValue>] static val mutable private total: int
    [<DefaultValue>] static val mutable private text: string
    static member Add x = DFStatic.total <- DFStatic.total + x; DFStatic.total
    static member Text = DFStatic.text

[<JavaScript>]
type DFStaticLet() =
    static let start = 5
    [<DefaultValue>] static val mutable private total: int
    static member Add x = DFStaticLet.total <- DFStaticLet.total + x + start; DFStaticLet.total

[<JavaScript>]
type DFException(msg: string) =
    inherit System.Exception(msg)
    [<DefaultValue>] val mutable Code: int

[<JavaScript>]
module DefaultFields =
    let Cases () =
        [
        C "default.field.numbers" (fun () -> let c = DFCounter() in string (c.Count + 1) + string (c.Ratio + 1.0) + string (c.Big + 1L))
        C "default.field.others" (fun () -> let c = DFCounter() in B c.Flag + string (int c.Letter) + B (isNull c.Text) + B c.Opt.IsNone + B c.VOpt.IsNone)
        C "default.field.structs" (fun () -> let c = DFCounter() in let struct (a, b) = c.Pair in c.S.V <- c.S.V + 2; string c.S.V + B (isNull c.S.Text) + string a + B b)
        C "default.field.enum" (fun () -> let c = DFCounter() in B (c.Kind = DFEnum.Zero) + (match c.Kind with DFEnum.Zero -> "zero" | _ -> "other"))
        C "default.field.set" (fun () -> let c, d = DFCounter(), DFCounter() in c.Add 2 |> ignore; Ji [ c.Add 3; d.Count; c.K ])
        C "default.field.self" (fun () -> let s = DFSelf 2 in Ji [ s.I; s.Auto ])
        C "default.field.explicit" (fun () -> let a, b, c = DFExplicit 1, DFExplicit(), DFExplicit(1, 2) in Ji [ a.A; a.B + 1; a.Items.Count; b.A; b.B + 1; c.A; c.B; c.Items.[0] ])
        C "default.field.derived" (fun () -> let d = DFDerived 4 in d.Count <- 1; Ji [ d.Sum; d.D; d.K ])
        C "default.field.explicit.derived" (fun () -> let d = DFExplicitDerived 4 in Ji [ d.I; d.E + 1; d.F ])
        C "default.field.generic" (fun () -> let g = DFGeneric<string>() in string (g.N + 1) + B (isNull g.Item))
        C "default.field.static" (fun () -> string (DFStatic.Add 1) + string (DFStatic.Add 2) + B (isNull DFStatic.Text))
        C "default.field.static.let" (fun () -> string (DFStaticLet.Add 1) + string (DFStaticLet.Add 2))
        C "default.field.exception" (fun () -> let e = DFException "m" in e.Message + string (e.Code + 1))
        C "default.enum" (fun () -> B (Unchecked.defaultof<DFEnum> = DFEnum.Zero) + string (int Unchecked.defaultof<DFEnum> + 1) + B (Unchecked.defaultof<DFLongEnum> = DFLongEnum.Zero))
        C "default.enum.array" (fun () -> B ((Array.zeroCreate<System.DayOfWeek> 1).[0] = System.DayOfWeek.Sunday))
        ]
