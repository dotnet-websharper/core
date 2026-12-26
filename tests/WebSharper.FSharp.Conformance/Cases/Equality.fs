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
/// Hash codes and equality
module Conformance.Equality

open System
open System.Collections.Generic
open WebSharper
open Conformance.H

[<JavaScript>]
type NoHash(x: int) =
    member this.X = x

[<JavaScript>]
type R = { A: int; B: string }
[<JavaScript>]
type RRef = { mutable C: int }
[<JavaScript; ReferenceEquality>]
type RRefEq = { D: int }
[<JavaScript>]
type U = U1 | U2 of int
[<JavaScript; Struct>]
type S = { E: int }
[<JavaScript; CustomEquality; NoComparison>]
type CE = { F: int; G: int } with
    override this.Equals o = match o with :? CE as c -> c.F = this.F | _ -> false
    override this.GetHashCode() = this.F
[<JavaScript>]
exception Ex1 of int

[<JavaScript>]
let Cases () =
    [
        C "hash.class" (fun () ->
            let a, b = NoHash 1, NoHash 1
            sprintf "%b %b %b %b" (a.GetHashCode() = a.GetHashCode()) (a.GetHashCode() = b.GetHashCode()) (hash a = hash b) (a = b))
        C "hash.records" (fun () ->
            sprintf "%b %b %b %b %b" (hash { A = 1; B = "x" } = hash { A = 1; B = "x" }) (hash { C = 1 } = hash { C = 1 }) (hash { D = 1 } = hash { D = 1 }) (hash { E = 1 } = hash { E = 1 }) (hash { F = 1; G = 1 } = hash { F = 1; G = 2 }))
        C "hash.unions" (fun () -> sprintf "%b %b %b %b" (hash U1 = hash U1) (hash (U2 1) = hash (U2 1)) (hash [1; 2] = hash [1; 2]) (hash (Some 1) = hash (Some 1)))
        C "hash.collections" (fun () -> sprintf "%b %b %b" (hash (Set [1; 2]) = hash (Set [2; 1])) (hash (Map [1, 2]) = hash (Map [1, 2])) (hash [| 1; 2 |] = hash [| 1; 2 |]))
        C "hash.tuples" (fun () -> sprintf "%b %b" (hash (1, "x") = hash (1, "x")) (hash (struct (1, 2)) = hash (struct (1, 2))))
        C "hash.reference" (fun () -> sprintf "%b %b" (hash (ref 1) = hash (ref 1)) (hash (obj()) = hash (obj())))
        C "hash.exception" (fun () -> sprintf "%b %b %b" (hash (Ex1 1) = hash (Ex1 1)) (Ex1 1 = Ex1 1) (let e = exn "a" in hash e = hash e))
        C "exception.equality" (fun () -> sprintf "%b %b %b %b" (exn "a" = exn "a") (exn "a" = exn "b") (Ex1 1 = Ex1 2) (let e = exn "a" in e = e))
        C "hash.dates" (fun () -> sprintf "%b %b %b" (hash (DateTime(2020, 1, 1)) = hash (DateTime(2020, 1, 1))) (hash (TimeSpan.FromDays 1.) = hash (TimeSpan.FromDays 1.)) (hash (Guid.Empty) = hash (Guid.Empty)))
        C "hash.dictionarykeys" (fun () ->
            let a, b = NoHash 1, NoHash 1
            let d = Dictionary()
            d[a] <- 1; d[b] <- 2
            let h = HashSet [ a; b; a ]
            sprintf "%d %d %d %d" d.Count d[a] d[b] h.Count)
        C "record.referenceequality" (fun () -> sprintf "%b %b" ({ D = 1 } = { D = 1 }) (let a = { D = 1 } in a = a))
        C "hash.nullable" (fun () -> sprintf "%b" (hash (Nullable 1) = hash (Nullable 1)))
        C "hash.bigint" (fun () -> sprintf "%b" (hash 12345678901234567890I = hash 12345678901234567890I))
        C "hash.result" (fun () -> sprintf "%b %b" (hash (Ok 1 : Result<int, string>) = hash (Ok 1 : Result<int, string>)) (hash (KeyValuePair(1, 2)) = hash (KeyValuePair(1, 2))))
        C "hash.cancellation" (fun () -> sprintf "%b" (hash (new System.Threading.CancellationTokenSource()) = hash (new System.Threading.CancellationTokenSource())))
    ]
