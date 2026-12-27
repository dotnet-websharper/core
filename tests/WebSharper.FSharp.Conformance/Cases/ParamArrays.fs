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
/// Methods with a ParamArray parameter
module Conformance.ParamArrays

open System
open System.Collections.Generic
open WebSharper
open Conformance.H

[<JavaScript>]
type SumOf = delegate of [<ParamArray>] xs: int[] -> int

[<JavaScript>]
type ILog =
    abstract Log: string * [<ParamArray>] xs: obj[] -> string

[<JavaScript>]
type Logger(prefix: string) =
    let mutable total = 0
    member val Items: int[] = [||] with get, set
    member this.Log(a: string, [<ParamArray>] xs: obj[]) = prefix + a + string xs.Length
    member this.Add([<ParamArray>] xs: int[]) = (for x in xs do total <- total + x); total
    member this.Keep([<ParamArray>] xs: int[]) = this.Items <- xs
    [<Inline>]
    member this.LogInline(a: string, [<ParamArray>] xs: obj[]) = this.Log(a, xs)
    [<Inline>]
    member this.LogItems(a: string, [<ParamArray>] xs: string[]) = this.Log(a + String.Join(",", (xs :> seq<string>)))
    [<Inline>]
    member this.LogFunction(f: int -> int -> int, x: int) = [ f ], x
    abstract Virt: [<ParamArray>] xs: int[] -> int
    default this.Virt([<ParamArray>] xs: int[]) = xs.Length
    interface ILog with
        member this.Log(a, xs) = "i" + a + string xs.Length

[<JavaScript>]
type LoggerDer() =
    inherit Logger("d")
    override this.Virt([<ParamArray>] xs: int[]) = base.Virt(xs) * 10 + Array.sum xs

[<JavaScript>]
type Items<'T>([<ParamArray>] xs: 'T[]) =
    member this.Count = xs.Length
    member this.With([<ParamArray>] ys: 'T[]) = Items<'T>(Array.append xs ys)

[<JavaScript>]
module Change =
    let bump (xs: int[]) = xs.[0] <- xs.[0] + 100

[<JavaScript>]
type P =
    static member Sum([<ParamArray>] xs: int[]) = Array.sum xs
    static member Loop([<ParamArray>] xs: int[]) = let mutable s = 0 in (for x in xs do s <- s + x); s
    static member Head(a: string, [<ParamArray>] xs: string[]) = a + ":" + String.Join(",", xs)
    static member Count([<ParamArray>] xs: obj[]) = xs.Length
    static member Arr([<ParamArray>] xs: 'T[]) = xs
    static member ArrIf(b, [<ParamArray>] xs: 'T[]) = if b then xs else [||]
    static member SetFirst([<ParamArray>] xs: int[]) = xs.[0] <- 9
    static member SortAll([<ParamArray>] xs: int[]) = Array.sortInPlace xs
    static member IsNull([<ParamArray>] xs: int[]) = isNull xs
    static member IsNullObj([<ParamArray>] xs: obj[]) = isNull (box xs)
    static member Pattern([<ParamArray>] xs: int[]) = match xs with [||] -> "none" | [| a |] -> "one" + string a | _ -> "more" + string xs.[1]
    static member Funcs([<ParamArray>] fs: (int -> int)[]) = fs |> Array.mapi (fun i f -> f i)
    static member Curried([<ParamArray>] fs: (int -> int -> int)[]) = fs |> Array.map (fun f -> f 1 2)
    static member Later([<ParamArray>] xs: int[]) = fun () -> xs.Length + xs.[0]
    static member Bump([<ParamArray>] xs: int[]) = Change.bump xs
    static member BumpPiped([<ParamArray>] xs: int[]) = xs |> Change.bump
    static member ViaId([<ParamArray>] xs: int[]) = id xs
    static member LazyMap([<ParamArray>] xs: int[]) = xs |> Seq.map ((*) 10)
    static member MapSum([<ParamArray>] xs: int[]) = xs |> Seq.map ((*) 10) |> Seq.filter (fun x -> x > 10) |> Seq.sum
    static member Lazy([<ParamArray>] xs: int[]) = seq { for x in xs do yield x; yield x * 10 }
    static member Tuples([<ParamArray>] xs: (string * int)[]) = xs |> Array.map (fun (a, b) -> a + string b) |> String.concat ","
    static member Record([<ParamArray>] xs: int[]) = {| A = xs; B = 1 |}
    static member Other([<ParamArray>] xs: int[]) = let ys = xs in ys.[0] <- 7; ys.Length
    static member Pass([<ParamArray>] xs: int[]) = P.Sum(xs) * 100 + P.Sum(xs.Length, xs.[0])
    static member Rec(acc, [<ParamArray>] xs: int[]) = if xs.Length = 0 then acc else P.Rec(acc * 10 + xs.[0], xs.[1 ..])
    static member Arrays([<ParamArray>] xs: int[][]) = xs |> Array.map Array.sum |> Ji
    static member inline Inlined([<ParamArray>] xs: int[]) = P.Sum(xs) + xs.Length
    [<Inline>]
    static member Inlined2([<ParamArray>] xs: int[]) = P.Sum(xs) + xs.Length
    static member Collect(l: ResizeArray<int[]>, [<ParamArray>] xs: int[]) = l.Add xs
    static member Async([<ParamArray>] xs: int[]) = async { return Array.sum xs }

[<JavaScript>]
module Ext =
    type System.String with
        member this.OneOf([<ParamArray>] xs: string[]) = Array.contains this xs
    type P with
        static member Product([<ParamArray>] xs: int[]) = Array.fold (*) 1 xs

open Ext

[<JavaScript>]
let Cases () =
    [
        C "paramarray.items" (fun () -> sprintf "%d %d %d %d" (P.Sum()) (P.Sum(1)) (P.Sum(1, 2, 3)) (P.Loop(4, 5)))
        C "paramarray.array" (fun () -> let a = [| 1; 2 |] in sprintf "%d %d %d %d" (P.Sum(a)) (P.Sum([| 3 |])) (P.Loop([||])) (P.Sum(Array.map ((*) 2) a)))
        C "paramarray.after.others" (fun () -> P.Head("a") + P.Head("b", "c") + P.Head("d", "e", "f") + P.Head("g", [| "h" |]))
        C "paramarray.objects" (fun () -> sprintf "%d %d %d %d" (P.Count(1, "a", null)) (P.Count([| box 1; box 2 |])) (P.Count([| 1; 2 |])) (P.Count()))
        C "paramarray.returned" (fun () -> let a = [| 1; 2 |] in (P.Arr(a)).[0] <- 5; (P.ArrIf(true, a)).[1] <- 6; Ji a)
        C "paramarray.changed" (fun () -> let a = [| 3; 1; 2 |] in P.SortAll(a); let s = Ji a in P.SetFirst(a); P.SetFirst(4); s + Ji a)
        C "paramarray.changed.by.function" (fun () -> let a = [| 1; 2 |] in P.Bump(a); P.BumpPiped(a); P.Bump(3); Ji a)
        C "paramarray.returned.by.function" (fun () -> let a = [| 1; 2 |] in (P.ViaId(a)).[0] <- 5; sprintf "%s %b" (Ji a) (obj.ReferenceEquals(a, P.ViaId(a))))
        C "paramarray.read.later" (fun () -> let a = [| 1; 2 |] in let f = P.Later(a) in let m = P.LazyMap(a) in let l = P.Lazy(a) in a.[0] <- 7; sprintf "%d %s %s" (f ()) (Ji m) (Ji l))
        C "paramarray.lazy.functions" (fun () -> sprintf "%d %d" (P.MapSum(1, 2, 3)) (P.MapSum([| 4 |])))
        C "paramarray.null" (fun () -> sprintf "%b %b %b %b %b" (P.IsNull(null)) (P.IsNull(1)) (P.IsNull()) (P.IsNullObj(1, 2)) (P.IsNullObj(null)))
        C "paramarray.pattern" (fun () -> P.Pattern() + P.Pattern(4) + P.Pattern(5, 6))
        C "paramarray.functions" (fun () -> Ji (P.Funcs((fun x -> x + 1), (fun x -> x * 5))) + Ji (P.Curried((fun a b -> a + b), (-))))
        C "paramarray.closure" (fun () -> sprintf "%d %d" (P.Later(7, 8) ()) (P.Later([| 3 |]) ()))
        C "paramarray.sequence" (fun () -> Ji (P.Lazy(1, 2)))
        C "paramarray.tuples" (fun () -> P.Tuples(("a", 1), ("b", 2)) + P.Tuples([| "c", 3 |]))
        C "paramarray.kept" (fun () -> let a = [| 1; 2 |] in let r = P.Record(a) in let l = Logger("k") in l.Keep(a); let n = P.Other(a) in sprintf "%d %d %d" r.A.[0] l.Items.[0] n)
        C "paramarray.passed.on" (fun () -> sprintf "%d %d" (P.Pass(1, 2, 3)) (P.Rec(0, 1, 2, 3)))
        C "paramarray.arrays" (fun () -> P.Arrays([| 1; 2 |], [| 3 |]) + P.Arrays([| [| 4 |] |]))
        C "paramarray.inline" (fun () -> sprintf "%d %d %d" (P.Inlined(1, 2)) (P.Inlined2(3, 4)) (P.Inlined2([| 5 |])))
        C "paramarray.inline.instance" (fun () -> let l = Logger("p") in sprintf "%s %s %s %s" (l.LogInline("a", 1, 2)) (l.LogInline("b")) (l.LogItems("c", "d", "e")) (l.LogItems("f", [| "g"; "h" |])))
        C "paramarray.inline.instance.function" (fun () -> let fs, x = Logger("p").LogFunction((fun a b -> a * 10 + b), 3) in string (fs.Head 1 2 + x))
        C "paramarray.instance" (fun () -> let l = Logger("p") in sprintf "%s %s %d %d" (l.Log("a", 1, 2)) ((l :> ILog).Log("b", 3)) (l.Add(1, 2)) (l.Add([| 3 |])))
        C "paramarray.virtual" (fun () -> let l = LoggerDer() :> Logger in sprintf "%d %d" (l.Virt(1, 2)) (Logger("").Virt(1, 2, 3)))
        C "paramarray.constructor" (fun () -> sprintf "%d %d" (Items<int>(1, 2).With(3, 4).Count) (Items<string>().With("a").Count))
        C "paramarray.extension" (fun () -> sprintf "%b %b %d" ("a".OneOf("b", "a")) ("a".OneOf()) (P.Product(2, 3, 4)))
        C "paramarray.function.value" (fun () -> let f = fun (xs: int[]) -> P.Sum xs in let g = fun (a, xs) -> P.Head(a, (xs: string[])) in sprintf "%d %d %s" (f [| 1; 2 |]) ([ [| 3 |]; [| 4; 5 |] ] |> List.sumBy f) (g ("x", [| "y" |])))
        C "paramarray.delegate" (fun () -> let d = SumOf(fun xs -> Array.sum xs) in let e = SumOf(fun xs -> P.Sum xs) in let f = Func<int[], int>(fun xs -> P.Sum xs) in sprintf "%d %d %d %d" (d.Invoke(1, 2)) (d.Invoke()) (e.Invoke(3, 4)) (f.Invoke [| 5; 6 |]))
        C "paramarray.object.expression" (fun () -> let o = { new ILog with member _.Log(a, xs) = a + string xs.Length } in o.Log("o", 1, 2) + o.Log("p"))
        C "paramarray.collected" (fun () -> let l = ResizeArray<int[]>() in P.Collect(l, 1); let a = [| 2; 3 |] in P.Collect(l, a); a.[0] <- 4; l |> Seq.map Ji |> String.concat "")
        C "paramarray.lists" (fun () -> P.Count([ 1; 2 ], "x") |> string)
    ]
