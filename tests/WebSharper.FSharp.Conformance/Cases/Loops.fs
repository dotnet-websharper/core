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
/// `for x in xs do` over every kind of collection
module Conformance.Loops

open System
open System.Collections
open System.Collections.Generic
open WebSharper
open Conformance.H

/// Logs what is called on it, `failAt` is the item where moving there throws
[<JavaScript>]
type LogEnumerator(log: ResizeArray<string>, count: int, failAt: int) =
    let mutable i = 0
    interface IEnumerator<int> with
        member this.Current = log.Add("c" + string i); i
    interface IEnumerator with
        member this.Current = box i
        member this.MoveNext() =
            i <- i + 1
            log.Add("m" + string i)
            if i = failAt then invalidOp "fail"
            i <= count
        member this.Reset() = ()
    interface IDisposable with
        member this.Dispose() = log.Add "d"

[<JavaScript>]
type Logged(log: ResizeArray<string>, count: int, failAt: int) =
    interface IEnumerable<int> with
        member this.GetEnumerator() = log.Add "g"; new LogEnumerator(log, count, failAt) :> IEnumerator<int>
    interface IEnumerable with
        member this.GetEnumerator() = new LogEnumerator(log, count, failAt) :> IEnumerator

/// Has the members a loop needs without implementing an interface
[<JavaScript>]
type CountDown(n: int) =
    let mutable i = n + 1
    member this.GetEnumerator() = CountDown n
    member this.MoveNext() = i <- i - 1; i > 0
    member this.Current = "n" + string i

[<JavaScript; Struct>]
type Point = { X: int; Y: int }

[<JavaScript; Struct>]
type Counter = { mutable N: int }

[<JavaScript>]
type Shape = Dot | Line of int | Box of int * int

[<JavaScript>]
let private join (xs: seq<'T>) =
    let mutable s = ""
    for x in xs do s <- s + show x + ";"
    s

[<JavaScript>]
let private logged count failAt body =
    let log = ResizeArray<string>()
    try
        for x in Logged(log, count, failAt) do body log x
    with e -> log.Add("e:" + e.Message)
    String.concat " " log

[<JavaScript>]
let private firstOver limit (xs: int list) =
    let mutable res = None
    for x in xs do
        if res.IsNone && x > limit then res <- Some x
    res

[<JavaScript>]
let inline private sumInline (xs: ^C) : int =
    let mutable s = 0
    for x in (xs :> seq<int>) do s <- s + x
    s

[<JavaScript>]
let Cases () =
    [
        C "loop.array" (fun () -> let mutable s = "" in (for x in [| 1; 2; 3 |] do s <- s + string x); s)
        C "loop.array.empty" (fun () -> let mutable s = "none" in (for x in ([||]: int[]) do s <- s + string x); s)
        C "loop.array.as.seq" (fun () -> join [| 1; 2 |])
        C "loop.array.2d" (fun () -> let mutable s = "" in (for x in array2D [ [ 1; 2 ]; [ 3; 4 ] ] do s <- s + string x); s)
        C "loop.array.2d.cast" (fun () -> let xs = array2D [ [ [| 1 |]; [| 2; 3 |] ] ] in string (xs |> Seq.cast<int[]> |> Seq.sumBy Array.sum) + string (Seq.length (Seq.cast<int[]> xs)))
        C "loop.array.set" (fun () -> let xs = [| 1; 2; 3 |] in let mutable s = "" in (for x in xs do (if x = 1 then xs.[2] <- 9); s <- s + string x); s)
        C "loop.array.reassigned" (fun () -> let mutable xs = [| 1; 2; 3 |] in let mutable s = "" in (for x in xs do xs <- [| 7 |]; s <- s + string x); s + string xs.Length)
        C "loop.list" (fun () -> let mutable s = "" in (for x in [ 1; 2; 3 ] do s <- s + string x); s)
        C "loop.list.empty" (fun () -> join ([]: int list))
        C "loop.list.function" (fun () -> string (firstOver 2 [ 1; 2; 3; 4 ]).Value)
        C "loop.string" (fun () -> let mutable s = "" in (for c in "a😀b" do s <- s + string (int c) + ","); s)
        C "loop.string.as.seq" (fun () -> let mutable n = 0 in (for c in ("a😀b" :> seq<char>) do n <- n + 1); string n)
        C "loop.seq" (fun () -> join (seq { yield 1; yield! [ 2; 3 ] }))
        C "loop.seq.function" (fun () -> join (Seq.map (fun x -> x * 2) [ 1; 2 ]))
        C "loop.seq.twice" (fun () -> let xs = Seq.init 3 id in join xs + join xs)
        C "loop.seq.infinite.take" (fun () -> join (Seq.initInfinite id |> Seq.take 3))
        C "loop.resizearray" (fun () -> join (ResizeArray [ 1; 2 ]) + (let mutable s = "" in (for x in ResizeArray [ 3; 4 ] do s <- s + string x); s))
        C "loop.resizearray.modified" (fun () -> let r = ResizeArray [ 1; 2; 3 ] in let mutable s = "" in (try (for x in r do s <- s + string x; r.Add x) with :? InvalidOperationException -> s <- s + "!"); s)
        C "loop.dictionary" (fun () -> let d = Dictionary<int, string>() in d.Add(2, "b"); d.Add(1, "a"); let mutable s = "" in (for KeyValue (k, v) in d do s <- s + string k + v); (for k in d.Keys do s <- s + string k); (for v in d.Values do s <- s + v); s)
        C "loop.hashset" (fun () -> let mutable s = "" in (for x in HashSet [ 3; 1; 3 ] do s <- s + string x); s)
        C "loop.set.map" (fun () -> let mutable s = "" in (for x in set [ 3; 1; 3 ] do s <- s + string x); (for KeyValue (k, v) in Map [ 2, "b"; 1, "a" ] do s <- s + string k + v); s)
        C "loop.queue.stack" (fun () -> let mutable s = "" in (for x in Queue<int> [ 1; 2 ] do s <- s + string x); (for x in Stack<int> [ 1; 2 ] do s <- s + string x); s)
        C "loop.linkedlist" (fun () -> let l = LinkedList<int>() in l.AddLast 1 |> ignore; l.AddFirst 0 |> ignore; let mutable s = "" in (for x in l do s <- s + string x); s)
        C "loop.sorted" (fun () -> let d = SortedDictionary<int, string>() in d.Add(2, "b"); d.Add(1, "a"); let mutable s = "" in (for KeyValue (k, v) in d do s <- s + string k + v); (for x in SortedSet [ 3; 1 ] do s <- s + string x); s)
        C "loop.tuple.pattern" (fun () -> let mutable s = "" in (for a, (b, _) in [ 1, (2, 3); 4, (5, 6) ] do s <- s + string (a + b) + ";"); s)
        C "loop.record.pattern" (fun () -> let mutable s = 0 in (for { X = x; Y = y } in [| { X = 1; Y = 2 }; { X = 3; Y = 4 } |] do s <- s + x * y); string s)
        C "loop.union.pattern" (fun () -> let mutable s = 0 in (for x in [ Dot; Line 2; Box (3, 4) ] do match x with Dot -> s <- s + 1 | Line a -> s <- s + a | Box (a, b) -> s <- s + a * b); string s)
        C "loop.incomplete.pattern" (fun () ->
            let mutable s = 0
#nowarn "25"
            for (Line a) in [ Dot; Line 2; Line 3 ] do s <- s + a
            string s)
        C "loop.wildcard" (fun () -> let mutable n = 0 in (for _ in [ 1; 2; 3 ] do n <- n + 1); (for _ in "ab" do n <- n + 1); string n)
        C "loop.mutable.struct" (fun () -> let xs = [ { N = 1 }; { N = 2 } ] in let mutable s = 0 in (for x in xs do let mutable c = x in c.N <- c.N * 10; s <- s + c.N); string s + string xs.Head.N)
        C "loop.closure" (fun () -> let fs = ResizeArray() in (for x in [ 1; 2; 3 ] do fs.Add(fun () -> x)); (for x in [| 4; 5 |] do fs.Add(fun () -> x)); Ji (fs |> Seq.map (fun f -> f ())))
        C "loop.closure.mutable" (fun () -> let fs = ResizeArray() in (for x in [ 1; 2 ] do let r = ref x in fs.Add(fun () -> r.Value <- r.Value + 1; r.Value)); Ji [ fs.[0] (); fs.[0] (); fs.[1] () ])
        C "loop.nested" (fun () -> let mutable s = "" in (for x in [ [ 1; 2 ]; [ 3 ] ] do (for y in x do s <- s + string y); s <- s + "|"); s)
        C "loop.nested.same.name" (fun () -> let mutable s = "" in (for x in [ 1; 2 ] do (for x in [| x; x * 10 |] do s <- s + string x + ","); s <- s + string x + "|"); s)
        C "loop.shadowed.source" (fun () -> let x = [ 1; 2 ] in let mutable s = "" in (for x in x do s <- s + string x); s + string x.Length)
        C "loop.source.once" (fun () -> let mutable n = 0 in let get () = (n <- n + 1; [ 1; 2; 3 ]) in (for x in get () do n <- n + x); string n)
        C "loop.conditional.source" (fun () -> let mutable s = 0 in (for x in (if s = 0 then [ 1; 2 ] else [ 5 ]) do s <- s + x); string s)
        C "loop.let.source" (fun () -> let mutable s = 0 in (for x in (let y = 3 in [| y; y + 1 |]) do s <- s + x); string s)
        C "loop.inline" (fun () -> string (sumInline [ 1; 2 ]) + string (sumInline [| 3; 4 |]) + string (sumInline (set [ 5 ])))
        C "loop.in.expression" (fun () -> let mutable s = 0 in let r = (for x in [ 1; 2 ] do s <- s + x), s in string (snd r))
        C "loop.members.only" (fun () -> let mutable s = "" in (for x in CountDown 3 do s <- s + x); s)
        C "loop.nongeneric" (fun () -> let mutable s = "" in (for x in ([ 1; 2 ] :> IEnumerable) do s <- s + show x); s)
        C "loop.enumerator.calls" (fun () -> logged 2 0 (fun log x -> log.Add("x" + string x)))
        C "loop.enumerator.empty" (fun () -> logged 0 0 (fun log x -> log.Add("x" + string x)))
        C "loop.enumerator.body.throws" (fun () -> logged 3 0 (fun log x -> if x = 2 then failwith "body"))
        C "loop.enumerator.move.throws" (fun () -> logged 3 2 (fun log x -> log.Add("x" + string x)))
        C "loop.seq.finally" (fun () ->
            let log = ResizeArray()
            let xs = seq { try yield 1; yield 2 finally log.Add "f" }
            try (for x in xs do log.Add(string x); if x = 1 then failwith "stop") with _ -> log.Add "e"
            for x in xs do log.Add(string x)
            String.concat " " log)
        C "loop.comprehension" (fun () -> let l = [ for x in [ 1; 2 ] do for y in "ab" do yield string x + string y ] in String.concat "," l)
        C "loop.comprehension.enumerator" (fun () -> let log = ResizeArray<string>() in let l = [ for x in Logged(log, 2, 0) -> x * 2 ] in Ji l + String.concat " " log)
    ]
