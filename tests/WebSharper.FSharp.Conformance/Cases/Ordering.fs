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

open System
open System.Collections.Generic
open System.Text
open WebSharper
open Conformance.H

// Evaluation order: a value read from mutable state is the value at the time of the read, whatever is assigned later,
// and a value bound outside a loop is computed once. (An optimizer that moves a read, or a call that only reads, to
// where its result is used changes the results.)

[<JavaScript>]
type Cell(start: int) =
    let mutable n = start
    static let mutable made = 0
    static member Made = made
    static member Make() = made <- made + 1; made
    member _.Value = n
    member _.Peek() = n
    member _.PeekPlus(k: int) = n + k
    member _.Next() = n <- n + 1; n
    member _.NextWithTen() = let next = (n <- n + 1; n * 10) in (n, next)
    member val Auto = 0 with get, set

[<JavaScript>]
type DerivedCell() =
    inherit Cell(5)
    member this.Twice = this.Value * 2

[<JavaScript>]
type Tally = { mutable N: int; Tag: string }

[<JavaScript>]
type OptionalTally = { [<OptionalField>] mutable Opt: int option }

[<JavaScript>]
type Named(name: string) =
    let mutable name = name
    member _.Rename n = name <- n
    override _.ToString() = name

[<JavaScript>]
type ISource =
    abstract Current: int

[<JavaScript>]
module OrderingState =
    let mutable total = 0
    let shared = ref 0
    let getTotal () = total
    let nextTotal () = total <- total + 1; total
    let read (t: Tally) = t.N
    let readMore (t: Tally) = read t + 1
    let bump (t: Tally) = t.N <- t.N + 1; t.N
    let first (xs: int[]) = xs.[0]
    let bumpFirst (xs: int[]) = xs.[0] <- xs.[0] + 1; xs.[0]
    let count (q: Queue<int>) = q.Count
    let newTally () = { N = 0; Tag = "" }
    let newArray () = [| 0 |]
    let pair (a: int) (b: int) = string a + "," + string b
    [<Inline>]
    let readThen (t: Tally) (a: int) = string t.N + "," + string a
    [<Inline "$t.N + ',' + $a">]
    let readThenJs (t: Tally) (a: int) = string t.N + "," + string a

open OrderingState

[<JavaScript>]
module Ordering =
    let Cases () =
        [
        C "order.ref" (fun () -> let c = ref 0 in let a = c.Value in c.Value <- 1; let b = c.Value in c.Value <- 2; Ji [ a; b; c.Value ])
        C "order.ref.module.value" (fun () -> let a = shared.Value in shared.Value <- a + 1; let b = shared.Value in shared.Value <- b + 1; Ji [ b - a; shared.Value - a ])
        C "order.ref.tuple" (fun () -> let c = ref 1 in let x, y = c.Value, c.Value + 1 in c.Value <- 50; Ji [ x; y ])
        C "order.ref.before.call" (fun () -> let c = ref 0 in let next () = (c.Value <- c.Value + 1; c.Value) in let a = c.Value in pair (next ()) a)
        C "order.ref.in.condition" (fun () -> let c = ref 1 in let a = c.Value in if (c.Value <- 2; true) then string a else "")
        C "order.ref.captured" (fun () -> let c = ref 1 in let a = c.Value in let f = (fun () -> a) in c.Value <- 2; string (f ()))
        C "order.ref.closure.reads.now" (fun () -> let c = ref 1 in let f = (fun () -> c.Value) in c.Value <- 2; string (f ()))
        C "order.ref.match" (fun () -> let c = ref 1 in match c.Value, (c.Value <- 5; c.Value) with a, b -> Ji [ a; b; c.Value ])
        C "order.ref.lazy" (fun () -> let c = ref 1 in let l = lazy c.Value in c.Value <- 2; let a = l.Value in c.Value <- 3; Ji [ a; l.Value ])
        C "order.mutable.local" (fun () -> let mutable m = 0 in let a = m in m <- 1; let b = m in m <- 2; Ji [ a; b; m ])
        C "order.module.mutable" (fun () -> total <- 1; let a = getTotal () in let b = nextTotal () in let c = getTotal () in let d = total in nextTotal () |> ignore; Ji [ a; b; c; d; total ])
        C "order.module.mutable.read" (fun () -> total <- 1; let a = total in total <- 2; Ji [ a; total ])
        C "order.module.function.read" (fun () -> total <- 1; let a = getTotal () in total <- 2; Ji [ a; total ])
        C "order.call.before.module.read" (fun () -> total <- 0; let a = nextTotal () in pair total a)
        C "order.call.before.function.read" (fun () -> total <- 0; let a = nextTotal () in pair (getTotal ()) a)
        C "order.record.field" (fun () -> let r = { N = 1; Tag = "" } in let a = r.N in let b = read r in let c = readMore r in r.N <- 70; Ji [ a; b; c; read r ])
        C "order.record.field.parameter" (fun () -> let f (r: Tally) = (let a = read r in r.N <- 70; a) in string (f { N = 1; Tag = "" }))
        C "order.call.before.record.read" (fun () -> let r = newTally () in let a = bump r in pair r.N a)
        C "order.call.before.record.read.tuple" (fun () -> let r = newTally () in let a = bump r in let t = (r.N, a) in string (fst t) + "," + string (snd t))
        C "order.call.before.record.read.operator" (fun () -> let r = newTally () in let a = bump r * 10 in string (r.N + a))
        C "order.two.calls.around.read" (fun () -> let r = newTally () in let a = bump r in let b = bump r in Ji [ a; r.N; b ])
        C "order.inline.argument" (fun () -> let r = newTally () in readThen r (bump r))
        C "order.inline.js.argument" (fun () -> let r = newTally () in readThenJs r (bump r))
        C "order.array.item" (fun () -> let xs = [| 5 |] in let a = xs.[0] in let b = first xs in xs.[0] <- 6; Ji [ a; b; first xs ])
        C "order.array.swap" (fun () -> let xs = [| 1; 2 |] in let t = xs.[0] in xs.[0] <- xs.[1]; xs.[1] <- t; Ji xs)
        C "order.array.item.before.call" (fun () -> let xs = [| 5 |] in let a = xs.[0] in pair (bumpFirst xs) a)
        C "order.call.before.array.item" (fun () -> let xs = [| 5 |] in let a = bumpFirst xs in pair xs.[0] a)
        C "order.array.sub" (fun () -> let xs = [| 1; 2; 3 |] in let s = xs.[1..] in xs.[1] <- 9; Ji s)
        C "order.array2d" (fun () -> let m = Array2D.create 2 2 0 in let a = m.[0, 0] in m.[0, 0] <- 4; Ji [ a; m.[0, 0] ])
        C "order.array.copy" (fun () -> let xs = [| 3; 1 |] in let d = Array.copy xs in xs.[0] <- 10; Ji d)
        C "order.array.append" (fun () -> let xs = [| 3; 1 |] in let d = Array.append xs [| 7 |] in xs.[0] <- 10; Ji d)
        C "order.array.concat" (fun () -> let xs = [| 3; 1 |] in let d = Array.concat [ xs; xs ] in xs.[0] <- 10; Ji d)
        C "order.array.rev" (fun () -> let xs = [| 3; 1 |] in let d = Array.rev xs in xs.[0] <- 10; Ji d)
        C "order.array.module.sub" (fun () -> let xs = [| 3; 1; 2 |] in let d = Array.sub xs 0 2 in xs.[0] <- 10; Ji d)
        C "order.array.sum.head" (fun () -> let xs = [| 3; 1 |] in let a = Array.sum xs in let b = Array.head xs in let c = Array.last xs in let d = Array.item 1 xs in xs.[0] <- 10; xs.[1] <- 20; Ji [ a; b; c; d ])
        C "order.list.of.array" (fun () -> let xs = [| 3; 1 |] in let l = List.ofArray xs in xs.[0] <- 10; Ji l)
        C "order.class.members" (fun () -> let c = Cell 1 in let a = c.Value in let b = c.Next() in let d = c.Peek() in c.Next() |> ignore; Ji [ a; b; d; c.Value ])
        C "order.class.property" (fun () -> let c = Cell 1 in let a = c.Value in c.Next() |> ignore; string a)
        C "order.class.method.argument" (fun () -> let c = Cell 1 in let a = c.PeekPlus 5 in c.Next() |> ignore; string a)
        C "order.call.before.member" (fun () -> let c = Cell 0 in let a = c.Next() in pair c.Value a)
        C "order.class.field.after.set" (fun () -> let a, b = (Cell 0).NextWithTen() in pair a b)
        C "order.auto.property" (fun () -> let c = Cell 0 in let a = c.Auto in c.Auto <- 2; let b = c.Auto in c.Auto <- 3; Ji [ a; b; c.Auto ])
        C "order.derived.member" (fun () -> let d = DerivedCell() in let a = d.Twice in d.Next() |> ignore; Ji [ a; d.Twice ])
        C "order.static.member" (fun () -> let a = Cell.Made in let b = Cell.Make() in let c = Cell.Made in Cell.Make() |> ignore; Ji [ b - a; c - a; Cell.Made - a ])
        C "order.interface.member" (fun () -> let r = ref 1 in let o = { new ISource with member _.Current = r.Value } in let a = o.Current in r.Value <- 2; Ji [ a; o.Current ])
        C "order.resizearray.count" (fun () -> let xs = ResizeArray<int>() in let a = xs.Count in xs.Add 1; pair a xs.Count)
        C "order.resizearray" (fun () -> let xs = ResizeArray<int>() in let a = xs.Count in xs.Add 1; let b = xs.Count in let c = xs.[0] in xs.Add 2; xs.[0] <- 9; Ji [ a; b; c; xs.Count; xs.[0] ])
        C "order.resizearray.add.before.count" (fun () -> let xs = ResizeArray<int>() in let a = (xs.Add 1; xs.Add 2; 7) in pair xs.Count a)
        C "order.resizearray.contains" (fun () -> let xs = ResizeArray<int>() in let a = xs.Contains 1 in let i = xs.IndexOf 1 in xs.Add 1; B a + "," + string i)
        C "order.resizearray.toarray" (fun () -> let xs = ResizeArray [ 1 ] in let a = xs.ToArray() in xs.[0] <- 2; Ji a)
        C "order.dictionary" (fun () -> let d = Dictionary<int, int>() in let a = d.Count in let k = d.ContainsKey 1 in d.[1] <- 1; let b = d.[1] in d.[1] <- 2; B k + Ji [ a; b; d.Count; d.[1] ])
        C "order.queue" (fun () -> let q = Queue<int>() in let a = count q in let b = q.Count in q.Enqueue 1; Ji [ a; b; count q ])
        C "order.queue.peek" (fun () -> let q = Queue<int>([ 4; 5 ]) in let p = q.Peek() in q.Dequeue() |> ignore; Ji [ p; q.Peek() ])
        C "order.hashset" (fun () -> let h = HashSet<int>() in let a = h.Count in let b = h.Contains 1 in h.Add 1 |> ignore; string a + B b + string h.Count)
        C "order.stack" (fun () -> let s = Stack<int>() in s.Push 4; let a = s.Count in let p = s.Peek() in s.Push 5; Ji [ a; p; s.Count; s.Peek() ])
        C "order.linkedlist" (fun () -> let l = LinkedList<int>() in let a = l.Count in l.AddLast 1 |> ignore; Ji [ a; l.Count ])
        C "order.stringbuilder" (fun () -> let sb = StringBuilder() in let a = sb.Length in let t = sb.ToString() in sb.Append "abc" |> ignore; string a + "," + t + "," + string sb.Length)
        C "order.loop.reads.once" (fun () -> let c = ref 1 in let a = c.Value in let mutable s = 0 in (for _ in 1 .. 3 do s <- s * 10 + a; c.Value <- 5); string s)
        C "order.loop.array" (fun () -> let xs = [| 0 |] in let mutable s = 0 in (for _ in 1 .. 3 do s <- s * 10 + bumpFirst xs); string s)
        C "order.loop.array.inline" (fun () -> let xs = [| 0 |] in let log = ResizeArray() in (for i in 1 .. 3 do log.Add(Array.append (bumpFirst xs |> Array.singleton) [| i |])); J (log |> Seq.map Ji))
        C "order.loop.array.function" (fun () -> let xs = newArray () in let mutable s = 0 in (for _ in 1 .. 3 do s <- s * 10 + bumpFirst xs); string s)
        C "order.loop.array.foreach" (fun () -> let xs = [| 0 |] in let mutable s = 0 in (for _ in [ 1; 2; 3 ] do s <- s * 10 + bumpFirst xs); string s)
        C "order.loop.array.while" (fun () -> let xs = [| 0 |] in let mutable s = 0 in let mutable i = 0 in (while s < 3 && i < 9 do s <- bumpFirst xs; i <- i + 1); Ji [ s; i ])
        C "order.loop.array.condition" (fun () -> let xs = [| 0 |] in let mutable s = 0 in (while bumpFirst xs < 4 && s < 9 do s <- s + 1); string s)
        C "order.loop.record" (fun () -> let r = { N = 0; Tag = "" } in let mutable s = 0 in (for _ in [ 1; 2; 3 ] do s <- s * 10 + bump r); string s)
        C "order.loop.record.function" (fun () -> let r = newTally () in let mutable s = 0 in (for _ in 1 .. 3 do s <- s * 10 + bump r); string s)
        C "order.loop.ref" (fun () -> let r = ref 0 in let inc (c: int ref) = (c.Value <- c.Value + 1; c.Value) in let mutable s = 0 in (for _ in 1 .. 3 do s <- s * 10 + inc r); string s)
        C "order.loop.iterated.array" (fun () -> let xs = [| 1; 2 |] in let mutable s = 0 in (for x in xs do s <- s * 10 + x); string s)
        C "order.list.expression" (fun () -> Ji [ let xs = [| 0 |] in for _ in 1 .. 3 do yield bumpFirst xs ])
        C "order.array.expression" (fun () -> Ji [| let xs = [| 0 |] in for _ in 1 .. 3 do yield bumpFirst xs |])
        C "order.seq.expression" (fun () -> Ji (seq { let xs = [| 0 |] in for _ in 1 .. 3 do yield bumpFirst xs }))
        C "order.record.optional.field" (fun () -> let r = { Opt = Some 1 } in let a = r.Opt in r.Opt <- None; B a.IsSome + B r.Opt.IsSome)
        C "order.tostring" (fun () -> let n = Named "a" in let s = n.ToString() in let t = string n in n.Rename "b"; s + t + string n)
        C "order.sprintf" (fun () -> let r = { N = 1; Tag = "x" } in let s = sprintf "%d%s" r.N r.Tag in let t = $"{r.N}" in r.N <- 2; s + t)
        C "order.equality" (fun () -> let r = { N = 1; Tag = "" } in let e = (r = newTally ()) in let g = compare r (newTally ()) in r.N <- 0; B e + string g)
        C "order.array.equality" (fun () -> let xs = [| 1 |] in let e = (xs = [| 1 |]) in xs.[0] <- 2; B e + B (xs = [| 1 |]))
        C "order.array.isempty" (fun () -> let xs = ResizeArray<int>() in let e = Seq.isEmpty xs in let l = Seq.length xs in xs.Add 1; B e + string l)
        C "order.array.map" (fun () -> let xs = [| 3; 1 |] in let m = Array.map ((+) 1) xs in let t = Array.tryHead xs in let x = Array.max xs in let c = Array.contains 3 xs in xs.[0] <- 10; Ji m + string t.Value + string x + B c)
        C "order.array.clone" (fun () -> let xs = [| 3; 1 |] in let d = xs.Clone() :?> int[] in xs.[0] <- 10; Ji d)
        C "order.array.collect" (fun () -> let xs = [| 3; 1 |] in let d = Array.collect (fun x -> [| x; x |]) xs in xs.[0] <- 10; Ji d)
        C "order.string.concat" (fun () -> let xs = [| "a"; "b" |] in let s = String.concat "," xs in let t = String.Join("-", xs) in let u = String.Concat xs in xs.[0] <- "c"; s + t + u)
        C "order.string.of.chars" (fun () -> let cs = [| 'a'; 'b' |] in let s = String cs in cs.[0] <- 'c'; s)
        C "order.enumerator" (fun () -> let e = (ResizeArray [ 1; 2 ]).GetEnumerator() :> IEnumerator<int> in e.MoveNext() |> ignore; let a = e.Current in e.MoveNext() |> ignore; Ji [ a; e.Current ])
        C "order.lazy.created" (fun () -> let l = lazy 1 in let a = l.IsValueCreated in l.Force() |> ignore; B a + B l.IsValueCreated)
        C "order.dictionary.keys" (fun () -> let d = Dictionary<int, int>() in d.[1] <- 1; let k = Seq.length d.Keys in let ok, v = d.TryGetValue 1 in d.[1] <- 5; d.[2] <- 2; string k + B ok + string v)
        C "order.local.function" (fun () -> let r = newTally () in let get () = r.N in let a = get () in r.N <- 3; Ji [ a; get () ])
        C "order.higher.order" (fun () -> let r = newTally () in let a = Some r |> Option.map (fun t -> t.N) in r.N <- 3; string a.Value)
        C "order.pipe" (fun () -> let r = newTally () in let a = r |> read in r.N <- 3; string a)
        C "order.nested.lets" (fun () -> let r = newTally () in let a = bump r in let b = r.N * 10 in let c = bump r in string (c + b + a))
        C "order.loop.computed.once" (fun () -> let r = newTally () in let k = bump r in let mutable s = 0 in (for i in 1 .. 3 do s <- s + k * i + r.N); pair s r.N)
        C "order.loop.nested" (fun () -> let mutable s = "" in (for i in 1 .. 2 do let xs = [| 0 |] in for _ in 1 .. 2 do s <- s + string (bumpFirst xs)); s)
        C "order.rec.loop" (fun () -> let xs = [| 0 |] in let rec go n acc = (if n = 0 then acc else go (n - 1) (acc * 10 + bumpFirst xs)) in string (go 3 0))
        C "order.sortedset" (fun () -> let h = SortedSet<int>() in let a = h.Count in let m = (h.Add 3 |> ignore; h.Min) in h.Add 1 |> ignore; Ji [ a; m; h.Count; h.Min ])
        C "order.sorteddictionary" (fun () -> let d = SortedDictionary<int, int>() in let a = d.Count in d.[1] <- 1; let b = d.[1] in d.[1] <- 2; Ji [ a; b; d.Count; d.[1] ])
        ]
