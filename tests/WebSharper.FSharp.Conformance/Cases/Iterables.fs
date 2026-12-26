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
/// Iterating .NET collections with the JavaScript iteration protocol, and changing collections while enumerating them
module Conformance.Iterables

open System
open System.Collections
open System.Collections.Generic
open System.Linq
open WebSharper
open Conformance.H

/// The items as JavaScript sees them
[<JavaScript; Inline "Array.from($s)">]
let Items (s: seq<'T>) : 'T[] = Seq.toArray s

[<JavaScript; Inline "[...$s]">]
let Spread (s: seq<'T>) : 'T[] = Seq.toArray s

/// Takes only the first item, the enumerator is disposed
[<JavaScript; Inline "(function(s) { for (const x of s) return x; })($s)">]
let First (s: seq<'T>) : 'T = Seq.head s

[<JavaScript>]
type Countdown(n: int) =
    member this.N = n
    interface IEnumerable<int> with
        member this.GetEnumerator() = (seq { for i in n .. -1 .. 1 -> i }).GetEnumerator()
    interface IEnumerable with
        member this.GetEnumerator() = (this :> seq<int>).GetEnumerator() :> IEnumerator

[<JavaScript>]
type CountdownDer() =
    inherit Countdown(2)

[<JavaScript>]
type Words(words: string list) =
    interface IReadOnlyCollection<string> with
        member this.Count = words.Length
        member this.GetEnumerator() = (words :> seq<string>).GetEnumerator()
        member this.GetEnumerator() = (words :> seq<string>).GetEnumerator() :> IEnumerator

/// Equal hash codes, so all keys are in the same bucket
[<JavaScript; CustomEquality; NoComparison>]
type SameHash =
    { Key: int }
    override this.GetHashCode() = 1
    override this.Equals(o) = match o with :? SameHash as o -> o.Key = this.Key | _ -> false
    override this.ToString() = "k" + string this.Key

[<JavaScript>]
let Attempt f = try f () with :? InvalidOperationException as e -> "InvalidOperation:" + e.Message | e -> e.Message

[<JavaScript>]
let Cases () =
    let kv (p: KeyValuePair<'K, 'V>) = string p.Key + "=" + string p.Value
    let dictOf (xs: list<int * string>) = let d = Dictionary<int, string>() in (for k, v in xs do d.Add(k, v)); d
    let same (xs: list<int>) = let d = Dictionary<SameHash, int>() in (for x in xs do d.Add({ Key = x }, x * 10)); d
    [
        C "iterable.array" (fun () -> Ji (Items [| 1; 2 |]) + Ji (Spread [||]))
        C "iterable.list" (fun () -> Ji (Items [ 1; 2; 3 ]) + Ji (Spread []) + Ji (Spread (List.map ((+) 1) [ 1; 2 ])))
        C "iterable.seq" (fun () -> Ji (Items (seq { yield 1; yield! [ 2; 3 ] })) + Ji (Spread (Seq.init 3 id)) + Ji (Items (seq { 1 .. 3 })))
        C "iterable.seq.functions" (fun () -> [ 1; 2; 3 ] |> Seq.map ((*) 2) |> Seq.filter ((<) 2) |> Seq.append [ 0 ] |> Spread |> Ji)
        C "iterable.seq.empty" (fun () -> Ji (Items Seq.empty) + Ji (Items (Seq.cache [ 4 ])) + Ji (Spread (Seq.readonly [| 5 |])) + Ji (Items (Seq.delay (fun () -> [ 6 ]))))
        C "iterable.set" (fun () -> Ji (Spread (Set.ofList [ 3; 1; 2 ])))
        C "iterable.map" (fun () -> J (Items (Map.ofList [ 2, "b"; 1, "a" ]) |> Seq.map kv))
        C "iterable.resizearray" (fun () -> Ji (Items (ResizeArray [ 1; 2 ])))
        C "iterable.dictionary" (fun () -> let d = dictOf [ 2, "b"; 1, "a" ] in J (Items d |> Seq.map kv) + Ji (Items d.Keys) + J (Spread d.Values))
        C "iterable.dict" (fun () -> J (Items (dict [ 2, "b"; 1, "a" ]) |> Seq.map kv) + J (Items (readOnlyDict [ 3, "c" ]) |> Seq.map kv))
        C "iterable.hashset" (fun () -> Ji (Spread (HashSet [ 3; 1; 3; 2 ])))
        C "iterable.sorteddictionary" (fun () -> let d = SortedDictionary<int, string>() in d.Add(2, "b"); d.Add(1, "a"); J (Items d |> Seq.map kv) + Ji (Items d.Keys) + J (Items d.Values))
        C "iterable.sortedset" (fun () -> Ji (Items (SortedSet [ 3; 1; 2 ])))
        C "iterable.linkedlist" (fun () -> Ji (Items (LinkedList [ 1; 2; 3 ])))
        C "iterable.queue.stack" (fun () -> Ji (Items (Queue<int>([ 1; 2 ]))) + Ji (Items (Stack<int>([ 1; 2 ]))))
        C "iterable.linq" (fun () -> let q = [ 1; 2; 3; 4 ].Where(fun x -> x > 1).Select(fun x -> x * 2) in Ji (Items q) + Ji (Items (q.OrderByDescending(fun x -> x))))
        C "iterable.linq.groupby" (fun () -> let g = [| 1; 2; 3 |].GroupBy(fun x -> x % 2) in J (Items g |> Seq.map (fun g -> string g.Key + Ji (Items g))))
        C "iterable.linq.lookup" (fun () -> let l = [| 1; 2; 3 |].ToLookup(fun x -> x % 2) in J (Items l |> Seq.map (fun g -> string g.Key + Ji (Spread g))) + Ji (Items l.[1]))
        C "iterable.class" (fun () -> let c = Countdown 3 in Ji (Items c) + Ji (Spread c) + Ji (Items (CountdownDer())))
        C "iterable.class.collection" (fun () -> J (Items (Words [ "a"; "b" ])))
        C "iterable.object.expression" (fun () ->
            let s = { new seq<int> with
                        member this.GetEnumerator() = (Seq.ofList [ 1; 2 ]).GetEnumerator()
                      interface IEnumerable with
                        member this.GetEnumerator() = (Seq.ofList [ 1; 2 ]).GetEnumerator() :> IEnumerator }
            Ji (Items s) + Ji (Spread s))
        C "iterable.object.expression.class" (fun () ->
            let s = { new Countdown(1) with
                        member this.ToString() = "x"
                      interface IEnumerable<int> with
                        member this.GetEnumerator() = (Seq.ofList [ 7; 8 ]).GetEnumerator() }
            Ji (Items s) + string s.N)
        C "iterable.first.disposes" (fun () ->
            let log = ResizeArray<string>()
            let s = seq { try yield 1; log.Add "no" finally log.Add "disposed" }
            let l = Loops.Logged(log, 2, 0)
            sprintf "%d %d %s" (First s) (First l) (String.concat " " log))
        C "iterable.calls" (fun () -> let log = ResizeArray<string>() in let l = Ji (Items (Loops.Logged(log, 2, 0))) in l + String.concat " " log)
        C "iterable.throws" (fun () -> let log = ResizeArray<string>() in Attempt (fun () -> Ji (Items (Loops.Logged(log, 3, 2)))) + String.concat " " log)
    ]
