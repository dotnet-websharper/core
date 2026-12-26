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

        // enumerating without copying first
        C "enumerate.dictionary.add" (fun () -> let d = dictOf [ 1, "a"; 2, "b" ] in let mutable n = 0 in Attempt (fun () -> (for p in d do n <- n + 1; d.Add(p.Key + 10, "x")); "added") + string n)
        C "enumerate.dictionary.set.new" (fun () -> let d = dictOf [ 1, "a" ] in Attempt (fun () -> (for p in d do d.[p.Key + 10] <- "x"); "added"))
        C "enumerate.dictionary.set" (fun () -> let d = dictOf [ 1, "a"; 2, "b" ] in Attempt (fun () -> let mutable s = "" in (for p in d do s <- s + kv p; d.[p.Key] <- p.Value + "!"; d.[2] <- "c"); s + J (Seq.map kv d)))
        C "enumerate.dictionary.remove" (fun () -> let d = dictOf [ 1, "a"; 2, "b"; 3, "c" ] in Attempt (fun () -> let mutable s = "" in (for p in d do s <- s + kv p; d.Remove(p.Key + 1) |> ignore); s + J (Seq.map kv d)))
        C "enumerate.dictionary.remove.all" (fun () -> let d = dictOf [ 1, "a"; 2, "b" ] in Attempt (fun () -> (for k in d.Keys do d.Remove k |> ignore); string d.Count))
        C "enumerate.dictionary.clear" (fun () -> let d = dictOf [ 1, "a"; 2, "b" ] in Attempt (fun () -> let mutable n = 0 in (for p in d do n <- n + 1; d.Clear()); string n + string d.Count))
        C "enumerate.dictionary.keys.add" (fun () -> let d = dictOf [ 1, "a"; 2, "b" ] in Attempt (fun () -> (for k in d.Keys do d.Add(k + 5, "")); "added"))
        C "enumerate.dictionary.add.after" (fun () -> let d = dictOf [ 1, "a" ] in Attempt (fun () -> let e = (d :> seq<_>).GetEnumerator() in e.MoveNext() |> ignore; let b = e.MoveNext() in d.Add(3, "c"); B b + B (e.MoveNext())))
        C "enumerate.dictionary.break" (fun () -> let d = dictOf [ 1, "a"; 2, "b"; 3, "c" ] in kv (Seq.head d) + kv (d |> Seq.find (fun p -> p.Key > 1)))
        C "enumerate.dictionary.nested" (fun () -> let d = dictOf [ 1, "a"; 2, "b" ] in J [ for p in d do for q in d -> p.Value + q.Value ])
        C "enumerate.dictionary.readd" (fun () -> let d = dictOf [ 1, "a"; 2, "b"; 3, "c" ] in d.Clear(); d.Add(5, "e"); d.Add(4, "d"); J (Seq.map kv d))
        C "enumerate.dictionary.empty" (fun () -> let d = Dictionary<int, int>() in string (Seq.length d) + string (Seq.length d.Values))
        C "enumerate.dictionary.enumerator" (fun () -> let mutable e = (dictOf [ 1, "a"; 2, "b" ]).GetEnumerator() in let mutable s = "" in (while e.MoveNext() do s <- s + kv e.Current); e.Dispose(); s)
        C "enumerate.collisions" (fun () -> let d = same [ 1; 2; 3 ] in J (Seq.map kv d) + J (Items d |> Seq.map kv))
        C "enumerate.collisions.remove" (fun () -> let d = same [ 1; 2; 3; 4 ] in Attempt (fun () -> let mutable s = "" in (for p in d do s <- s + kv p; d.Remove({ Key = p.Key.Key + 1 }) |> ignore); s + J (Seq.map kv d)))
        C "enumerate.collisions.remove.current" (fun () -> let d = same [ 1; 2; 3 ] in Attempt (fun () -> let mutable s = "" in (for p in d do s <- s + kv p; d.Remove p.Key |> ignore); s + string d.Count))
        C "enumerate.collisions.remove.set" (fun () -> let d = same [ 1; 2; 3 ] in Attempt (fun () -> let mutable s = "" in (for p in d do s <- s + kv p; d.Remove { Key = 1 } |> ignore; d.[{ Key = 3 }] <- 5); s))
        C "enumerate.hashset.add" (fun () -> let h = HashSet [ 1; 2 ] in Attempt (fun () -> (for x in h do h.Add(x + 5) |> ignore); "added"))
        C "enumerate.hashset.add.existing" (fun () -> let h = HashSet [ 1; 2 ] in Attempt (fun () -> (for x in h do h.Add 1 |> ignore); "added"))
        C "enumerate.hashset.remove" (fun () -> let h = HashSet [ 1; 2; 3 ] in Attempt (fun () -> let mutable s = "" in (for x in h do s <- s + string x; h.Remove(x + 1) |> ignore); s + Ji h))
        C "enumerate.hashset.clear" (fun () -> let h = HashSet [ 1; 2; 3 ] in Attempt (fun () -> let mutable s = "" in (for x in h do s <- s + string x; h.Clear()); s + Ji h))
        C "enumerate.hashset.collisions" (fun () -> let h = HashSet [ for i in 1 .. 4 -> { Key = i } ] in Attempt (fun () -> let mutable s = "" in (for x in h do s <- s + string x; h.Remove { Key = x.Key + 1 } |> ignore); s + J (Seq.map string h)))
        C "enumerate.hashset.self" (fun () -> let h = HashSet [ 1; 2; 3 ] in h.ExceptWith h; let g = HashSet [ 1; 2 ] in g.UnionWith g; g.IntersectWith g; let s = HashSet [ 1; 2 ] in s.SymmetricExceptWith s; string h.Count + Ji g + string s.Count)
        C "enumerate.linkedlist.changed" (fun () -> let l = LinkedList [ 1; 2 ] in Attempt (fun () -> (for x in l do l.AddLast x |> ignore); "added"))

        C "enumerate.linkedlist.removed" (fun () -> let l = LinkedList [ 1; 2; 3 ] in Attempt (fun () -> (for x in l do l.RemoveLast()); "removed"))
        C "enumerate.linkedlist.set" (fun () -> let l = LinkedList [ 1; 2; 3 ] in Attempt (fun () -> let mutable s = 0 in (for x in l do s <- s + x; l.Last.Value <- 9); string s))
        C "enumerate.sorted.changed" (fun () ->
            let d = SortedDictionary<int, string>()
            d.Add(1, "a"); d.Add(2, "b")
            let s = SortedSet [ 1; 2; 3 ]
            Attempt (fun () -> (for p in d do d.Add(p.Key + 10, "x")); "added")
            + Attempt (fun () -> (for p in d do d.Remove p.Key |> ignore); "removed")
            + Attempt (fun () -> (for x in s do s.Remove x |> ignore); "removed")
            + string d.Count + string s.Count)
        C "enumerate.sorted.enumerator" (fun () -> let mutable e = (SortedSet [ 3; 1 ]).GetEnumerator() in let mutable s = "" in (while e.MoveNext() do s <- s + string e.Current); s)
    ]
