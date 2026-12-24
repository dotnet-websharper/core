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
open System.Linq
open System.Text
open System.Threading
open WebSharper
open WebSharper.JavaScript
open Conformance.H

/// Members of the standard library that gave other results than .NET, or did not exist on the client
[<JavaScript>]
module StdLibMembers =
    type Point = { X: int }

    let private err (f: unit -> string) =
        try f () with
        | :? ArgumentNullException -> "ArgumentNull"
        | :? ArgumentOutOfRangeException -> "ArgumentOutOfRange"
        | :? ArgumentException -> "Argument"
        | :? KeyNotFoundException -> "KeyNotFound"

    /// the default value of 'T is not known here
    let private minOf (s: SortedSet<'T>) = s.Min

    let private noCase = StringComparer.OrdinalIgnoreCase
    let private a5 = [| 1; 2; 1; 2; 1 |]
    let private noComparer : IEqualityComparer<string> = null

    let private useDictionary (d: IDictionary<string, int>) =
        d.Add("b", 2)
        d.["a"] <- 1
        d.Add(KeyValuePair("c", 3))
        let ok, v = d.TryGetValue "b"
        let removed = d.Remove "b"
        J [ B ok; string v; B removed; string d.Count; B (d.ContainsKey "a"); B d.IsReadOnly
            B (d.Contains(KeyValuePair("c", 3))); B (d.Contains(KeyValuePair("c", 4))); B (d.Contains(KeyValuePair("x", 0)))
            B (d.Remove(KeyValuePair("c", 4))); B (d.Remove(KeyValuePair("c", 3)))
            J d.Keys; Ji d.Values; J (d |> Seq.map (fun kv -> kv.Key + string kv.Value)); string d.["a"] ]

    let private useReadOnly (d: IReadOnlyDictionary<string, int>) =
        let ok, v = d.TryGetValue "a"
        J [ B ok; string v; string d.Count; B (d.ContainsKey "x"); J d.Keys; Ji d.Values; string d.["a"] ]

    let private useSet (s: ISet<int>) =
        let added = J [ B (s.Add 3); B (s.Add 3) ]
        (s :> ICollection<int>).Add 7
        s.UnionWith [ 5; 4 ]
        let all = [ B (s.IsSubsetOf [ 1; 3; 4; 5; 7 ]); B (s.IsProperSubsetOf [ 3; 4; 5; 7; 7 ]); B (s.IsSupersetOf [ 3; 3 ]); B (s.IsProperSupersetOf [ 3; 4; 5 ]); B (s.Overlaps [ 9; 3 ]); B (s.SetEquals [ 7; 5; 4; 3; 3 ]) ]
        s.IntersectWith [ 3; 4; 9 ]
        let i = Ji (Seq.sort s)
        s.SymmetricExceptWith [ 4; 6; 6 ]
        let x = Ji (Seq.sort s)
        s.ExceptWith [ 6 ]
        let target = Array.zeroCreate 3
        s.CopyTo(target, 1)
        J (added :: all @ [ i; x; string s.Count; B (s.Contains 3); B s.IsReadOnly; Ji target; B (s.Remove 3) ])

    let Cases () =
        [
        C "member.linq.sequenceequal" (fun () -> B ([ 1; 2 ].SequenceEqual [ 3; 4 ]) + B ([ 1; 2 ].SequenceEqual [ 1; 2 ]) + B ([ 1; 2 ].SequenceEqual [ 1 ]) + B ([ 1 ].SequenceEqual [ 1; 2 ]) + B ([ "a" ].SequenceEqual([ "A" ], noCase)))
        C "member.array.lastindexof" (fun () -> Ji [ Array.LastIndexOf(a5, 1, 3); Array.LastIndexOf(a5, 1, 3, 1); Array.LastIndexOf(a5, 1, 3, 4); Array.LastIndexOf(a5, 2, 0); Array.LastIndexOf(a5, 1); Array.LastIndexOf(a5, 9) ])
        C "member.array.lastindexof.empty" (fun () -> Ji [ Array.LastIndexOf(([||] : int[]), 1); Array.LastIndexOf(([||] : int[]), 1, 0); Array.LastIndexOf(([||] : int[]), 1, -1) ])
        C "member.array.lastindexof.range" (fun () -> J [ err (fun () -> string (Array.LastIndexOf(a5, 1, 5))); err (fun () -> string (Array.LastIndexOf(a5, 1, -1))); err (fun () -> string (Array.LastIndexOf(a5, 1, 1, 3))) ])
        C "member.array.findlastindex" (fun () -> let one = Predicate(fun x -> x = 1) in Ji [ Array.FindLastIndex(a5, one); Array.FindLastIndex(a5, 3, one); Array.FindLastIndex(a5, 3, 1, one); Array.FindLastIndex(a5, 3, 0, one); Array.FindLastIndex([||], one); Array.FindLastIndex([||], -1, one) ])
        C "member.array.findlastindex.range" (fun () -> let one = Predicate(fun x -> x = 1) in J [ err (fun () -> string (Array.FindLastIndex(a5, 5, one))); err (fun () -> string (Array.FindLastIndex([||], 0, one))); err (fun () -> string (Array.FindLastIndex(a5, 1, 3, one))) ])
        C "member.array.copyto" (fun () -> let t = Array.zeroCreate 4 in [| 1; 2 |].CopyTo(t, 1); let l = Array.zeroCreate 4 in ResizeArray([ 3; 4 ]).CopyTo(l, 2); Ji t + Ji l + err (fun () -> [| 1; 2 |].CopyTo(t, 3); "") + err (fun () -> [| 1; 2 |].CopyTo(t, -1); "") + err (fun () -> ResizeArray([ 1; 2 ]).CopyTo [| 0 |]; ""))
        C "member.list.lastindexof" (fun () -> let l = ResizeArray a5 in let one = Predicate(fun x -> x = 1) in Ji [ l.LastIndexOf(1, 3); l.LastIndexOf(1, 3, 1); l.LastIndexOf 1; l.FindLastIndex(3, one); l.FindLastIndex(3, 1, one); l.FindLastIndex one; ResizeArray<int>().LastIndexOf 1 ])
        C "member.dictionary.keepskey" (fun () -> let d = Dictionary<string, int>(noCase) in d.["a"] <- 1; d.["A"] <- 2; J d.Keys + Ji d.Values)
        C "member.sorteddictionary.keepskey" (fun () -> let d = SortedDictionary<string, int>(noCase) in d.["a"] <- 1; d.["A"] <- 2; J d.Keys + Ji d.Values)
        C "member.dictionary.nullcomparer" (fun () -> let d = Dictionary<string, int>(noComparer) in d.["a"] <- 1; d.["A"] <- 2; let e = Dictionary<string, int>(d, noComparer) in string d.Count + string e.["A"])
        C "member.hashset.nullcomparer" (fun () -> let s = HashSet<string>(noComparer) in B (s.Add "a") + B (s.Add "A") + B (s.Add "a") + string (HashSet<string>([ "a"; "a" ], noComparer)).Count)
        C "member.sorted.nullcomparer" (fun () -> let c : IComparer<int> = null in string (SortedSet<int>(c).Add 1) + Ji (SortedSet<int>([ 3; 1 ], c)) + (let d = SortedDictionary<int, int>(c) in d.[2] <- 1; Ji d.Keys))
        C "member.hashset.capacity" (fun () -> let s = HashSet<string>(10) in let t = HashSet<string>(10, noCase) in B (s.Add "a") + B (s.Add "A") + B (t.Add "a") + B (t.Add "A"))
        C "member.dictionary.pairs" (fun () -> let kv = [ KeyValuePair("a", 1); KeyValuePair("b", 2) ] in let d = Dictionary<string, int>(kv) in let e = Dictionary<string, int>(kv, noCase) in Ji d.Values + string e.["B"] + err (fun () -> string (Dictionary<string, int>(kv @ kv)).Count))
        C "member.keyvaluepair.create" (fun () -> let p = KeyValuePair.Create("a", 1) in p.Key + string p.Value)
        C "member.sortedset.minmax" (fun () -> let s = SortedSet<int>() in let t = SortedSet<string>() in let e = Ji [ s.Min; s.Max ] + B (isNull t.Min) in s.Add 4 |> ignore; s.Add 2 |> ignore; e + Ji [ s.Min; s.Max; minOf s ])
        C "member.sortedset.members" (fun () -> let s = SortedSet [ 4; 1; 3; 2 ] in let n = s.RemoveWhere(fun x -> x % 2 = 0) in let a = Array.zeroCreate 2 in s.CopyTo a; string n + Ji s + Ji a + Ji (s.Reverse()))
        C "member.dictionary.interface" (fun () -> useDictionary (Dictionary()))
        C "member.sorteddictionary.interface" (fun () -> useDictionary (SortedDictionary()))
        C "member.sorteddictionary.readonly" (fun () -> useReadOnly (SortedDictionary(dict [ "b", 2; "a", 1 ])) + useReadOnly (Dictionary(dict [ "a", 1 ])))
        C "member.sorteddictionary.keys" (fun () -> let d = SortedDictionary<int, string>() in d.Add(2, "b"); d.Add(1, "a"); let mutable r = "" in (for k in d.Keys do r <- r + string k); (for v in d.Values do r <- r + v); r + string d.Keys.Count + B (d.Remove 2) + B (d.Remove 2) + err (fun () -> d.Add(1, "x"); ""))
        C "member.hashset.interface" (fun () -> useSet (HashSet()))
        C "member.sortedset.interface" (fun () -> useSet (SortedSet()))
        C "member.collection.readonly" (fun () -> let c (x: IReadOnlyCollection<int>) = string x.Count in c (HashSet [ 1; 2 ]) + c (SortedSet [ 1 ]) + c (ResizeArray [ 1; 2; 3 ]) + c (Queue [ 1; 2 ]) + c (Stack [ 1 ]) + c [| 1; 2 |])
        C "member.linq.nonenumeratedcount" (fun () -> let t (x: seq<int>) = (let ok, n = x.TryGetNonEnumeratedCount() in B ok + string n) in J [ t [| 1; 2 |]; t (HashSet [ 1 ]); t (SortedSet [ 1; 2 ]); t (ResizeArray [ 1 ]); t (seq { yield 1 }) ])
        C "member.map.oflist.duplicate" (fun () -> let l = [ 1, "a"; 2, "x"; 1, "b" ] in (Map.ofList l).[1] + (Map.ofArray (Array.ofList l)).[1] + (Map.ofSeq l).[1] + (Map l).[1])
        C "member.map.map" (fun () -> let m = Map.ofList [ for i in 9 .. -1 .. 1 -> i, string i ] |> Map.map (fun k v -> k * 10) in Ji (m |> Seq.map (fun kv -> kv.Value)) + string m.[4] + string (m.Add(0, 5)).[0] + string (m.Remove 5).Count)
        C "member.query.thenby" (fun () -> J (query { for s in [ "bb"; "a"; "ab"; "c" ] do sortBy s.Length; thenByDescending s; select s }))
        C "member.interlocked.reference" (fun () ->
            let mutable x = { X = 1 }
            let first = x
            let a = Interlocked.CompareExchange(&x, { X = 2 }, { X = 1 })
            let b = Interlocked.CompareExchange(&x, { X = 3 }, first)
            let mutable s = "a"
            let c = Interlocked.CompareExchange(&s, "b", "a")
            Ji [ a.X; b.X; x.X ] + c + s)
        C "member.stringbuilder.replace" (fun () -> J [ StringBuilder("aaaa").Replace("a", "b", 1, 2).ToString(); StringBuilder("abcabc").Replace('a', 'x', 3, 3).ToString(); StringBuilder("a.b.c").Replace(".", "$&", 0, 5).ToString(); StringBuilder("aba").Replace("a", null).ToString(); StringBuilder("ab").Replace("a", "b", 0, 0).ToString() ])
        C "member.stringbuilder.replace.invalid" (fun () -> J [ err (fun () -> StringBuilder("ab").Replace("a", "b", 1, 2).ToString()); err (fun () -> StringBuilder("ab").Replace("", "b").ToString()) ])
        C "member.stringbuilder.capacity" (fun () -> StringBuilder(16).Append("a").ToString() + StringBuilder("b", 16).Append("c").ToString() + string (StringBuilder(16)).Length)
        C "member.string.replace" (fun () -> J [ "a-b".Replace("-", "$$"); "a-b-c".Replace("-", "[$&]"); "a-b".Replace("-", null); "aaa".Replace("aa", "b"); "abc".Replace("x", "y"); "a.b".Replace('.', '$'); "abab".Replace("ab", "abab") ])
        C "member.string.replace.long" (fun () -> string ((String.replicate 20000 "+").Replace("+", "--")).Length)
        C "member.string.replace.invalid" (fun () -> let n : string = null in J [ err (fun () -> "abc".Replace("", "x")); err (fun () -> "abc".Replace(n, "x")) ])
        C "member.exception.inner" (fun () -> let e = ArgumentException("m", exn "i") in let f = ArgumentException("m", "p", exn "j") in J [ e.Message; e.InnerException.Message; B (isNull e.ParamName); f.Message; f.ParamName; f.InnerException.Message; B (isNull (ArgumentException "x").InnerException) ])
        C "member.exception.aggregate" (fun () -> let e = AggregateException() in let f = AggregateException "m" in J [ e.Message; string e.InnerExceptions.Count; B (isNull e.InnerException); f.Message; string f.InnerExceptions.Count ])
        C "member.exception.nullmessage" (fun () -> let n : string = null in J [ InvalidOperationException(n).Message; NotSupportedException(n).Message; ArgumentException(n, "p").Message; FormatException(n).Message ])
        C "member.valueoption.string" (fun () -> let n : string = null in J [ string (ValueSome 3); string (ValueNone : int voption); string (ValueSome n); string (ValueSome true); string (ValueSome(Some 1)); string (Some(ValueSome 2)); string [ ValueSome 1; ValueNone ]; string (ValueSome 0) ])
        C "member.math.divrem" (fun () ->
            let struct (a, b) = Math.DivRem(-7, 2)
            let struct (c, d) = Math.DivRem(-7L, 2L)
            let struct (e, f) = Math.DivRem(4000000000u, 7u)
            let struct (g, h) = Math.DivRem(200uy, 7uy)
            J [ string a; string b; string c; string d; string e; string f; string g; string h ])
        C "member.convert.tostring" (fun () -> let o : obj = null in J [ Convert.ToString 5; Convert.ToString -5L; Convert.ToString 1.5; Convert.ToString true; Convert.ToString 'c'; Convert.ToString "s"; Convert.ToString o; Convert.ToString(box 7); Convert.ToString 200uy ])
        C "member.dictionary.default.generic" (fun () -> let get (d: Dictionary<'K, 'V>) k = d.GetValueOrDefault k in let d = Dictionary<string, string>() in d.["a"] <- "x"; get d "a" + B (isNull (get d "b")))
    ]
