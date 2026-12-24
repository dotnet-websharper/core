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

namespace WebSharper.Collections

open System.Collections
open System.Collections.Generic
open WebSharper
open WebSharper.JavaScript
open WebSharper.Collections
open System.Runtime.InteropServices

module T = BalancedTree

[<JavaScript>]
[<AutoOpen>]
module private MapUtil =

    let fromSeq(s: seq<_>) =
        let a : Pair<_,_> [] =
            s
            |> Seq.rev
            |> Seq.distinctBy fst
            |> Seq.map (fun (k, v) ->
                { Key = k; Value = v }
            )
            |> Array.ofSeq
        Array.sortInPlace a
        T.OfSorted a

/// Implements a proxy for the F# Map type.
[<Name "FSharpMap">]
[<Proxy(typeof<Map<_,_>>)>]
type internal FSharpMap<'K,'V when 'K : comparison>

    [<Name "FromTree">] private (tree: T.Tree<Pair<'K,'V>>) =

        [<Name "FromEnumerable">]
        new (s: seq<'K * 'V>) = new FSharpMap<'K,'V>(fromSeq s)

        [<Name "Empty">]
        new () = new FSharpMap<'K,'V>(T.Empty)

        /// for the Map module, the constructor is private so that it is not public in TypeScript
        [<Inline>]
        static member OfTree(tree: T.Tree<Pair<'K,'V>>) = As<Map<'K,'V>> (new FSharpMap<'K,'V>(tree))

        member this.Tree with [<Inline>] get () = tree

        /// `Add` in JavaScript is ICollection's, which throws for a map
        [<Name "With">]
        member this.Add(k: 'K, v: 'V) : Map<'K,'V> =
            As (FSharpMap<'K,'V>(tree |> T.Add {Key=k; Value=v}))

        member this.Change(k: 'K, f: 'V option -> 'V option) : Map<'K,'V> =
            As (FSharpMap<'K,'V>(tree |> T.Change {Key=k; Value=JS.Undefined} (fun x -> f (x |> Option.map (fun p -> p.Value)) |> Option.map (fun v -> {Key=k; Value=v}))))

        member this.ContainsKey k = 
            tree |> T.Contains {Key=k; Value = JS.Undefined}

        member this.TryGetValue (k: 'K, [<Out>] r: byref<'V>) = 
            match this.TryFind k with
            | Some v ->
                r <- v
                true
            | _ ->
                false

        [<Name("Count")>]
        member this.Count = T.Count tree

        member this.IsEmpty = T.IsEmpty tree

        member this.Item 
            with get (k: 'K) : 'V =
                match this.TryFind k with
                | Some v    ->v
                | None      ->
                    raise (KeyNotFoundException())

        /// `Remove` in JavaScript is ICollection's, which throws for a map
        [<Name "Without">]
        member this.Remove(k: 'K) : Map<'K,'V> =
            As (FSharpMap(tree |> T.Remove {Key=k; Value=JS.Undefined}))

        member this.TryFind(k: 'K) =
            tree
            |> T.TryFind {Key=k; Value=JS.Undefined}
            |> Option.map (fun kv -> kv.Value)

        [<Name("GetEnumerator")>]
        member this.GetEnumerator() =
            let s =
                T.Ascend tree
                |> Seq.map (fun kv ->
                    new KeyValuePair<_,_>(kv.Key, kv.Value))
            s.GetEnumerator()

        override this.GetHashCode() =
            hash (Seq.toArray this)

        override this.Equals(other) =
            let other = As<FSharpMap<'K,'V>> other
            this.Count = other.Count
            && Seq.forall2 ( = ) this other

        interface System.IComparable with
            member this.CompareTo other =
                Seq.compareWith (fun x y ->
                    compare (As<Pair<'K,'V>> x) (As<Pair<'K,'V>> y))
                    this
                    (As<Map<'K,'V>> other)

        interface IEnumerable with
            [<JavaScript(false)>]
            member this.GetEnumerator() = X<_>

        interface IEnumerable<KeyValuePair<'K,'V>> with
            [<JavaScript(false)>]
            member this.GetEnumerator() = X<_>

        member this.Keys : System.Collections.Generic.ICollection<'K> =
            Seq.map (fun kvp -> kvp.Key) (T.Ascend this.Tree)
            |> ResizeArray
            :> _

        member this.Values : System.Collections.Generic.ICollection<'V> =
            Seq.map (fun kvp -> kvp.Value) (T.Ascend this.Tree)
            |> ResizeArray
            :> _

        interface ICollection<KeyValuePair<'K,'V>> with
            member this.IsReadOnly = true
            [<JavaScript(false)>]
            member this.Count = X<int>  
            member this.Add(p) = failwith "Map values cannot be mutated."
            member this.Clear() = failwith "Map values cannot be mutated."
            member this.Contains(p) =
                let mutable v = JS.Undefined
                if this.TryGetValue(p.Key, &v) then Unchecked.equals v p.Value else false 
            member this.CopyTo(arr: KeyValuePair<'K,'V>[], index: int) =
                (Seq.toArray this).CopyTo(arr, index)
            member this.Remove(p) = failwith "Map values cannot be mutated."
