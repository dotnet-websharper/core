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

open DictionaryUtil

// not really used, the enumerator of the buckets is cast to this type instead
// proxy is needed so calls against it compile
[<Proxy(typeof<HashSet<_>.Enumerator>)>]
[<Stub>]
type private HashSetEnumeratorProxy<'T> [<JavaScript(false)>] () =
    member this.Current with get() = X<'T>        
    member this.MoveNext() = X<bool>
    member this.Dispose() = ()

[<Proxy(typeof<HashSet<_>>)>]
[<Name "HashSet">]
type internal HashSetProxy<'T when 'T : equality>

    [<Name "Init">]
    private (init   : seq<'T>,
             equals : FuncWithArgs<'T * 'T, bool>,
             hash   : 'T -> int) =

        let data = newBuckets ()
        let mutable count = 0
        let mutable version = 0

        let arrContains (item: 'T) (arr: Array<'T>)  =
            let mutable c = true
            let mutable i = 0
            let l = arr.Length
            while c && i < l do
                if equals.Call(arr.[i], item) then
                    c <- false
                else
                    i <- i + 1
            not c

        let arrRemove (item: 'T) (arr: Array<'T>)  =
            let mutable c = true
            let mutable i = 0
            let l = arr.Length
            while c && i < l do
                if equals.Call(arr.[i], item) then
                    arr.Splice(i, 1) |> ignore
                    c <- false
                else
                    i <- i + 1
            not c

        let add (item: 'T) =
            let h = hash item
            let arr : Array<'T> = getBucket data h
            if arr ==. null then
                setBucket data h (As [| item |])
                count <- count + 1
                version <- version + 1
                true
            else
                if arrContains item arr then false else    
                    arr.Push item |> ignore
                    count <- count + 1
                    version <- version + 1
                    true

        do for x in init do add x |> ignore

        new () = HashSetProxy<'T>([||], genEquals<'T>(), hash)

        [<Name "FromEnumerable">]
        new (init: seq<'T>) = new HashSetProxy<'T>(init, genEquals<'T>(), hash)

        [<Name "WithComparer">]
        new (init: seq<'T>, comparer: IEqualityComparer<'T>) =
            new HashSetProxy<'T>(init, equals comparer, getHashCode comparer)

        [<Inline>]
        new (comparer: IEqualityComparer<'T>) =
            new HashSetProxy<'T>(([||] : 'T[]) :> seq<'T>, comparer)

        // the capacity is not used
        [<Inline>]
        new (capacity: int) = new HashSetProxy<'T>()

        [<Inline>]
        new (capacity: int, comparer: IEqualityComparer<'T>) =
            new HashSetProxy<'T>(([||] : 'T[]) :> seq<'T>, comparer)

        [<Name "SAdd">]
        member this.Add(item: 'T) = add item

        member this.Clear() =
            clearBuckets data
            count <- 0

        member x.Contains(item: 'T) =
            let arr : Array<'T> = getBucket data (hash item)
            if arr ==. null then false else arrContains item arr

        [<Name("CopyTo")>]
        member x.CopyTo(arr: 'T[], index: int) =
            let all = allItems data 
            for i = 0 to all.Length - 1 do 
                arr.[i + index] <- all.[i]

        [<Inline>]
        member x.CopyTo(arr: 'T[]) = x.CopyTo(arr, 0)

        [<Name "CopyCountTo">]
        member x.CopyTo(arr: 'T[], index: int, count: int) =
            let all = allItems data 
            for i = 0 to count - 1 do 
                arr.[i + index] <- all.[i]

        [<Name("Count")>]
        member x.Count = count

        member x.ExceptWith(xs: seq<'T>) =
            for item in xs do
                x.Remove(item) |> ignore

        [<Name("GetEnumerator")>]
        member this.GetEnumerator() =
            let same = FuncWithArgs(fun (a: 'T, b: 'T) -> a ===. b)
            As<HashSet<'T>.Enumerator> (new BucketsEnumerator<_>(data, same, fun () -> version))

        interface IEnumerable with
            [<JavaScript(false)>]
            member this.GetEnumerator() = X<_>
        
        interface IEnumerable<'T> with
            [<JavaScript(false)>]
            member this.GetEnumerator() = X<_>

        // TODO: optimize methods by checking if other collection
        // is a HashSet with the same IEqualityComparer
        
        member x.IntersectWith(xs: seq<'T>) =
            let other = HashSetProxy(xs, equals, hash) 
            let all = allItems data
            for i = 0 to all.Length - 1 do
                let item = all.[i]
                if other.Contains(item) |> not then
                    x.Remove(item) |> ignore

        member private x.IsWithin(other: HashSetProxy<'T>) =
            As<_[]>(allItems data) |> Array.forall other.Contains

        member x.IsProperSubsetOf(xs: seq<'T>) =
            let other = HashSetProxy(xs, equals, hash)
            count < other.Count && x.IsWithin other

        member x.IsProperSupersetOf(xs: seq<'T>) =
            let other = HashSetProxy(xs, equals, hash)
            count > other.Count && other.IsWithin x

        member x.IsSubsetOf(xs: seq<'T>) =
            x.IsWithin(HashSetProxy(xs, equals, hash))

        member x.IsSupersetOf(xs: seq<'T>) =
            xs |> Seq.forall x.Contains

        member x.Overlaps(xs: seq<'T>) =
            xs |> Seq.exists x.Contains

        member x.Remove(item: 'T) =
            let h = hash item
            let arr : Array<'T> = getBucket data h
            if arr ==. null then false else
                if arrRemove item arr then
                    count <- count - 1
                    if arr.Length = 0 then deleteBucket data h
                    true
                else false

        member x.RemoveWhere(cond: System.Predicate<'T>) =
            let all = allItems data
            let mutable res = 0
            for i = 0 to all.Length - 1 do
                let item = all.[i]
                if cond.Invoke item then
                    if x.Remove(item) then
                        res <- res + 1
            res

        member x.SetEquals(xs: seq<'T>) =
            let other = HashSetProxy(xs, equals, hash)
            x.Count = other.Count && other.IsWithin x

        member x.SymmetricExceptWith(xs: seq<'T>) =
            for item in HashSetProxy(xs, equals, hash) do
                if not (x.Remove item) then
                    x.Add(item) |> ignore

        member x.UnionWith(xs: seq<'T>) =
            for item in xs do
                x.Add(item) |> ignore

        interface ICollection<'T> with
            member this.IsReadOnly = false
            [<JavaScript(false)>]
            member this.Count = X<int>  
            member this.Add(x) = this.Add(x) |> ignore
            [<JavaScript(false)>]
            member this.Clear() = ()
            [<JavaScript(false)>]
            member this.Contains(p) = X<bool>
            [<JavaScript(false)>]
            member this.CopyTo(arr: 'T[], index: int) = ()
            [<JavaScript(false)>]
            member this.Remove(x) = X<bool>

        interface ISet<'T> with
            [<JavaScript(false)>]
            member this.Add(item: 'T) = X<bool>
            [<JavaScript(false)>]
            member this.ExceptWith(other: IEnumerable<'T>) = ()            
            [<JavaScript(false)>]
            member this.IntersectWith(other: IEnumerable<'T>) = ()
            [<JavaScript(false)>]
            member this.IsProperSubsetOf(other: IEnumerable<'T>) = X<bool>
            [<JavaScript(false)>]
            member this.IsProperSupersetOf(other: IEnumerable<'T>) = X<bool>
            [<JavaScript(false)>]
            member this.IsSubsetOf(other: IEnumerable<'T>) = X<bool>
            [<JavaScript(false)>]
            member this.IsSupersetOf(other: IEnumerable<'T>) = X<bool>
            [<JavaScript(false)>]
            member this.Overlaps(other: IEnumerable<'T>) = X<bool>
            [<JavaScript(false)>]
            member this.SetEquals(other: IEnumerable<'T>) = X<bool>
            [<JavaScript(false)>]
            member this.SymmetricExceptWith(other: IEnumerable<'T>) = ()
            [<JavaScript(false)>]
            member this.UnionWith(other: IEnumerable<'T>) = ()