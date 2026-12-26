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

open WebSharper
open WebSharper.JavaScript
open System.Collections
open System.Collections.Generic

/// The sorted collections keep their items in a JS array in comparer order; lookups are binary searches.
[<JavaScript>]
module internal SortedUtil =

    /// The index of `key` in `arr` (by `cmp` on `keyOf` of the items), or the bitwise complement of its insertion point
    let search (arr: Array<'T>) (keyOf: 'T -> 'K) (cmp: System.Comparison<'K>) (key: 'K) =
        let mutable lo = 0
        let mutable hi = arr.Length - 1
        let mutable res = -1
        while res < 0 && lo <= hi do
            let mid = (lo + hi) >>> 1
            let c = cmp.Invoke(keyOf arr.[mid], key)
            if c = 0 then res <- mid
            elif c < 0 then lo <- mid + 1
            else hi <- mid - 1
        if res >= 0 then res else ~~~lo

    /// The function of a comparer, null is the default comparer
    let comparerFn (c: IComparer<'K>) : System.Comparison<'K> =
        if isNull c then System.Comparison(compare) else System.Comparison(fun x y -> c.Compare(x, y))

open SortedUtil

type private SD<'K,'V> = SortedDictionary<'K,'V>

/// Enumerates the array of a collection without copying it. Like in .NET, adding or removing items while enumerating is an error.
[<JavaScript; Sealed>]
type internal SortedEnumerator<'T>(items: 'T[]) =
    let length = items.Length
    let mutable i = -1

    interface IEnumerator<'T> with
        member this.Current = items.[i]
        member this.Current = (As<IEnumerator<obj>> this).Current
        member this.MoveNext() =
            if items.Length <> length then
                raise (System.InvalidOperationException "Collection was modified after the enumerator was instantiated.")
            i <- i + 1
            i < length
        member this.Dispose() = ()
        [<JavaScript(false)>]
        member this.Reset() = ()

// The key and value collections are arrays (snapshots); arrays enumerate as sequences.
[<Proxy(typeof<SD<_,_>.KeyCollection.Enumerator>)>]
[<Stub>]
type private SortedKeyCollectionEnumeratorProxy<'K,'V> [<JavaScript(false)>] () =
    member this.Current with get() = X<'K>
    member this.MoveNext() = X<bool>
    member this.Dispose() = ()

[<Proxy(typeof<SD<_,_>.ValueCollection.Enumerator>)>]
[<Stub>]
type private SortedValueCollectionEnumeratorProxy<'K,'V> [<JavaScript(false)>] () =
    member this.Current with get() = X<'V>
    member this.MoveNext() = X<bool>
    member this.Dispose() = ()

[<Proxy(typeof<SD<_,_>.KeyCollection>)>]
[<Stub>]
type private SortedKeyCollectionProxy<'K,'V> =
    member this.Count with [<Inline "$this.length">] get () = X<int>
    [<Inline>]
    member this.GetEnumerator() = As<SD<'K,'V>.KeyCollection.Enumerator> ((As<seq<'K>> this).GetEnumerator())

[<Proxy(typeof<SD<_,_>.ValueCollection>)>]
[<Stub>]
type private SortedValueCollectionProxy<'K,'V> =
    member this.Count with [<Inline "$this.length">] get () = X<int>
    [<Inline>]
    member this.GetEnumerator() = As<SD<'K,'V>.ValueCollection.Enumerator> ((As<seq<'V>> this).GetEnumerator())

[<Proxy(typeof<SD<_,_>.Enumerator>)>]
[<Stub>]
type private SortedDictionaryEnumeratorProxy<'K,'V> [<JavaScript(false)>] () =
    member this.Current with get() = X<KeyValuePair<'K,'V>>
    member this.MoveNext() = X<bool>
    member this.Dispose() = ()

[<Proxy(typeof<SD<_,_>>)>]
[<Name "SortedDictionary">]
type internal SortedDictionaryProxy<'K,'V when 'K : comparison>
    [<Name "Init">]
    private (init: seq<KeyValuePair<'K,'V>>, cmp: System.Comparison<'K>) =

    let items = Array<KeyValuePair<'K,'V>>()
    let find k = search items (fun (kv: KeyValuePair<'K,'V>) -> kv.Key) cmp k

    let set (k: 'K) (v: 'V) (add: bool) =
        let i = find k
        if i >= 0 then
            if add then raise (System.ArgumentException("An item with the same key has already been added."))
            // the key object stays, like in .NET
            items.[i] <- KeyValuePair(items.[i].Key, v)
        else items.Splice(~~~i, 0, KeyValuePair(k, v)) |> ignore

    do for kv in init do set kv.Key kv.Value true

    new () = SortedDictionaryProxy<'K,'V>([||], compare)

    [<Name "FromDictionary">]
    new (dictionary: IDictionary<'K,'V>) = SortedDictionaryProxy<'K,'V>(dictionary, compare)

    [<Name "WithComparer">]
    new (init: seq<KeyValuePair<'K,'V>>, comparer: IComparer<'K>) =
        SortedDictionaryProxy<'K,'V>(init, comparerFn comparer)

    [<Inline>]
    new (comparer: IComparer<'K>) =
        SortedDictionaryProxy<'K,'V>(([||] : KeyValuePair<'K,'V>[]) :> seq<_>, comparer)

    [<Inline>]
    new (dictionary: IDictionary<'K,'V>, comparer: IComparer<'K>) =
        SortedDictionaryProxy<'K,'V>(dictionary :> seq<KeyValuePair<'K,'V>>, comparer)

    member this.Count = items.Length

    [<Name "Item">]
    member this.Item
        with get (k: 'K) : 'V =
            let i = find k
            if i < 0 then raise (KeyNotFoundException()) else items.[i].Value
        and set (k: 'K) (v: 'V) = set k v false

    [<Name "DAdd">]
    member this.Add(k: 'K, v: 'V) = set k v true

    member this.ContainsKey(k: 'K) = find k >= 0

    member this.ContainsValue(v: 'V) = items.Self |> Array.exists (fun kv -> Unchecked.equals kv.Value v)

    [<Name "RemoveKey">]
    member this.Remove(k: 'K) =
        let i = find k
        if i < 0 then false else
            items.Splice(i, 1) |> ignore
            true

    member this.TryGetValue(k: 'K, [<System.Runtime.InteropServices.Out>] res: byref<'V>) =
        let i = find k
        if i < 0 then false else
            res <- items.[i].Value
            true

    member this.Clear() = items.Splice(0, items.Length) |> ignore

    member this.Keys = As<SD<'K,'V>.KeyCollection> (items.Self |> Array.map (fun kv -> kv.Key))

    member this.Values = As<SD<'K,'V>.ValueCollection> (items.Self |> Array.map (fun kv -> kv.Value))

    member this.GetEnumerator() =
        As<SD<'K,'V>.Enumerator> (new SortedEnumerator<_>(items.Self) :> IEnumerator<_>)

    interface IEnumerable with
        [<JavaScript(false)>]
        member this.GetEnumerator() = X<_>

    interface IEnumerable<KeyValuePair<'K,'V>> with
        [<JavaScript(false)>]
        member this.GetEnumerator() = X<_>

    interface ICollection<KeyValuePair<'K,'V>> with
        member this.IsReadOnly = false
        [<JavaScript(false)>]
        member this.Count = X<int>
        member this.Add(p) = this.Add(p.Key, p.Value)
        [<JavaScript(false)>]
        member this.Clear() = ()
        member this.Contains(p) = DictionaryUtil.containsPair (As<SD<'K,'V>> this) p
        member this.CopyTo(arr: KeyValuePair<'K,'V>[], index: int) = (Seq.toArray this).CopyTo(arr, index)
        member this.Remove(p) = DictionaryUtil.containsPair (As<SD<'K,'V>> this) p && this.Remove p.Key

    // translated by name to the class members, see Dictionary
    interface IDictionary<'K,'V> with
        [<JavaScript(false)>]
        member this.Item
            with get (k: 'K) = X<'V>
            and set (k: 'K) (v: 'V) = ()
        [<JavaScript(false)>]
        member this.Keys = X<ICollection<'K>>
        [<JavaScript(false)>]
        member this.Values = X<ICollection<'V>>
        [<JavaScript(false)>]
        member this.Add(k: 'K, v: 'V) = ()
        [<JavaScript(false)>]
        member this.ContainsKey(k: 'K) = X<bool>
        [<JavaScript(false)>]
        member this.Remove(k: 'K) = X<bool>
        [<JavaScript(false)>]
        member this.TryGetValue(k: 'K, res: byref<'V>) = X<bool>

    interface IReadOnlyCollection<KeyValuePair<'K,'V>> with
        [<JavaScript(false)>]
        member this.Count = X<int>

    interface IReadOnlyDictionary<'K,'V> with
        [<JavaScript(false)>]
        member this.Item with get (k: 'K) = X<'V>
        [<JavaScript(false)>]
        member this.Keys = X<IEnumerable<'K>>
        [<JavaScript(false)>]
        member this.Values = X<IEnumerable<'V>>
        [<JavaScript(false)>]
        member this.ContainsKey(k: 'K) = X<bool>
        [<JavaScript(false)>]
        member this.TryGetValue(k: 'K, res: byref<'V>) = X<bool>

[<Proxy(typeof<SortedSet<_>.Enumerator>)>]
[<Stub>]
type private SortedSetEnumeratorProxy<'T> [<JavaScript(false)>] () =
    member this.Current with get() = X<'T>
    member this.MoveNext() = X<bool>
    member this.Dispose() = ()

[<Proxy(typeof<SortedSet<_>>)>]
[<Name "SortedSet">]
type internal SortedSetProxy<'T when 'T : comparison>
    [<Name "Init">]
    private (init: seq<'T>, cmp: System.Comparison<'T>) =

    let items = Array<'T>()
    let find x = search items id cmp x

    let add (x: 'T) =
        let i = find x
        if i >= 0 then false else
            items.Splice(~~~i, 0, x) |> ignore
            true

    do for x in init do add x |> ignore

    new () = SortedSetProxy<'T>([||], compare)

    [<Name "FromEnumerable">]
    new (collection: seq<'T>) = SortedSetProxy<'T>(collection, compare)

    [<Name "WithComparer">]
    new (collection: seq<'T>, comparer: IComparer<'T>) = SortedSetProxy<'T>(collection, comparerFn comparer)

    [<Inline>]
    new (comparer: IComparer<'T>) = SortedSetProxy<'T>(([||] : 'T[]) :> seq<'T>, comparer)

    member this.Count = items.Length

    [<Name "SAdd">]
    member this.Add(x: 'T) = add x

    member this.Contains(x: 'T) = find x >= 0

    member this.Remove(x: 'T) =
        let i = find x
        if i < 0 then false else
            items.Splice(i, 1) |> ignore
            true

    member this.Clear() = items.Splice(0, items.Length) |> ignore

    member private this.MinOr(defaultValue: 'T) = if items.Length = 0 then defaultValue else items.[0]

    member private this.MaxOr(defaultValue: 'T) = if items.Length = 0 then defaultValue else items.[items.Length - 1]

    member this.Min with [<Inline>] get () = this.MinOr(WebSharper.Utils.defaultOrNull<'T>())

    member this.Max with [<Inline>] get () = this.MaxOr(WebSharper.Utils.defaultOrNull<'T>())

    [<Inline>]
    member this.CopyTo(arr: 'T[]) = this.CopyTo(arr, 0)

    member this.CopyTo(arr: 'T[], index: int) = items.Self.CopyTo(arr, index)

    member this.RemoveWhere(cond: System.Predicate<'T>) =
        let removed = items.Self |> Array.filter cond.Invoke
        this.ExceptWith removed
        removed.Length

    member this.UnionWith(xs: seq<'T>) = for x in xs do add x |> ignore

    member this.ExceptWith(xs: seq<'T>) = for x in xs do this.Remove x |> ignore

    member this.IntersectWith(xs: seq<'T>) =
        let other = SortedSetProxy<'T>(xs, cmp)
        this.RemoveWhere(fun x -> not (other.Contains x)) |> ignore

    member this.SymmetricExceptWith(xs: seq<'T>) =
        for x in SortedSetProxy<'T>(xs, cmp) do
            if not (this.Remove x) then add x |> ignore

    member private this.IsWithin(other: SortedSetProxy<'T>) = items.Self |> Array.forall other.Contains

    member this.IsSubsetOf(xs: seq<'T>) = this.IsWithin(SortedSetProxy<'T>(xs, cmp))

    member this.IsSupersetOf(xs: seq<'T>) = xs |> Seq.forall this.Contains

    member this.IsProperSubsetOf(xs: seq<'T>) =
        let other = SortedSetProxy<'T>(xs, cmp)
        this.Count < other.Count && this.IsWithin other

    member this.IsProperSupersetOf(xs: seq<'T>) =
        let other = SortedSetProxy<'T>(xs, cmp)
        this.Count > other.Count && other.IsWithin this

    member this.Overlaps(xs: seq<'T>) = xs |> Seq.exists this.Contains

    member this.SetEquals(xs: seq<'T>) =
        let other = SortedSetProxy<'T>(xs, cmp)
        this.Count = other.Count && this.IsWithin other

    member this.Reverse() = As<seq<'T>> (items.Self |> Array.rev)

    member this.GetEnumerator() =
        As<SortedSet<'T>.Enumerator> (new SortedEnumerator<_>(items.Self) :> IEnumerator<_>)

    interface IEnumerable with
        [<JavaScript(false)>]
        member this.GetEnumerator() = X<_>

    interface IEnumerable<'T> with
        [<JavaScript(false)>]
        member this.GetEnumerator() = X<_>

    interface ICollection<'T> with
        member this.IsReadOnly = false
        member this.Add(x) = this.Add x |> ignore
        [<JavaScript(false)>]
        member this.Count = X<int>
        [<JavaScript(false)>]
        member this.Clear() = ()
        [<JavaScript(false)>]
        member this.Contains(p) = X<bool>
        [<JavaScript(false)>]
        member this.CopyTo(arr: 'T[], index: int) = ()
        [<JavaScript(false)>]
        member this.Remove(x) = X<bool>

    interface IReadOnlyCollection<'T> with
        [<JavaScript(false)>]
        member this.Count = X<int>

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
