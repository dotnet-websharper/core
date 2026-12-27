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

type private KVP<'K,'V> = KeyValuePair<'K,'V>
type private D<'K,'V> = Dictionary<'K,'V>

[<JavaScript>]
module internal DictionaryUtil =

    let notPresent (key: obj) =
        raise (KeyNotFoundException("The given key '" + string key + "' was not present in the dictionary."))

    let alreadyAdded () =
        raise (System.ArgumentException("An item with the same key has already been added."))

    [<Inline>]
    let genEquals<'T when 'T : equality> () = 
        FuncWithArgs(fun (x :'T, y) -> x = y)

    /// The equality of a comparer, null is the default comparer
    let equals (c: IEqualityComparer<'T>) =
        if isNull c then genEquals<'T>() else FuncWithArgs(fun (x, y) -> c.Equals(x, y))

    /// The hash function of a comparer, null is the default comparer
    let getHashCode (c: IEqualityComparer<'T>) : 'T -> int =
        if isNull c then hash else fun x -> c.GetHashCode x

    /// ICollection<KeyValuePair<'K, 'V>>.Contains of a dictionary
    [<JavaScript(JavaScriptOptions.DefaultToUndefined)>]
    let containsPair (d: IReadOnlyDictionary<'K, 'V>) (p: KeyValuePair<'K, 'V>) =
        match d.TryGetValue(p.Key) with
        | true, v -> Unchecked.equals v p.Value
        | _ -> false

    // Buckets by hash code in a JS Map: a Map enumerates in insertion order (a sparse array or object would
    // enumerate integer keys in ascending order), so a dictionary or set enumerates in insertion order like .NET.
    [<Inline "new Map()">]
    let newBuckets () = X<obj>

    [<Inline "$m.get($h)">]
    let getBucket (m: obj) (h: int) = X<Array<'T>>

    [<Inline "$m.set($h, $b)">]
    let setBucket (m: obj) (h: int) (b: Array<'T>) = X<unit>

    [<Inline "$m.delete($h)">]
    let deleteBucket (m: obj) (h: int) = X<unit>

    [<Inline "$m.clear()">]
    let clearBuckets (m: obj) = X<unit>

    [<Inline "Array.prototype.concat.apply([], Array.from($m.values()))">]
    let allItems (m: obj) = X<Array<'T>>

    /// Enumerates the items of the buckets without copying them first. Like in .NET, adding an item while enumerating
    /// is an error, but removing one is not. `same` finds an item again among those with the same hash code.
    [<Sealed>]
    type BucketsEnumerator<'T>(buckets: obj, same: FuncWithArgs<'T * 'T, bool>, version: unit -> int) =
        let start = version()
        let entries = JS.Inline<obj>("$0.entries()", buckets)
        let mutable hash = 0
        let mutable items : 'T[] = [||]
        let mutable i = 0
        let mutable current = JS.Undefined<'T>
        let mutable started = false
        let mutable hasCurrent = false

        interface IEnumerator<'T> with
            member this.Current = if hasCurrent then current else Enumerator.Errors.NoCurrent started
            member this.Current = (As<IEnumerator<obj>> this).Current
            member this.MoveNext() =
                if version() <> start then
                    raise (System.InvalidOperationException "Collection was modified; enumeration operation may not execute.")
                let mutable found = false
                let mutable next = true
                while next do
                    i <- i + 1
                    if i < items.Length then
                        if i = 0 then
                            current <- items.[0]
                            found <- true
                        else
                            // the bucket can have changed since the first item
                            let bucket : Array<'T> = getBucket buckets hash
                            if bucket !=. null then
                                match bucket.Self |> Array.tryFind (fun x -> same.Call(x, items.[i])) with
                                | Some x ->
                                    current <- x
                                    found <- true
                                | None -> ()
                        next <- not found
                    else
                        let entry = JS.Inline<obj>("$0.next()", entries)
                        if entry?``done`` then
                            next <- false
                        else
                            hash <- JS.Inline("$0.value[0]", entry)
                            items <- JS.Inline("$0.value[1].slice()", entry)
                            i <- -1
                started <- true
                hasCurrent <- found
                found
            member this.Dispose() = ()
            [<JavaScript(false)>]
            member this.Reset() = ()

open DictionaryUtil
open System.Runtime.InteropServices

// not really used, a sequence enumerator is cast to this type instead
// proxy is needed so calls against it compile
[<Proxy(typeof<D<_,_>.KeyCollection.Enumerator>)>]
[<Stub>]
type private KeyCollectionEnumeratorProxy<'K,'V> [<JavaScript(false)>] () =
    member this.Current with get() = X<'K>        
    member this.MoveNext() = X<bool>
    member this.Dispose() = ()

// not really used, a sequence enumerator is cast to this type instead
// proxy is needed so calls against it compile
[<Proxy(typeof<D<_,_>.ValueCollection.Enumerator>)>]
[<Stub>]
type private ValueCollectionEnumeratorProxy<'K,'V> [<JavaScript(false)>] () =
    member this.Current with get() = X<'V>        
    member this.MoveNext() = X<bool>
    member this.Dispose() = ()

[<Name "WebSharper.Collections.KeyCollection">]
[<Proxy(typeof<D<_,_>.KeyCollection>)>]
type private KeyCollectionProxy<'K,'V> (d: D<'K,'V>) =
    [<Name "Count">]
    member this.Count = d.Count 

    member this.CopyTo(arr: 'K[], index: int) =
        (Seq.toArray this).CopyTo(arr, index)    

    [<Name "IsReadOnly">]
    member this.IsReadOnly = true

    member this.Contains(item: 'K) = d.ContainsKey(item)

    [<Name "GetEnumerator">]
    member this.GetEnumerator() =
        As<D<'K,'V>.KeyCollection.Enumerator>(
            (d |> Seq.map(fun kvp -> kvp.Key)).GetEnumerator())
            
    interface IEnumerable<'K> with
        [<JavaScript(false)>]
        member this.GetEnumerator() = X<IEnumerator<'K>>
    
    interface IEnumerable with
        [<JavaScript(false)>]
        member this.GetEnumerator() = X<IEnumerator>

    interface ICollection with
        [<JavaScript(false)>]
        member this.CopyTo(array: System.Array, index: int) = ()
        [<JavaScript(false)>]
        member this.Count = X<int>
        [<JavaScript(false)>]
        member this.IsSynchronized = X<bool>
        [<JavaScript(false)>]
        member this.SyncRoot = X<obj>

    interface ICollection<'K> with
        [<JavaScript(false)>]
        member this.IsReadOnly = X<bool>
        [<JavaScript(false)>]
        member this.Count = X<int>  
        [<JavaScript(false)>]
        member this.Add(p) = ()
        [<JavaScript(false)>]
        member this.Clear() = ()
        [<JavaScript(false)>]
        member this.Contains(p) = X<bool>
        [<JavaScript(false)>]
        member this.CopyTo(arr: 'K[], index: int) = ()
        [<JavaScript(false)>]
        member this.Remove(p) = X<bool>

[<Name "WebSharper.Collections.ValueCollection">]
[<Proxy(typeof<D<_,_>.ValueCollection>)>]
type private ValueCollectionProxy<'K,'V> (d: D<'K,'V>) =
    [<Name "Count">]
    member this.Count = d.Count 

    member this.CopyTo(arr: 'V[], index: int) =
        (Seq.toArray this).CopyTo(arr, index)    

    [<Name "IsReadOnly">]
    member this.IsReadOnly = true

    member this.Contains(item: 'V) = d.ContainsValue(item)

    [<Name "GetEnumerator">]
    member this.GetEnumerator() =
        As<D<'K,'V>.ValueCollection.Enumerator>(
            (d |> Seq.map(fun kvp -> kvp.Value)).GetEnumerator())
            
    interface IEnumerable<'V> with
        [<JavaScript(false)>]
        member this.GetEnumerator() = X<IEnumerator<'V>>

    interface IEnumerable with
        [<JavaScript(false)>]
        member this.GetEnumerator() = X<IEnumerator>

    interface ICollection with
        [<JavaScript(false)>]
        member this.CopyTo(array: System.Array, index: int) = ()
        [<JavaScript(false)>]
        member this.Count = X<int>
        [<JavaScript(false)>]
        member this.IsSynchronized = X<bool>
        [<JavaScript(false)>]
        member this.SyncRoot = X<obj>

    interface ICollection<'V> with
        [<JavaScript(false)>]
        member this.IsReadOnly = X<bool>
        [<JavaScript(false)>]
        member this.Count = X<int>  
        [<JavaScript(false)>]
        member this.Add(p) = ()
        [<JavaScript(false)>]
        member this.Clear() = ()
        [<JavaScript(false)>]
        member this.Contains(p) = X<bool>
        [<JavaScript(false)>]
        member this.CopyTo(arr: 'V[], index: int) = ()
        [<JavaScript(false)>]
        member this.Remove(p) = X<bool>

[<Proxy(typeof<D<_,_>.Enumerator>)>]
[<Stub>]
type private DictionaryEnumeratorProxy<'K,'V> [<JavaScript(false)>] () =    
    member this.Current with get() = X<KVP<'K,'V>>        
    member this.MoveNext() = X<bool>
    member this.Dispose() = ()

/// Implements a proxy for the .NET dictionary.
[<Name "WebSharper.Collections.Dictionary">]
[<Proxy(typeof<D<_,_>>)>]
type internal Dictionary<'K,'V when 'K : equality>

    [<Name "Init">]
    private (init   : seq<KVP<'K,'V>>,
             equals : FuncWithArgs<'K * 'K, bool>,
             hash   : 'K -> int) =

        let mutable count = 0
        let mutable version = 0
        let data = newBuckets ()

        let get k =
            let h = hash k
            let d : Array<KVP<'K,'V>> = getBucket data h
            if d ==. null then
                notPresent (box k)
            else
                match d.Self |> Array.tryPick (fun (KeyValue(dk, v)) -> 
                        if equals.Call(dk, k) then Some v else None
                    ) with
                | Some v -> v
                | None -> notPresent (box k)

        let set k v =
            let h = hash k
            let d : Array<KVP<'K,'V>> = getBucket data h
            if d ==.null then
                count <- count + 1
                version <- version + 1
                setBucket data h (Array(KVP(k, v)))
            else
                match d.Self |> Array.tryFindIndex (fun (KeyValue(dk, _)) -> equals.Call(dk, k)) with
                | Some i ->
                    // the key object stays, like in .NET
                    d.[i] <- KVP(d.[i].Key, v) 
                | None ->
                    count <- count + 1
                    version <- version + 1
                    d.Push(KVP(k, v)) |> ignore
                    
        let add k v =
            let h = hash k
            let d : Array<KVP<'K,'V>> = getBucket data h
            if d ==. null then
                count <- count + 1
                version <- version + 1
                setBucket data h (Array(KVP(k, v)))
            else
                if d.Self |> Array.exists (fun (KeyValue(dk, _)) -> equals.Call(dk, k)) then
                    alreadyAdded()                    
                count <- count + 1
                version <- version + 1
                d.Push(KVP(k, v)) |> ignore
                    
        let remove k =
            let h = hash k 
            let d : Array<KVP<'K,'V>> = getBucket data h
            if d ==. null then
                false
            else
                let r = d.Self |> Array.filter (fun (KeyValue(dk, _)) -> not (equals.Call(dk, k)))
                if r.Length < d.Length then                  
                    count <- count - 1
                    if r.Length = 0 then deleteBucket data h else setBucket data h r.JS
                    true
                else
                    false

        // a duplicate key is an error, like in .NET
        do for x in init do
            add x.Key x.Value

        new () = new Dictionary<'K,'V>([||], genEquals<'K>(), hash)

        [<Name "FromEnumerable">]
        new (collection: seq<KVP<'K,'V>>) =
            new Dictionary<'K,'V>(collection, genEquals<'K>(), hash)

        [<Name "WithComparer">]
        new (collection: seq<KVP<'K,'V>>, comparer: IEqualityComparer<'K>) =
            new Dictionary<'K,'V>(collection, equals comparer, getHashCode comparer)

        // the other overloads only forward, the capacity is not used
        [<Inline>]
        new (capacity: int) = new Dictionary<'K,'V>()

        [<Inline>]
        new (comparer: IEqualityComparer<'K>) =
            new Dictionary<'K,'V>(([||] : KVP<'K,'V>[]) :> seq<_>, comparer)

        [<Inline>]
        new (capacity: int, comparer: IEqualityComparer<'K>) =
            new Dictionary<'K,'V>(([||] : KVP<'K,'V>[]) :> seq<_>, comparer)

        [<Inline>]
        new (dictionary: IDictionary<'K,'V>) =
            new Dictionary<'K,'V>(dictionary :> seq<KVP<'K,'V>>)

        [<Inline>]
        new (dictionary: IDictionary<'K,'V>, comparer: IEqualityComparer<'K>) =
            new Dictionary<'K,'V>(dictionary :> seq<KVP<'K,'V>>, comparer)

        [<Name "DAdd">]
        member this.Add(k: 'K, v: 'V) =
            add k v

        member this.Clear() =
            clearBuckets data
            count <- 0

        /// adds the pair unless the key is already present
        member this.TryAdd(k: 'K, v: 'V) =
            if this.ContainsKey k then false
            else
                add k v
                true

        member this.ContainsKey(k: 'K) =
            let h = hash k
            let d : Array<KVP<'K,'V>> = getBucket data h
            if d ==. null then
                false
            else
                d.Self |> Array.exists (fun (KeyValue(dk, _)) -> 
                    equals.Call(dk, k)
                ) 

        member this.ContainsValue(v: 'V) =
            (As<D<'K,'V>> this) |> Seq.exists (fun (KeyValue(_, x)) -> Unchecked.equals x v)

        member this.Count with [<Inline>] get () = count

        [<Name("Item")>]
        member this.Item
            with get (k: 'K) : 'V = get k
            and set (k: 'K) (v: 'V) = set k v

        [<Name("GetEnumerator")>]
        member this.GetEnumerator() = 
            let same = FuncWithArgs(fun (a: KVP<'K,'V>, b: KVP<'K,'V>) -> a.Key ===. b.Key)
            As<D<'K,'V>.Enumerator> (new BucketsEnumerator<_>(data, same, fun () -> version))
            
        interface System.Collections.IEnumerable with
            [<JavaScript(false)>]
            member this.GetEnumerator() = X<_>            
        
        interface IEnumerable<KeyValuePair<'K,'V>> with
            [<JavaScript(false)>]
            member this.GetEnumerator() = X<_>            

        interface ICollection<KeyValuePair<'K,'V>> with
            member this.IsReadOnly = false
            member this.Count = count  
            member this.Add(p) = this.Add(p.Key, p.Value)
            [<JavaScript(false)>]
            member this.Clear() = ()
            member this.Contains(p) = containsPair (As<D<'K,'V>> this) p
            member this.CopyTo(arr: KeyValuePair<'K,'V>[], index: int) =
                (Seq.toArray this).CopyTo(arr, index)
            member this.Remove(p) = containsPair (As<D<'K,'V>> this) p && this.Remove p.Key

        interface ICollection with
            [<JavaScript(false)>]
            member this.CopyTo(array: System.Array, index: int) = ()
            [<JavaScript(false)>]
            member this.Count = X<int>
            [<JavaScript(false)>]
            member this.IsSynchronized = X<bool>
            [<JavaScript(false)>]
            member this.SyncRoot = X<obj>

        interface IDictionary with
            [<JavaScript(false)>]
            member this.Add(key: obj, value: obj) = ()
            [<JavaScript(false)>]
            member this.Clear() = ()
            [<JavaScript(false)>]
            member this.Contains(key: obj) = X<bool>
            [<JavaScript(false)>]
            member this.GetEnumerator() = X<IDictionaryEnumerator>
            [<JavaScript(false)>]
            member this.Remove(key: obj) = ()
            member this.IsFixedSize = false
            [<JavaScript(false)>]
            member this.IsReadOnly = X<bool>
            [<JavaScript(false)>]
            member this.Item 
                with get key = X<obj>
                and set key value = ()
            [<JavaScript(false)>]
            member this.Keys = X<ICollection>
            [<JavaScript(false)>]
            member this.Values = X<ICollection>

        // The members below are translated by name to the class members.
        // Declaring the interfaces lets dead code elimination keep those
        // members when they are only called through the interface.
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

        [<Name("RemoveKey")>]
        member this.Remove(k: 'K) =
            remove k

        member this.TryGetValue(k: 'K, [<Out>] res : byref<'V>) =
            let h = hash k
            let d : Array<KVP<'K,'V>> = getBucket data h
            if d ==. null then
                false
            else
                let v =
                    d.Self |> Array.tryPick (fun (KeyValue(dk, v)) -> 
                        if equals.Call(dk, k) then Some v else None
                    ) 
                match v with 
                | Some v -> 
                    res <- v
                    true
                | _ -> false

        [<Name("Values")>]
        member this.Values =
            As<D<'K,'V>.ValueCollection>(ValueCollectionProxy(As<D<'K,'V>>this))

        [<Name("Keys")>]
        member this.Keys =
            As<D<'K,'V>.KeyCollection>(KeyCollectionProxy(As<D<'K,'V>>this))

/// System.Collections.Generic.CollectionExtensions (.NET Core 2.0+)
[<Proxy "System.Collections.Generic.CollectionExtensions, netstandard">]
type internal CollectionExtensionsProxy =

    static member GetValueOrDefault<'K, 'V>(dictionary: IReadOnlyDictionary<'K, 'V>, key: 'K, defaultValue: 'V) : 'V =
        // the default value of 'V is not known here, so the variable starts as `defaultValue`
        let mutable res = defaultValue
        if dictionary.TryGetValue(key, &res) then res else defaultValue

    [<Inline>]
    static member GetValueOrDefault<'K, 'V>(dictionary: IReadOnlyDictionary<'K, 'V>, key: 'K) : 'V =
        CollectionExtensionsProxy.GetValueOrDefault(dictionary, key, WebSharper.Utils.defaultOrNull<'V>())

    static member TryAdd<'K, 'V>(dictionary: IDictionary<'K, 'V>, key: 'K, value: 'V) : bool =
        if dictionary.ContainsKey key then false
        else
            dictionary.Add(key, value)
            true
