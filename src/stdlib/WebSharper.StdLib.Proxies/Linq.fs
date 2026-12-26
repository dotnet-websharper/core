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

namespace WebSharper

open System
open System.Linq
open System.Collections
open System.Collections.Generic
open WebSharper.Core
open WebSharper.JavaScript

[<Proxy(typeof<IGrouping<_, _>>)>]
type internal IGroupingProxy<'K, 'T> =
    inherit seq<'T>
    [<Name "Key">]
    abstract Key : 'K

[<JavaScript>]
type internal Grouping<'K, 'T> (k: 'K, v: ResizeArray<'T>) =

    interface seq<'T> with
        member this.GetEnumerator() =
            v.GetEnumerator()

    interface System.Collections.IEnumerable with
        [<JavaScript(false)>]
        member this.GetEnumerator() = X<_>

    interface System.Linq.IGrouping<'K, 'T> with
        member this.Key = k

    [<Inline>]
    member this.AsArray() = As<'T[]> v

[<Proxy(typeof<IOrderedEnumerable<_>>)>]
type internal IOrderedEnumerableProxy<'T> =
    inherit seq<'T>
    [<Name "CreateOrderedEnumerable">]
    abstract CreateOrderedEnumerable<'K>
        : keySelector: Func<'T, 'K>
        * comparer: IComparer<'K>
        * descending: bool
        -> IOrderedEnumerable<'T>

[<JavaScript>]
type internal FsComparer<'T when 'T : comparison>() =
    interface IComparer<'T> with
        member this.Compare(x, y) =
            compare x y

[<JavaScript>]
type internal ProjectionComparer<'T, 'K>(primary: IComparer<'K>, projection: Func<'T, 'K>) =
    interface IComparer<'T> with
        member this.Compare(x, y) =
            primary.Compare(projection.Invoke x, projection.Invoke y)

[<JavaScript>]
type internal CompoundComparer<'T>(primary: IComparer<'T>, secondary: IComparer<'T>) =
    interface IComparer<'T> with
        member this.Compare(x, y) =
            match primary.Compare(x, y) with
            | 0 -> secondary.Compare(x, y)
            | n -> n

[<JavaScript>]
type internal ReverseComparer<'T, 'K>(primary: IComparer<'K>, projection: Func<'T, 'K>) =
    interface IComparer<'T> with
        member this.Compare(x, y) =
            primary.Compare(projection.Invoke y, projection.Invoke x)

[<JavaScript>]
type internal OrderedEnumerable<'T>(source: seq<'T>, primary: IComparer<'T>) =
    interface IOrderedEnumerable<'T> with
        member this.CreateOrderedEnumerable(keySelector, secondary, descending) =
            let secondary =
                if descending then
                    ReverseComparer(secondary, keySelector) :> IComparer<'T>
                else
                    ProjectionComparer(secondary, keySelector) :> IComparer<'T>
            OrderedEnumerable<'T>(source, CompoundComparer(primary, secondary)) :> _
    interface seq<'T> with
        member this.GetEnumerator() =
            let a = Array.ofSeq source
            Array.sortInPlaceWith (fun x y -> primary.Compare(x, y)) a
            (a :> seq<'T>).GetEnumerator()
    interface IEnumerable with
        [<JavaScript(false)>]
        member this.GetEnumerator() = X<_>

[<Proxy(typeof<ILookup<_, _>>)>]
type internal ILookupProxy<'K, 'E> =
    inherit seq<IGrouping<'K, 'E>>
    [<Name "Item">]
    abstract Item : 'K -> seq<'E> with get
    [<Name "Count">]
    abstract Count : int with get
    [<Name "Contains">]
    abstract Contains : 'K -> bool

/// ToLookup's result: the groups in first-occurrence order, an empty sequence for a missing key
[<JavaScript>]
type internal Lookup<'K, 'E>(d: Dictionary<'K, ResizeArray<'E>>) =

    interface seq<IGrouping<'K, 'E>> with
        member this.GetEnumerator() =
            (d |> Seq.map (fun kv -> Grouping(kv.Key, kv.Value) :> IGrouping<_, _>)).GetEnumerator()

    interface IEnumerable with
        [<JavaScript(false)>]
        member this.GetEnumerator() = X<_>

    interface ILookup<'K, 'E> with
        member this.Item with get k = if d.ContainsKey k then d.[k] :> seq<'E> else Seq.empty
        member this.Count = d.Count
        member this.Contains(k) = d.ContainsKey k

type private LinqMacro() =
    inherit Macro()

    override this.TranslateCall(c) = //e, t, m, a, _) =
        let targ = c.Method.Generics.[0]
        WebSharper.Core.Macros.EqualityComparer.GetDefault(c.Compilation, targ)
        |> MacroResult.Map (fun ec ->
            let m' =
                let t =
                    AST.Type.ConcreteType {
                        Generics = [targ]
                        Entity =
                            typedefof<IEqualityComparer<int>>
                            |> AST.Reflection.ReadTypeDefinition
                    }
                let m = c.Method.Entity.Value
                { m with Parameters = m.Parameters @ [t] }
            let m = { c.Method with Entity = Hashed m' }
            AST.Call(c.This, c.DefiningType, c.Method, c.Arguments @ [ec]))

/// Decimals have no proxy here, only in WebSharper.MathJS.Extensions: they are
/// decimal.js objects, so their methods are used.
[<JavaScript>]
module internal LinqDecimals =
    [<Inline "$a.plus($b)">]
    let add (a: decimal) (b: decimal) = X<decimal>

    [<Inline "$a.dividedBy($b)">]
    let divideByInt (a: decimal) (b: int) = X<decimal>

    let sum (zero: decimal) (s: seq<decimal>) =
        Seq.fold add zero s

    let sumNullable (zero: decimal) (s: seq<Nullable<decimal>>) =
        Seq.fold (fun acc (x: Nullable<decimal>) -> if x.HasValue then add acc x.Value else acc) zero s

/// LINQ's empty-sequence errors are InvalidOperationException in .NET
[<JavaScript>]
module internal LinqErrors =
    let noElements () = raise (InvalidOperationException "Sequence contains no elements")
    let nonEmpty (s: seq<'T>) : 'T[] =
        let a = Array.ofSeq s
        if a.Length = 0 then noElements () else a

[<Name "WebSharper.Linq">]
[<Proxy(typeof<System.Linq.Enumerable>)>]
[<JavaScript>]
type private LinqProxy =

    static member Chunk<'T>(source: seq<'T>, size: int) : seq<'T[]> =
        if isNull source then raise (ArgumentNullException("source"))
        if size < 1 then raise (ArgumentOutOfRangeException("size"))
        Seq.chunkBySize size source

    [<Inline>]
    static member Aggregate<'T>(source: seq<'T>, func: Func<'T, 'T, 'T>) : 'T =
        Seq.reduce (fun x y -> func.Invoke(x, y)) source

    [<Inline>]
    static member Aggregate<'T, 'U>(source: seq<'T>, seed: 'U, func: Func<'U, 'T, 'U>) : 'U =
        Seq.fold (fun x y -> func.Invoke(x, y)) seed source

    [<Inline>]
    static member Aggregate<'T, 'U, 'R>(source: seq<'T>, seed: 'U, func: Func<'U, 'T, 'U>, resultSelector: Func<'U, 'R>) : 'R =
        resultSelector.Invoke(Seq.fold (fun x y -> func.Invoke(x, y)) seed source)

    [<Name "AggregateBy">]
    static member AggregateByImpl<'T,'K,'A>(source: seq<'T>, keySelector: Func<'T, 'K>, seedSelector: Func<'K,'A>, func: Func<'A,'T,'A>, keyComparer: IEqualityComparer<'K>) : seq<KeyValuePair<'K,'A>> =
        source.GroupBy(keySelector, keyComparer)
        |> Seq.map (fun g ->
            KeyValuePair(g.Key, As<Grouping<'K, 'T>>(g).AsArray() |> Array.fold (fun x y -> func.Invoke(x, y)) (seedSelector.Invoke(g.Key)))
        )
    
    [<Inline>]
    static member AggregateBy<'T,'K,'A>(source: seq<'T>, keySelector: Func<'T, 'K>, seedSelector: Func<'K,'A>, func: Func<'A,'T,'A>, keyComparer: IEqualityComparer<'K>) : seq<KeyValuePair<'K,'A>> =
        let keyComparer = if isNull keyComparer then EqualityComparer.Default :> IEqualityComparer<'K> else keyComparer
        LinqProxy.AggregateByImpl(source, keySelector, seedSelector, func, keyComparer)

    [<Inline>]
    static member AggregateBy<'T,'K,'A>(source: seq<'T>, keySelector: Func<'T, 'K>, seed: 'A, func: Func<'A,'T,'A>, keyComparer: IEqualityComparer<'K>) : seq<KeyValuePair<'K,'A>> =
        let keyComparer = if isNull keyComparer then EqualityComparer.Default :> IEqualityComparer<'K> else keyComparer
        LinqProxy.AggregateByImpl(source, keySelector, (fun _ -> seed), func, keyComparer)

    [<Inline>]
    static member All<'T>(source: seq<'T>, predicate: Func<'T, bool>) : bool =
        Seq.forall predicate.Invoke source

    [<Inline>]
    static member Any<'T>(source: seq<'T>) : bool =
        not (Seq.isEmpty source)

    [<Inline>]
    static member Any<'T>(source: seq<'T>, predicate: Func<'T, bool>) : bool =
        Seq.exists predicate.Invoke source

    [<Inline>]
    static member AsEnumerable<'T>(source: seq<'T>) : seq<'T> =
        source

    [<Inline>]
    static member Average(source: seq<Nullable<int>>) : Nullable<float> =
        LinqProxy.Average(As<seq<Nullable<float>>> source)

    [<Inline>]
    static member Average(source: seq<Nullable<int64>>) : Nullable<float> =
        LinqProxy.Average(As<seq<Nullable<float>>> source)

    [<Name "AverageNullable">]
    static member Average(source: seq<Nullable<float>>) : Nullable<float> =
        let mutable x = [||]
        use e = source.GetEnumerator()
        while e.MoveNext() do
            if e.Current.HasValue then
                x.JS.Push e.Current.Value |> ignore
        if x.Length = 0 then
            Nullable()
        else
            Nullable(Seq.sum x / float x.Length)

    [<Inline>]
    static member Average(source: seq<float>) : float =
        Seq.average (LinqErrors.nonEmpty source)

    [<Inline>]
    static member Average(source: seq<int64>) : float =
        Seq.average (LinqErrors.nonEmpty (As<seq<float>> source))

    [<Inline>]
    static member Average(source: seq<int>) : float =
        Seq.average (LinqErrors.nonEmpty (As<seq<float>> source))

    [<Name "AverageNullableDecimal">]
    static member Average(source: seq<Nullable<decimal>>) : Nullable<decimal> =
        let mutable sum = Nullable<decimal>()
        let mutable count = 0
        for x in source do
            if x.HasValue then
                sum <- if count = 0 then x else Nullable(LinqDecimals.add sum.Value x.Value)
                count <- count + 1
        if count = 0 then sum else Nullable(LinqDecimals.divideByInt sum.Value count)

    [<Name "AverageDecimal">]
    static member Average(source: seq<decimal>) : decimal =
        let res = LinqProxy.Average(As<seq<Nullable<decimal>>> source)
        if res.HasValue then res.Value else LinqErrors.noElements ()

    [<Inline>]
    static member Average<'T>(source: seq<'T>, selector: Func<'T, Nullable<decimal>>) : Nullable<decimal> =
        LinqProxy.Average (Seq.map selector.Invoke source)

    [<Inline>]
    static member Average<'T>(source: seq<'T>, selector: Func<'T, decimal>) : decimal =
        LinqProxy.Average (Seq.map selector.Invoke source)

    [<Inline>]
    static member Average<'T>(source: seq<'T>, selector: Func<'T, Nullable<int64>>) : Nullable<float> =
        LinqProxy.Average (As<seq<Nullable<float>>> (Seq.map selector.Invoke source))

    [<Inline>]
    static member Average<'T>(source: seq<'T>, selector: Func<'T, int64>) : float =
        Seq.average (As<seq<float>> (Seq.map selector.Invoke source))

    [<Inline>]
    static member Average<'T>(source: seq<'T>, selector: Func<'T, Nullable<int>>) : Nullable<float> =
        LinqProxy.Average (As<seq<Nullable<float>>> (Seq.map selector.Invoke source))

    [<Inline>]
    static member Average<'T>(source: seq<'T>, selector: Func<'T, Nullable<float>>) : Nullable<float> =
        LinqProxy.Average (Seq.map selector.Invoke source)

    [<Inline>]
    static member Average<'T>(source: seq<'T>, selector: Func<'T, float>) : float =
        Seq.average (Seq.map selector.Invoke source)

    [<Inline>]
    static member Average<'T>(source: seq<'T>, selector: Func<'T, int>) : float =
        Seq.average (As<seq<float>> (Seq.map selector.Invoke source))

    [<Inline>]
    static member Cast<'T>(source: IEnumerable) : seq<'T> =
        Seq.cast source

    /// Enumerable.Cast<T> for a T the C# compiler can test (numbers, bool, string, classes), see CodeReader:
    /// each item is checked when enumerated, null passes, and a value of another type throws InvalidCastException
    static member CastChecked(source: obj, test: obj, typeName: string) : obj =
        let test = As<obj -> bool> test
        box (Seq.cast<obj> (As<IEnumerable> source) |> Seq.map (fun x ->
            if x ==. null || test x then x
            else raise (System.InvalidCastException("Unable to cast object to type '" + typeName + "'."))))

    [<Inline>]
    static member Concat<'T>(source: seq<'T>, second: seq<'T>) : seq<'T> =
        Seq.append source second

    [<Inline>]
    static member Contains<'T>(source: seq<'T>, value: 'T) : bool =
        LinqProxy.Contains(source, value, EqualityComparer.Default)

    [<Inline>]
    static member Contains<'T>(source: seq<'T>, value: 'T, comparer: IEqualityComparer<'T>) : bool =
        Seq.exists (fun x -> comparer.Equals(value, x)) source

    [<Inline>]
    static member Count<'T>(source: seq<'T>) : int =
        Seq.length source

    [<Inline>]
    static member Count<'T>(source: seq<'T>, predicate: Func<'T, bool>) : int =
        Seq.length (Seq.filter predicate.Invoke source)

    [<Name "CountBy">]
    static member CountByImpl<'T, 'K>(source: seq<'T>, keySelector: Func<'T, 'K>, keyComparer: IEqualityComparer<'K>) : seq<KeyValuePair<'K, int>> =
        source.GroupBy(keySelector, keyComparer)
        |> Seq.map (fun g ->
            KeyValuePair(g.Key, As<Grouping<'K, 'T>>(g).AsArray().Length)
        )

    [<Inline>]
    static member CountBy<'T, 'K>(source: seq<'T>, keySelector: Func<'T, 'K>, keyComparer: IEqualityComparer<'K>) : seq<KeyValuePair<'K, int>> =
        let keyComparer = if isNull keyComparer then EqualityComparer.Default :> IEqualityComparer<'K> else keyComparer
        LinqProxy.CountByImpl(source, keySelector, keyComparer)

    [<Inline>]
    static member DefaultIfEmpty<'T>(source: seq<'T>) : seq<'T> =
        LinqProxy.DefaultIfEmpty(source, Unchecked.defaultof<'T>)

    static member DefaultIfEmpty<'T>(source: seq<'T>, defaultValue: 'T) : seq<'T> =
        if Seq.isEmpty source then
            Seq.singleton defaultValue
        else source

    [<Inline>]
    static member Distinct<'T>(source: seq<'T>) : seq<'T> =
        LinqProxy.Distinct(source, EqualityComparer.Default)

    static member Distinct<'T>(source: seq<'T>, comparer: IEqualityComparer<'T>) : seq<'T> =
        seq {
            use e = source.GetEnumerator()
            let tbl = HashSet(comparer)
            while e.MoveNext() do
                if tbl.Add(e.Current) then
                    yield e.Current
        }

    [<Inline>]
    static member ElementAt<'T>(source: seq<'T>, index: int): 'T =
        Seq.item index source

    [<Inline>]
    static member ElementAtOrDefault<'T>(source: seq<'T>, index: int) =
        LinqProxy.JSElementAtOrDefault(source, index, Unchecked.defaultof<'T>)

    [<Name "ElementAtOrDefault">]
    static member JSElementAtOrDefault<'T>(source: seq<'T>, index: int, defaultValue: 'T) : 'T =
        try Seq.item index source
        with _ -> defaultValue

    [<Inline>]
    static member Empty<'T>() : seq<'T> =
        Seq.empty

    [<Inline>]
    static member Except<'T>(source: seq<'T>, second: seq<'T>) : seq<'T> =
        LinqProxy.Except(source, second, EqualityComparer.Default)

    static member Except<'T>(source: seq<'T>, second: seq<'T>, comparer: IEqualityComparer<'T>) : seq<'T> =
        let tbl = HashSet(source, comparer)
        for x in second do tbl.Remove(x) |> ignore
        tbl :> _

    static member First<'T>(source: seq<'T>) : 'T =
        use e = source.GetEnumerator()
        if e.MoveNext() then e.Current else LinqErrors.noElements ()

    [<Inline>]
    static member First<'T>(source: seq<'T>, predicate: Func<'T, bool>) : 'T =
        Seq.find predicate.Invoke source

    [<Inline>]
    static member FirstOrDefault<'T>(source: seq<'T>) : 'T =
        LinqProxy.JSFirstOrDefault(source, Unchecked.defaultof<'T>)

    [<Name "FirstOrDefault">]
    static member JSFirstOrDefault<'T>(source: seq<'T>, defaultValue: 'T) : 'T =
        use e = source.GetEnumerator()
        if e.MoveNext() then e.Current else defaultValue

    [<Inline>]
    static member FirstOrDefault<'T>(source: seq<'T>, predicate: Func<'T, bool>) : 'T =
        LinqProxy.JSFirstOrDefault(source, predicate, Unchecked.defaultof<'T>)

    [<Name "FirstOrDefaultWhere">]
    static member JSFirstOrDefault<'T>(source: seq<'T>, predicate: Func<'T, bool>, defaultValue: 'T) : 'T =
        match Seq.tryFind predicate.Invoke source with
        | Some x -> x
        | None -> defaultValue

    [<Inline>]
    static member GroupBy<'T, 'K when 'K : equality>(source: seq<'T>, keySelector: Func<'T, 'K>) : seq<IGrouping<'K, 'T>> =
        LinqProxy.GroupBy(source, keySelector, EqualityComparer.Default)

    [<Inline>]
    static member GroupBy<'T, 'K when 'K : equality>(source: seq<'T>, keySelector: Func<'T, 'K>, comparer: IEqualityComparer<'K>) : seq<IGrouping<'K, 'T>> =
        LinqProxy.GroupBy(source, keySelector, (fun x -> x), comparer)

    [<Inline>]
    static member GroupBy<'T, 'K, 'R when 'K : equality>(source: seq<'T>, keySelector: Func<'T, 'K>, resultSelector: Func<'K, seq<'T>, 'R>) : seq<'R> =
        LinqProxy.GroupBy(source, keySelector, resultSelector, EqualityComparer.Default)

    [<Inline>]
    static member GroupBy<'T, 'K, 'E when 'K : equality>(source: seq<'T>, keySelector: Func<'T, 'K>, elementSelector: Func<'T, 'E>) : seq<IGrouping<'K, 'E>> =
        LinqProxy.GroupBy(source, keySelector, elementSelector, EqualityComparer.Default)

    static member GroupBy<'T, 'K, 'E when 'K : equality>(source: seq<'T>, keySelector: Func<'T, 'K>, elementSelector: Func<'T, 'E>, comparer: IEqualityComparer<'K>) : seq<IGrouping<'K, 'E>> =
        Seq.delay (fun () ->
            // Using an array instead of a seq is important here: the returned groupings
            // use a ResizeArray that is filled here, so this enumeration must be finished
            // before the user can enumerate any of the groupings.
            [|
                let t = Dictionary<'K, ResizeArray<'E>>(comparer)
                for x in source do
                    let k = keySelector.Invoke x
                    let e = elementSelector.Invoke x
                    match t.TryGetValue k with
                    | true, a -> a.Add(e)
                    | false, _ ->
                        let a = ResizeArray<'E>()
                        a.Add(e)
                        t.[k] <- a
                        yield Grouping(k, a) :> IGrouping<_,_>
            |] :> _
        )

    [<Inline>]
    static member GroupBy<'T, 'K, 'R when 'K : equality>(source: seq<'T>, keySelector: Func<'T, 'K>, resultSelector: Func<'K, seq<'T>, 'R>, comparer: IEqualityComparer<'K>) : seq<'R> =
        LinqProxy.GroupBy(source, keySelector, (fun x -> x), resultSelector, comparer)

    [<Inline>]
    static member GroupBy<'T, 'K, 'E, 'R when 'K : equality>(source: seq<'T>, keySelector: Func<'T, 'K>, elementSelector: Func<'T, 'E>, resultSelector: Func<'K, seq<'E>, 'R>) : seq<'R> =
        LinqProxy.GroupBy(source, keySelector, elementSelector, resultSelector, EqualityComparer.Default)

    [<Name "GroupByResult">]
    static member GroupBy<'T, 'K, 'E, 'R when 'K : equality>(source: seq<'T>, keySelector: Func<'T, 'K>, elementSelector: Func<'T, 'E>, resultSelector: Func<'K, seq<'E>, 'R>, comparer: IEqualityComparer<'K>) : seq<'R> =
        LinqProxy.GroupBy(source, keySelector, elementSelector, comparer)
        |> Seq.map (fun g -> resultSelector.Invoke(g.Key, g))

    [<Inline>]
    static member GroupJoin<'O, 'I, 'K, 'R>(outer: seq<'O>, inner: seq<'I>, outerKeySelector: Func<'O, 'K>, innerKeySelector: Func<'I, 'K>, resultSelector: Func<'O, seq<'I>, 'R>) : seq<'R> =
        LinqProxy.GroupJoin(outer, inner, outerKeySelector, innerKeySelector, resultSelector, EqualityComparer.Default)

    static member GroupJoin<'O, 'I, 'K, 'R>(outer: seq<'O>, inner: seq<'I>, outerKeySelector: Func<'O, 'K>, innerKeySelector: Func<'I, 'K>, resultSelector: Func<'O, seq<'I>, 'R>, comparer: IEqualityComparer<'K>) : seq<'R> =
        Seq.delay (fun () ->
            let t = Dictionary<'K, 'O * ResizeArray<'I>>(comparer)
            let a = [|
                for o in outer do
                    let k = outerKeySelector.Invoke o
                    match t.TryGetValue k with
                    | true, _ -> ()
                    | false, _ ->
                        let pair = (o, ResizeArray())
                        t.Add(k, pair)
                        yield pair
            |]
            for i in inner do
                let k = innerKeySelector.Invoke i
                match t.TryGetValue k with
                | true, (_, a) -> a.Add(i)
                | false, _ -> ()
            a |> Array.iteri (fun i (o, is) ->
                a.[i] <- As (resultSelector.Invoke(o, is)))
            As a
        )

    [<Inline>]
    static member Index<'T>(source: seq<'T>) : seq<struct (int * 'T)> =
        source |> Seq.mapi (fun i x -> struct (i, x))

    [<Inline>]
    static member InfiniteSequence<'T when 'T :> System.Numerics.INumber<'T>>(start: 'T, step: 'T) : seq<'T> =
        Seq.unfold (fun s -> Some (s, s + step)) start

    [<Inline>]
    static member Intersect<'T>(source: seq<'T>, second: seq<'T>) : seq<'T> =
        LinqProxy.Intersect(source, second, EqualityComparer.Default)

    static member Intersect<'T>(source: seq<'T>, second: seq<'T>, comparer: IEqualityComparer<'T>) : seq<'T> =
        // in the order of the first sequence, like .NET
        seq {
            let t2 = HashSet(second, comparer)
            for x in source do
                if t2.Remove(x) then
                    yield x
        }

    [<Inline>]
    static member Join<'O, 'I, 'K, 'R>(outer: seq<'O>, inner: seq<'I>, outerKeySelector: Func<'O, 'K>, innerKeySelector: Func<'I, 'K>, resultSelector: Func<'O, 'I, 'R>) : IEnumerable<'R> =
        LinqProxy.Join(outer, inner, outerKeySelector, innerKeySelector, resultSelector, EqualityComparer.Default)

    static member Join<'O, 'I, 'K, 'R>(outer: seq<'O>, inner: seq<'I>, outerKeySelector: Func<'O, 'K>, innerKeySelector: Func<'I, 'K>, resultSelector: Func<'O, 'I, 'R>, comparer: IEqualityComparer<'K>) : IEnumerable<'R> =
        Seq.delay (fun () ->
            let t = Dictionary<'K, 'O * ResizeArray<'I>>(comparer)
            let a = [|
                for o in outer do
                    let k = outerKeySelector.Invoke o
                    match t.TryGetValue k with
                    | true, _ -> ()
                    | false, _ ->
                        let pair = (o, ResizeArray())
                        t.Add(k, pair)
                        yield pair
            |]
            for i in inner do
                let k = innerKeySelector.Invoke i
                match t.TryGetValue k with
                | true, (_, a) -> a.Add(i)
                | false, _ -> ()
            [|
                for (o, is) in a do
                    for i in is do
                        yield resultSelector.Invoke(o, i)
            |] :> _
        )

    static member Last<'T>(source: seq<'T>) : 'T =
        let a = LinqErrors.nonEmpty source
        a.[a.Length - 1]

    static member LastPred(source: seq<'T>, predicate: Func<'T, bool>) : option<'T> =
        (None, source)
        ||> Seq.fold (fun acc elt ->
            if predicate.Invoke elt then Some elt else acc)

    [<Name "LastWhere">]
    static member Last<'T>(source: seq<'T>, predicate: Func<'T, bool>) : 'T =
        match LinqProxy.LastPred(source, predicate) with
        | Some x -> x
        | None -> invalidOp "Sequence contains no matching element"

    [<Inline>]
    static member LastOrDefault<'T>(source: seq<'T>) : 'T =
        Enumerable.LastOrDefault(source, fun _ -> true)

    [<Inline>]
    static member LastOrDefault<'T>(source: seq<'T>, predicate: Func<'T, bool>) : 'T =
        LinqProxy.JSLastOrDefault(source, predicate, Unchecked.defaultof<'T>)

    [<Name "LastOrDefault">]
    static member JSLastOrDefault<'T>(source: seq<'T>, predicate: Func<'T, bool>, defaultValue: 'T) : 'T =
        match LinqProxy.LastPred(source, predicate) with
        | Some x -> x
        | None -> defaultValue

    [<Inline>]
    static member LongCount<'T>(source: seq<'T>) : int64 =
        int64 (Enumerable.Count(source))

    [<Inline>]
    static member LongCount<'T>(source: seq<'T>, predicate: Func<'T, bool>) : int64 =
        int64 (Enumerable.Count(source, predicate))

    [<Inline>]
    static member Max(source: seq<Nullable<int>>) : Nullable<int> =
        As(LinqProxy.Max(As<seq<Nullable<float>>> source))

    [<Inline>]
    static member Max(source: seq<float>) : float =
        Seq.max (LinqErrors.nonEmpty source)

    [<Inline>]
    static member Max(source: seq<Nullable<int64>>) : Nullable<int64> =
        As(LinqProxy.Max(As<seq<Nullable<float>>> source))

    [<Inline>]
    static member Max(source: seq<int64>) : int64 =
        Seq.max (LinqErrors.nonEmpty source)

    [<Name "MaxNullable">]
    static member Max(source: seq<Nullable<float>>) : Nullable<float> =
        let s = source |> Seq.choose (fun x -> if x.HasValue then Some x.Value else None)
        if Seq.isEmpty s then Nullable() else Nullable(Seq.max s)

    [<Inline>]
    static member Max(source: seq<int>) : int =
        Seq.max (LinqErrors.nonEmpty source)

    [<Inline>]
    static member Max<'T when 'T : comparison>(source: seq<'T>) : 'T =
        Seq.max (LinqErrors.nonEmpty source)

    [<Name "MaxNullableDecimal">]
    static member Max(source: seq<Nullable<decimal>>) : Nullable<decimal> =
        let s = source |> Seq.choose (fun x -> if x.HasValue then Some x.Value else None)
        if Seq.isEmpty s then Nullable() else Nullable(Seq.max s)

    [<Inline>]
    static member Max(source: seq<decimal>) : decimal =
        Seq.max (LinqErrors.nonEmpty source)

    [<Inline>]
    static member Max<'T>(source: seq<'T>, selector: Func<'T, Nullable<decimal>>) : Nullable<decimal> =
        LinqProxy.Max(Seq.map selector.Invoke source)

    [<Inline>]
    static member Max<'T>(source: seq<'T>, selector: Func<'T, decimal>) : decimal =
        LinqProxy.Max(Seq.map selector.Invoke source)

    [<Inline>]
    static member Max<'T>(source: seq<'T>, selector: Func<'T, int64>) : int64 =
        LinqProxy.Max(Seq.map selector.Invoke source)

    [<Inline>]
    static member Max<'T>(source: seq<'T>, selector: Func<'T, float>) : float =
        LinqProxy.Max(Seq.map selector.Invoke source)

    [<Inline>]
    static member Max<'T>(source: seq<'T>, selector: Func<'T, Nullable<float>>) : Nullable<float> =
        LinqProxy.Max(Seq.map selector.Invoke source)

    [<Inline>]
    static member Max<'T>(source: seq<'T>, selector: Func<'T, Nullable<int64>>) : Nullable<int64> =
        LinqProxy.Max(Seq.map selector.Invoke source)

    [<Inline>]
    static member Max<'T>(source: seq<'T>, selector: Func<'T, Nullable<int>>) : Nullable<int> =
        LinqProxy.Max(Seq.map selector.Invoke source)

    [<Inline>]
    static member Max<'T>(source: seq<'T>, selector: Func<'T, int>) : int =
        LinqProxy.Max(Seq.map selector.Invoke source)

    [<Inline>]
    static member Max<'T, 'R when 'R : comparison>(source: seq<'T>, selector: Func<'T, 'R>) : 'R =
        LinqProxy.Max(Seq.map selector.Invoke source)

    [<Inline>]
    static member Min(source: seq<Nullable<int>>) : Nullable<int> =
        As(LinqProxy.Min(As<seq<Nullable<float>>> source))

    [<Inline>]
    static member Min(source: seq<float>) : float =
        Seq.min (LinqErrors.nonEmpty source)

    [<Inline>]
    static member Min(source: seq<Nullable<int64>>) : Nullable<int64> =
        As(LinqProxy.Min(As<seq<Nullable<float>>> source))

    [<Inline>]
    static member Min(source: seq<int64>) : int64 =
        Seq.min (LinqErrors.nonEmpty source)

    [<Name "MinNullable">]
    static member Min(source: seq<Nullable<float>>) : Nullable<float> =
        let s = source |> Seq.choose (fun x -> if x.HasValue then Some x.Value else None)
        if Seq.isEmpty s then Nullable() else Nullable(Seq.min s)

    [<Inline>]
    static member Min(source: seq<int>) : int =
        Seq.min (LinqErrors.nonEmpty source)

    [<Inline>]
    static member Min<'T when 'T : comparison>(source: seq<'T>) : 'T =
        Seq.min (LinqErrors.nonEmpty source)

    [<Name "MinNullableDecimal">]
    static member Min(source: seq<Nullable<decimal>>) : Nullable<decimal> =
        let s = source |> Seq.choose (fun x -> if x.HasValue then Some x.Value else None)
        if Seq.isEmpty s then Nullable() else Nullable(Seq.min s)

    [<Inline>]
    static member Min(source: seq<decimal>) : decimal =
        Seq.min (LinqErrors.nonEmpty source)

    [<Inline>]
    static member Min<'T>(source: seq<'T>, selector: Func<'T, Nullable<decimal>>) : Nullable<decimal> =
        LinqProxy.Min(Seq.map selector.Invoke source)

    [<Inline>]
    static member Min<'T>(source: seq<'T>, selector: Func<'T, decimal>) : decimal =
        LinqProxy.Min(Seq.map selector.Invoke source)

    [<Inline>]
    static member Min<'T>(source: seq<'T>, selector: Func<'T, int64>) : int64 =
        LinqProxy.Min(Seq.map selector.Invoke source)

    [<Inline>]
    static member Min<'T>(source: seq<'T>, selector: Func<'T, float>) : float =
        LinqProxy.Min(Seq.map selector.Invoke source)

    [<Inline>]
    static member Min<'T>(source: seq<'T>, selector: Func<'T, Nullable<float>>) : Nullable<float> =
        LinqProxy.Min(Seq.map selector.Invoke source)

    [<Inline>]
    static member Min<'T>(source: seq<'T>, selector: Func<'T, Nullable<int64>>) : Nullable<int64> =
        LinqProxy.Min(Seq.map selector.Invoke source)

    [<Inline>]
    static member Min<'T>(source: seq<'T>, selector: Func<'T, Nullable<int>>) : Nullable<int> =
        LinqProxy.Min(Seq.map selector.Invoke source)

    [<Inline>]
    static member Min<'T>(source: seq<'T>, selector: Func<'T, int>) : int =
        LinqProxy.Min(Seq.map selector.Invoke source)

    [<Inline>]
    static member Min<'T, 'R when 'R : comparison>(source: seq<'T>, selector: Func<'T, 'R>) : 'R =
        LinqProxy.Min(Seq.map selector.Invoke source)

    [<Inline>]
    static member OfType<'T>(source: IEnumerable) : seq<'T> =
        // a type test on 'T: needs the type argument, resolved where OfType is inlined
        Seq.cast<obj> source |> Seq.filter (fun x -> x :? 'T) |> Seq.cast<'T>

    [<Inline>]
    static member OrderBy<'T, 'K>(source: seq<'T>, keySelector: Func<'T, 'K>) : IOrderedEnumerable<'T> =
        LinqProxy.OrderBy(source, keySelector, Comparer<'K>.Default)

    static member OrderBy<'T, 'K>(source: seq<'T>, keySelector: Func<'T, 'K>, comparer: IComparer<'K>) : IOrderedEnumerable<'T> =
        OrderedEnumerable(source, ProjectionComparer(comparer, keySelector)) :> _

    [<Inline>]
    static member OrderByDescending<'T, 'K>(source: seq<'T>, keySelector: Func<'T, 'K>) : IOrderedEnumerable<'T> =
        LinqProxy.OrderByDescending(source, keySelector, Comparer<'K>.Default)

    static member OrderByDescending<'T, 'K>(source: seq<'T>, keySelector: Func<'T, 'K>, comparer: IComparer<'K>) : IOrderedEnumerable<'T> =
        OrderedEnumerable(source, ReverseComparer(comparer, keySelector)) :> _

    static member Range(start: int, count: int) : seq<int> =
        if count < 0 then raise (ArgumentOutOfRangeException("count"))
        Seq.init count ((+) start)

    static member Repeat<'T>(element: 'T, count: int) : seq<'T> =
        Seq.init count (fun _ -> element)

    static member Reverse<'T>(source: seq<'T>) : seq<'T> =
        Array.rev (Array.ofSeq source) :> _

    [<Inline>]
    static member Reverse<'T>(source: 'T[]) : seq<'T> =
        Array.rev source :> _

    [<Name "SelectIndexed">]
    static member Select<'T, 'R>(source: seq<'T>, selector: Func<'T, int, 'R>) : seq<'R> =
        Seq.mapi (fun i x -> selector.Invoke(x, i)) source

    [<Inline>]
    static member Select<'T, 'R>(source: seq<'T>, selector: Func<'T, 'R>) : seq<'R> =
        Seq.map selector.Invoke source

    [<Name "SelectManyIndexed">]
    static member SelectMany<'T, 'R>(source: seq<'T>, selector: Func<'T, int, seq<'R>>) : seq<'R> =
        Seq.mapi (fun i x -> selector.Invoke(x, i)) source |> Seq.concat

    [<Inline>]
    static member SelectMany<'T, 'R>(source: seq<'T>, selector: Func<'T, seq<'R>>) : seq<'R> =
        Seq.collect selector.Invoke source

    static member SelectMany<'T, 'C, 'R>(source: seq<'T>, selector: Func<'T, seq<'C>>, collectionSelector: Func<'T, 'C, 'R>) : seq<'R> =
        source
        |> Seq.map (fun t -> t, selector.Invoke t)
        |> Seq.collect (fun (t, cs) ->
            cs |> Seq.map (fun c -> collectionSelector.Invoke(t, c)))

    [<Inline>]
    static member SelectMany<'T, 'C, 'R>(source: seq<'T>, selector: Func<'T, int, seq<'C>>, collectionSelector: Func<'T, 'C, 'R>) : seq<'R> =
        LinqProxy.SelectMany(source, Func<'T, int, seq<'R>>(fun t i ->
            Seq.map (fun c -> collectionSelector.Invoke(t, c)) (selector.Invoke(t, i))))

    [<Inline>]
    static member Sequence<'T when 'T :> System.Numerics.INumber<'T> and 'T: comparison>(start: 'T, endInclusive: 'T, step: 'T) : seq<'T> =
        seq { start .. step .. endInclusive }

    [<Inline>]
    static member SequenceEqual<'T>(source: seq<'T>, second: seq<'T>) : bool =
        LinqProxy.SequenceEqualImpl(source, second, EqualityComparer.Default)

    [<Name "SequenceEqual">]
    static member SequenceEqualImpl<'T>(source: seq<'T>, second: seq<'T>, comparer: IEqualityComparer<'T>) : bool =
        use e1 = source.GetEnumerator()
        use e2 = second.GetEnumerator()
        let rec go() =
            if e1.MoveNext() then
                e2.MoveNext() && comparer.Equals(e1.Current, e2.Current) && go()
            else
                not (e2.MoveNext())
        go()

    [<Inline>]
    static member SequenceEqual<'T>(source: seq<'T>, second: seq<'T>, comparer: IEqualityComparer<'T>) : bool =
        let comparer = if isNull comparer then EqualityComparer.Default :> IEqualityComparer<'T> else comparer
        LinqProxy.SequenceEqualImpl(source, second, comparer)

    static member Single<'T>(source: seq<'T>) : 'T =
        use e = source.GetEnumerator()
        if not (e.MoveNext()) then LinqErrors.noElements () else
        let x = e.Current
        if e.MoveNext() then raise (InvalidOperationException "Sequence contains more than one element") else x

    [<Name "SingleWhere">]
    static member Single<'T>(source: seq<'T>, predicate: Func<'T, bool>) : 'T =
        let x =
            (None, source)
            ||> Seq.fold (fun state cur ->
                if predicate.Invoke cur then
                    if state.IsSome then
                        invalidOp "Sequence contains more than one matching element"
                    else Some cur
                else state
            )
        match x with
        | None -> invalidOp "Sequence contains no elements"
        | Some x -> x

    [<Inline>]
    static member SingleOrDefault<'T>(source: seq<'T>) : 'T =
        LinqProxy.SingleOrDefault(source, fun _ -> true)

    [<Inline>]
    static member SingleOrDefault<'T>(source: seq<'T>, predicate: Func<'T, bool>) : 'T =
        LinqProxy.JSSingleOrDefault(source, predicate, Unchecked.defaultof<'T>)

    [<Name "SingleOrDefault">]
    static member JSSingleOrDefault<'T>(source: seq<'T>, predicate: Func<'T, bool>, defaultValue: 'T) : 'T =
        use e = source.GetEnumerator()
        let mutable found = None
        while e.MoveNext() do
            if predicate.Invoke e.Current then
                match found with
                | None -> found <- Some e.Current
                | Some _ -> invalidOp "Sequence contains more than one element"
        match found with
        | Some x -> x
        | None -> defaultValue

    static member Skip<'T>(source: seq<'T>, count: int) : seq<'T> =
        seq {
            use e = source.GetEnumerator()
            let mutable i = 0
            while i < count && e.MoveNext() do i <- i + 1
            while e.MoveNext() do yield e.Current
        }

    [<Name "SkipWhileIndexed">]
    static member SkipWhile<'T>(source: seq<'T>, predicate: Func<'T, int, bool>) : seq<'T> =
        seq {
            use e = source.GetEnumerator()
            let mutable i = 0
            let mutable predWasTrue = true
            while predWasTrue && e.MoveNext() do
                if predicate.Invoke(e.Current, i) then
                    i <- i + 1
                else
                    predWasTrue <- false
            if not predWasTrue then
                yield e.Current
                while e.MoveNext() do yield e.Current
        }

    static member SkipWhile<'T>(source: seq<'T>, predicate: Func<'T, bool>) : seq<'T> =
        seq {
            use e = source.GetEnumerator()
            let mutable predWasTrue = true
            while predWasTrue && e.MoveNext() do
                if not (predicate.Invoke e.Current) then
                    predWasTrue <- false
            if not predWasTrue then
                yield e.Current
                while e.MoveNext() do yield e.Current
        }

    /// checked like .NET: OverflowException when the sum leaves the Int64 range
    [<Name "SumInt64">]
    static member Sum(source: seq<int64>) : int64 =
        let s = Seq.sum source
        if JS.Inline("$0 > 9223372036854775807n || $0 < -9223372036854775808n", s) then
            raise (System.OverflowException("Arithmetic operation resulted in an overflow."))
        s

    [<Inline>]
    static member Sum(source: seq<Nullable<int64>>) : Nullable<int64> =
        As(LinqProxy.Sum(As<seq<Nullable<float>>> source))

    [<Inline>]
    static member Sum(source: seq<float>) : float =
        Seq.sum source

    [<Name "SumNullable">]
    static member Sum(source: seq<Nullable<float>>) : Nullable<float> =
        let s = source |> Seq.choose (fun x -> if x.HasValue then Some x.Value else None)
        if Seq.isEmpty s then Nullable() else Nullable(Seq.sum s)

    [<Inline>]
    static member Sum(source: seq<Nullable<int>>) : Nullable<int> =
        As(LinqProxy.Sum(As<seq<Nullable<float>>> source))

    /// checked like .NET: OverflowException when the sum leaves the Int32 range
    static member Sum(source: seq<int>) : int =
        let s = Seq.fold (fun (acc: float) (x: int) -> acc + float x) 0.0 source
        if s > 2147483647.0 || s < -2147483648.0 then
            raise (System.OverflowException("Arithmetic operation resulted in an overflow."))
        As<int> s

    [<Inline>]
    static member Sum(source: seq<decimal>) : decimal =
        LinqDecimals.sum LanguagePrimitives.GenericZero<decimal> source

    /// nulls are skipped, the sum of no items is 0
    [<Inline>]
    static member Sum(source: seq<Nullable<decimal>>) : Nullable<decimal> =
        Nullable(LinqDecimals.sumNullable LanguagePrimitives.GenericZero<decimal> source)

    [<Inline>]
    static member Sum<'T>(source: seq<'T>, selector: Func<'T, decimal>) : decimal =
        LinqDecimals.sum LanguagePrimitives.GenericZero<decimal> (Seq.map selector.Invoke source)

    [<Inline>]
    static member Sum<'T>(source: seq<'T>, selector: Func<'T, Nullable<decimal>>) : Nullable<decimal> =
        Nullable(LinqDecimals.sumNullable LanguagePrimitives.GenericZero<decimal> (Seq.map selector.Invoke source))

    [<Inline>]
    static member Sum<'T>(source: seq<'T>, selector: Func<'T, int64>) : int64 =
        LinqProxy.Sum(Seq.map selector.Invoke source)

    [<Inline>]
    static member Sum<'T>(source: seq<'T>, selector: Func<'T, float>) : float =
        LinqProxy.Sum(Seq.map selector.Invoke source)

    [<Inline>]
    static member Sum<'T>(source: seq<'T>, selector: Func<'T, Nullable<float>>) : Nullable<float> =
        LinqProxy.Sum(Seq.map selector.Invoke source)

    [<Inline>]
    static member Sum<'T>(source: seq<'T>, selector: Func<'T, Nullable<int64>>) : Nullable<int64> =
        LinqProxy.Sum(Seq.map selector.Invoke source)

    [<Inline>]
    static member Sum<'T>(source: seq<'T>, selector: Func<'T, Nullable<int>>) : Nullable<int> =
        LinqProxy.Sum(Seq.map selector.Invoke source)

    [<Inline>]
    static member Sum<'T>(source: seq<'T>, selector: Func<'T, int>) : int =
        LinqProxy.Sum(Seq.map selector.Invoke source)

    /// Take(Range): the items in the range, clamped to the sequence like .NET (never throws)
    [<Name "TakeRange">]
    static member Take<'T>(source: seq<'T>, range: Range) : seq<'T> =
        Seq.delay (fun () ->
            let a = Array.ofSeq source
            let n = a.Length
            let clamp i = if i < 0 then 0 elif i > n then n else i
            let st = clamp (if range.Start.IsFromEnd then n - range.Start.Value else range.Start.Value)
            let en = clamp (if range.End.IsFromEnd then n - range.End.Value else range.End.Value)
            if en <= st then Seq.empty else Array.sub a st (en - st) :> seq<'T>)

    [<Inline>]
    static member ToLookup<'T, 'K when 'K : equality>(source: seq<'T>, keySelector: Func<'T, 'K>) : ILookup<'K, 'T> =
        LinqProxy.ToLookup(source, keySelector, (fun x -> x), EqualityComparer.Default)

    [<Inline>]
    static member ToLookup<'T, 'K when 'K : equality>(source: seq<'T>, keySelector: Func<'T, 'K>, comparer: IEqualityComparer<'K>) : ILookup<'K, 'T> =
        LinqProxy.ToLookup(source, keySelector, (fun x -> x), comparer)

    [<Inline>]
    static member ToLookup<'T, 'K, 'E when 'K : equality>(source: seq<'T>, keySelector: Func<'T, 'K>, elementSelector: Func<'T, 'E>) : ILookup<'K, 'E> =
        LinqProxy.ToLookup(source, keySelector, elementSelector, EqualityComparer.Default)

    static member ToLookup<'T, 'K, 'E when 'K : equality>(source: seq<'T>, keySelector: Func<'T, 'K>, elementSelector: Func<'T, 'E>, comparer: IEqualityComparer<'K>) : ILookup<'K, 'E> =
        let d = Dictionary<'K, ResizeArray<'E>>(comparer)
        for x in source do
            let k = keySelector.Invoke x
            let e = elementSelector.Invoke x
            if d.ContainsKey k then d.[k].Add e else d.[k] <- ResizeArray [| e |]
        Lookup(d) :> ILookup<'K, 'E>

    static member Take<'T>(source: seq<'T>, count: int) =
        seq {
            use e = source.GetEnumerator()
            let mutable i = 0
            while i < count && e.MoveNext() do
                i <- i + 1
                yield e.Current
        }

    [<Name "TakeWhileIndexed">]
    static member TakeWhile<'T>(source: seq<'T>, predicate: Func<'T, int, bool>) : seq<'T> =
        seq {
            use e = source.GetEnumerator()
            let mutable i = 0
            while e.MoveNext() && predicate.Invoke(e.Current, i) do
                i <- i + 1
                yield e.Current
        }

    static member TakeWhile<'T>(source: seq<'T>, predicate: Func<'T, bool>) : seq<'T> =
        seq {
            use e = source.GetEnumerator()
            while e.MoveNext() && predicate.Invoke(e.Current) do
                yield e.Current
        }

    [<Inline>]
    static member ThenBy<'T, 'K>(source: IOrderedEnumerable<'T>, keySelector: Func<'T, 'K>) : IOrderedEnumerable<'T> =
        source.CreateOrderedEnumerable(keySelector, Comparer<_>.Default, false)

    [<Inline>]
    static member ThenBy<'T, 'K>(source: IOrderedEnumerable<'T>, keySelector: Func<'T, 'K>, comparer: IComparer<'K>) : IOrderedEnumerable<'T> =
        source.CreateOrderedEnumerable(keySelector, comparer, false)

    [<Inline>]
    static member ThenByDescending<'T, 'K>(source: IOrderedEnumerable<'T>, keySelector: Func<'T, 'K>) : IOrderedEnumerable<'T> =
        source.CreateOrderedEnumerable(keySelector, Comparer<_>.Default, true)

    [<Inline>]
    static member ThenByDescending<'T, 'K>(source: IOrderedEnumerable<'T>, keySelector: Func<'T, 'K>, comparer: IComparer<'K>) : IOrderedEnumerable<'T> =
        source.CreateOrderedEnumerable(keySelector, comparer, true)

    [<Inline>]
    static member ToArray<'T>(source: seq<'T>) : 'T[] =
        Seq.toArray source

    [<Inline>]
    static member ToDictionary<'T, 'K> (source: seq<'T>, keySelector: Func<'T, 'K>) : Dictionary<'K, 'T> =
        LinqProxy.ToDictionary(source, keySelector, (fun x -> x), EqualityComparer.Default)

    [<Inline>]
    static member ToDictionary<'T, 'K> (source: seq<'T>, keySelector: Func<'T, 'K>, comparer: IEqualityComparer<'K>) : Dictionary<'K, 'T> =
        LinqProxy.ToDictionary(source, keySelector, (fun x -> x), comparer)

    [<Inline>]
    static member ToDictionary<'T, 'K, 'E> (source: seq<'T>, keySelector: Func<'T, 'K>, elementSelector: Func<'T, 'E>) : Dictionary<'K, 'E> =
        LinqProxy.ToDictionary(source, keySelector, elementSelector, EqualityComparer.Default)

    static member ToDictionary<'T, 'K, 'E> (source: seq<'T>, keySelector: Func<'T, 'K>, elementSelector: Func<'T, 'E>, comparer: IEqualityComparer<'K>) : Dictionary<'K, 'E> =
        let d = Dictionary(comparer)
        Seq.iter (fun x -> d.Add(keySelector.Invoke x, elementSelector.Invoke x)) source
        d

    [<Inline>]
    static member ToList<'T>(source: seq<'T>) : List<'T> =
        List<'T>(source)

    //[<Macro(typeof<LinqMacro>)>]
//    static member ToLookup<'T, 'K>(this: seq<'T>, keySelector: Func<'T, 'K>) : ILookup<'K, 'T> =
//        Lookup<'K, 'T, 'T>(this, keySelector, Func<'T,'T>(id), EqualityComparer<'K>.Default) :> _

//    [<Inline>]
//    static member ToLookup<'T, 'K>(this: seq<'T>, keySelector: Func<'T, 'K>, comparer: IEqualityComparer<'K>) : ILookup<'K, 'T> =
//        Lookup<'K, 'T, 'T>(this, keySelector, Func<'T,'T>(id), comparer) :> _

    //[<Macro(typeof<LinqMacro>)>]
//    static member ToLookup<'T, 'K, 'E>(this: seq<'T>, keySelector: Func<'T, 'K>, elementSelector: Func<'T, 'E>) : ILookup<'K, 'E> =
//        Lookup<'K, 'T, 'E>(this, keySelector, elementSelector, EqualityComparer<'K>.Default) :> _

//    [<Inline>]
//    static member ToLookup<'T, 'K, 'E>(this: seq<'T>, keySelector: Func<'T, 'K>, elementSelector: Func<'T, 'E>, comparer: IEqualityComparer<'K>) : ILookup<'K, 'E> =
//        Lookup<'K, 'T, 'E>(this, keySelector, elementSelector, comparer) :> _

    static member TryGetNonEnumeratedCount(source: seq<'T>, count: outref<int>) : bool =
        match box source with
        | null ->
            raise (ArgumentNullException("source"))
        | :? System.Array as a -> 
            count <- a.Length
            true
        | :? string as s -> 
            count <- s.Length
            true
        | :? ICollection as c -> 
            count <- c.Count
            true
        | c when JS.In "Count" c ->
            count <- (As<ICollection<'T>> c).Count
            true
        | _ ->
            count <- 0
            false

    [<Inline>]
    static member Union<'T>(source: seq<'T>, second: seq<'T>) : seq<'T> =
        LinqProxy.Union(source, second, EqualityComparer<'T>.Default)

    static member Union<'T>(source: seq<'T>, second: seq<'T>, comparer: IEqualityComparer<'T>) : seq<'T> =
        let tbl = HashSet(source, comparer)
        for e in second do tbl.Add(e) |> ignore
        tbl :> _

    [<Name "WhereIndexed">]
    static member Where<'T>(source: seq<'T>, predicate: Func<'T, int, bool>) : seq<'T> =
        seq {
            use e = source.GetEnumerator()
            let mutable i = 0
            while e.MoveNext() do
                if predicate.Invoke(e.Current, i) then
                    yield e.Current
                i <- i + 1
        }

    [<Inline>]
    static member Where<'T>(source: seq<'T>, predicate: Func<'T, bool>) : seq<'T> =
        Seq.filter predicate.Invoke source

    [<Inline>]
    static member Zip<'T, 'U, 'R>(source: seq<'T>, second: seq<'U>, resultSelector: Func<'T, 'U, 'R>) : seq<'R> =
        Seq.map2 (fun x y -> resultSelector.Invoke(x, y)) source second

    /// Zip without a selector: (first, second) tuples, as long as the shorter sequence
    [<Inline>]
    static member Zip<'T, 'U>(source: seq<'T>, second: seq<'U>) : seq<struct ('T * 'U)> =
        Seq.map2 (fun x y -> struct (x, y)) source second

    [<Inline>]
    static member Append<'T>(source: seq<'T>, element: 'T) : seq<'T> =
        Seq.append source [| element |]

    [<Inline>]
    static member Prepend<'T>(source: seq<'T>, element: 'T) : seq<'T> =
        Seq.append [| element |] source

    [<Inline>]
    static member ToHashSet<'T>(source: seq<'T>) : HashSet<'T> =
        HashSet<'T>(source)

    static member TakeLast<'T>(source: seq<'T>, count: int) : seq<'T> =
        let a = Array.ofSeq source
        if count <= 0 then Seq.empty
        elif count >= a.Length then a :> _
        else Array.sub a (a.Length - count) count :> _

    static member SkipLast<'T>(source: seq<'T>, count: int) : seq<'T> =
        let a = Array.ofSeq source
        if count <= 0 then a :> _
        elif count >= a.Length then Seq.empty
        else Array.sub a 0 (a.Length - count) :> _

    static member DistinctBy<'T, 'K>(source: seq<'T>, keySelector: Func<'T, 'K>) : seq<'T> =
        seq {
            let seen = HashSet<'K>()
            for x in source do
                if seen.Add(keySelector.Invoke x) then yield x
        }

    static member MinBy<'T, 'K>(source: seq<'T>, keySelector: Func<'T, 'K>) : 'T =
        let a = Array.ofSeq source
        if a.Length = 0 then raise (InvalidOperationException "Sequence contains no elements")
        let mutable best = a.[0]
        let mutable bestKey = keySelector.Invoke best
        for i in 1 .. a.Length - 1 do
            let k = keySelector.Invoke a.[i]
            if Unchecked.compare (box k) (box bestKey) < 0 then
                best <- a.[i]
                bestKey <- k
        best

    static member MaxBy<'T, 'K>(source: seq<'T>, keySelector: Func<'T, 'K>) : 'T =
        let a = Array.ofSeq source
        if a.Length = 0 then raise (InvalidOperationException "Sequence contains no elements")
        let mutable best = a.[0]
        let mutable bestKey = keySelector.Invoke best
        for i in 1 .. a.Length - 1 do
            let k = keySelector.Invoke a.[i]
            if Unchecked.compare (box k) (box bestKey) > 0 then
                best <- a.[i]
                bestKey <- k
        best

    [<Inline>]
    static member Order<'T>(source: seq<'T>) : IOrderedEnumerable<'T> =
        LinqProxy.OrderBy(source, Func<'T, 'T>(id), Comparer<'T>.Default)

    [<Inline>]
    static member OrderDescending<'T>(source: seq<'T>) : IOrderedEnumerable<'T> =
        LinqProxy.OrderByDescending(source, Func<'T, 'T>(id), Comparer<'T>.Default)

    [<Inline>]
    static member FirstOrDefault<'T>(source: seq<'T>, defaultValue: 'T) : 'T =
        LinqProxy.JSFirstOrDefault(source, defaultValue)

    [<Inline>]
    static member FirstOrDefault<'T>(source: seq<'T>, predicate: Func<'T, bool>, defaultValue: 'T) : 'T =
        LinqProxy.JSFirstOrDefault(source, predicate, defaultValue)
