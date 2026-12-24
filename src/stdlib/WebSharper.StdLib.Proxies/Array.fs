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
open WebSharper.JavaScript
module F = WebSharper.IntrinsicFunctionProxy
type private IComparer = System.Collections.IComparer
type private IComparer<'T> = System.Collections.Generic.IComparer<'T>
type private JSArray<'T> = WebSharper.JavaScript.Array<'T>
type private Comparer<'T> = System.Collections.Generic.Comparer<'T>

[<AutoOpen; JavaScript>]
module ArrayProxy =

    [<Name "binarySearch">]
    let binarySearch (haystack: 'T[]) (comparer: 'T -> int) start finish =
        if start < 0 then raise (ArgumentOutOfRangeException("index", "Non-negative number required."))
        if finish > haystack.Length then raise (ArgumentException("Offset and length were out of bounds for the array or count is greater than the number of elements from index to the end of the source collection."))
        if finish < start then raise (ArgumentOutOfRangeException("length", "Non-negative number required."))
        let rec search left right =
            if left > right then
                ~~~left
            else
                let pivot = (left + right) / 2
                let cmp = comparer haystack.[pivot]
                if left = right then
                    if cmp = 0 then left
                    elif cmp > 0 then ~~~(left + 1)
                    else ~~~left
                elif cmp <= 0 then
                    search left pivot
                else
                    search (pivot + 1) right
        search start (finish - 1)

    [<Name "binarySearchComparer">]
    let objBinarySearchComparer (needle: obj) =
       // Check for an implementation of IComparable
       if needle?CompareTo0 then
           As<IComparable>(needle).CompareTo
       else
           fun x ->
               if x?CompareTo0 then
                   -As<IComparable>(x).CompareTo(needle)
               else
                   InvalidOperationException(
                       "Failed to compare two elements in the array.",
                       ArgumentException("At least one object must implement IComparable."))
                   |> raise

    [<Name "sortInternal">]
    let sortInternal (keys: 'K[]) (index: int) (length: int) (comp: 'K * 'K -> int) (swap: int -> int -> unit) : unit =
        let partition l r =
            let pivot = keys.JS.[r]
            let mutable i = l - 1
            for j = l to r - 1 do
                if comp(keys.JS.[j], pivot) < 0 then
                    i <- i + 1
                    swap i j
            if comp(keys.JS.[r], keys.JS.[i + 1]) < 0 then
                swap (i + 1) r
            i + 1
        let rec quicksort l r =
            if l < r then
                let p = partition l r
                quicksort l (p - 1)
                quicksort (p + 1) r
        quicksort index (index + length - 1)

    [<Name "sortSub">]
    let sortSub (keys: 'K[]) (index: int) (length: int) (comp: 'K * 'K -> int) : unit =
        let swap i j =
            let k = keys.JS.[i]
            keys.JS.[i] <- keys.JS.[j]
            keys.JS.[j] <- k
        sortInternal keys index length comp swap

    [<Name "sortByKeys">]
    let sortByKeys (keys: 'K[]) (items: 'V[]) (index: int) (length: int) (comp: 'K * 'K -> int) : unit =
        let swap i j =
            let k = keys.JS.[i]
            keys.JS.[i] <- keys.JS.[j]
            keys.JS.[j] <- k
            let v = items.JS.[i]
            items.JS.[i] <- items.JS.[j]
            items.JS.[j] <- v
        sortInternal keys index length comp swap

    /// The predicate of IndexOf and LastIndexOf
    [<Name "equalsTo">]
    let equalsTo (needle: 'T) : Predicate<'T> =
        if isNull (box needle) then Predicate(fun x -> isNull (box x)) else Predicate(fun x -> needle.Equals(x))

    [<Name "lastIndexOf">]
    let lastIndexOf (array: 'T[]) (needle: 'T) (startIndex: int) (count: int) : int =
        if array.Length = 0 then -1 else System.Array.FindLastIndex(array, startIndex, count, equalsTo needle)

    /// The default value depends on the type argument, so the Inline members pass it
    [<Name "findOrDefault">]
    let findOrDefault (array: 'T[]) (predicate: 'T -> bool) (defaultValue: 'T) : 'T =
        defaultArg (Array.tryFind predicate array) defaultValue

    [<Name "findBackOrDefault">]
    let findBackOrDefault (array: 'T[]) (predicate: 'T -> bool) (defaultValue: 'T) : 'T =
        defaultArg (Array.tryFindBack predicate array) defaultValue

    [<Name "resize">]
    let resize (array: 'T[]) (newSize: int) (defaultValue: 'T) : 'T[] =
        let res = Array.create newSize defaultValue
        if not (isNull array) then
            Array.blit array 0 res 0 (min newSize array.Length)
        res

    /// a T[,] is an array of row arrays with dims = 2 (like F#'s Array2D)
    [<Name "getLength">]
    let getLength (array: System.Array) (dimension: int) : int =
        if dimension = 0 then
            (if JS.Inline("$0.dims", array) = 2 then F.GetArray2DLength1 (As array) else (As<obj[]> array).Length)
        elif dimension = 1 && JS.Inline("$0.dims", array) = 2 then F.GetArray2DLength2 (As array)
        else raise (System.IndexOutOfRangeException("Index was outside the bounds of the array."))

[<Proxy(typeof<System.Array>)>]
[<Type "Array">]
type private ArrayProxy =

    [<Inline "void $array.fill($value)">]
    static member Fill<'T>(array: 'T[], value: 'T) = X<unit>

    [<Inline "void $array.fill($value, $startIndex, $startIndex + $count)">]
    static member Fill<'T>(array: 'T[], value: 'T, startIndex: int, count: int) = X<unit>

    [<Inline>]
    static member BinarySearch(haystack: System.Array, needle: obj) : int =
        binarySearch (As<obj[]> haystack) (objBinarySearchComparer needle) 0 haystack.Length

    [<Inline>]
    static member BinarySearch(haystack: System.Array, needle: obj, comparer: IComparer) : int =
        binarySearch (As<obj[]> haystack) (fun o -> comparer.Compare(needle, o)) 0 haystack.Length

    [<Inline>]
    static member BinarySearch(haystack: System.Array, start: int, length: int, needle: obj) : int =
        binarySearch (As<obj[]> haystack) (objBinarySearchComparer needle) start (start + length)

    [<Inline>]
    static member BinarySearch(haystack: System.Array, start: int, length: int, needle: obj, comparer: IComparer) : int =
        binarySearch (As<obj[]> haystack) (fun o -> comparer.Compare(needle, o)) start (start + length)

    [<Inline>]
    static member BinarySearch<'T>(haystack: 'T[], needle: 'T) : int =
        let compare y = compare (As<IComparable> needle) (As<IComparable> y)
        binarySearch haystack compare 0 haystack.Length

    [<Inline>]
    static member BinarySearch<'T>(haystack: 'T[], start: int, length: int, needle: 'T) : int =
        let compare y = compare (As<IComparable> needle) (As<IComparable> y)
        binarySearch haystack compare start (start + length)

    [<Inline>]
    static member BinarySearch<'T>(haystack: 'T[], needle: 'T, comparer: IComparer<'T>) : int =
        binarySearch haystack (fun o -> comparer.Compare(needle, o)) 0 haystack.Length

    [<Inline>]
    static member BinarySearch<'T>(haystack: 'T[], start: int, length: int, needle: 'T, comparer: IComparer<'T>) : int =
        binarySearch haystack (fun o -> comparer.Compare(needle, o)) start (start + length)

    [<Name "clear">]
    static member Clear(array: System.Array, index: int, length: int) : unit =
        if isNull array then raise (ArgumentNullException("array"))
        if index < 0 || length < 0 || index + length > array.Length then raise (IndexOutOfRangeException())
        for i = index to index + length - 1 do
            (As<JSArray<obj>> array).[i] <-
                match JS.TypeOf (As<JSArray<obj>> array).[i] with
                | JS.Number -> box 0
                | _ -> null

    [<Inline>]
    member this.Clone() =
        Array.copy (As<obj[]> this) :> obj

    [<Name "constrainedCopy">]
    static member ConstrainedCopy(src: System.Array, srcIndex: int, dst: System.Array, dstIndex: int, length: int) =
        if src ===. dst && dstIndex <= srcIndex + length then
            let tmp = Array.init length (fun i -> (As<obj[]> src).[srcIndex + i])
            Array.blit tmp 0 (As<obj[]> dst) dstIndex length
        else
            Array.blit (As<obj[]> src) srcIndex (As<obj[]> dst) dstIndex length

    [<Inline>]
    static member Copy(src: System.Array, srcIndex: int, dst: System.Array, dstIndex: int, length: int) =
        Array.blit (As<obj[]> src) srcIndex (As<obj[]> dst) dstIndex length

    [<Inline>]
    member this.CopyTo(dst: System.Array, index: int) =
        Enumerator.ArrayCopyTo (As<System.Array> this) dst index

    [<Inline>]
    static member Copy(src: System.Array, dst: System.Array, length: int) =
        Array.blit (As<obj[]> src) 0 (As<obj[]> dst) 0 length

    [<Inline>]
    static member ConvertAll<'T, 'U>(array: 'T[], converter: Converter<'T, 'U>) : 'U[] =
        Array.map converter.Invoke array

    [<Inline>]
    static member Empty<'T>() : 'T[] =
        Array.empty

    [<Inline>]
    static member Exists<'T>(array: 'T[], predicate: Predicate<'T>) : bool =
        Array.exists predicate.Invoke array

    [<Inline>]
    static member Find<'T>(array: 'T[], predicate: Predicate<'T>) : 'T =
        findOrDefault array predicate.Invoke Unchecked.defaultof<'T>

    [<Inline>]
    static member FindAll<'T>(array: 'T[], predicate: Predicate<'T>) : 'T[] =
        Array.filter predicate.Invoke array

    [<Name "findIndexBound">]
    static member FindIndex<'T>(array: 'T[], startIndex: int, count: int, predicate: Predicate<'T>) : int =
        if isNull array then raise (ArgumentNullException("array"))
        if isNull predicate then raise (ArgumentNullException("match"))
        if startIndex < 0 then raise (ArgumentOutOfRangeException("startIndex", "Index was out of range. Must be non-negative and less than the size of the collection."))
        if count < 0 || startIndex + count > array.Length then raise (ArgumentOutOfRangeException("count", "Count must be positive and count must refer to a location within the string/array/collection."))
        let rec f finish i =
            if i = finish then
                -1
            elif predicate.Invoke(array.[i]) then
                i
            else
                f finish (i + 1)
        f (startIndex + count) startIndex

    [<Inline>]
    static member FindIndex<'T>(array: 'T[], startIndex: int, predicate: Predicate<'T>) : int =
        System.Array.FindIndex<'T>(array, startIndex, array.Length - startIndex, predicate)

    [<Inline>]
    static member FindIndex<'T>(array: 'T[], predicate: Predicate<'T>) : int =
        System.Array.FindIndex<'T>(array, 0, array.Length, predicate)

    [<Inline>]
    static member FindLast<'T>(array: 'T[], predicate: Predicate<'T>) : 'T =
        findBackOrDefault array predicate.Invoke Unchecked.defaultof<'T>

    /// Searches `count` items backward from `startIndex`. The start for an empty array is -1.
    [<Name "findLastIndexBound">]
    static member FindLastIndex<'T>(array: 'T[], startIndex: int, count: int, predicate: Predicate<'T>) : int =
        if isNull array then raise (ArgumentNullException("array"))
        if isNull predicate then raise (ArgumentNullException("match"))
        if startIndex >= array.Length || startIndex < min 0 (array.Length - 1) then raise (ArgumentOutOfRangeException("startIndex", "Index was out of range. Must be non-negative and less than the size of the collection."))
        if count < 0 || count > startIndex + 1 then raise (ArgumentOutOfRangeException("count", "Count must be positive and count must refer to a location within the string/array/collection."))
        let rec f finish i =
            if i = finish then
                -1
            elif predicate.Invoke(array.[i]) then
                i
            else
                f finish (i - 1)
        f (startIndex - count) startIndex

    [<Inline>]
    static member FindLastIndex<'T>(array: 'T[], startIndex: int, predicate: Predicate<'T>) : int =
        System.Array.FindLastIndex<'T>(array, startIndex, startIndex + 1, predicate)

    [<Inline>]
    static member FindLastIndex<'T>(array: 'T[], predicate: Predicate<'T>) : int =
        System.Array.FindLastIndex<'T>(array, array.Length - 1, array.Length, predicate)

    [<Inline>]
    static member ForEach<'T>(array: 'T[], action: Action<'T>) : unit =
        Array.iter action.Invoke array

    [<Inline>]
    member this.GetValue(i: int) =
        (As<obj[]> this).[i]

    [<Inline>]
    static member IndexOf(haystack: System.Array, needle: obj, startIndex: int, count:  int) : int =
        System.Array.FindIndex(As<obj[]> haystack, startIndex, count, equalsTo needle)

    [<Inline>]
    static member IndexOf(haystack: System.Array, needle: obj, startIndex: int) : int =
        System.Array.FindIndex(As<obj[]> haystack, startIndex, equalsTo needle)

    [<Inline>]
    static member IndexOf(haystack: System.Array, needle: obj) : int =
        System.Array.FindIndex(As<obj[]> haystack, equalsTo needle)

    [<Inline>]
    static member IndexOf<'T when 'T : null and 'T : equality>(haystack: 'T[], needle: 'T, startIndex: int, count:  int) : int =
        System.Array.FindIndex(haystack, startIndex, count, equalsTo needle)

    [<Inline>]
    static member IndexOf<'T when 'T : null and 'T : equality>(haystack: 'T[], needle: 'T, startIndex: int) : int =
        System.Array.FindIndex(haystack, startIndex, equalsTo needle)

    [<Inline>]
    static member IndexOf<'T when 'T : null and 'T : equality>(haystack: 'T[], needle: 'T) : int =
        System.Array.FindIndex(haystack, equalsTo needle)

    [<Inline>]
    static member LastIndexOf(haystack: System.Array, needle: obj, startIndex: int, count:  int) : int =
        lastIndexOf (As<obj[]> haystack) needle startIndex count

    [<Inline>]
    static member LastIndexOf(haystack: System.Array, needle: obj, startIndex: int) : int =
        lastIndexOf (As<obj[]> haystack) needle startIndex (startIndex + 1)

    [<Inline>]
    static member LastIndexOf(haystack: System.Array, needle: obj) : int =
        lastIndexOf (As<obj[]> haystack) needle (haystack.Length - 1) haystack.Length

    [<Inline>]
    static member LastIndexOf<'T when 'T : null and 'T : equality>(haystack: 'T[], needle: 'T, startIndex: int, count:  int) : int =
        lastIndexOf haystack needle startIndex count

    [<Inline>]
    static member LastIndexOf<'T when 'T : null and 'T : equality>(haystack: 'T[], needle: 'T, startIndex: int) : int =
        lastIndexOf haystack needle startIndex (startIndex + 1)

    [<Inline>]
    static member LastIndexOf<'T when 'T : null and 'T : equality>(haystack: 'T[], needle: 'T) : int =
        lastIndexOf haystack needle (haystack.Length - 1) haystack.Length

    [<Inline>]
    static member Resize<'T>(array: byref<'T[]>, newSize: int) =
        array <- resize array newSize Unchecked.defaultof<'T>

    [<Inline "$array.reverse()">]
    static member Reverse(array: System.Array) = X<unit>

    [<Inline "$array.reverse()">]
    static member Reverse<'T>(array: 'T[]) = X<unit>

    [<Name "reverse">]
    static member Reverse(array: System.Array, offset: int, length: int) =
        let a = Array.rev (Array.sub (As array) offset length)
        Array.blit a 0 (As array) offset a.Length

    [<Inline>]
    static member Reverse(array: 'T[], offset: int, length: int) =
        System.Array.Reverse(As<System.Array> array, offset, length)

    [<Inline>]
    member this.SetValue(v: obj, index: int) =
        (As<obj[]> this).[index] <- v

    [<Inline>]
    static member Sort<'K, 'V>(keys: 'K[], items: 'V[], index: int, length: int, comp: IComparer<'K>) : unit =
        sortByKeys keys items index length comp.Compare

    [<Inline>]
    static member Sort<'K, 'V>(keys: 'K[], items: 'V[], index: int, length: int) : unit =
        sortByKeys keys items index length (fun (x, y) -> compare (As x) (As y))

    [<Inline>]
    static member Sort<'K, 'V>(keys: 'K[], items: 'V[], comparer: IComparer<'K>) : unit =
        sortByKeys keys items 0 keys.Length comparer.Compare

    [<Inline>]
    static member Sort<'K, 'V>(keys: 'K[], items: 'V[]) : unit =
        sortByKeys keys items 0 keys.Length (fun (x, y) -> compare (As x) (As y))

    [<Inline>]
    static member Sort<'K>(keys: 'K[], index: int, length: int, comparer: IComparer<'K>) : unit =
        sortSub keys index length comparer.Compare

    [<Inline>]
    static member Sort<'K>(keys: 'K[], index: int, length: int) : unit =
        sortSub keys index length (fun (x, y) -> compare (As x) (As y))

    [<Inline>]
    static member Sort<'K>(keys: 'K[], comparer: IComparer<'K>) : unit =
        sortSub keys 0 keys.Length comparer.Compare

    [<Inline>]
    static member Sort<'K>(keys: 'K[]) : unit =
        sortSub keys 0 keys.Length (fun (x, y) -> compare (As x) (As y))

    [<Inline>]
    static member Sort<'K>(keys: 'K[], comparison: Comparison<'K>) =
        sortSub keys 0 keys.Length comparison.Invoke

    [<Inline>]
    static member Sort(keys: System.Array, index: int, length: int, comparer: IComparer) : unit =
        sortSub (As<obj[]> keys) index length comparer.Compare

    [<Inline>]
    static member Sort(keys: System.Array, index: int, length: int) : unit =
        sortSub (As<obj[]> keys) index length (fun (x, y) -> compare (As x) (As y))

    [<Inline>]
    static member Sort(keys: System.Array, comparer: IComparer) : unit =
        sortSub (As<obj[]> keys) 0 keys.Length comparer.Compare

    [<Inline>]
    static member Sort(keys: System.Array, items: System.Array, index: int, length: int, comp: IComparer) : unit =
        sortByKeys (As<obj[]> keys) (As<obj[]> items) index length comp.Compare

    [<Inline>]
    static member Sort(keys: System.Array, items: System.Array, index: int, length: int) : unit =
        sortByKeys (As<obj[]> keys) (As<obj[]> items) index length (fun (x, y) -> compare (As x) (As y))

    [<Inline>]
    static member Sort(keys: System.Array, items: System.Array, comp: IComparer) : unit =
        sortByKeys (As<obj[]> keys) (As<obj[]> items) 0 keys.Length comp.Compare

    [<Inline>]
    static member Sort(keys: System.Array, items: System.Array) : unit =
        sortByKeys (As<obj[]> keys) (As<obj[]> items) 0 keys.Length (fun (x, y) -> compare (As x) (As y))

    [<Inline>]
    static member Sort(keys: System.Array) : unit =
        sortSub (As<obj[]> keys) 0 keys.Length (fun (x, y) -> compare (As x) (As y))

    [<Inline>]
    static member TrueForAll<'T>(array : 'T[], predicate: Predicate<'T>) : bool =
        Array.forall predicate.Invoke array

    member this.Length
        with [<Inline>] get() = F.GetLength (As this)   

    /// a T[,] is an array of row arrays with dims = 2 (like F#'s Array2D)
    member this.Rank
        with [<Inline "(($this as any).dims || 1)">] get() = X<int>

    [<Inline>]
    member this.GetLength(dimension: int) : int =
        getLength (As<System.Array> this) dimension

    [<Inline>]
    member this.GetUpperBound(dimension: int) : int = getLength (As<System.Array> this) dimension - 1

    [<Inline>]
    member this.GetLowerBound(dimension: int) : int = 0

    [<Inline>]
    member this.GetEnumerator() = Enumerator.Get0 (As this)         
