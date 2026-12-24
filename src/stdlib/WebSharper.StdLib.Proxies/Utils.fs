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

/// Defines macros used by proxy definitions.
module private WebSharper.Utils

open WebSharper.JavaScript

/// The default value of a type, or null for a type parameter that is not known at compile time
[<Macro(typeof<WebSharper.Core.Macros.DefaultOrNull>)>]
let defaultOrNull<'T> () = X<'T>

[<JavaScript>]
let toSafe (s: string) =
    if s ==. null then "" else s  

[<JavaScript>]
let plusForPos (n: obj, s) =
    if 0 <=. n then "+" + s else s     

[<JavaScript>]
let spaceForPos (n: obj, s) =
    if 0 <=. n then " " + s else s      

[<Inline "$s.substr(1)">]
let skip1 (s: string) = X<string>

[<JavaScript>]
let padNumLeft (s: string, l) =
    let f = (As<string[]> s).[0]
    if f = " " || f = "+" || f = "-" then
        f + (skip1 s).PadLeft(l - 1, '0')
    else s.PadLeft(l, '0')

[<JavaScript>]
let printList (p: obj -> string, o: obj list) =
    "[" + (o |> Seq.map p |> String.concat "; ") + "]" 

[<JavaScript>]
let printArray (p: obj -> string, o: obj[]) =
    if o ===. null then "null" else
    "[|" + (o |> Array.map p |> String.concat "; ") + "|]" 

[<JavaScript>]
let printArray2D (p: obj -> string, o: obj[,]) =
    if o ===. null then "null" else
     "[[" + (
        seq {
            let l2 = Array2D.length2 o
            for i in 0 .. Array2D.length1 o - 1 ->
                seq { for j in 0 .. l2 - 1 -> p o.[i, j] } 
                |> String.concat "; "
        }
        |> String.concat "]["
     ) + "]]" 

[<JavaScript>]
let rec prettyPrint (o: obj) =
    let printObject (o: obj) =
        let s : string = JS.Inline("String($0)", o)
        if s = "[object Object]" then
            "{" + (JS.GetFields o |> Array.map (fun (k, v) -> k + " = " + prettyPrint v) |> String.concat "; ") + "}"
        else s
    if o ===. null then "null" else
    let t = JS.TypeOf o
    if t  ==. JS.String then
        "\"" + As o + "\""
    elif t  ==. JS.Object then
        if o :? System.Array then
            "[|" + (As o |> Array.map prettyPrint |> String.concat "; ") + "|]"
        else printObject o
    else JS.Inline("String($0)", o)

[<JavaScript>]
let zeroStep () = invalidArg "step" "The step of a range cannot be zero."

[<JavaScript>]
let charRange (min: char) (max: char) : seq<char> =
    let minv = int min
    let count = 1 + int max - minv
    if count <= 0 then Seq.empty
    else Seq.init count (fun x -> char (x + minv))

[<JavaScript>]
let charStep (min: char) (step: char) (max: char) : seq<char> =
    let minv = int min
    let maxv = int max
    let step = int step
    if step = 0 then zeroStep ()
    if minv > maxv then Seq.empty
    else Seq.init (1 + (maxv - minv) / step) (fun x -> char (minv + x * step))

[<JavaScript>]
let bigintRange (min: bigint) (max: bigint) : seq<bigint> =
    Seq.unfold (fun state -> if state > max then None else Some(state, state + 1I)) min

[<JavaScript>]
let bigintStep (min: bigint) (step: bigint) (max: bigint) : seq<bigint> =
    if step = 0I then zeroStep ()
    let up = step > 0I
    Seq.unfold (fun state -> if (if up then state > max else state < max) then None else Some(state, state + step)) min

/// Like .NET, multiplies the step if the end is a whole number of steps away, otherwise adds it to the last value.
[<JavaScript>]
let floatStep (min: float) (step: float) (max: float) : seq<float> =
    if step = 0.0 then zeroStep ()
    let steps = (max - min) / step
    if steps % 1.0 = 0.0 && abs steps < 2147483647.0 then
        if steps < 0.0 then Seq.empty
        else Seq.init (As<int> steps + 1) (fun k -> min + float k * step)
    else
        if JS.IsNaN min || JS.IsNaN step || JS.IsNaN max then
            invalidArg "range" "The start, step and end of a range cannot be NaN."
        let up = step > 0.0
        min |> Seq.unfold (fun state ->
            if (if up then state <= max else state >= max) then
                let next = state + step
                // a step lost to rounding ends the range: NaN is not before the end
                Some(state, if next = state then nan else next)
            else None
        )

[<JavaScript>]
let floatRange (min: float) (max: float) : seq<float> = floatStep min 1.0 max

// decimals have no proxy here, only in WebSharper.MathJS.Extensions: they are decimal.js objects, so their methods are used
[<Inline "$a.plus($b)">]
let private decimalPlus (a: decimal) (b: obj) = X<decimal>

[<Inline "$a.comparedTo($b)">]
let private decimalCompare (a: decimal) (b: obj) = X<int>

[<JavaScript>]
let decimalRange (min: decimal) (max: decimal) : seq<decimal> =
    Seq.unfold (fun state -> if decimalCompare state max > 0 then None else Some(state, decimalPlus state 1)) min

[<JavaScript>]
let decimalStep (min: decimal) (step: decimal) (max: decimal) : seq<decimal> =
    let dir = decimalCompare step 0
    if dir = 0 then zeroStep ()
    Seq.unfold (fun state -> if decimalCompare state max * dir > 0 then None else Some(state, decimalPlus state step)) min

[<Inline "$x ** $n">]
let private jsPow (x: 'T) (n: 'U) = X<'T>

/// `pown` on integers represented by JavaScript numbers: a negative exponent divides 1 by the power
[<JavaScript>]
let powInteger (x: float) (n: int) =
    if n >= 0 then jsPow x n
    elif x = 0.0 then raise (System.DivideByZeroException())
    elif x = 1.0 || x = -1.0 then jsPow x -n
    else 0.0

/// `pown` on integers represented by JavaScript bigints
[<JavaScript>]
let powBigInteger (x: bigint) (n: int) =
    if n >= 0 then jsPow x (bigint n)
    elif x = 0I then raise (System.DivideByZeroException())
    elif x = 1I || x = -1I then jsPow x (bigint -n)
    else 0I

[<JavaScript>]
let nullableOp (a: obj) (b: obj) f = if a ==. null || b ==. null then null else f a b

[<JavaScript>]
let nullableOpL (a: obj) (b: obj) f = if a ==. null then null else f a b

[<JavaScript>]
let nullableOpR (a: obj) (b: obj) f = if b ==. null then null else f a b

[<JavaScript>]
let nullableCmp (a: obj) (b: obj) f = if a ==. null || b ==. null then false else f a b

[<JavaScript>]
let nullableCmpE (a: obj) (b: obj) f =
    if a ==. null then
        b ==. null
    elif b ==. null then 
        false 
    else f a b

[<JavaScript>]
let nullableCmpNE (a: obj) (b: obj) f =
    if a ==. null then
        b !=. null
    elif b ==. null then 
        true 
    else f a b

[<JavaScript>]
let nullableCmpL (a: obj) (b: obj) f = if a ==. null then false else f a b

[<JavaScript>]
let nullableCmpR (a: obj) (b: obj) f = if b ==. null then false else f a b

[<JavaScript>]
let nullableConv (a: obj) f = if a ==. null then null else f a

[<JavaScript>]
let adjustSigned (number: obj) (length: int) =
    if number <. 0 then
        if length = 32 then
            number +. ((1 <<. 16) *. (1 <<. 16))
        else
            number +. (1 <<. length)
    else
        number

[<Inline>]
let plusForPosSignAdjusted s =
    "+" + s     

[<Inline>]
let spaceForPosSignAdjusted s =
    " " + s
