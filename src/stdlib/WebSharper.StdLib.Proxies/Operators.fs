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

[<WebSharper.Name "Operators">]
[<WebSharper.Proxy "Microsoft.FSharp.Core.Operators, FSharp.Core">]
module private WebSharper.OperatorsProxy

#nowarn "86"

open WebSharper.JavaScript

module M = WebSharper.Core.Macros

[<JavaScript>]
[<Name "range">]
[<Macro(typeof<M.Range>)>]
let ( .. ) (min: 'T) (max: 'T) : seq<'T> =
    // the values are numbers of any type: compute with floats, which do not wrap around like int arithmetic
    let count = 1.0 + As<float> max - As<float> min
    if count <= 0.0 then Seq.empty
    else Seq.init (As<int> count) (fun x -> As (float x + As<float> min))

[<JavaScript>]
[<Name "step">]
[<Macro(typeof<M.Step>)>]
let ( .. .. ) (min: 'T1) (step: 'T2) (max: 'T1) : seq<'T1> =
    let s = float (sign (As<float> step))
    if s = 0.0 then WebSharper.Utils.zeroStep ()
    Seq.initInfinite (fun k -> As<float> min + float k * As<float> step)
    |> Seq.takeWhile (fun k -> s * (As<float> max - k) >= 0.0)
    |> As

[<Inline "$r[0]">]
let ( ! ) (r: ref<'T>) = X<'T>

[<Macro(typeof<M.Arith>)>]
let ( % ) (a: 'T1) (b: 'T2) = X<'T3>

[<Macro(typeof<M.Arith>)>]
let ( &&& ) (a: 'T1) (b: 'T1) = X<'T1>

[<Macro(typeof<M.Arith>)>]
let ( * ) (a: 'T1) (b: 'T2) = X<'T3>

[<Macro(typeof<M.Arith>)>]
let ( ** ) (a: 'T1) (b: 'T2) = X<'T1>

[<Macro(typeof<M.PowInteger>)>]
let PowInteger (a: 'T, p: int) = X<'T>

[<Macro(typeof<M.Arith>)>]
let ( + ) (a: 'T1) (b: 'T2) = X<'T3>

[<Macro(typeof<M.Arith>)>]
let ( - ) (a: 'T1) (b: 'T2) = X<'T3>

[<Macro(typeof<M.Arith>)>]
let ( / ) (x: 'T1) (y: 'T2) = X<'T3>

[<Inline "void ($a[0] = $b)">]
let ( := ) (a: ref<'T>) (b: 'T) = X<unit>

[<Inline>]
let ( << ) (f: 'T1 -> 'T2) (g: 'T3 -> 'T1) : 'T3 -> 'T2 = 
    ()
    fun x -> f (g x)

[<Macro(typeof<M.Arith>)>]
let inline ( <<< ) (a: 'T) (b: int) = X<'T>

[<Inline>]
let ( <| ) (f: 'T -> 'TR) (x: 'T) : 'TR = f x

[<Inline>]
let ( <|| ) (f: 'T1 -> 'T2 -> 'TR) (x: 'T1, y: 'T2) : 'TR = f x y

[<Inline>]
let ( <||| ) (f: 'T1 -> 'T2 -> 'T3 -> 'TR)
             (x: 'T1, y: 'T2, z: 'T3) : 'TR = f x y z

[<Macro(typeof<M.Comp>)>]
let ( = ) (a: 'T) (b: 'T) = X<bool>

[<Macro(typeof<M.Comp>)>]
let ( <> ) (a: 'T) (b: 'T) =  X<bool>

[<Macro(typeof<M.Comp>)>]
let ( < ) (a: 'T) (b: 'T) = X<bool>

[<Macro(typeof<M.Comp>)>]
let ( > ) (a: 'T) (b: 'T) = X<bool>

[<Macro(typeof<M.Comp>)>]
let ( <= ) (a: 'T) (b: 'T) = X<bool>

[<Macro(typeof<M.Comp>)>]
let ( >= ) (a: 'T) (b: 'T) = X<bool>

[<Inline>]
let ( >> ) (f: 'T1 -> 'T2) (g: 'T2 -> 'T3): 'T1->'T3 = 
    ()
    fun x -> g (f x)

[<Macro(typeof<M.Arith>)>]
let inline ( >>> ) (a: 'T) (b: int) : 'T = X<'T>

[<Inline>]
let ( @ ) a b = List.append a b

[<Inline "$a + $b">]
let ( ^ ) (a: string) (b: string) : string = a + b

[<Macro(typeof<M.Arith>)>]
let ( ^^^ ) (a: 'T) (b: 'T) = X<'T>

[<Inline>]
let ( |> ) (x: 'T1) (f: 'T1 -> 'T2) : 'T2 = f x

[<Inline>]
let ( ||> ) (x: 'T1, y: 'T2) (f: 'T1 -> 'T2 -> 'TR) : 'TR = f x y

[<Macro(typeof<M.Arith>)>]
let ( ||| ) (a: 'T) (b: 'T) = X<'T>

[<Inline>]
let ( |||> ) (x: 'T1, y: 'T2, z: 'T3)
             (f: 'T1 -> 'T2 -> 'T3 -> 'TR) : 'TR = f x y z

[<Macro(typeof<M.Arith>)>]
let ( ~+ ) (x: 'T) = X<'T>

[<Macro(typeof<M.Arith>)>]
let ( ~- ) (x: 'T) = X<'T>

[<Macro(typeof<M.Arith>)>]
let ( ~~~ ) (x: 'T) = X<'T>

[<Name "bigIntAbs">]
let BigIntAbs (x: int64) =
    match x with
    | n when n < 0L -> -x
    | _             -> x

[<Name "checkedAbs">]
let CheckedAbs (x: int) (minValue: int) =
    if x = minValue then raise (System.OverflowException "Negating the minimum value of a twos complement number is invalid.")
    elif x < 0 then -x
    else x

/// F# `string` of a value whose static type is not known to be a number: `null` and `undefined` give "",
/// bools "True"/"False", as on .NET (see the String macro).
[<Name "toStr">]
let ToStr (x: obj) : string =
    if x ==. null then ""
    elif JS.TypeOf x ==. JS.Boolean then (if As<bool> x then "True" else "False")
    else JS.Inline("String($0)", x)

/// F# `string` of a list, as FSharpList.ToString: at most three elements, then "; ... ".
[<Name "listToString">]
let ListToString (p: obj -> string) (l: obj list) : string =
    let mutable s = "["
    let mutable r = l
    let mutable i = 0
    while i < 3 && not r.IsEmpty do
        if i > 0 then s <- s + "; "
        s <- s + p r.Head
        r <- r.Tail
        i <- i + 1
    if r.IsEmpty then s + "]" else s + "; ... ]"

[<Macro(typeof<M.Abs>)>]
[<Inline "Math.abs($x)">]
let Abs (x: 'T) = X<'T>

[<Macro(typeof<M.Op>)>]
[<Inline "Math.acos($x)">]
let Acos (x: 'T) = X<'T>

[<Macro(typeof<M.Op>)>]
[<Inline "Math.asin($x)">]
let Asin (x: 'T) = X<'T>

[<Macro(typeof<M.Op>)>]
[<Inline "Math.atan($x)">]
let Atan (x: 'T) = X<'T>

[<Macro(typeof<M.Op>)>]
[<Inline "Math.atan2($x, $y)">]
let Atan2 (x: 'T1) (y: 'T1) = X<'T2>

[<Inline "$x">]
let Box (x: 'T) = X<obj>

[<Macro(typeof<M.Op>)>]
[<Inline "Math.ceil($x)">]
let Ceiling (x: 'T) = X<'T>

[<Macro(typeof<M.Char>)>]
let ToChar (x: 'T) = X<char>

[<Macro(typeof<M.Conversion>)>]
let ToByte (x: 'T) = X<byte>

[<Macro(typeof<M.Conversion>)>]
let ToSByte (x: 'T) = X<sbyte>

[<Inline>]
let Compare<'T> (a: 'T) (b: 'T) = Unchecked.compare a b

[<Macro(typeof<M.Op>)>]
[<Inline "Math.cos($x)">]
let Cos (x: 'T) = X<'T>

[<Macro(typeof<M.Op>)>]
[<Inline "(Math.exp($x)+Math.exp(-$x))/2">]
let Cosh<'T> (x: 'T) = X<'T>

[<Inline "void ($x[0]--)">]
let Decrement (x: ref<int>) = ()

[<Inline>]
let DefaultArg x d =
    match x with
    | Some x -> x
    | None   -> d

[<Inline>]
let DefaultValueArg x d =
    match x with
    | ValueSome x -> x
    | ValueNone   -> d

[<Inline "$x">]
let Enum<'T when 'T : enum<int>> (x: 'T) = X<'T>

[<Macro(typeof<M.Conversion>)>]
let ToDecimal (x: 'T) = X<decimal>

[<Macro(typeof<M.Conversion>)>]
let ToDouble (x: 'T) = X<double>

[<Macro(typeof<M.Op>)>]
[<Inline "Math.exp($x)">]
let inline Exp (x: 'T) = X<'T>

let FailWith (msg: string) : 'T = raise (exn msg)

[<Macro(typeof<M.Conversion>)>]
let ToFloat (x: 'T) = X<float>

[<Macro(typeof<M.Op>)>]
[<Inline "Math.floor($x)">]
let Floor (x: 'T) = X<'T>

[<Inline "$x[0]">]
let Fst (x: TupleProxy<'T1,'T2>) = X<'T1>

[<Inline>]
let Hash<'T when 'T : equality> (x: 'T) = Unchecked.hash x

[<Inline "$x">]
let Identity (x: 'T) = X<'T>

[<Inline "void $x">]
let Ignore (x: 'T) = X<unit>

[<Inline "void ($x[0]++)">]
let Increment (x: ref<int>) = ()

[<Inline "Infinity">]
let Infinity = Unchecked.defaultof<double>

let InvalidOp (msg: string) : 'T = raise (System.InvalidOperationException(msg))

let InvalidArg (arg: string) (msg: string) : 'T = raise (System.ArgumentException(msg, arg))

let NullArg (arg: string) : 'T = raise (System.ArgumentNullException(arg))

[<Inline>]
let Lock (o: 'TLock) (act: unit -> 'T) = act()

[<Macro(typeof<M.Conversion>)>]
let ToInt (x: 'T) = X<int>

[<Macro(typeof<M.Conversion>)>]
let ToInt16 (x: 'T) = X<int16>

[<Macro(typeof<M.Conversion>)>]
let ToSingle (x: 'T) = X<single>

[<Macro(typeof<M.Conversion>)>]
let ToInt32 (x: 'T) = X<int32>

let toUInt (x: float) : int =
    (if x < 0. then Math.Ceil(x) else Math.Floor(x)) >>>. 0 |> As<int>

[<Inline "4294967296">]
let intRange = X<int>

let toInt (x: float) : int =
    let u = toUInt x
    if u > 2147483647 then u - As<int> intRange else u

/// `int "..."` and the other integer conversions from string accept what FSharp.Core's ParseInt32 accepts
/// (surrounding whitespace, a sign, decimal digits or a 0x/0o/0b literal) and throw FormatException otherwise.
let integralLiteral (s: string) : string =
    if isNull s then nullArg "s"
    let t = s.Trim()
    if not (JS.Inline("/^[+-]?(\\d+|0[xX][0-9a-fA-F]+|0[oO][0-7]+|0[bB][01]+)$/.test($0)", t)) then
        raise (System.FormatException ("The input string '" + s + "' was not in a correct format."))
    t

let parseIntegral (s: string) : float =
    let t = integralLiteral s
    if t.StartsWith "-" then -(JS.Inline("Number($0)", t.Substring 1))
    elif t.StartsWith "+" then JS.Inline("Number($0)", t.Substring 1)
    else JS.Inline("Number($0)", t)

let parseBigIntegral (s: string) : int64 =
    let t = integralLiteral s
    if t.StartsWith "-" then JS.Inline("-BigInt($0)", t.Substring 1)
    elif t.StartsWith "+" then JS.Inline("BigInt($0)", t.Substring 1)
    else JS.Inline("BigInt($0)", t)

/// What Double.Parse accepts: surrounding whitespace, a sign, digits with thousands separators, a decimal point,
/// an exponent, or Infinity and NaN in any casing.
let isFloating (s: string) : bool =
    JS.Inline("/^[\\t-\\r ]*[+-]?(\\d[\\d,]*\\.?\\d*(e[+-]?\\d+)?|\\.\\d+(e[+-]?\\d+)?|infinity|nan)[\\t-\\r ]*$/i.test($0)", s)

let floatingValue (s: string) : float =
    if JS.Inline("/n/i.test($0)", s) then
        if JS.Inline("/nan/i.test($0)", s) then nan
        elif s.IndexOf '-' >= 0 then -infinity
        else infinity
    else JS.Inline("Number($0.replace(/,/g, ''))", s)

/// Double.Parse, Single.Parse and `float "..."`
let parseFloating (s: string) : float =
    if isNull s then nullArg "s"
    if not (isFloating s) then
        raise (System.FormatException ("The input string '" + s + "' was not in a correct format."))
    floatingValue s

[<Inline "$x">]
let ToEnum<'T> (x: int) = X<'T>

[<Macro(typeof<M.Conversion>)>]
let ToInt64 (x: 'T) = X<int64>

[<Macro(typeof<M.Conversion>)>]
let ToUInt16 (x: 'T) = X<uint16>

[<Macro(typeof<M.Conversion>)>]
let ToUInt32 (x: 'T) = X<uint32>

[<Macro(typeof<M.Conversion>)>]
let ToUInt64 (x: 'T) = X<uint64>

[<Inline "Math.log($x)">]
let Log (x: 'T) = X<'T>

[<Inline "Math.log10($x)">]
let Log10 (x: 'T) = X<'T>

[<Name "floatMax">]
let FloatMax (a: float) (b: float) =
    if a < b || JS.Inline("$0 !== $0", b) then b else a

[<Name "floatMin">]
let FloatMin (a: float) (b: float) =
    if a < b || JS.Inline("$0 !== $0", a) then a else b

[<Macro(typeof<M.FloatMinMax>)>]
[<Inline>]
let Max<'T when 'T : comparison> (a: 'T) (b: 'T) =
    if a > b then a else b

[<Macro(typeof<M.FloatMinMax>)>]
[<Inline>]
let Min<'T when 'T : comparison> (a: 'T) (b: 'T) =
    if a < b then a else b

[<Inline "Infinity">]
let InfinitySingle = single infinity

[<Inline "NaN">]
let NaNSingle = single nan

[<Inline "NaN">]
let NaN = nan

[<Inline "!$x">]
let Not (x: bool) = X<bool>

[<Inline "throw $e">]
let Raise (e: exn) = X<'T>

[<Inline "[$x] as [T]">]
let Ref (x: 'T) = X<ref<'T>>

/// `round` rounds halfway values to even, as in .NET (`round 2.5 = 2.0`); decimals use their own Round.
[<Macro(typeof<M.Op>)>]
[<Inline>]
let Round (x: 'T) = As<'T> (System.Math.Round (As<float> x))

[<Inline "$x">]
let CreateSequence (x: seq<'T>) = X<seq<'T>>

[<Name "bigIntSign">]
let BigIntSign (x: int64) =
    match x with
    | 0L            -> 0
    | n when n < 0L -> -1
    | _             -> 1

[<Macro(typeof<M.Sign>); JavaScript>]
let Sign<'T> (x: 'T) =
    match As<int> x with
    | 0            -> 0
    | n when n < 0 -> -1
    | _            -> 1

[<Macro(typeof<M.Op>)>]
[<Inline "Math.sin($x)">]
let Sin (x: 'T) = X<'T>

[<Macro(typeof<M.Op>)>]
[<Inline "(Math.exp($x)-Math.exp(-$x))/2">]
let Sinh (x: 'T) = x

[<Inline "$x[1]">]
let Snd (x: TupleProxy<'T1,'T2>) = X<'T2>

[<Inline "Math.sqrt($x)">]
let Sqrt (x: 'T1) = X<'T2>

[<Macro(typeof<M.String>)>]
let ToString (x: 'T) = X<string>

[<Macro(typeof<M.Op>)>]
[<Inline "Math.tan($x)">]
let inline Tan (x: 'T) = X<'T>

[<Macro(typeof<M.Op>)>]
[<Inline "(Math.exp(2*$x)-1)/(Math.exp(2*$x)+1)">]
let Tanh (x: 'T) = X<'T>

[<Inline>]
let inline Truncate<'T> (x: 'T) =
    if x <. 0 then Ceiling x else Floor x

[<Inline "$x as any as T">]
let Unbox (x: obj) = X<'T>

/// Inlined, because the type test needs to know the type argument
[<Inline>]
let TryUnbox<'T> (x: obj) : option<'T> =
    match x with
    | :? 'T as v -> Some v
    | _ -> None

[<Inline "$x == null">]
let IsNull (x: 'T) = X<bool>

[<Inline>]
let Using t f =
    try f t finally (t :> System.IDisposable).Dispose()

[<Inline>]
let Failure (message: string) : exn = System.Exception(message)

/// `Failure msg` matches exceptions created by `failwith`/`exn msg` (exactly System.Exception), as in FSharp.Core.
[<Name "Failure">]
let FailurePattern (e: exn) : string option =
    if JS.Inline("$0 instanceof Error && $0.constructor === Error", e) then Some e.Message else None

[<Name "KeyValue">]
let KeyValuePattern (kvp: System.Collections.Generic.KeyValuePair<_,_>) =
    (kvp.Key, kvp.Value)

