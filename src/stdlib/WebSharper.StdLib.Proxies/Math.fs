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

open WebSharper.JavaScript

[<Name "Math">]
[<Proxy(typeof<System.Math>)>]
type private MathProxy =

    [<Inline>]
    static member Abs(value: sbyte) = abs value

    [<Inline>]
    static member Abs(value: int16) = abs value

    [<Inline>]
    static member Abs(value: int) = abs value

    [<Inline>]
    static member Abs(value: int64) = abs value

    [<Inline>]
    static member Abs(value: single) = abs value

    [<Inline>]
    static member Abs(value: double) = abs value

    [<Inline "Math.acos($d)">]
    static member Acos(d: double) = X<double>

    [<Inline "Math.asin($d)">]
    static member Asin(d: double) = X<double>

    [<Inline "Math.atan($d)">]
    static member Atan(d: double) = X<double>

    [<Inline "Math.atan2($y,$x)">]
    static member Atan2(y: double, x: double) = X<double>

    [<Inline "BigInt($a) * BigInt($b)">]
    static member BigMul(a: int, b: int) = X<int64>

    [<Inline "Math.ceil($a)">]
    static member Ceiling(a: double) = X<double>

    [<Inline "Math.cos($d)">]
    static member Cos(d: double) = X<double>

    [<Inline>]
    static member Cosh(value: double) = cosh value

    static member E with [<Inline "Math.E">] get () = 0.

    [<Inline "Math.exp($d)">]
    static member Exp(d: double) = X<double>

    [<Inline "Math.floor($d)">]
    static member Floor(d: double) = X<double>

    [<Inline "Math.log($d)">]
    static member Log(d: double) = X<double>

    [<Inline "Math.log($a)/Math.log($newBase)">]
    static member Log(a: double, newBase: double) = X<double>

    [<Inline "Math.log10($d)">]
    static member Log10(d: double) = X<double>

    [<Inline>]
    static member Max(val1: sbyte, val2: sbyte) = max val1 val2

    [<Inline>]
    static member Max(val1: byte, val2: byte) = max val1 val2

    [<Inline>]
    static member Max(val1: int16, val2: int16) = max val1 val2

    [<Inline>]
    static member Max(val1: uint16, val2: uint16) = max val1 val2

    [<Inline>]
    static member Max(val1: int, val2: int) = max val1 val2

    [<Inline>]
    static member Max(val1: uint32, val2: uint32) = max val1 val2

    [<Inline>]
    static member Max(val1: int64, val2: int64) = max val1 val2

    [<Inline>]
    static member Max(val1: uint64, val2: uint64) = max val1 val2

    [<Inline>]
    static member Max(val1: single, val2: single) = max val1 val2

    [<Inline>]
    static member Max(val1: double, val2: double) = max val1 val2

    [<Inline>]
    static member Min(val1: sbyte, val2: sbyte) = min val1 val2

    [<Inline>]
    static member Min(val1: byte, val2: byte) = min val1 val2

    [<Inline>]
    static member Min(val1: int16, val2: int16) = min val1 val2

    [<Inline>]
    static member Min(val1: uint16, val2: uint16) = min val1 val2

    [<Inline>]
    static member Min(val1: int, val2: int) = min val1 val2

    [<Inline>]
    static member Min(val1: uint32, val2: uint32) = min val1 val2

    [<Inline>]
    static member Min(val1: int64, val2: int64) = min val1 val2

    [<Inline>]
    static member Min(val1: uint64, val2: uint64) = min val1 val2

    [<Inline>]
    static member Min(val1: single, val2: single) = min val1 val2

    [<Inline>]
    static member Min(val1: double, val2: double) = min val1 val2

    static member PI with [<Inline "Math.PI">] get () = 0.

    static member DivRem(a: int, b: int, [<System.Runtime.InteropServices.Out>] result: byref<int>) : int =
        let q = a / b
        result <- a % b
        q

    [<Name "DivRemInt64">]
    static member DivRem(a: int64, b: int64, [<System.Runtime.InteropServices.Out>] result: byref<int64>) : int64 =
        let q = a / b
        result <- a % b
        q

    [<Inline>]
    static member DivRem(a: int, b: int) = struct (a / b, a % b)
    [<Inline>]
    static member DivRem(a: uint32, b: uint32) = struct (a / b, a % b)
    [<Inline>]
    static member DivRem(a: int64, b: int64) = struct (a / b, a % b)
    [<Inline>]
    static member DivRem(a: uint64, b: uint64) = struct (a / b, a % b)
    [<Inline>]
    static member DivRem(a: sbyte, b: sbyte) = struct (a / b, a % b)
    [<Inline>]
    static member DivRem(a: byte, b: byte) = struct (a / b, a % b)
    [<Inline>]
    static member DivRem(a: int16, b: int16) = struct (a / b, a % b)
    [<Inline>]
    static member DivRem(a: uint16, b: uint16) = struct (a / b, a % b)

    [<Inline "Math.pow($x,$y)">]
    static member Pow(x: double, y: double) = X<double>

    /// .NET rounds a value halfway between two integers to the even one (2.5 -> 2, 3.5 -> 4)
    static member Round(a: double) : double =
        let f : double = JS.Inline("Math.floor($0)", a)
        let diff = a - f
        if diff > 0.5 then f + 1.0
        elif diff < 0.5 then f
        elif JS.Inline("$0 % 2 === 0", f) then f
        else f + 1.0

    [<Name "RoundMode">]
    static member Round(a: double, mode: System.MidpointRounding) : double =
        match mode with
        | System.MidpointRounding.AwayFromZero ->
            let r : double = JS.Inline("Math.floor(Math.abs($0) + 0.5)", a)
            if a < 0.0 then -r else r
        | System.MidpointRounding.ToZero -> JS.Inline("Math.trunc($0)", a)
        | System.MidpointRounding.ToNegativeInfinity -> JS.Inline("Math.floor($0)", a)
        | System.MidpointRounding.ToPositiveInfinity -> JS.Inline("Math.ceil($0)", a)
        | _ -> System.Math.Round a

    /// Round(value, digits): to the nearest value with `digits` decimals, by the exact binary value
    /// (2.345 is slightly above 2.345 and gives 2.35, 1.005 slightly below and gives 1); exact ties go to even
    [<Name "RoundDigits">]
    static member Round(a: double, digits: int) : double =
        if digits < 0 || digits > 15 then raise (System.ArgumentOutOfRangeException("digits"))
        let scaled : double = a * JS.Inline("Math.pow(10, $0)", digits)
        let isTie : bool = JS.Inline("Number.isInteger($0 * 2) && !Number.isInteger($0)", scaled)
        if isTie then
            let down : double = JS.Inline("Math.floor($0)", scaled)
            let even = if JS.Inline("$0 % 2 === 0", down) then down else down + 1.0
            even / JS.Inline("Math.pow(10, $0)", digits)
        else
            JS.Inline("Number(Math.abs($0).toFixed($1)) * Math.sign($0)", a, digits)

    /// `<` and `>` work for all number types and bigint
    [<Name "Clamp">]
    static member private ClampAny<'T>(value: 'T, min: 'T, max: 'T) : 'T =
        if min >. max then raise (System.ArgumentException("min must be less than or equal to max"))
        elif value <. min then min elif value >. max then max else value

    [<Inline>]
    static member Clamp(value: int, min: int, max: int) =
        MathProxy.ClampAny<int>(value, min, max)

    [<Inline>]
    static member Clamp(value: double, min: double, max: double) =
        MathProxy.ClampAny<double>(value, min, max)

    [<Inline>]
    static member Clamp(value: int64, min: int64, max: int64) =
        MathProxy.ClampAny<int64>(value, min, max)

    [<Inline>]
    static member Sign(value: sbyte) = sign value

    [<Inline>]
    static member Sign(value: int16) = sign value

    [<Inline>]
    static member Sign(value: int) = sign value

    [<Inline>]
    static member Sign(value: int64) = sign value

    [<Inline>]
    static member Sign(value: single) = sign value

    [<Inline>]
    static member Sign(value: double) = sign value

    [<Inline "Math.sin($a)">]
    static member Sin(a: double) = X<double>

    [<Inline>]
    static member Sinh(value: double) = sinh value

    [<Inline "Math.sqrt($d)">]
    static member Sqrt(d: double) = X<double>

    [<Inline "Math.tan($a)">]
    static member Tan(a: double) = X<double>

    [<Inline>]
    static member Tanh(value: double) = tanh value

    [<Inline>]
    static member Truncate(d: double) = truncate d

