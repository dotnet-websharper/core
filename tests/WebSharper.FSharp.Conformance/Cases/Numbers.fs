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
open WebSharper
open Conformance.H

[<JavaScript>]
module Numbers =
    let private big () = Int32.MaxValue
    let private bigL () = Int64.MaxValue
    let private zero () = 0
    let private n64 (x: int) = int64 x
    [<Measure>]
    type unit1
    [<Inline>]
    let inline private rangeOf (a: ^T) (step: ^T) (b: ^T) = [ a .. step .. b ]
    let private zeroF () = 0.0
    let private n (x: int) = x

    let Cases () = [
        C "int.overflow.wraps" (fun () -> string (big () + 1))
        C "int.multiply.wraps" (fun () -> string (big () * 2))
        C "int.negate.min" (fun () -> string (-(Int32.MinValue + n 0)))
        C "int.division.truncates" (fun () -> string (-7 / n 2) + "," + string (7 / n -2))
        C "int.remainder.sign" (fun () -> string (-7 % n 3) + "," + string (7 % n -3))
        C "int.divide.zero" (fun () -> string (1 / zero ()))
        C "int.modulo.zero" (fun () -> string (1 % zero ()))
        C "int64.overflow.wraps" (fun () -> string (bigL () + 1L))
        C "int64.large" (fun () -> string (9007199254740993L + int64 (n 0)))
        C "int64.multiply" (fun () -> string (123456789L * int64 (n 1000000)))
        C "int64.division" (fun () -> string (-9000000000000000007L / int64 (n 2)))
        C "uint32.wraps" (fun () -> string (0u - uint32 (n 1)))
        C "byte.wraps" (fun () -> string (255uy + byte (n 1)))
        C "sbyte.wraps" (fun () -> string (127y + sbyte (n 1)))
        C "int16.wraps" (fun () -> string (32767s + int16 (n 1)))
        C "int.multiply.large" (fun () -> let x = (1 <<< 28) + n 1 in string (x * x) + "," + string (uint32 (n -1) * uint32 (n -1)))
        C "int.wrap.chain" (fun () -> string (big () + big () + big ()) + "," + string (big () * 3 + n 7) + "," + B (big () + 1 > 0))
        C "uint32.divide" (fun () -> string (uint32 (n -6) / 1u) + "," + string (int16 (n -32768) / -1s) + "," + string (sbyte (n -128) / -1y))
        C "narrow.bitwise" (fun () -> string (~~~ (byte (n 250))) + "," + string (byte (n 250) <<< 1) + "," + string (1uy <<< n 9) + "," + string (120y <<< n 1) + "," + string (~~~ (uint16 (n 0))))
        C "shift.count.mask" (fun () -> string (1L <<< n 65) + "," + string (-8L >>> n -1) + "," + string (n 1 <<< n 33) + "," + string (~~~ (uint64 (n 0))))
        C "checked.ok" (fun () -> string (Checked.(+) 1 (n 2)) + "," + string (Checked.int64 (n 5)) + "," + string (Checked.byte 2.7) + "," + string (Checked.(~-) (n 4)))
        C "checked.overflow.more" (fun () -> let t f = (try string (f ()) with :? OverflowException -> "overflow") in t (fun () -> Checked.(*) (big ()) 2) + "," + t (fun () -> Checked.byte (n 300)) + "," + t (fun () -> Checked.(-) Int32.MinValue (n 1)) + "," + t (fun () -> Checked.int nan))
        C "uint64.max" (fun () -> string (UInt64.MaxValue - uint64 (n 0)))
        C "checked.overflow" (fun () -> string (Checked.(+) (big ()) 1))
        C "checked.int.conversion" (fun () -> string (Checked.int 3000000000.0))
        C "conversion.int.of.float" (fun () -> string (int 3.99) + "," + string (int -3.99))
        C "conversion.byte.of.int" (fun () -> string (byte (n 300)))
        C "conversion.int.of.string" (fun () -> string (int "42"))
        C "conversion.int.of.bad.string" (fun () -> string (int "4x2"))
        C "conversion.float.of.string" (fun () -> string (float "2.5"))
        C "conversion.float.of.bad.string" (fun () -> string (float "4x2"))
        C "conversion.int64.of.string" (fun () -> string (int64 " -0x1F") + "," + string (int64 "+12"))
        C "conversion.int64.of.bad.string" (fun () -> string (int64 ""))
        C "conversion.int.of.char" (fun () -> string (int 'A'))
        C "conversion.char.of.int" (fun () -> string (char (n 66)))
        C "conversion.int64.of.int" (fun () -> string (int64 (n -5)))
        C "conversion.uint32.of.negative" (fun () -> string (uint32 (n -1)))
        C "int.parse" (fun () -> string (Int32.Parse "-17"))
        C "int.parse.bad" (fun () -> string (Int32.Parse "abc"))
        C "int.parse.overflow" (fun () -> string (Int32.Parse "3000000000"))
        C "int.tryparse" (fun () -> match Int32.TryParse "12" with | true, v -> string v | _ -> "no")
        C "int.tryparse.bad" (fun () -> match Int32.TryParse "1.5" with | true, v -> string v | _ -> "no")
        C "int.tryparse.formats" (fun () -> [ ""; " "; "1.0"; "1e3"; "0x10"; " +12 "; "-0"; "1,000"; "1 2" ] |> List.map (fun s -> match Int32.TryParse s with | true, v -> string v | _ -> "no") |> String.concat ";")
        C "int64.tryparse.formats" (fun () -> [ ""; " "; "1.0"; "1e3"; "0x10"; " +12 "; "-7"; "9223372036854775808" ] |> List.map (fun s -> match Int64.TryParse s with | true, v -> string v | _ -> "no") |> String.concat ";")
        C "float.tostring" (fun () -> string 1.5 + "," + string 2.0 + "," + string 0.1)
        C "float.tostring.large" (fun () -> string 1e21 + "," + string 123456789012.0)
        C "float.tostring.small" (fun () -> string 1e-7)
        C "float.nan" (fun () -> string nan + "," + string infinity + "," + string -infinity)
        C "float.divide.zero" (fun () -> string (1.0 / zeroF ()))
        C "float.nan.equality" (fun () -> B (nan = nan) + "," + B (nan <> nan))
        C "float.compare.nan" (fun () -> string (compare nan 1.0))
        C "float.round.banker" (fun () -> string (round 2.5) + "," + string (round 3.5) + "," + string (round -2.5))
        C "float.math.round" (fun () -> string (Math.Round 0.5) + "," + string (Math.Round 1.5))
        C "float.math.round.digits" (fun () -> string (Math.Round(2.345, 2)))
        C "float.truncate" (fun () -> string (truncate -2.7) + "," + string (floor -2.7) + "," + string (ceil -2.2))
        C "float32.precision" (fun () -> string (float32 0.1))
        C "float32.arith" (fun () -> string (0.1f + 0.2f))
        C "float.sum" (fun () -> string (0.1 + 0.2))
        C "float.parse" (fun () -> string (Double.Parse "1e3"))
        C "float.parse.bad" (fun () -> string (Double.Parse "x"))
        C "float.parse.formats" (fun () -> [ ""; " "; "x"; "0x10"; "1,234.5"; ",1"; "1,,2"; "1,.5"; "5."; ".5"; "."; "-.5e-1"; "1e"; "1e400"; " +2 "; "\t3\n"; "infinity"; "-Infinity"; "+NaN"; "-nan"; "1-"; "--1"; "$1"; "(1)" ] |> List.map (fun s -> (try string (Double.Parse(s, System.Globalization.CultureInfo.InvariantCulture)) with e -> e.Message)) |> String.concat ";")
        C "float.tryparse.formats" (fun () -> [ ""; "2.5"; "2.5.1"; null ] |> List.map (fun s -> let ok, v = Double.TryParse s in B ok + string v) |> String.concat ";")
        C "float.tostring.format" (fun () -> (3.14159).ToString("F2"))
        C "float.tostring.n" (fun () -> (1234567.891).ToString("N2"))
        C "int.tostring.d" (fun () -> (42).ToString("D5"))
        C "int.tostring.x" (fun () -> (255).ToString("X") + "," + (255).ToString("x4"))
#if !JS
        C "decimal.add" (fun () -> string (0.1M + 0.2M))
#else
        C "decimal.add" (fun () -> "WS-COMPILE-ERROR")
#endif
#if !JS
        C "decimal.divide" (fun () -> string (1M / 3M))
#else
        C "decimal.divide" (fun () -> "WS-COMPILE-ERROR")
#endif
        C "bigint.pow" (fun () -> string (bigint 2 ** 100))
        C "bigint.divide" (fun () -> string (bigint.Parse "1000000000000000000000" / bigint 7))
        C "pown.int" (fun () -> string (pown 3 (n 4)) + "," + string (pown -3 (n 3)) + "," + string (pown (n 2) -2) + "," + string (pown (n -1) -3) + "," + string (pown (n 0) 0))
        C "pown.int64" (fun () -> string (pown 10L 18) + "," + string (pown 3UL (n 40)) + "," + string (pown 2L -1) + "," + string (pown -1L -3))
        C "pown.bigint" (fun () -> string (pown 10I (n 30)) + "," + string (pown 2I -1) + "," + string (pown 1I -1))
        C "pown.small" (fun () -> string (pown 3uy 5) + "," + string (pown -2s 15) + "," + string (pown 7u 11))
        C "pown.overflow" (fun () -> string (try pown 3 40 with :? OverflowException -> -1) + "," + string (try pown 3L (n 50) with :? OverflowException -> -1L) + "," + string (try pown 3uy (n 7) with :? OverflowException -> 0uy))
        C "pown.zero.negative" (fun () -> string (try pown (n 0) -1 with :? DivideByZeroException -> -1) + "," + string (try pown 0L -1 with :? DivideByZeroException -> -1L))
        C "unchecked.default.struct.tuple" (fun () -> let struct (a, b) = Unchecked.defaultof<struct (int * string)> in string a + "," + string (isNull b))
        C "unchecked.default.bool.char" (fun () -> string (Unchecked.defaultof<bool> = false) + "," + string (int Unchecked.defaultof<char>))
        C "unchecked.default.guid.keyvaluepair" (fun () -> string (Unchecked.defaultof<Guid> = Guid.Empty) + "," + string Unchecked.defaultof<System.Collections.Generic.KeyValuePair<int, string>>.Key)
        C "pown" (fun () -> string (pown 2 10) + "," + string (pown 2.0 -2))
        C "abs.sign" (fun () -> string (abs (n -5)) + "," + string (sign (n -5)) + "," + string (sign -0.0))
        C "abs.min.int" (fun () -> string (abs Int32.MinValue))
        C "min.max" (fun () -> string (min 3 (n 5)) + "," + string (max 3.0 nan))
        C "sqrt.negative" (fun () -> string (sqrt -1.0))
        C "math.pow" (fun () -> string (2.0 ** 0.5))
        C "bitwise.ops" (fun () -> string (n 12 &&& 10) + "," + string (n 12 ||| 3) + "," + string (n 12 ^^^ 5) + "," + string (~~~ (n 0)))
        C "bitwise.shift" (fun () -> string (n 1 <<< 31) + "," + string (n -16 >>> 2) + "," + string (n 1 <<< 33))
        C "bitwise.shift.uint" (fun () -> string (0x80000000u >>> 31))
        C "bitwise.int64" (fun () -> string (1L <<< 40))
        C "hex.literal" (fun () -> string 0xFF + "," + string 0b1010 + "," + string 0o17)
        C "int.compare" (fun () -> string (compare 1 (n 2)) + "," + string (compare "b" "a"))
        C "int.max.value" (fun () -> string Int32.MaxValue + "," + string Int64.MinValue)
        C "char.arith" (fun () -> string (char (int 'a' + n 1)))
        C "range.step" (fun () -> Ji [ 10 .. -3 .. 0 ])
        C "range.float" (fun () -> J (List.map string [ 0.0 .. 0.5 .. 1.5 ]))
        C "range.int64" (fun () -> J (Seq.map string [ 1L .. n64 3 ]))
        C "range.int64.empty" (fun () -> J (Seq.map string [ 3L .. n64 1 ]))
        C "range.int64.step" (fun () -> J (Seq.map string [ 1L .. 3L .. n64 11 ]))
        C "range.int64.step.down" (fun () -> J (Seq.map string [ n64 3 .. -1L .. 1L ]))
        C "range.int64.step.down.uneven" (fun () -> J (Seq.map string [ n64 10 .. -4L .. -3L ]))
        C "range.int64.step.empty" (fun () -> J (Seq.map string (Seq.append [ n64 1 .. -1L .. 3L ] [ n64 3 .. 1L .. 1L ])))
        C "range.int64.step.single" (fun () -> J (Seq.map string (Seq.append [ n64 2 .. -1L .. 2L ] [ n64 2 .. 5L .. 2L ])))
        C "range.int64.limits" (fun () -> J (Seq.map string (Seq.append [ Int64.MaxValue - n64 1 .. Int64.MaxValue ] [ Int64.MinValue + n64 5 .. -3L .. Int64.MinValue ])))
        C "range.int64.step.zero" (fun () -> J (Seq.map string (Seq.truncate 3 (seq { 1L .. n64 0 .. 3L }))))
        C "range.int64.for" (fun () -> let mutable s = "" in (for i in n64 9 .. -3L .. 1L do s <- s + string i + ";"); s)
        C "range.int64.array.seq" (fun () -> J (Seq.map string [| n64 3 .. -1L .. 1L |]) + J (Seq.map string (seq { n64 3 .. -1L .. 1L })))
        C "range.uint64.step" (fun () -> J (Seq.map string [ 1UL .. 2UL .. uint64 (n 7) ]))
        C "range.uint64.limit" (fun () -> J (Seq.map string [ UInt64.MaxValue - uint64 (n 3) .. 2UL .. UInt64.MaxValue ]))
        C "range.bigint" (fun () -> J (Seq.map string [ 1I .. bigint (n 3) ]))
        C "range.bigint.step" (fun () -> J (Seq.map string [ 1I .. 4I .. bigint (n 10) ]))
        C "range.bigint.step.down" (fun () -> J (Seq.map string [ bigint (n 3) .. -1I .. 1I ]))
        C "range.bigint.step.empty" (fun () -> J (Seq.map string (Seq.append [ bigint (n 1) .. -1I .. 3I ] [ bigint (n 3) .. 1I .. 1I ])))
        C "range.bigint.step.zero" (fun () -> J (Seq.map string (Seq.truncate 3 (seq { 1I .. bigint (n 0) .. 3I }))))
        C "range.char" (fun () -> J (Seq.map string [ 'a' .. char (n 100) ]))
        C "range.char.empty" (fun () -> J (Seq.map string [ 'd' .. char (n 97) ]))
        C "range.char.step" (fun () -> J (Seq.map string [ 'a' .. char (n 2) .. 'h' ]))
        C "range.char.step.empty" (fun () -> J (Seq.map string [ 'h' .. char (n 2) .. 'a' ]))
        C "range.char.step.close" (fun () -> J (Seq.map string [ 'c' .. char (n 5) .. 'a' ]))
        C "range.char.step.zero" (fun () -> J (Seq.map string (Seq.truncate 3 (seq { 'a' .. char (n 0) .. 'c' }))))
        C "range.step.zero" (fun () -> Ji (Seq.truncate 3 (seq { 1 .. n 0 .. 3 })))
        C "range.step.empty" (fun () -> Ji [ 1 .. n -1 .. 3 ] + Ji [ 3 .. n 1 .. 1 ])
        C "range.step.single" (fun () -> Ji [ 2 .. n -1 .. 2 ] + Ji [ 2 .. n 7 .. 2 ])
        C "range.int.limits" (fun () -> Ji [ Int32.MaxValue - n 1 .. Int32.MaxValue ] + Ji [ Int32.MaxValue - n 4 .. 3 .. Int32.MaxValue ] + Ji [ Int32.MinValue + n 4 .. -3 .. Int32.MinValue ])
        C "range.byte" (fun () -> J (Seq.map string (Seq.append [ byte (n 253) .. 255uy ] [ byte (n 250) .. 2uy .. 255uy ])))
        C "range.sbyte.step.down" (fun () -> J (Seq.map string [ sbyte (n 5) .. -4y .. -5y ]))
        C "range.uint32" (fun () -> J (Seq.map string [ uint32 (n 1) .. 2u .. 6u ]))
        C "range.float.default" (fun () -> J (Seq.map string [ 1.0 .. float (n 3) + 0.5 ]))
        C "range.float.default.empty" (fun () -> J (Seq.map string [ 1.0 .. float (n 0) + 0.5 ]))
        C "range.float.step.down" (fun () -> J (Seq.map string [ float (n 2) .. -0.5 .. 0.0 ]))
        C "range.float.step.whole" (fun () -> J (Seq.map string [ 0.0 .. 0.1 .. float (n 1) ]))
        C "range.float.step.uneven" (fun () -> J (Seq.map string [ 0.0 .. 0.1 .. float (n 1) + 0.05 ]))
        C "range.float.step.empty" (fun () -> J (Seq.map string [ 0.0 .. -0.1 .. float (n 1) ]))
        C "range.float.step.zero" (fun () -> J (Seq.map string (Seq.truncate 3 (seq { 0.0 .. float (n 0) .. 1.0 }))))
        C "range.float.start" (fun () -> J (Seq.map string [ 0.1 .. float (n 11) ]))
        C "range.float.step.end" (fun () -> J (Seq.map string [ 0.0 .. 0.1 .. float (n 3) / 10.0 ]) + J (Seq.map string [ 0.0 .. 0.1 .. float (n 7) * 0.1 ]))
        C "range.float.step.lost" (fun () -> string (Seq.length [ 1e16 .. 1.0 .. 1e16 + float (n 3) ]) + "," + string (Seq.length [ 1e17 .. 1.5 .. 1e17 + float (n 64) ]))
        C "range.float.infinity" (fun () -> J (Seq.map string (Seq.truncate 3 (seq { float (n 1) .. infinity }))) + string (Seq.length [ infinity .. float (n 1) .. infinity ]) + string (Seq.length [ float (n 1) .. -infinity ]))
        C "range.float32" (fun () -> J (Seq.map string [ 1.0f .. -0.25f .. float32 (n 0) ]))
        C "range.seq.twice" (fun () -> let s = seq { n64 3 .. -1L .. 1L } in string (Seq.sum s) + "," + string (Seq.sum s))
        C "range.float.nan" (fun () -> J (Seq.map string (Seq.truncate 3 (seq { float (n 0) .. nan }))))
        C "range.generic" (fun () -> J (Seq.map string (rangeOf (n64 3) -1L 1L)) + J (Seq.map string (rangeOf (n 3) -1 1)))
        C "range.measure" (fun () -> J (Seq.map string [ n64 3 * 1L<unit1> .. -1L<unit1> .. 1L<unit1> ]) + J (Seq.map string [ n 3 * 1<unit1> .. -1<unit1> .. 1<unit1> ]))
        C "incr.decr" (fun () -> let r = ref 0 in incr r; incr r; decr r; string r.Value)
    ]
