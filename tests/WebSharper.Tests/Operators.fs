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

module WebSharper.Tests.Operators

open WebSharper
open WebSharper.JavaScript
open WebSharper.Testing
module R = WebSharper.Testing.RandomValues

type CustomNumber(x: int) =
    let inner = x

    member this.Inner = inner
    static member op_Multiply(cn1: CustomNumber, cn2: CustomNumber) =
        cn1.Inner * cn2.Inner


[<Proxy(typeof<CustomNumber>)>]
type internal CN =
    
    [<Inline "$x">]
    new (x: int) = {}

    [<Inline "$this.x">]
    member this.Inner = X<int>

    [<Inline "55">]
    static member op_Multiply(cn1: CustomNumber, cn2: CustomNumber) = X<int>


[<JavaScript>]
type IValue<'T> =
    abstract member Value : 'T with get
    
[<JavaScript; Inline>]
let inline ( !! ) (o: ^x) : ^a = (^x: (member Value: ^a with get) o)

type WithValue<^x, ^a when ^x: (member Value: ^a with get)> = ^x 

[<JavaScript; Inline>]
let inline ( !!! ) (o: ^x) : ^a when WithValue<^x, ^a> = o.Value

[<JavaScript>] 
type IntWithAdd(x) =
    member this.Value = x

    static member Add (x: IntWithAdd, y) = x.Value + y
    static member Add (x, y: IntWithAdd) = x + y.Value

    static member (~-) (x: IntWithAdd) =
       IntWithAdd(-x.Value * 2)

    static member (~~~) (x: IntWithAdd) =
       IntWithAdd(~~~x.Value * 2)

    static member (|||) (x: IntWithAdd, y: IntWithAdd) =
       IntWithAdd((x.Value ||| y.Value) + 1)

    static member (|?|) (x: IntWithAdd, y: IntWithAdd) =
       IntWithAdd((x.Value ||| y.Value) + 2)

    static member (<<<) (x: IntWithAdd, y: int) =
       IntWithAdd((x.Value <<< y) + 1)

    static member Sin (x: IntWithAdd) =
       IntWithAdd(3) 

[<JavaScript; Inline>]
let inline ( ++ ) (a: ^x) (b: ^y) : ^a = ((^x or ^y): (static member Add: ^x * ^y -> ^a) (a, b))

[<JavaScript>] 
type OpOverload(x: int) =
    member this.Value = x
    
    static member (+) (x: OpOverload, y: OpOverload) = x.Value + y.Value + 1
    
    [<Inline>]
    static member (+) (x: OpOverload, y: int) = x + OpOverload y + 2

    [<Inline>]
    static member (+) (x: int, y: OpOverload) = OpOverload x + y + 3

[<JavaScript>] 
type OpOverload<'T>(x: int) =
    member this.Value = x
    
    static member FromNonGeneric<'T>(x: OpOverload) = OpOverload<'T> (x.Value)

    static member (+) (x: OpOverload<'T>, y: OpOverload<'U>) = x.Value + y.Value + 5
    
    [<Inline>]
    static member (+) (x: OpOverload<'T>, y: int) = x + OpOverload<'T> y + 5

    [<Inline>]
    static member (+) (x: int, y: OpOverload<'T>) = OpOverload<'T> x + y + 6

    [<Inline>]
    static member (+) (x: OpOverload<'T>, y: OpOverload) = x + OpOverload.FromNonGeneric y + 7

    [<Inline>]
    static member (+) (x: OpOverload, y: OpOverload<'T>) = OpOverload.FromNonGeneric x + y + 8

[<JavaScript>]
type Singletons =
    | Case0
    | Case1
    | Case2

[<JavaScript>]
module ExtensionOperators =
    type System.String with
        static member ( * ) (s: string, n: int) = String.replicate n s

        [<Inline>]
        static member (/) (s: string, n: int) = s.Substring(0, n)

    [<Inline>]
    let inline multiply (x: ^T) (n: int) = x * n

    [<Inline>]
    let inline divide (x: ^T) (n: int) = x / n

    #nowarn "77" // Explicit constraints on standard operator names.
    [<Inline>]
    let inline multiplyViaConstraint (x: ^T) (n: int) : ^T =
        (^T : (static member ( * ) : ^T * int -> ^T) (x, n))
    #warnon "77"

open ExtensionOperators

/// A stand-in for a decimal on a JavaScript number, with the methods of decimal.js that ranges and type tests use
[<JavaScript>]
type DecimalStandIn =
    {
        n: float
        plus: obj -> DecimalStandIn
        comparedTo: obj -> int
        toString: unit -> string
    }

[<JavaScript>]
let rec private decimalStandIn (n: float) : DecimalStandIn =
    let value (x: obj) = if x :? float then As<float> x else (As<DecimalStandIn> x).n
    {
        n = n
        plus = fun x -> decimalStandIn (n + value x)
        comparedTo = fun x -> sign (n - value x)
        toString = fun () -> string n
    }

[<JavaScript>]
let DecimalNumber (n: float) = As<decimal> (decimalStandIn n)

/// An object with the fields and the methods of a decimal.js number: its sign,
/// exponent and digits, seven in each item.
[<Inline "((s, e, d) => { const n = s * parseFloat(d[0] + (d[1] ? '.' + d[1] : '')); return Object.assign(Object.create({ comparedTo(o) { return n < o.toNumber() ? -1 : n > o.toNumber() ? 1 : 0 }, toNumber() { return n }, toString() { return String(n) } }), { s, e, d }) })($s, $e, $d)">]
let DecimalJs (s: int) (e: int) (d: int[]) = X<System.IComparable>

[<Inline>]
let inline RangeOf (first: ^T) (step: ^T) (last: ^T) = [ first .. step .. last ]

(* TODO: the coverage of the Operators module is far from complete. *)
[<JavaScript>]
let Tests =

    TestCategory "Operators" {

        Test "=" {
            equal null null
            notEqual null (obj ())
            notEqual (obj ()) null
        }

        Test "+" {
            equal (1 + 2) 3
        }

        Test "max" {
            equal (max 1 3) 3
            equal (max "asdf" "asdg") "asdg"
            equal (max (1, 2) (2, 1)) (2, 1)
        }

        Test "min" {
            equal (min 1 3) 1
            equal (min "asdf" "asdg") "asdf"
            equal (min (1, 2) (2, 1)) (1, 2)
            property (fun (x: int, y: int) -> Do {
                isTrue (max x y >= min x y)
            })
        }

        let add1 = ((+) 1)
        let twice = (( * ) 2)
        let add (x, y) = x + y

        Test ">>" {
            equal ((List.length >> add1 >> twice) [1; 2]) 6
            equal ((id >> add) (1, 2)) 3
        }

        Test "<<" {
            equal ((twice << add1 << List.length) [1; 2]) 6
            equal ((add << id) (1, 2)) 3
        }

        Test "|>" {
            equal ((1, 2) |> add) 3
            equal (0 |> add1 |> twice |> add1) 3   
            let x = ref 0
            equal ((1 |> fun a -> x := a); !x) 1
        }

        Test "<|" {
            equal (add <| (1, 2)) 3
        }

        Test "!" {
            let r = ref 3
            equal !r 3
        }

        Test ":=" {
            let r = ref 3
            r := 4
            equal !r 4
        }

        Test "incr" {
            let r = ref 3
            incr r
            equal !r 4
        }

        Test "decr" {
            let r = ref 3
            decr r
            equal !r 2
        }

        Test "int" {
            equal (int "3") 3
            equal (int 3.5) 3
            equal (int -3.5) -3
            equal (int 'a') 97
            equal (int "0b10101") 21
            equal (int "0x42") 66
        }

        Test "float" {
            equal (float "3.5") 3.5
            equal (float "1e3") 1000.
            equal (float 'a') 97.
        }

        Test "|>!" {
            let a =
                ref 1
                |>! incr
            equal !a 2
        }

        Test "trait call" {
            let r = ref 3
            equal !!r 3
            let i = { new IValue<int> with member this.Value = 4 }
            equal !!i 4
        }
 
        Test "F# 7 trait call" {
            let r = ref 3
            equal !!!r 3
            let i = { new IValue<int> with member this.Value = 4 }
            equal !!!i 4
        }

        Test "trait call with multiple types" {
            let a = IntWithAdd 40
            equal (IntWithAdd.Add (a, 2)) 42
            equal (a ++ 2) 42
            equal (2 ++ a) 42
        }

        Test "overloaded operators" {
            let a = OpOverload 1
            let b = OpOverload<string> 1
            let c = OpOverload<bool> 1
            equal (a + a) 3
            equal (a + 1) 5
            equal (1 + a) 6
            equal (b + b) 7
            equal (b + c) 7
            equal (b + 1) 12
            equal (1 + b) 13
            equal (a + b) 15
            equal (b + a) 14
        }

        Test "Operators via type extensions" {
            equal (ExtensionOperators.multiply "ha" 3) "hahaha"
            equal (ExtensionOperators.multiply "ha" 0) ""
            equal (ExtensionOperators.multiply 6 7) 42
            equal (ExtensionOperators.multiply "ha" (ExtensionOperators.multiply 2 3)) "hahahahahaha"
            equal (ExtensionOperators.divide "hello" 2) "he"
            equal (ExtensionOperators.divide 84 2) 42
            equal (ExtensionOperators.multiplyViaConstraint "ab" 2) "abab"
            equal (ExtensionOperators.multiplyViaConstraint 6 7) 42
        }

        Test "taking unit" {
            let x = ref 0
            let f() = x := !x + 1
            f()
            f()
            equal !x 2 
        }

        Test "singleton union case comparisons" {
            let u = Case1
            isTrue (u = Case1) 
            isTrue (u < Case2) 
            isTrue (Case0 < u) 
            isTrue (Case0 < Case2)
        }

        Test "* op proxy" {
            let u1 = CustomNumber(5)
            let u2 = CustomNumber(6)
            equal (u1*u2) 55
        }

        Test "custom unary op" {
            let u1 = IntWithAdd(5)
            equal (-u1).Value -10
        }

        Test "custom bitwise op" {
            let u1 = IntWithAdd(5)
            let u2 = IntWithAdd(6)
            equal (u1 ||| u2).Value ((5 ||| 6) + 1)
            equal (u1 |?| u2).Value ((5 ||| 6) + 2)
            let u3 = IntWithAdd(1000)
            equal (~~~u3).Value -2002
        }

        Test "custom shift op" {
            let u1 = IntWithAdd(5)
            equal (u1 <<< 1).Value ((5 <<< 1) + 1)
        }

        Test "<<<" {
            equal (20y <<< 2) 80y
            equal (20s <<< 8) 5120s
            equal (20 <<< 16) 1310720
            equal (20L <<< 32) 85899345920L
        }

        Test ">>>" {
            equal (80y >>> 2) 20y
            equal (5120s >>> 8) 20s
            equal (1310720 >>> 16) 20
            equal (85899345920L >>> 32) 20L
        }

        Test "custom trigonometric function" {
            let u1 = IntWithAdd(5)
            equal (sin u1).Value 3
        }

        Test "Ranges of decimals" {
            let s (x: seq<decimal>) = x |> Seq.map string |> String.concat ","
            let d = DecimalNumber
            equal (s (seq { d 1. .. d 3. })) "1,2,3"
            equal (s (seq { d 1.5 .. d 3. })) "1.5,2.5"
            equal (s (seq { d 3. .. d 1. })) ""
            equal (s (seq { d 1. .. d 0.5 .. d 2.5 })) "1,1.5,2,2.5"
            equal (s (seq { d 3. .. d -1. .. d 1. })) "3,2,1"
            equal (s (List.toSeq [ d 1. .. d 2. ])) "1,2"
            raises (seq { d 1. .. d 0. .. d 2. } |> Seq.length)
        }

        Test "Ranges of int64 and bigint" {
            equal [ 1L .. 3L ] [ 1L; 2L; 3L ]
            equal [ 3L .. -1L .. 1L ] [ 3L; 2L; 1L ]
            equal [ 10L .. -4L .. -3L ] [ 10L; 6L; 2L; -2L ]
            equal [ 1L .. -1L .. 3L ] []
            equal [ 3L .. 1L .. 1L ] []
            equal [| 1UL .. 2UL .. 6UL |] [| 1UL; 3UL; 5UL |]
            equal [ 3I .. -1I .. 1I ] [ 3I; 2I; 1I ]
            let loop () =
                let items = ResizeArray()
                for i in 9L .. -3L .. 1L do items.Add i
                List.ofSeq items
            equal (loop ()) [ 9L; 6L; 3L ]
            equal (RangeOf 3L -1L 1L) [ 3L; 2L; 1L ]
            equal (RangeOf 3 -1 1) [ 3; 2; 1 ]
        }

        Test "Ranges of chars" {
            equal [ 'a' .. 'd' ] [ 'a'; 'b'; 'c'; 'd' ]
            equal [ 'a' .. '\002' .. 'h' ] [ 'a'; 'c'; 'e'; 'g' ]
            equal [ 'c' .. '\005' .. 'a' ] []
        }

        Test "Ranges of floats" {
            equal [ 1.0 .. 3.5 ] [ 1.0; 2.0; 3.0 ]
            equal [ 2.0 .. -0.5 .. 1.0 ] [ 2.0; 1.5; 1.0 ]
            // whole number of steps: multiplied, otherwise added up
            equal (List.item 8 [ 0.0 .. 0.1 .. 1.0 ]) 0.8
            equal (List.item 8 [ 0.0 .. 0.1 .. 1.05 ]) 0.7999999999999999
        }

        Test "The step of a range cannot be zero" {
            raises (seq { 1 .. 0 .. 3 } |> Seq.truncate 3 |> Seq.length)
            raises (seq { 1L .. 0L .. 3L } |> Seq.truncate 3 |> Seq.length)
            raises (seq { 1.0 .. 0.0 .. 3.0 } |> Seq.truncate 3 |> Seq.length)
            raises (seq { 'a' .. '\000' .. 'c' } |> Seq.truncate 3 |> Seq.length)
        }

        Test "Type test of a decimal" {
            let isDecimal (o: obj) = match o with :? decimal -> true | _ -> false
            isTrue (isDecimal (box (DecimalNumber 1.5)))
            isFalse (isDecimal (box 1.5))
            isFalse (isDecimal (box "1.5"))
            isFalse (isDecimal null)
        }

        Test "decimal.js objects, as the decimals of WebSharper.MathJS" {
            let d = DecimalJs
            equal (compare (d 1 0 [| 2 |]) (d 1 0 [| 1; 5000000 |])) 1
            equal (compare (d 1 0 [| 1; 5000000 |]) (d 1 0 [| 2 |])) -1
            equal (compare (d -1 0 [| 3 |]) (d 1 0 [| 1 |])) -1
            isTrue ([ d 1 0 [| 2 |]; d 1 0 [| 1; 5000000 |]; d 1 1 [| 10 |]; d -1 0 [| 3 |] ] |> List.sort |> List.map string = [ "-3"; "1.5"; "2"; "10" ])
            isTrue ((1, d 1 0 [| 2 |]) > (1, d 1 0 [| 1; 5000000 |]))
            // -0 is 0
            isTrue (Some (d -1 0 [| 0 |]) = Some (d 1 0 [| 0 |]))
            isTrue (hash (d -1 0 [| 0 |]) = hash (d 1 0 [| 0 |]))
            isFalse (Some (d 1 0 [| 2 |]) = Some (d 1 0 [| 1; 5000000 |]))
        }

        Test "#860 tryUnbox and Failure" {
            equal (tryUnbox<string> (box "a")) (Some "a")
            equal (tryUnbox<string> (box 1)) None
            equal (tryUnbox<int> (box 1)) (Some 1)
            equal (tryUnbox<int> null) None
            equal ([ box "a"; box 1; box "b" ] |> List.choose tryUnbox<string>) [ "a"; "b" ]
            let isFailure e = match e with Failure m -> m | _ -> "other"
            equal (isFailure (Failure "msg")) "msg"
            equal (try raise (Failure "msg") with e -> e.Message) "msg"
        }

        Test "#837 ||. and &&." {
            let calls = ref 0
            let call (x: obj) =
                calls.Value <- calls.Value + 1
                x
            let a, zero, empty, one = ref "a", ref 0, ref "", ref 1
            equal (a.Value ||. call "b") (box "a")
            equal (zero.Value &&. call "b") (box 0)
            equal calls.Value 0
            equal (empty.Value ||. call "b") (box "b")
            equal (one.Value &&. call "b") (box "b")
            equal calls.Value 2
            // the right side needs statements
            let sum n =
                let mutable s = 0
                for i in 1 .. n do s <- s + i
                box s
            equal (call "" ||. (for i in 1 .. 2 do calls.Value <- calls.Value + 1
                                sum 3)) (box 6)
            equal (call "a" ||. (for i in 1 .. 2 do calls.Value <- calls.Value + 1
                                 sum 3)) (box "a")
            equal (call "a" &&. (for i in 1 .. 2 do calls.Value <- calls.Value + 1
                                 sum 3)) (box 6)
            equal (call "" &&. (for i in 1 .. 2 do calls.Value <- calls.Value + 1
                                sum 3)) (box "")
            equal calls.Value 10
        }

        Test "lock" {
            let x =
                lock (obj()) (fun () -> 1 + 1)
            equal x 2
        }
    }
