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

open System.Collections.Generic
open WebSharper
open Conformance.H

// Struct records with mutable fields: changing a copy in place does not change the original

[<JavaScript; Struct>]
type MStruct =
    { mutable V: int }
    member this.Plus k = this.V + k
    member this.Self = this

[<JavaScript; Struct>]
type MOuter = { mutable Inner: MStruct; mutable W: int }

[<JavaScript; Struct>]
type MGeneric<'T> = { mutable Item: 'T; Tag: string }

[<JavaScript>]
type MHolder = { mutable S: MStruct; Name: string }

[<JavaScript>]
type MClass(start: MStruct) =
    let mutable s = start
    member _.S = s
    member _.Set v = s <- v
    member _.Change v = s.V <- v

[<JavaScript; Struct>]
type DRecord = { X: int; Text: string; Big: int64; Flag: bool; In: MStruct }

[<JavaScript; Struct>]
type DUnion =
    | DA of a: int
    | DB of b: string

[<JavaScript; Struct>]
type DEmptyFirst =
    | SNone
    | SSome of x: int

[<Struct>]
type DPlain = { P: int; Q: bool }

[<JavaScript>]
module MutableStructState =
    let origin = { V = 1 }
    let mutable current = origin
    let mutable other = { V = 5 }
    let first (xs: 'T[]) = xs.[0]
    let same (x: 'T) = x
    let make v = { V = v }
    let setField (r: byref<MStruct>) = r.V <- 9
    let getField (r: byref<MStruct>) = r.V
    let getFieldIn (r: inref<MStruct>) = r.V
    let callMember (r: byref<MStruct>) = r.Plus 2
    let passOn (r: byref<MStruct>) = setField &r; r.V <- r.V + 1
    let setNested (r: byref<MOuter>) = r.Inner.V <- 7; r.W <- r.Inner.V + 1
    let passNested (r: byref<MOuter>) = setField &r.Inner
    let replaceThenSet (r: byref<MStruct>) (v: MStruct) = r <- v; r.V <- r.V + 1
    let setClassField (r: byref<MHolder>) = r.S.V <- 6; r <- { S = { V = 3 }; Name = r.Name + "x" }
    let intToString (r: byref<int>) = r.ToString()
    [<Inline>]
    let inlineDefault<'T> () = Unchecked.defaultof<MGeneric<'T>>
    [<Inline>]
    let inlineTupleDefault<'T> () = Unchecked.defaultof<struct ('T * int)>
    let replaceByRef (r: byref<MStruct>) (v: MStruct) = r <- v
    let readByRef (r: byref<MStruct>) = let s = r in r <- { V = 8 }; s.V

open MutableStructState

[<JavaScript>]
module MutableStructs =
    let Cases () =
        [
        C "mutable.struct.bound" (fun () -> let mutable a = { V = 1 } in let mutable b = a in b.V <- 2; Ji [ a.V; b.V ])
        C "mutable.struct.bound.immutable" (fun () -> let mutable a = { V = 1 } in let b = a in a.V <- 2; Ji [ a.V; b.V ])
        C "mutable.struct.from.immutable" (fun () -> let a = { V = 1 } in let mutable b = a in b.V <- 2; Ji [ a.V; b.V ])
        C "mutable.struct.assigned" (fun () -> let mutable a = { V = 1 } in let mutable b = { V = 0 } in b <- a; b.V <- 2; Ji [ a.V; b.V ])
        C "mutable.struct.assigned.immutable" (fun () -> let a = { V = 1 } in let mutable b = { V = 0 } in b <- a; b.V <- 2; Ji [ a.V; b.V ])
        C "mutable.struct.conditional" (fun () -> let a = { V = 1 } in let mutable b = (if a.V = 1 then a else { V = 7 }) in b.V <- 2; Ji [ a.V; b.V ])
        C "mutable.struct.match" (fun () -> let a = { V = 1 } in let mutable b = (match a.V with 1 -> a | 2 -> { V = 3 } | _ -> origin) in b.V <- 2; Ji [ a.V; b.V ])
        C "mutable.struct.nested.let" (fun () -> let a = { V = 1 } in let mutable b = (let c = a in c) in b.V <- 2; Ji [ a.V; b.V ])
        C "mutable.struct.array.literal" (fun () -> let mutable a = { V = 1 } in let xs = [| a; a |] in xs.[0].V <- 2; Ji [ a.V; xs.[0].V; xs.[1].V ])
        C "mutable.struct.array.literal.immutable" (fun () -> let a = { V = 1 } in let xs = [| a; a |] in xs.[0].V <- 2; Ji [ a.V; xs.[0].V; xs.[1].V ])
        C "mutable.struct.from.array" (fun () -> let xs = [| { V = 1 } |] in let mutable a = xs.[0] in a.V <- 2; Ji [ xs.[0].V; a.V ])
        C "mutable.struct.from.array.immutable" (fun () -> let xs = [| { V = 1 } |] in let a = xs.[0] in xs.[0].V <- 2; Ji [ xs.[0].V; a.V ])
        C "mutable.struct.to.array" (fun () -> let mutable a = { V = 1 } in let xs = Array.create 1 { V = 0 } in xs.[0] <- a; a.V <- 2; Ji [ xs.[0].V; a.V ])
        C "mutable.struct.to.array.immutable" (fun () -> let a = { V = 1 } in let xs = [| { V = 0 } |] in xs.[0] <- a; xs.[0].V <- 2; Ji [ xs.[0].V; a.V ])
        C "mutable.struct.array.swap" (fun () -> let xs = [| { V = 1 }; { V = 2 } |] in let t = xs.[0] in xs.[0] <- xs.[1]; xs.[1] <- t; xs.[0].V <- 5; Ji [ xs.[0].V; xs.[1].V; t.V ])
        C "mutable.struct.array.item.to.item" (fun () -> let xs = [| { V = 1 }; { V = 2 } |] in xs.[0] <- xs.[1]; xs.[0].V <- 5; Ji [ xs.[0].V; xs.[1].V ])
        C "mutable.struct.array.create" (fun () -> let xs = Array.create 3 { V = 1 } in xs.[0].V <- 2; Ji [ xs.[0].V; xs.[1].V; xs.[2].V ])
        C "mutable.struct.array.copy" (fun () -> let xs = [| { V = 1 } |] in let ys = Array.copy xs in xs.[0].V <- 2; Ji [ xs.[0].V; ys.[0].V ])
        C "mutable.struct.array.functions" (fun () -> let xs = [| { V = 1 }; { V = 2 } |] in let a, b, c, d = Array.append xs xs, Array.rev xs, xs.[1..], Array.filter (fun x -> x.V > 1) xs in xs.[1].V <- 9; a.[0].V <- 8; Ji [ a.[0].V; a.[1].V; a.[2].V; b.[0].V; c.[0].V; d.[0].V; xs.[0].V ])
        C "mutable.struct.array.init" (fun () -> let a = { V = 1 } in let xs = Array.init 2 (fun _ -> a) in let ys = Array.init 2 (fun i -> { V = i }) in xs.[0].V <- 2; ys.[0].V <- 3; Ji [ a.V; xs.[0].V; xs.[1].V; ys.[0].V; ys.[1].V ])
        C "mutable.struct.array.map" (fun () -> let xs = [| { V = 1 } |] in let ys = Array.map id xs in let zs = xs |> Array.map (fun x -> { x with V = x.V + 1 }) in ys.[0].V <- 2; zs.[0].V <- 7; Ji [ xs.[0].V; ys.[0].V; zs.[0].V ])
        C "mutable.struct.array.to.list" (fun () -> let xs = [| { V = 1 } |] in let l, m, n = Array.toList xs, List.ofArray xs, List.ofSeq xs in xs.[0].V <- 2; Ji [ l.[0].V; m.[0].V; n.[0].V ])
        C "mutable.struct.list.to.array" (fun () -> let l = [ { V = 1 } ] in let xs, ys = List.toArray l, Array.ofList l in xs.[0].V <- 2; ys.[0].V <- 3; Ji [ l.[0].V; xs.[0].V; ys.[0].V ])
        C "mutable.struct.array.for" (fun () -> let xs = [| { V = 1 }; { V = 2 } |] in let l = ResizeArray() in (for x in xs do (l.Add x; xs.[1].V <- 5)); xs.[0].V <- 9; Ji (l |> Seq.map (fun x -> x.V)))
        C "mutable.struct.array.2d" (fun () -> let m = Array2D.create 2 2 { V = 1 } in m.[0, 0].V <- 2; let a = m.[0, 0] in m.[0, 0].V <- 3; Ji [ m.[0, 0].V; m.[0, 1].V; m.[1, 0].V; a.V ])
        C "mutable.struct.resizearray" (fun () -> let mutable a = { V = 1 } in let l = ResizeArray() in l.Add a; a.V <- 2; let xs = l.ToArray() in xs.[0].V <- 3; let mutable b = l.[0] in b.V <- 4; Ji [ l.[0].V; xs.[0].V; a.V; b.V ])
        C "mutable.struct.argument" (fun () -> let mutable a = { V = 1 } in let get (s: MStruct) = (fun () -> s.V) in let f = get a in a.V <- 2; Ji [ f (); a.V ])
        C "mutable.struct.generic.function" (fun () -> let a = { V = 1 } in let xs = [| a |] in let mutable b = same a in let mutable c = first xs in let d = first xs in b.V <- 2; c.V <- 3; xs.[0].V <- 4; Ji [ a.V; b.V; c.V; d.V; xs.[0].V ])
        C "mutable.struct.returned" (fun () -> let f () = (let mutable a = { V = 1 } in a.V <- a.V + 1; a) in let mutable b = f () in b.V <- b.V + 1; Ji [ b.V; (f ()).V; (make 3).V ])
        C "mutable.struct.nested.struct" (fun () -> let mutable a = { Inner = { V = 1 }; W = 1 } in let mutable b = a in b.Inner.V <- 2; b.W <- 3; let i = b.Inner in b.Inner.V <- 4; Ji [ a.Inner.V; a.W; b.Inner.V; b.W; i.V ])
        C "mutable.struct.nested.array" (fun () -> let xs = Array.create 2 { Inner = { V = 1 }; W = 1 } in xs.[0].Inner.V <- 2; Ji [ xs.[0].Inner.V; xs.[1].Inner.V ])
        C "mutable.struct.generic" (fun () -> let mutable a = { Item = { V = 1 }; Tag = "t" } in let mutable b = a in b.Item.V <- 2; Ji [ a.Item.V; b.Item.V ])
        C "mutable.struct.record.field" (fun () -> let mutable a = { V = 1 } in let h = { S = a; Name = "n" } in a.V <- 2; let b = h.S in h.S.V <- 3; Ji [ a.V; b.V; h.S.V ])
        C "mutable.struct.record.field.set" (fun () -> let a = { V = 1 } in let h = { S = { V = 0 }; Name = "n" } in h.S <- a; h.S.V <- 3; let k = { h with Name = "k" } in h.S.V <- 4; Ji [ a.V; k.S.V; h.S.V ])
        C "mutable.struct.with" (fun () -> let mutable a = { Inner = { V = 1 }; W = 1 } in let mutable b = { a with W = 2 } in b.Inner.V <- 5; Ji [ a.Inner.V; a.W; b.Inner.V; b.W ])
        C "mutable.struct.class.field" (fun () -> let a = { V = 1 } in let c = MClass a in c.Change 2; let b = c.S in c.Change 3; let d = { V = 4 } in c.Set d; c.Change 5; Ji [ a.V; b.V; d.V; c.S.V ])
        C "mutable.struct.module.value" (fun () -> current.V <- 2; let a = current in current.V <- 3; other <- origin; other.V <- 4; Ji [ origin.V; a.V; current.V; other.V ])
        C "mutable.struct.ref" (fun () -> let mutable a = { V = 1 } in let r = ref a in a.V <- 2; let mutable b = r.Value in b.V <- 3; Ji [ r.Value.V; a.V; b.V ])
        C "mutable.struct.byref" (fun () -> let mutable a = { V = 1 } in let b = a in let c = { V = 5 } in let mutable d = a in replaceByRef &d c; d.V <- 6; let e = readByRef &a in Ji [ a.V; b.V; c.V; d.V; e ])
        C "mutable.struct.byref.array" (fun () -> let xs = [| { V = 1 } |] in let a = xs.[0] in let b = { V = 2 } in replaceByRef &xs.[0] b; xs.[0].V <- 3; Ji [ a.V; b.V; xs.[0].V ])
        C "byref.field.set" (fun () -> let mutable a = { V = 1 } in let b = a in setField &a; Ji [ a.V; b.V ])
        C "byref.field.get" (fun () -> let mutable a = { V = 1 } in Ji [ getField &a; getFieldIn &a ])
        C "byref.member" (fun () -> let mutable a = { V = 1 } in let mutable n = 12 in string (callMember &a) + intToString &n)
        C "byref.passed.on" (fun () -> let mutable a = { V = 1 } in passOn &a; string a.V)
        C "byref.nested" (fun () -> let mutable a = { Inner = { V = 1 }; W = 1 } in let mutable b = a in setNested &a; passNested &b; Ji [ a.Inner.V; a.W; b.Inner.V; b.W ])
        C "byref.array.item" (fun () -> let xs = [| { V = 1 }; { V = 2 } |] in setField &xs.[0]; let r = &xs.[1] in r.V <- r.V + 4; Ji [ xs.[0].V; xs.[1].V; r.V ])
        C "byref.record.field" (fun () -> let h = { S = { V = 1 }; Name = "n" } in setField &h.S; string h.S.V)
        C "byref.replaced" (fun () -> let mutable a = { V = 1 } in let c = { V = 5 } in replaceThenSet &a c; Ji [ a.V; c.V ])
        C "byref.reference.type" (fun () -> let h = { S = { V = 1 }; Name = "n" } in let mutable k = h in setClassField &k; string h.S.V + string k.S.V + k.Name)
        C "struct.default.record" (fun () -> let r = Unchecked.defaultof<DRecord> in string r.X + B (isNull r.Text) + string (r.Big + 1L) + B r.Flag + string r.In.V)
        C "struct.default.record.equality" (fun () -> B (Unchecked.defaultof<MStruct> = { V = 0 }) + B (Unchecked.defaultof<DRecord> = { X = 0; Text = null; Big = 0L; Flag = false; In = { V = 0 } }))
        C "struct.default.record.plain" (fun () -> let r = Unchecked.defaultof<DPlain> in string r.P + B r.Q)
        C "struct.default.record.generic" (fun () -> string Unchecked.defaultof<MGeneric<int>>.Item + B Unchecked.defaultof<MGeneric<bool>>.Item + string Unchecked.defaultof<MGeneric<MStruct>>.Item.V)
        C "struct.default.inline" (fun () -> let struct (a, b) = inlineTupleDefault<bool> () in string (inlineDefault<int> ()).Item + B (inlineDefault<bool> ()).Item + B a + string b)
        C "struct.default.union" (fun () -> (match Unchecked.defaultof<DUnion> with DA a -> "A" + string a | DB b -> "B" + b) + (match Unchecked.defaultof<DEmptyFirst> with SNone -> "N" | SSome x -> string x))
        C "struct.default.union.equality" (fun () -> B (Unchecked.defaultof<DUnion> = DA 0) + B (Unchecked.defaultof<DEmptyFirst> = SNone) + B (Unchecked.defaultof<DEmptyFirst> = SSome 0))
        C "struct.default.voption.result" (fun () -> B Unchecked.defaultof<int voption>.IsNone + (match Unchecked.defaultof<Result<int, string>> with Ok a -> "ok" + string a | Error _ -> "error"))
        C "struct.default.tuple" (fun () -> let struct (a, b) = Unchecked.defaultof<struct (MStruct * int)> in Ji [ a.V; b ])
        C "struct.default.array" (fun () -> let xs = Array.zeroCreate<MStruct> 3 in xs.[0].V <- 2; let mutable a = xs.[1] in a.V <- 3; Ji [ xs.[0].V; xs.[1].V; xs.[2].V; a.V ])
        C "struct.default.array.2d" (fun () -> let m = Array2D.zeroCreate<MStruct> 2 2 in m.[0, 1].V <- 2; Ji [ m.[0, 0].V; m.[0, 1].V; m.[1, 1].V ])
        C "struct.default.array.nested" (fun () -> let xs = Array.zeroCreate<MOuter> 2 in xs.[0].Inner.V <- 2; Ji [ xs.[0].Inner.V; xs.[1].Inner.V; xs.[1].W ])
        C "struct.default.dictionary" (fun () -> let d = Dictionary<int, MStruct>() in let ok, v = d.TryGetValue 1 in B ok + string v.V)
        C "mutable.struct.tuple.option" (fun () -> let mutable a = { V = 1 } in let t, o = (a, 1), Some a in a.V <- 2; Ji [ (fst t).V; o.Value.V; a.V ])
        C "mutable.struct.members" (fun () -> let mutable a = { V = 1 } in let s = a.Self in a.V <- 2; Ji [ s.V; a.Plus 3; s.Plus 3 ])
        C "mutable.struct.equality" (fun () -> let mutable a = { V = 1 } in let b = a in let e = (a = b) in a.V <- 2; B e + B (a = b) + string (compare a b) + string a.V)
        C "mutable.struct.loop" (fun () -> let mutable a = { V = 0 } in let l = ResizeArray() in (for i in 1 .. 3 do (a.V <- i; l.Add a)); Ji (l |> Seq.map (fun x -> x.V)))
        C "mutable.struct.dictionary" (fun () -> let d = Dictionary<int, MStruct>() in let mutable a = { V = 1 } in d.[0] <- a; a.V <- 2; let mutable b = d.[0] in b.V <- 3; Ji [ d.[0].V; a.V; b.V ])
        ]
