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
open System.Collections.Generic
open System.Linq
open System.Text
open WebSharper
open Conformance.H

/// Classes of the standard library through each constructor overload, also as base classes: most overloads are inlined
/// into a call of one constructor.
[<JavaScript>]
module StdLibOverloads =
    type ArgMessage(message: string) =
        inherit ArgumentException(message)

    type ArgMessageParam(message: string, param: string) =
        inherit ArgumentException(message, param)

    type ArgDefault() =
        inherit ArgumentException()

    type NullParam(param: string) =
        inherit ArgumentNullException(param)

    type RangeParam(param: string, message: string) =
        inherit ArgumentOutOfRangeException(param, message)

    type InvalidOpDefault() =
        inherit InvalidOperationException()

    type InvalidOpInner(message: string, inner: exn) =
        inherit InvalidOperationException(message, inner)

    type Canceled(message: string) =
        inherit OperationCanceledException(message)

    type Many(errors: exn[]) =
        inherit AggregateException(errors)

    type TimeoutDefault() =
        inherit TimeoutException()

    let private log = ResizeArray<string>()

    let private logged (x: 'T) = log.Add(string (box x)); x

    type SizedDictionary(size: int) =
        inherit Dictionary<string, int>(logged size, StringComparer.OrdinalIgnoreCase)

    type SizedDictionary2(size: int) =
        inherit Dictionary<string, int>(logged size + 1)

    type LoggedArgument(code: int) =
        inherit ArgumentException(logged ("code " + string code), logged ("param " + string code))

    type LoggedNull(code: int) =
        inherit ArgumentNullException(logged ("param " + string code))

    type NameDictionary() =
        inherit Dictionary<string, int>()
        member this.AddTwice(k: string) = this.Add(k, 1); this.Add(k + k, 2)

    type NoCaseDictionary() =
        inherit Dictionary<string, int>(StringComparer.OrdinalIgnoreCase)

    type CopyDictionary(d: IDictionary<string, int>) =
        inherit Dictionary<string, int>(d)

    type NoCaseSet(items: seq<string>) =
        inherit HashSet<string>(items, StringComparer.OrdinalIgnoreCase)

    type EmptySet() =
        inherit HashSet<int>()

    type NumberSet(items: seq<int>) =
        inherit SortedSet<int>(items)

    type Chain() =
        inherit LinkedList<int>()

    type Chain2(items: seq<int>) =
        inherit LinkedList<int>(items)

    type Descending() =
        inherit Comparer<int>()
        override this.Compare(a, b) = compare b a

    type Parity() =
        inherit EqualityComparer<int>()
        override this.Equals(a: int, b: int) = a % 2 = b % 2
        override this.GetHashCode(a: int) = a % 2

    let private descending () = { new IComparer<int> with member this.Compare(a, b) = compare b a }

    let private kv (k: 'K) (v: 'V) = KeyValuePair(k, v)

    let private pairs (d: seq<KeyValuePair<string, int>>) = J [ for x in d -> x.Key.ToLower() + string x.Value ]

    let Cases () = [
        C "overload.exception.nullmessage" (fun () -> let s : string = null in J [ ArgumentException(s).Message; InvalidOperationException(s).Message; FormatException(s).Message; TimeoutException(s).Message; DivideByZeroException(s).Message; KeyNotFoundException(s).Message; NotSupportedException(s).Message ])
        C "overload.exception.nullmessage.param" (fun () -> let s : string = null in J [ ArgumentException(s, "p").Message; ArgumentNullException("p", s).Message; ArgumentOutOfRangeException("p", s).Message ])
        C "overload.exception.nullparam" (fun () -> let s : string = null in J [ ArgumentException("m", s).Message; ArgumentNullException(s).Message; ArgumentOutOfRangeException(s).Message ])
        C "overload.exception.paramname" (fun () -> J [ ArgumentException("m", "p").ParamName; ArgumentNullException("p").ParamName; ArgumentOutOfRangeException("p", "m").ParamName; string (isNull (ArgumentException("m").ParamName)) ])
        C "overload.exception.inner" (fun () -> let i = exn "i" in J [ InvalidOperationException("m", i).InnerException.Message; OperationCanceledException("m", i).InnerException.Message; string (isNull (InvalidOperationException("m").InnerException)) ])
        C "overload.exception.aggregate" (fun () -> let e = AggregateException([ exn "a"; exn "b" ]) in J [ string e.InnerExceptions.Count; e.InnerException.Message; e.Message ])
        C "overload.inherit.argument" (fun () -> J [ ArgMessage("m").Message; ArgMessageParam("m", "p").Message; ArgMessageParam("m", "p").ParamName; ArgDefault().Message ])
        C "overload.inherit.argument.derived" (fun () -> J [ NullParam("p").Message; NullParam("p").ParamName; RangeParam("p", "m").Message; RangeParam("p", "m").ParamName ])
        C "overload.inherit.other" (fun () -> J [ InvalidOpDefault().Message; InvalidOpInner("m", exn "i").InnerException.Message; Canceled("c").Message; TimeoutDefault().Message ])
        C "overload.inherit.arguments" (fun () -> log.Clear(); let e = LoggedArgument 5 in let n = LoggedNull 6 in let d = SizedDictionary 7 in d.["a"] <- 1; d.["A"] <- 2; let d2 = SizedDictionary2 8 in d2.["b"] <- 3; J [ e.Message; e.ParamName; n.Message; n.ParamName ] + pairs d + pairs d2 + J log)
        C "overload.inherit.aggregate" (fun () -> let e = Many [| exn "a"; exn "b" |] in e.Message + string e.InnerExceptions.Count)
        C "overload.inherit.catch" (fun () -> try raise (NullParam "x") with :? ArgumentOutOfRangeException -> "range" | :? ArgumentNullException as e -> "null:" + e.ParamName)
        C "overload.dictionary.capacity" (fun () -> let d = Dictionary<string, int>(5) in d.["a"] <- 1; pairs d)
        C "overload.dictionary.capacity.comparer" (fun () -> let d = Dictionary<string, int>(5, StringComparer.OrdinalIgnoreCase) in d.["a"] <- 1; d.["A"] <- 2; pairs d)
        C "overload.dictionary.capacity.effect" (fun () -> let mutable n = 0 in let next () = n <- n + 1; n in let d = Dictionary<string, int>(next ()) in d.["a"] <- 1; pairs d + string n)
        C "overload.dictionary.copy" (fun () -> let d = Dictionary<string, int>() in d.["a"] <- 1; let c = Dictionary<string, int>(d) in c.["b"] <- 2; pairs d + pairs c)
        C "overload.dictionary.copy.comparer" (fun () -> let d = Dictionary<string, int>() in d.["a"] <- 1; let c = Dictionary<string, int>(d, StringComparer.OrdinalIgnoreCase) in c.["A"] <- 2; pairs c)
        C "overload.dictionary.pairs" (fun () -> pairs (Dictionary<string, int>([ kv "a" 1; kv "b" 2 ])))
        C "overload.dictionary.pairs.duplicate" (fun () -> pairs (Dictionary<string, int>([ kv "a" 1; kv "a" 2 ])))
        C "overload.dictionary.pairs.comparer" (fun () -> let d = Dictionary<string, int>([ kv "a" 1 ], StringComparer.OrdinalIgnoreCase) in B (d.ContainsKey "A"))
        C "overload.dictionary.inherit" (fun () -> let d = NameDictionary() in d.AddTwice "x"; pairs d + string d.Count)
        C "overload.dictionary.inherit.comparer" (fun () -> let d = NoCaseDictionary() in d.["a"] <- 1; d.["A"] <- 2; pairs d)
        C "overload.dictionary.inherit.copy" (fun () -> let d = Dictionary<string, int>() in d.["a"] <- 1; let c = CopyDictionary d in c.["b"] <- 2; pairs d + pairs c)
        C "overload.hashset.comparer" (fun () -> let s = HashSet<string>(StringComparer.OrdinalIgnoreCase) in let a = s.Add "a" in let b = s.Add "A" in B a + B b + J s)
        C "overload.hashset.items.comparer" (fun () -> J (HashSet<string>([ "a"; "A"; "b" ], StringComparer.OrdinalIgnoreCase)))
        C "overload.hashset.copyto" (fun () -> let s = HashSet<int>([ 1; 2; 3 ]) in let a = Array.zeroCreate 5 in s.CopyTo a; let b = Array.zeroCreate 5 in s.CopyTo(b, 1); let c = Array.zeroCreate 5 in s.CopyTo(c, 2, 2); Ji a + Ji b + Ji c)
        C "overload.hashset.inherit" (fun () -> let s = EmptySet() in s.Add 3 |> ignore; Ji s + J (NoCaseSet [ "a"; "A" ]))
        C "overload.sorteddictionary" (fun () -> let d = Dictionary<int, string>() in d.[2] <- "b"; d.[1] <- "a"; let c = SortedDictionary<int, string>(d, descending ()) in J d.Values + J c.Values + J (SortedDictionary<int, string>(d)).Values)
        C "overload.sorteddictionary.comparer" (fun () -> let d = SortedDictionary<int, string>(descending ()) in d.[2] <- "b"; d.[3] <- "c"; J d.Values)
        C "overload.sortedset" (fun () -> let d = SortedSet<int>(descending ()) in d.Add 1 |> ignore; d.Add 2 |> ignore; Ji d + Ji (SortedSet<int>([ 3; 1; 2 ])) + Ji (SortedSet<int>([ 3; 1; 2 ], descending ())) + Ji (NumberSet [ 2; 1 ]))
        C "overload.linkedlist" (fun () -> let l = LinkedList<int>([ 1; 2; 3 ]) in l.Remove(l.First); let r = l.Remove 7 in Ji l + B r + string (l.Remove 3) + Ji l)
        C "overload.linkedlist.inherit" (fun () -> let l = Chain() in l.AddLast 1 |> ignore; l.AddFirst 0 |> ignore; Ji l + Ji (Chain2 [ 4; 5 ]))
        C "overload.comparer.inherit" (fun () -> let c = Descending() in let l = ResizeArray [ 1; 3; 2 ] in l.Sort c; Ji l + string (c.Compare(1, 2)) + string ((c :> System.Collections.IComparer).Compare(box 1, box 2)) + string ((c :> IComparer<int>).Compare(2, 1)))
        C "overload.equalitycomparer.inherit" (fun () -> let c = Parity() in let e = c :> System.Collections.IEqualityComparer in B (c.Equals(1, 3)) + B (e.Equals(box 1, box 2)) + Ji (HashSet<int>([ 1; 2; 3; 4 ], c)))
        C "overload.stringcomparer" (fun () -> let c = StringComparer.OrdinalIgnoreCase in let e = c :> IEqualityComparer<string> in let o = c :> System.Collections.IComparer in B (c.Equals("a", "A")) + B (e.Equals("a", "b")) + string (o.Compare(box "A", box "a")) + string (sign (StringComparer.Ordinal.Compare("a", "b"))))
        C "overload.map.duplicates" (fun () -> let l = [ 1, "a"; 2, "b"; 1, "c" ] in J (Map.ofList l |> Map.toList |> List.map snd) + J (Map.ofArray (Array.ofList l) |> Map.toList |> List.map snd) + J (Map.ofSeq l |> Map.toList |> List.map snd))
        C "overload.map.constructor" (fun () -> let m = Map<int, string>([ 2, "b"; 1, "a" ]) in J [ for KeyValue(k, v) in m.Add(3, "c").Remove(2) -> string k + v ])
        C "overload.set.constructor" (fun () -> let s = Set<int>([ 3; 1; 2; 3 ]) in Ji (s.Add(5).Remove(1)) + string s.Count)
        C "overload.set.operators" (fun () -> Ji (set [ 1; 2 ] + set [ 2; 3 ]) + Ji (set [ 1; 2 ] - set [ 2; 3 ]))
        C "overload.stringbuilder" (fun () -> let s = StringBuilder().Append("abcabc").Replace("a", "x") in let t = StringBuilder("aaaa").Replace("a", "b", 0, 2) in s.ToString() + t.ToString() + StringBuilder(null : string).Append("z").ToString())
        C "overload.enumerator" (fun () -> let l = ResizeArray [ 1; 2 ] in let mutable e = l.GetEnumerator() in let mutable r = 0 in (while e.MoveNext() do r <- r * 10 + e.Current); string r)
        C "overload.math" (fun () -> let mutable r = 0 in let q = Math.DivRem(7, 2, &r) in let mutable rl = 0L in let ql = Math.DivRem(-7L, 2L, &rl) in J [ string q; string r; string ql; string rl; string (Math.Round(2.5)); string (Math.Round(2.5, MidpointRounding.AwayFromZero)); string (Math.Round(2.345, 1)) ])
        C "overload.math.clamp" (fun () -> J [ string (Math.Clamp(5, 1, 3)); string (Math.Clamp(-5L, 1L, 3L)); string (Math.Clamp(2.5, 1.0, 3.0)) ])
        C "overload.math.clamp.invalid" (fun () -> string (Math.Clamp(5, 3, 1)))
        C "overload.convert.base" (fun () -> J [ Convert.ToString(10, 2); Convert.ToString(255L, 16); Convert.ToString(-1, 16) ])
        C "overload.linq.indexed" (fun () -> let l = [ 5; 6; 7 ] in Ji (l.Select(fun x i -> x * i)) + Ji (l.Where(fun x i -> i <> 1)) + Ji (l.SkipWhile(fun x i -> i < 1)) + Ji (l.TakeWhile(fun x i -> i < 2)) + Ji (l.SelectMany(fun x (i: int) -> Seq.replicate i x)))
        C "overload.linq.default" (fun () -> let l = [ 5; 6 ] in J [ string (l.FirstOrDefault(fun x -> x > 5)); string (l.FirstOrDefault(fun x -> x > 6)); string (l.FirstOrDefault((fun x -> x > 6), 9)); string ((Seq.empty<int>).FirstOrDefault(8)); string (l.Last(fun x -> x < 6)); string (l.Single(fun x -> x = 6)) ])
        C "overload.linq.nullable" (fun () -> let l = [ Nullable 1; Nullable(); Nullable 4 ] in J [ string (l.Sum()); string (l.Max()); string (l.Min()); string (l.Average()) ])
        C "overload.linq.group" (fun () -> let l = [ 1; 2; 3; 4 ] in J (l.GroupBy((fun x -> x % 2), (fun k (s: seq<int>) -> string k + ":" + string (Seq.sum s)))) + J [ for g in l.GroupBy(fun x -> x % 2) -> string g.Key + Ji g ])
        C "overload.linq.lookup" (fun () -> let l = [ 1; 2; 3 ].ToLookup(fun x -> x % 2) in string l.Count + B (l.Contains 1) + B (l.Contains 5) + Ji l.[1] + Ji l.[5])
        C "overload.linq.thenby" (fun () -> J ([ "bb"; "a"; "ab"; "c" ].OrderBy(fun s -> s.Length).ThenByDescending(fun s -> s)))
        C "overload.linq.todictionary" (fun () -> let d = [ "a"; "b" ].ToDictionary((fun x -> x), StringComparer.OrdinalIgnoreCase) in d.["A"] + d.["B"])
        C "overload.linq.chunk" (fun () -> J ([ 1; 2; 3 ].Chunk(2) |> Seq.map Ji) + (try string (Seq.length ([ 1 ].Chunk(0))) with :? ArgumentOutOfRangeException -> "range"))
        C "overload.array.find" (fun () -> let a = [| 1; 2; 3; 2 |] in J [ string (Array.Find(a, fun x -> x > 1)); string (Array.Find(a, fun x -> x > 5)); string (Array.FindLast(a, fun x -> x < 3)); string (Array.FindLast(a, fun x -> x > 5)) ])
        C "overload.array.indexof" (fun () -> let a = [| "a"; null; "b"; "a" |] in J [ string (Array.IndexOf(a, "a")); string (Array.IndexOf(a, null)); string (Array.IndexOf(a, "a", 1)); string (Array.IndexOf(a, "b", 0, 2)); string (Array.LastIndexOf(a, "a")); string (Array.LastIndexOf(a, "z")) ])
        C "overload.list.indexof" (fun () -> let a = ResizeArray [ "a"; null; "b"; "a" ] in J [ string (a.IndexOf "a"); string (a.IndexOf null); string (a.IndexOf("a", 1)); string (a.LastIndexOf "a"); string (a.IndexOf "z") ])
        C "overload.array.resize" (fun () -> let mutable a = [| 1; 2; 3 |] in Array.Resize(&a, 5); let mutable b = [| "a"; "b" |] in Array.Resize(&b, 1); let mutable c : int[] = null in Array.Resize(&c, 2); Ji a + J b + Ji c)
        C "overload.array.length" (fun () -> let a = Array2D.zeroCreate<int> 2 3 in J [ string (a.GetLength 0); string (a.GetLength 1); string (a.GetUpperBound 1); string ([| 1; 2 |].GetLength 0) ])
        C "overload.array.length.invalid" (fun () -> string ([| 1; 2 |].GetLength 1))
        C "overload.dictionary.getvalueordefault" (fun () -> let d = Dictionary<string, int>() in d.["a"] <- 1; J [ string (d.GetValueOrDefault "a"); string (d.GetValueOrDefault "b"); string (d.GetValueOrDefault("b", 7)) ])
        C "overload.datetime.kind" (fun () -> let d = DateTime(2024, 2, 29, 13, 5, 9, DateTimeKind.Utc) in J [ string d.Year; string d.Month; string d.Day; string d.Hour; string d.DayOfYear ])
        C "overload.datetime.kind.invalid" (fun () -> string (DateTime(2023, 2, 29, 0, 0, 0, DateTimeKind.Utc)).Day)
        C "overload.datetime.tryparse" (fun () -> let ok, d = DateTime.TryParse "2024-02-29T10:00:00" in let bad, e = DateTime.TryParse "x" in B ok + string d.Day + B bad + string e.Year)
        C "overload.dateonly" (fun () -> let d = DateOnly(2024, 2, 28).AddDays 2 in J [ string d.Month; string d.Day; string d.DayOfYear ])
        C "dateonly.string" (fun () -> string (DateOnly(2024, 2, 9)) + "|" + sprintf "%O" (DateOnly(2024, 2, 9)) + "|" + DateOnly(2024, 2, 9).ToString("yyyy-MM-dd"))
        C "dateonly.compare" (fun () -> let a, b = DateOnly(2024, 2, 9), DateOnly(2024, 10, 1) in B (a < b) + B (a = DateOnly.Parse "2024-02-09") + B (max a b = b) + string (List.sort [ b; a ] |> List.map (fun d -> d.Month)))
        C "timeonly.string" (fun () -> string (TimeOnly(13, 5, 9)) + "|" + sprintf "%O" (TimeOnly(13, 5, 9)) + "|" + TimeOnly(13, 5, 9).ToString("HH:mm:ss"))
        C "timeonly.ops" (fun () -> let a, b = TimeOnly(23, 30), TimeOnly(1, 0) in B (a > b) + B (a = TimeOnly.Parse "23:30") + string (b - a).TotalMinutes + "," + string (a.AddHours 2.).Hour + "," + string (a.AddMinutes 45.).Minute + B (hash a = hash (TimeOnly(23, 30))))
        C "timeonly.tryparse" (fun () -> let ok, t = TimeOnly.TryParse "7:08" in let bad, u = TimeOnly.TryParse "x" in B ok + string t.Hour + string t.Minute + B bad + string u.Hour)
        C "timeonly.default" (fun () -> string (Unchecked.defaultof<TimeOnly>.Hour))
        C "overload.datetimeoffset" (fun () -> let d = DateTimeOffset(DateTime(2024, 2, 28, 1, 2, 3), TimeSpan.Zero) in J [ string d.DateTime.Year; string d.DateTime.Hour ])
        C "overload.interlocked" (fun () -> let mutable x = 5 in let a = System.Threading.Interlocked.CompareExchange(&x, 7, 5) in let b = System.Threading.Interlocked.CompareExchange(&x, 9, 5) in Ji [ a; b; x ])
        C "overload.option.map" (fun () -> J [ string (Option.map2 (+) (Some 1) (Some 2)); string (Option.map2 (+) (Some 1) None); string (Option.map3 (fun a b c -> a + b + c) (Some 1) (Some 2) (Some 3)); string (ValueOption.map2 (+) (ValueSome 1) (ValueSome 2)).Value ])
        C "overload.result" (fun () -> let a : Result<int, string> = Ok 1 in let b : Result<int, string> = Error "e" in B (Result.isOk a) + B (Result.isError a) + B (Result.isOk b) + B (Result.isError b))
        C "overload.replicate.tail" (fun () -> Ji (Array.replicate 2 5) + Ji (Array.tail [| 1; 2; 3 |]) + Ji (Seq.tail [ 1; 2; 3 ]))
        C "overload.string.pad" (fun () -> J [ "a".PadLeft 3; "a".PadLeft(3, '-'); "a".PadRight 3; "a".PadRight(3, '-'); "abc".PadLeft 2; "abc".PadRight 0 ])
        C "overload.string.trim" (fun () -> let s = " \t a b \n" in J [ s.Trim(); s.TrimStart(); s.TrimEnd(); "xxaxx".Trim('x'); "xxaxx".TrimStart('x'); "xxaxx".TrimEnd('x') ])
        C "overload.string.nullorempty" (fun () -> let n : string = null in B (String.IsNullOrEmpty n) + B (String.IsNullOrEmpty "") + B (String.IsNullOrEmpty "0") + B (String.IsNullOrEmpty " "))
        C "overload.string.chararray" (fun () -> J (Seq.map string ("abc".ToCharArray())) + J (Seq.map string ("abcd".ToCharArray(1, 2))) + string ("".ToCharArray().Length))
        C "overload.string.chararray.invalid" (fun () -> string ("abcd".ToCharArray(3, 2).Length))
        C "overload.string.indexof" (fun () -> J [ string ("abcabc".IndexOf('b', 2)); string ("abcabc".LastIndexOf('b', 3)); "abcd".Substring(1, 2); "a.b".Replace('.', '-'); String.Join("-", [| "a"; "b" |]) ])
        C "overload.enum.flags" (fun () -> string (AttributeTargets.Class ||| AttributeTargets.Method))
    ]
