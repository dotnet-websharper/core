/// F# classes: self-references in constructors, auto-properties, static values
module Conformance.Classes

open System
open System.Collections.Generic
open WebSharper
open Conformance.H

type Named =
    abstract Name : string with get, set

[<JavaScript>]
type SelfLet(x: int) as self =
    let show = fun () -> self.Text + "!"
    let mutable count = 0
    member this.Text = "t" + string x
    member this.Show() = count <- count + 1; show () + string count

[<JavaScript>]
type SelfDo(x: int) as self =
    inherit SelfLet(x + 1)
    let items = ResizeArray<string>()
    do self.Add "do"
    do for i in 1 .. 2 do self.Add(string i)
    member this.Add(s: string) = items.Add(s + string x)
    member this.Items = items
    new (s: string) as this = SelfDo(s.Length) then this.Add s

[<JavaScript>]
type SelfLocal(x: int) as self =
    let add y = x + y
    let me = self
    do if not (Object.ReferenceEquals(me, self)) then failwith "self"
    member this.Same = Object.ReferenceEquals(me, this)
    member this.Add = add

/// a user's own reference cell of the class type is kept
[<JavaScript; AllowNullLiteral>]
type SelfCell(x: int) as self =
    let other = ref (null: SelfCell)
    let mutable log = ""
    do other.Value <- self
    member this.X = x
    member this.Other = other
    member this.Log with get () = log and set v = log <- v
    member this.Test() = self.Log <- self.Log + string other.Value.X; other.Value <- null; this.Log + B (isNull other.Value)

[<JavaScript>]
type Auto(a: int) =
    let mutable changes = 0
    member val Count = a with get, set
    member val Label = "l" + string a
    member val Items : list<int> = [ a ] with get, set
    member this.Total = this.Count + List.sum this.Items
    static member val Shared = 5 with get, set
    static member val Log = ResizeArray<string>()

[<JavaScript>]
type AutoGeneric<'T>(x: 'T) =
    member val Value = x with get, set
    member val History = ResizeArray<'T>() with get

[<AbstractClass; JavaScript>]
type AutoBase() =
    abstract Kind : string with get, set
    abstract Size : int
    default val Size = 1
    member val Plain = "p" with get, set

[<JavaScript>]
type AutoDerived() =
    inherit AutoBase()
    override val Kind = "k" with get, set
    override val Size = 2
    member this.BaseSize = base.Size

[<JavaScript>]
type AutoInterface(n: string) =
    member val Name = n with get, set
    interface Named with
        member this.Name with get () = "I" + this.Name and set v = this.Name <- v

[<JavaScript>]
type StaticLet() =
    static let mutable created = 0
    static let names = [ "a"; "b" ]
    do created <- created + 1
    static member Created = created
    static member Names = names

[<JavaScript>]
type Steps(f: int -> int, start: int) =
    let mutable log = ""
    do log <- log + string (f start)
    member this.Run x = log + "," + string (f (x + start))
    // the functions need the argument after its place is used for the arguments of the other constructor
    new (a: int) =
        let g x = if x > 100 then x else a + x + 1
        Steps(g, g 1)
    new (a: string) =
        let n = a.Length
        let g x = n * x + a.Length
        Steps((fun x -> g x + g 1), n)

[<CustomComparison; CustomEquality; JavaScript>]
type ByDifference =
    { N : int }
    override this.Equals o = match o with :? ByDifference as d -> d.N = this.N | _ -> false
    override this.GetHashCode() = this.N
    interface IComparable with
        // not only -1, 0 and 1
        member this.CompareTo o = this.N - (o :?> ByDifference).N

[<JavaScript>]
let private lengthOf (a: Array) = a.Length

[<JavaScript>]
type GetSet() =
    let mutable v = 1
    abstract V : int with get, set
    default this.V with get() = v and set x = v <- x

[<JavaScript>]
type GetOnly() =
    inherit GetSet()
    override this.V with get() = base.V + 100

[<JavaScript>]
type SetOnly() =
    inherit GetOnly()
    override this.V with set x = base.V <- x * 2

[<JavaScript>]
type BaseF() =
    member val P = 2 with get, set
    abstract VP : int with get, set
    default val VP = 3 with get, set

[<JavaScript>]
type DerF() =
    inherit BaseF()
    member this.R() =
        base.P <- base.P + 5
        base.VP <- base.VP * 2
        base.P * 100 + base.VP

[<JavaScript>]
type DerV() =
    inherit BaseF()
    override this.VP with get() = base.VP + 1 and set x = base.VP <- x + 1

[<JavaScript>]
type DerVal() =
    inherit BaseF()
    override val VP = 30 with get, set

[<JavaScript>]
let Cases () =
    [
        C "class.self.let" (fun () -> let s = SelfLet 3 in J [ s.Show(); s.Show(); s.Text ])
        C "class.self.do" (fun () -> let s = SelfDo 3 in J [ J s.Items; s.Show(); J (SelfDo "ab").Items ])
        C "class.self.local" (fun () -> let s = SelfLocal 3 in B s.Same + string (s.Add 2))
        C "class.self.cell" (fun () -> (SelfCell 3).Test())
        C "class.auto" (fun () ->
            let a = Auto 2
            a.Count <- a.Count + 1
            a.Items <- a.Count :: a.Items
            Auto.Shared <- Auto.Shared + 1
            Auto.Log.Add a.Label
            J [ string a.Count; a.Label; Ji a.Items; string a.Total; string Auto.Shared; J Auto.Log ])
        C "class.auto.generic" (fun () ->
            let a = AutoGeneric "x"
            a.History.Add a.Value
            a.Value <- "y"
            a.Value + J a.History)
        C "class.auto.override" (fun () ->
            let d = AutoDerived()
            let b = d :> AutoBase
            b.Kind <- b.Kind + "2"
            b.Plain <- b.Plain + "3"
            J [ d.Kind; b.Plain; string b.Size; string d.BaseSize ])
        C "class.auto.interface" (fun () ->
            let a = AutoInterface "n"
            let i = a :> Named
            i.Name <- i.Name + "m"
            a.Name + "," + i.Name)
        C "class.auto.setter" (fun () -> let a = Auto(1, Count = 4, Items = [ 1; 2 ]) in string a.Total)
        C "class.constructor.capture" (fun () -> J [ Steps(10).Run 1; Steps("abc").Run 2 ])
        C "class.static.let" (fun () ->
            let before = StaticLet.Created
            StaticLet() |> ignore
            string (StaticLet.Created - before) + J StaticLet.Names)
        C "class.array.length" (fun () -> J [ string [| 1; 2 |].Length; string (Array.length [| 1 |]); string (Array2D.zeroCreate<int> 2 3).Length; string (lengthOf [| 1; 2; 3 |]); string ([| [| 1; 2 |] |].[0].Length); string (Array.filter (fun x -> x > 1) [| 1; 2; 3 |]).Length ])
        C "class.property.override.oneaccessor" (fun () ->
            let a = GetOnly() :> GetSet
            let b = SetOnly() :> GetSet
            a.V <- 5; b.V <- 5
            sprintf "%d %d" a.V b.V)
        C "class.property.base.field" (fun () -> string (DerF().R()))
        C "class.property.override.val" (fun () ->
            let d = DerV() :> BaseF
            d.VP <- 5
            let e = DerVal() :> BaseF
            e.VP <- e.VP + 1
            sprintf "%d %d" d.VP e.VP)
        C "map.comparer.difference" (fun () ->
            let m = [ 5; 1; 9; 3; 7 ] |> List.map (fun n -> { N = n }, string n) |> Map.ofList
            let s = set [ for n in [ 8; 2; 6; 4; 2 ] -> { N = n } ]
            J [ J (Map.toSeq m |> Seq.map snd); m.[{ N = 9 }]; B (m.ContainsKey { N = 4 }); J (s |> Seq.map (fun x -> string x.N)); B (s.Contains { N = 6 })
                J ((s.Remove { N = 6 }).Add({ N = 5 }) |> Seq.map (fun x -> string x.N)) ])
        C "map.map.order" (fun () ->
            let log = ResizeArray<string>()
            let m = Map.ofList [ for i in [ 4; 2; 9; 1; 7; 3 ] -> i, string i ]
            let n = m |> Map.map (fun k v -> log.Add v; k * 2)
            let o = n.Add(5, 0).Remove(4)
            J [ J log; Ji n.Values; string n.Count; Ji o.Keys; Ji o.Values; B (Map.isEmpty (Map.map (fun _ v -> v) (Map.empty<int, int>))) ])
        C "async.order" (fun () ->
            let log = ResizeArray<string>()
            let a =
                async {
                    log.Add "start"
                    let! x = async { return 1 }
                    try
                        for i in 1 .. 3 do
                            do! async { log.Add(string i) }
                            if i = x + 1 then failwith "stop"
                    with e -> log.Add e.Message
                    use d = { new IDisposable with member this.Dispose() = log.Add "disposed" }
                    let mutable n = 0
                    while n < 2 do
                        n <- n + 1
                        do! async { log.Add("w" + string n) }
                    try
                        return! async { return raise (InvalidOperationException "io") }
                    finally
                        log.Add "finally"
                }
            // nothing runs before the async is started
            let before = log.Count
            Async.StartImmediate(async { try do! a with e -> log.Add e.Message })
            string before)
    ]
