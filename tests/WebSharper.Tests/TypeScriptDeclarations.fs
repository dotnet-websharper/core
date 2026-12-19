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

// Shapes used from TypeScript by tests/Web.TypeScript.Declarations/consumer, against their .d.ts declarations.
// Changing them needs a matching change there.

// FS0061: Maybe is represented by null on purpose, to declare its members with a `this` parameter
#nowarn "61"

namespace WebSharper.Tests.TypeScriptDeclarations

open WebSharper
open WebSharper.JavaScript

[<JavaScript>]
type Plain =
    | PA of int
    | PB of string * bool
    | PC

[<JavaScript>]
type WithMember =
    | WA of int
    | WB of name: string * count: int
    member this.Describe() =
        match this with
        | WA i -> string i
        | WB (n, c) -> n + string c

[<JavaScript>]
type Tree<'T> =
    | Leaf
    | Node of Tree<'T> * 'T * Tree<'T>
    member this.Count =
        match this with
        | Leaf -> 0
        | Node (l, _, r) -> l.Count + 1 + r.Count

[<JavaScript; CompilationRepresentation(CompilationRepresentationFlags.UseNullAsTrueValue)>]
type Maybe<'T> =
    | Nothing
    | Just of 'T
    member this.OrDefault d = match this with Just x -> x | Nothing -> d

/// A case named like the union, and one named like a JavaScript global
[<JavaScript>]
type Message =
    | Message of string
    | Error of code: int

[<JavaScript>]
type Point = { X: float; Y: float }

[<JavaScript>]
type Box<'T> = { Value: 'T; Label: string }

[<JavaScript>]
type OptRec = { Req: int; [<OptionalField>] Opt: string option }

[<JavaScript>]
type MutRec = { mutable Count: int; Name: string }

[<JavaScript>]
type Spot(x: int, y: int) =
    new () = Spot(0, 0)
    [<Name "OnXAxis">]
    new (x: int) = Spot(x, 0)
    private new (s: string) = Spot(int s, 0)
    member this.X = x
    member this.Y = y

[<JavaScript>]
[<AbstractClass>]
type Shape(name: string) =
    abstract Area: unit -> float
    member this.Name = name

[<JavaScript>]
type Circle(r: float) =
    inherit Shape("circle")
    override this.Area() = 3.0 * r * r

// members that are not public are private (instance methods protected) in the declarations
[<JavaScript>]
type Counter(start: int) =
    let mutable count = start
    member private this.Bump() = count <- count + 1
    member internal this.Reset() = count <- 0
    member this.Next() = this.Bump(); count

type Status =
    | Active = 1
    | Inactive = 2

// a union that inlines erase to its single field (as WebSharper.UI's View), typed as that by [<Type>]
[<JavaScript; Type "() => $0">]
type Thunk<'T> =
    | Thunk of (unit -> 'T)

[<JavaScript>]
module ThunkOptimization =
    [<Inline "$f">]
    let mkThunk (f: unit -> 'T) = Thunk f
    [<Inline "$t">]
    let (|Run|) (t: Thunk<'T>) = let (Thunk f) = t in f

// no JavaScript annotation (translated when first used), named like a DOM type (as WebSharper.UI's Animation)
type Animation =
    | Finally of int
    | Work of string

// named like a DOM type (as WebSharper.UI's TemplateHole Event), used together with that in Api
[<JavaScript>]
type Event(name: string) =
    member this.Name = name

// a statement in tail position of a void function (as WebSharper.UI's Docs.Sync)
[<JavaScript>]
type TextState = { mutable Dirty: bool; mutable Text: string; Value: string }

[<JavaScript>]
type SyncNode =
    | TextLeaf of TextState
    | SyncPair of SyncNode * SyncNode

// an abstract class referring to its subclass: written as a lazy class expression where modules import each other
[<JavaScript; AbstractClass>]
type AbstractNode<'T>(value: 'T) =
    abstract Name: string
    abstract Next: unit -> AbstractNode<'T>
    default this.Next() = LastNode<'T>(value) :> AbstractNode<'T>
    member this.Value = value
    // accessors and fields of a static member cannot refer to 'T in TypeScript
    static member val Created = 0 with get, set
    static member val All = ResizeArray<'T>() with get, set

and [<JavaScript>] LastNode<'T>(value: 'T) =
    inherit AbstractNode<'T>(value)
    override this.Name = "last"
    override this.Next() =
        AbstractNode<'T>.Created <- AbstractNode<'T>.Created + 1
        AbstractNode<'T>.All.Add value
        this :> AbstractNode<'T>

/// Uses of a binding with no TypeScript declarations, only checked by type, there is no such library
[<JavaScript>]
module UntypedBinding =
    open WebSharper.InterfaceGenerator.Tests.NoTypes

    type Widget() =
        inherit Box<string>("w")
        member this.Length = this.Value.Length

    let create () =
        let options = Library.LibraryOptions("main")
        let library = Library(options)
        let box = Box<int>(1)
        box.Value <- library.Box().Value
        library

    let log (l: Library) (xs: int[]) = l.Log("a", 1, xs)

    let listen (l: Library) (f: Library.IListener -> unit) =
        f l.Options.Listener
        l.Target

    let observerOptions (l: Library) = l.ObserverOptions

    let performance (l: Library) = l.Performance

[<JavaScript>]
module Api =
    let abstractNode () = LastNode<int>(1).Next().Name
    let plain () = PC
    // a local generic function returning a tuple
    let localGeneric (x: 'T) =
        let pair y (z: 'T) = y, z, 1
        pair "a" x, pair 2 x
    let withMember (w: WithMember) = w.Describe()
    let tree () = Node(Leaf, 1, Leaf)
    let maybe (m: Maybe<int>) = m.OrDefault 0
    let message (m: Message) = match m with Message s -> s | Error c -> string c
    let point () = { X = 1.0; Y = 2.0 }
    let box (x: 'T) = { Value = x; Label = "box" }
    let identity (x: 'T) = x
    let apply (f: 'T -> 'U) (x: 'T) = f x
    // `identity ()` passes undefined: its parameter is typed `T`
    let unitIdentity () = identity ()
    let status (s: Status) = s = Status.Active
    let anon () = {| A = 1; B = "b" |}
    let anonOption () = {| A = 1; B = Some "b" |}
    let optRec () = { Req = 1; Opt = None }
    let circle () = Circle 1.0
    let mutRec () = { Count = 0; Name = "m" }
    let private hidden () = 1
    let internal hiddenToo () = 2
    let visible () = hidden () + hiddenToo ()
    let thunk () = ThunkOptimization.mkThunk (fun () -> 1)
    let runThunk (ThunkOptimization.Run f: Thunk<int>) = f () + 1
    let animation (a: Animation) = match a with Finally i -> i | Work s -> s.Length
    let pair (k: string) (v: string) = k + "=" + v
    // local functions called with all their arguments at once
    let localOperator () =
        let (==>) k v = pair k v
        String.concat "," [ "a" ==> "1"; "b" ==> "2" ]
    let localTupled (x: int) =
        let add (a: int, b: int) = a * 10 + b + x
        add (1, 2) + add (3, 4)
    let eventName (e: Event) (d: Dom.Event) = e.Name + d.Type
    let rec syncNode (n: SyncNode) =
        match n with
        | SyncPair (a, b) -> syncNode a; syncNode b
        | TextLeaf d ->
            if d.Dirty then
                d.Text <- d.Value
                d.Dirty <- false
    let replaced (s: string) = RegExp("a", "g").Replace(s, FuncWithArgs(fun (m: string, i: int) -> m + string i))
