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

[<JavaScript>]
module Api =
    let plain () = PC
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
