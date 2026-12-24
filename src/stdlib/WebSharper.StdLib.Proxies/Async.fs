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

type private CT  = System.Threading.CancellationToken
type private CTS  = System.Threading.CancellationTokenSource
type private CTR  = System.Threading.CancellationTokenRegistration
type private OCE = System.OperationCanceledException
module C = WebSharper.Concurrency

[<Proxy(typeof<Async>)>]
type private AsyncProxy =

    [<Inline>]
    static member Catch(a: Async<'T>) : Async<Choice<'T,exn>>  =
        As (C.Catch (As a))

    [<Inline>]
    static member Start(computation: Async<unit>, ?t: CT) : unit =
        C.Start (As computation, As t)

    [<Inline>]
    static member Ignore (computation: Async<'T>) : Async<unit> =
        As (C.Ignore (As computation))

    [<Inline>]
    static member Sleep milliseconds : Async<unit> =
        As (C.Sleep milliseconds)

    [<Inline>]
    static member StartWithContinuations(op: Async<'T>,
                                         c1: 'T -> unit,
                                         c2: exn -> unit,
                                         c3: OCE -> unit,
                                         ?t: CT) : unit =
        C.StartWithContinuations (As op, c1, c2, c3, As t)

    [<Inline>]
    static member FromContinuations(callback: (('T -> unit) *
                                               (exn -> unit) *
                                               (OCE -> unit)) -> unit)
                                    : Async<'T> =
        As (C.FromContinuations callback)

    [<Inline>]
    static member AwaitEvent(ev: IEvent<'D,'T>, ?t: unit -> unit) : Async<'T> =
        As (C.AwaitEvent (As ev, t))

    [<Inline>]
    static member AwaitTask(t : System.Threading.Tasks.Task) : Async<unit> =
        As (C.AwaitTask t)

    [<Inline>]
    static member AwaitTask(t : System.Threading.Tasks.Task<'T>) : Async<'T> =
        As (C.AwaitTaskResult t)

    [<Inline>]
    static member StartChild(a: Async<'T>, ?timeOut: int) : Async<Async<'T>> =
        As (C.StartChild (As a, timeOut))

    [<Inline>]
    static member StartChildAsTask(a: Async<'T>, ?opt :System.Threading.Tasks.TaskCreationOptions) 
        : Async<System.Threading.Tasks.Task<'T>> =
        As (C.StartChildAsTask (As a))

    [<Inline>]
    static member Parallel(cs: seq<Async<'T>>) : Async<'T []> =
        As (C.Parallel (As cs))

    [<Inline>]
    static member Parallel(cs: seq<Async<'T>>, ?d: int) : Async<'T []> =
        As (C.ParallelWithMaxDegree (As cs) (Option.defaultValue 0 d))

    [<Inline>]
    static member Sequential(cs: seq<Async<'T>>) : Async<'T []> =
        As (C.Sequential (As cs))

    [<Inline>]
    static member StartImmediate(c: Async<unit>, ?t: CT) : unit =
        C.StartImmediate (As c, As t)

    [<Inline>]
    static member StartAsTask (a: Async<'T>, ?opt :System.Threading.Tasks.TaskCreationOptions, ?t: CT) 
        : System.Threading.Tasks.Task<'T> =
        C.StartAsTask(As a, As t)        

    [<Inline>]
    static member StartImmediateAsTask (a: Async<'T>, ?t: CT) 
        : System.Threading.Tasks.Task<'T> =
        C.StartImmediateAsTask(As a, As t)        

    [<Inline>]
    static member DefaultCancellationToken : CT =
        As !C.defCTS

    [<Inline>]
    static member CancelDefaultToken() : unit =
        let cts = !C.defCTS
        C.defCTS := new CTS()
        cts.Cancel()    

    [<Inline>]
    static member CancellationToken : Async<CT> =
        As C.GetCT

    [<Inline>]
    static member OnCancel(action: unit -> unit) : Async<System.IDisposable> =
        As (C.OnCancel action)
    
    [<Inline>]
    static member TryCancelled(p: Async<'T>, f: OCE -> unit) : Async<'T> =
        As (C.TryCancelled(As p, f))

[<Proxy(typeof<Async<_>>)>]
[<Type "(a: $wstype(../WebSharper.StdLib/WebSharper.Concurrency.AsyncBody`1)<$0>) => void">]
type private Async1Proxy<'T> =
    class end

[<Proxy(typeof<CT>)>]
[<Type "{c: boolean, r: (() => void)[]}">]
type private CancellationTokenProxy =
    [<Inline "$this.c">]
    member this.IsCancellationRequested = X<bool>

    [<Inline>]
    static member CtorProxy() = CT.None

    [<Inline "{c: $canceled, r: []}">]
    new (canceled: bool) = {}

    [<Inline>]
    member this.CanBeCanceled = this !==. C.noneCT

    [<Inline>]
    member this.Equals(other: CT) = this ===. other

    [<Inline "$left === $right">]
    static member op_Equality(left: CT, right: CT) = X<bool>

    [<Inline "$left !== $right">]
    static member op_Inequality(left: CT, right: CT) = X<bool>

    [<Inline>]
    member this.Register(callback: System.Action) =
        As<CTR> (C.Register (As this) callback.Invoke)

    [<Inline>]
    member this.Register(callback: System.Action<obj>, state: obj) =
        As<CTR> (C.Register (As this) (fun () -> callback.Invoke state))

    [<Inline>]
    member this.ThrowIfCancellationRequested() =
        if this.IsCancellationRequested then raise (OCE(As<CT> this)) 

    [<Inline>]
    static member None = As<CT> C.noneCT
        
[<Proxy(typeof<CTS>)>]
[<Name "CancellationTokenSource">]
type private CancellationTokenSourceProxy () =
    let mutable c = false

    let mutable pending = None

    let r = [||] : (unit -> unit)[]

    [<Inline>]
    new (delay: int) as this = 
        CancellationTokenSourceProxy() then this.CancelAfter(delay)

    [<Inline>]
    new (delay: System.TimeSpan) as this = 
        CancellationTokenSourceProxy() then this.CancelAfter(delay)

    [<Inline>]
    member this.IsCancellationRequested = c

    member this.Token 
        with [<Inline "$this">] get() = X<CT>

    [<Inline>]
    member this.Cancel() = this.Cancel(false)

    member this.Cancel(throwOnFirstException: bool) =
        if not c then
            c <- true
            if throwOnFirstException then
                r |> Array.iter (fun a -> a())
            else
                let errors = 
                    r |> Array.choose (fun a -> 
                        try a()
                            None
                        with e -> Some e
                    )
                if errors.Length > 0 then
                    raise (System.AggregateException(errors))

    member this.CancelAfter(delay: int) =
        if not c then
            pending |> Option.iter JS.ClearTimeout
            pending <- Some <| JS.SetTimeout (fun () -> this.Cancel(false)) delay

    [<Inline>]
    member this.CancelAfter(delay: System.TimeSpan) = this.CancelAfter(As<int> delay)

    [<Inline>]
    member this.Dispose() = (As<System.IDisposable> this).Dispose()

    static member CreateLinkedTokenSource(tokens: CT[]) =
        let cts = new CTS()
        tokens |> Array.iter (fun t -> t.Register(fun () -> cts.Cancel()) |> ignore)
        cts

    [<Inline>]
    static member CreateLinkedTokenSource(t1: CT, t2: CT) =
        CancellationTokenSourceProxy.CreateLinkedTokenSource [| t1; t2 |]

    [<Inline>]
    static member CreateLinkedTokenSource(token: CT) =
        CancellationTokenSourceProxy.CreateLinkedTokenSource [| token |]

    [<Inline>]
    static member CreateLinkedTokenSource(tokens: ReadOnlySpanProxy<CT>) =
        CancellationTokenSourceProxy.CreateLinkedTokenSource(As<CT[]> tokens)

[<Proxy(typeof<System.Threading.CancellationTokenRegistration>)>]
type private CancellationTokenRegistrationProxy =
    [<Inline>]
    member this.Dispose() = (As<System.IDisposable> this).Dispose() 
