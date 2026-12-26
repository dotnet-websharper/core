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

open System.Threading
open System.Threading.Tasks

[<Proxy(typeof<Task>); Name "Task">]
type internal TaskProxy(action: System.Action, token: CT, status, exc) =
    [<Name "status">]
    let mutable status = status
    [<Name "continuations">]
    let continuations = [||] : TaskProxy[]
    [<Name "exc">]
    let mutable exc = exc : System.AggregateException

    abstract Execute : unit -> unit
    default this.Execute() = action.Invoke()

    member this.Exception = exc

    member this.IsCanceled = 
        status = TaskStatus.Canceled

    member this.IsCompleted = 
        status = TaskStatus.RanToCompletion || status = TaskStatus.Faulted || status = TaskStatus.Canceled

    member this.IsFaulted =
        status = TaskStatus.Faulted

    member this.Status = status

    [<Inline>]
    new (action) = TaskProxy(action, CT.None, TaskStatus.Created, null)

    [<Inline>]
    new (action, ct) = TaskProxy(action, ct, TaskStatus.Created, null)
    
    [<Inline>]
    new (action: System.Action<obj>, obj: obj) = TaskProxy((fun () -> action.Invoke(obj)), CT.None, TaskStatus.Created, null)

    [<Inline>]
    new (action: System.Action<obj>, obj: obj, ct: CT) = TaskProxy((fun () -> action.Invoke(obj)), ct, TaskStatus.Created, null)

    member private this.OnCompleted(cont : unit -> unit) =
        if this.IsCompleted then 
            cont()
        else 
            if this.Status = TaskStatus.Created then this.Start()
            this.ContinueWith(fun (_: Task) -> cont()) |> ignore

    member this.RunContinuations() =
        for c in continuations do
            c.StartContinuation()    

    /// The exception `await` throws for a failed or canceled task: the first inner exception, as in .NET
    member private this.AwaitedException() : exn =
        match As<obj> exc with
        | :? System.AggregateException as a when a.InnerExceptions.Count > 0 -> a.InnerExceptions.[0]
        | null when status = TaskStatus.Canceled -> TaskCanceledException() :> exn
        | e -> As<exn> e

    /// The result of a completed task, or throws its exception, used by `await` in C# state machines
    member private this.AwaitResult() : obj =
        if status = TaskStatus.RanToCompletion then this?result
        else raise (this.AwaitedException())

    /// Makes tasks awaitable with JavaScript `await`, the callbacks run when the task completes
    [<Name "then">]
    member this.Then(onFulfilled: obj -> unit, onRejected: obj -> unit) =
        this.OnCompleted(fun () ->
            if status = TaskStatus.RanToCompletion then onFulfilled (this?result)
            else onRejected (this.AwaitedException())
        )

    [<Inline "$p.then($onFulfilled, $onRejected)">]
    static member private PromiseThen(p: obj, onFulfilled: obj -> unit, onRejected: obj -> unit) = ()

    /// Only makes the dependency graph include a member that JavaScript calls (`then`)
    [<Inline "void 0">]
    static member private KeepMember(_: obj) = ()

    static member private FromAsyncImpl<'T>(run: unit -> obj, boxed: bool) : Task =
        // native async functions await tasks with `then`
        TaskProxy.KeepMember(fun (t: TaskProxy) -> t.Then(ignore, ignore))
        let task = TaskProxy<'T>(null, CT.None, TaskStatus.Running, null, As<'T> JS.Undefined)
        TaskProxy.PromiseThen(run(),
            (fun r ->
                task?result <- (if boxed then (As<obj[]> r).[0] else r)
                task?status <- TaskStatus.RanToCompletion
                task.RunContinuations()
            ),
            (fun e ->
                task?status <- (match e with :? OCE -> TaskStatus.Canceled | _ -> TaskStatus.Faulted)
                task?exc <- System.AggregateException(As<exn> e)
                task.RunContinuations()
            )
        )
        As<Task> task

    /// The task of a JavaScript async function, used for C# async methods
    static member FromAsync(run: unit -> obj) : Task = TaskProxy.FromAsyncImpl<obj>(run, false)

    /// Same as FromAsync, for results that may be thenable themselves, the async function returns `[result]`
    static member FromAsyncBoxed(run: unit -> obj) : Task = TaskProxy.FromAsyncImpl<obj>(run, true)

    [<Inline>]
    member this.ContinueWith(action: System.Action<Task>) =
        this.ContinueWith(action, CT.None)

    member this.ContinueWith(action: System.Action<Task>, ct) =
        let res = TaskProxy((fun () -> action.Invoke (As<Task> this)), ct, TaskStatus.WaitingForActivation, null)
        if this.IsCompleted then
            res.StartContinuation()     
        else
            continuations.JS.Push res |> ignore
        As<Task> res

    [<Inline>]
    member this.ContinueWith(func: System.Func<Task,'T>) =
        this.ContinueWith(func, CT.None)

    [<Name "ContinueWithResult">]
    member this.ContinueWith(func: System.Func<Task,'T>, ct) =
        let res = TaskProxy<'T>((fun () -> func.Invoke (As<Task> this)), ct, TaskStatus.WaitingForActivation, null, JS.Undefined)
        if this.IsCompleted then
            res.StartContinuation()     
        else
            continuations.JS.Push res |> ignore
        As<Task<'T>> res

    [<Inline>]
    member this.ContinueWith(action: System.Action<Task, obj>, obj: obj) =
        this.ContinueWith(System.Action<Task>(fun t -> action.Invoke (t, obj)))

    [<Inline>]
    member this.ContinueWith(action: System.Action<Task, obj>, obj: obj, ct) =
        this.ContinueWith(System.Action<Task>(fun t -> action.Invoke (t, obj)), ct)

    [<Inline>]
    member this.ContinueWith(func: System.Func<Task, obj, 'T>, obj: obj) =
        this.ContinueWith(fun t -> func.Invoke (t, obj))

    [<Inline>]
    member this.ContinueWith(func: System.Func<Task, obj, 'T>, obj: obj, ct) =
        this.ContinueWith((fun t -> func.Invoke (t, obj)), ct)

    member private this.StartContinuation() =
        if status = TaskStatus.WaitingForActivation then
            status <- TaskStatus.WaitingToRun
            Concurrency.fork (fun () -> 
                if status = TaskStatus.WaitingToRun then
                    status <- TaskStatus.Running
                    try
                        this.Execute()
                        status <- TaskStatus.RanToCompletion
                    with e ->
                        exc <- System.AggregateException(e)
                        status <- TaskStatus.Faulted
                    this.RunContinuations()
            )

    member this.Start() =
        if status = TaskStatus.Created then
            status <- TaskStatus.WaitingToRun
            Concurrency.fork (fun () -> 
                status <- TaskStatus.Running
                try
                    this.Execute()
                    status <- TaskStatus.RanToCompletion
                with
                | :? OCE as e when e.CancellationToken = token ->
                    Console.Log("Task cancellation caught:", e)
                    exc <- System.AggregateException(e)
                    status <- TaskStatus.Canceled
                | e ->
                    Console.Log("Task error caught:", e)
                    exc <- System.AggregateException(e)
                    status <- TaskStatus.Faulted
                this.RunContinuations()
            )
        else
            invalidOp "Task not in initial state"
        
    [<Inline>]
    static member FromCanceled(ct: CT) : Task = 
        As<Task> (TaskProxy.FromCanceled<obj> ct)

    static member FromCanceled<'T>(ct: CT) : Task<'T> = 
        As<Task<'T>> (TaskProxy<'T>(null, ct, TaskStatus.Canceled, System.AggregateException(TaskCanceledException()), As<'T> null)) 

    [<Inline>]
    static member FromException (exc: exn) : Task =
        As<Task> (TaskProxy.FromException<obj> exc)

    static member FromException<'T>(exc: exn) : Task<'T> =
        As<Task<'T>> (TaskProxy<'T>(null, CT.None, TaskStatus.Faulted, System.AggregateException(exc), As<'T> null))

    static member FromResult (res: 'T) = 
        As<Task<'T>> (TaskProxy<'T>(null, CT.None, TaskStatus.RanToCompletion, null, res)) 

    static member CompletedTask =
        As<Task> (TaskProxy(null, CT.None, TaskStatus.RanToCompletion, null))

    [<Inline>]
    static member Run(action : System.Action) =
       TaskProxy.Run(action, CT.None)
        
    static member Run(action : System.Action, ct) =
        let res = TaskProxy(action, ct, TaskStatus.Created, null)
        res.Start()
        As<Task> res

    [<Inline>]
    static member Run(func : System.Func<Task>) =
        TaskProxy.Run(func, CT.None)

    [<Inline>]
    static member Run(func : System.Func<Task>, ct: CT) : Task =
        As<Task> (TaskProxy.RunTask<obj>(As<System.Func<Task<obj>>> func, ct))

    [<Inline>]
    static member Run(func : System.Func<'T>) =
        TaskProxy.Run(func, CT.None)

    [<Name "RunFunc">]
    static member Run(func : System.Func<'T>, ct) =
        let res = TaskProxy<'T>(func, ct, TaskStatus.Created, null, JS.Undefined)
        res.Start()
        As<Task<'T>> res   

    [<Inline>]
    static member Run(func : System.Func<Task<'T>>) =
        TaskProxy.Run(func, CT.None)

    [<Inline>]
    static member Run(func : System.Func<Task<'T>>, ct: CT) : Task<'T> =
        TaskProxy.RunTask<'T>(func, ct)

    static member RunTask<'T>(func : System.Func<Task<'T>>, ct: CT) : Task<'T> =
        let task = func.Invoke()
        if ct.IsCancellationRequested then TaskProxy.FromCanceled<'T> ct else
        if task.Status = TaskStatus.Created then
            task.Start()
        task

    static member Delay(time: int) =   
        Async.StartAsTask (Async.Sleep time) :> Task
             
    [<Name "DelayWithToken">]
    static member Delay(time: int, ct) =        
        Async.StartAsTask (Async.Sleep time, cancellationToken = ct) :> Task

    [<Inline>]
    static member Delay(time: System.TimeSpan) =        
        TaskProxy.Delay(As<int> time)
             
    [<Inline>]
    static member Delay(time: System.TimeSpan, ct) =        
        TaskProxy.Delay(As<int> time, ct)

    [<Inline>]
    static member WhenAny(tasks: Task[]) : Task<Task> =
        As<Task<Task>> (TaskProxy.WhenAny<obj>(As<Task<obj>[]> tasks))
            
    [<Inline>]                         
    static member WhenAny(tasks: seq<Task>) = TaskProxy.WhenAny(Array.ofSeq tasks)

    static member WhenAny<'T>(tasks: Task<'T>[]) : Task<Task<'T>> =
        if tasks.Length = 0 then
            raise (System.ArgumentException("The tasks argument contains no tasks.", "tasks"))
        let source = TaskCompletionSource<Task<'T>>()
        match tasks |> Array.tryFind (fun t -> t.IsCompleted) with
        | Some t -> source.SetResult t
        | _ ->
            for t in tasks do
                t.ContinueWith(fun t -> source.TrySetResult t |> ignore) |> ignore
        source.Task
            
    [<Inline>]                         
    static member WhenAny(tasks: seq<Task<'T>>) = TaskProxy.WhenAny(Array.ofSeq tasks)

    [<Inline>]
    static member WhenAny(tasks: ReadOnlySpanProxy<Task>) = TaskProxy.WhenAny(As<Task[]> tasks)

    [<Inline>]
    static member WhenAny(tasks: ReadOnlySpanProxy<Task<'T>>) = TaskProxy.WhenAny(As<Task<'T>[]> tasks)

    [<Inline>]
    static member WhenAny(task1: Task, task2: Task) = TaskProxy.WhenAny([| task1; task2 |])

    [<Inline>]
    static member WhenAny(task1: Task<'T>, task2: Task<'T>) = TaskProxy.WhenAny([| task1; task2 |])

    /// Waits for all tasks, also if one of them fails, and collects the exceptions of all failed tasks
    static member private WhenAllCompleted<'R>(tasks: Task[], getResult: unit -> 'R) : Task<'R> =
        let source = TaskCompletionSource<'R>()
        let pending = tasks |> Array.filter (fun t -> not t.IsCompleted)
        let remaining = ref pending.Length
        let complete () =
            let failed = tasks |> Array.filter (fun t -> t.IsFaulted)
            if failed.Length > 0 then
                source.SetException(failed |> Seq.collect (fun t -> t.Exception.InnerExceptions))
            elif tasks |> Array.exists (fun t -> t.IsCanceled) then
                source.SetCanceled()
            else
                source.SetResult(getResult())
        if pending.Length = 0 then complete ()
        for t in pending do
            t.ContinueWith(fun (_: Task) ->
                remaining.Value <- remaining.Value - 1
                if remaining.Value = 0 then complete ()
            ) |> ignore
        source.Task

    static member WhenAll(tasks: Task[]) : Task =
        TaskProxy.WhenAllCompleted(tasks, ignore) :> Task

    [<Inline>]
    static member WhenAll(tasks: seq<Task>) = TaskProxy.WhenAll(Array.ofSeq tasks)

    [<Inline>]
    static member WhenAll(tasks: ReadOnlySpanProxy<Task>) = TaskProxy.WhenAll(As<Task[]> tasks)

    [<Inline>]
    static member WhenAll(tasks: ReadOnlySpanProxy<Task<'T>>) = TaskProxy.WhenAll(As<Task<'T>[]> tasks)

    [<Name "WhenAllResults">]
    static member WhenAll(tasks: Task<'T>[]) : Task<'T[]> =
        TaskProxy.WhenAllCompleted(As<Task[]> tasks, fun () -> tasks |> Array.map (fun t -> t.Result))

    [<Inline>]
    static member WhenAll(tasks: seq<Task<'T>>) = TaskProxy.WhenAll(Array.ofSeq tasks)

    static member Yield() =
        new Task(fun () -> ()) |> As<System.Runtime.CompilerServices.YieldAwaitable>  

    /// JavaScript has a single thread, there is no context to continue on
    [<Inline "$this">]
    member this.ConfigureAwait(continueOnCapturedContext: bool) = X<System.Runtime.CompilerServices.ConfiguredTaskAwaitable>

and [<Proxy(typeof<Task<_>>); Name "Task1">] internal TaskProxy<'T>(func: System.Func<'T>, token: CT, status: TaskStatus, exc: System.AggregateException, result: 'T) =
    inherit TaskProxy(null, token, status, exc)
    
    [<Name "result">]
    let mutable result = result

    [<Inline>]
    new (func) = TaskProxy<'T>(func, CT.None, TaskStatus.Created, null, As<'T> JS.Undefined)

    [<Inline>]
    new (func, ct) = TaskProxy<'T>(func, ct, TaskStatus.Created, null, As<'T> JS.Undefined)

    [<Inline>]
    new (func: System.Func<obj, 'T>, obj: obj) = TaskProxy<'T>((fun () -> func.Invoke obj), CT.None, TaskStatus.Created, null, As<'T> JS.Undefined)

    [<Inline>]
    new (func: System.Func<obj, 'T>, obj: obj, ct: CT) = TaskProxy<'T>((fun () -> func.Invoke obj), ct, TaskStatus.Created, null, As<'T> JS.Undefined)

    member this.Result = 
        match this.Status with
        | TaskStatus.RanToCompletion -> result
        | TaskStatus.Faulted
        | TaskStatus.Canceled -> raise this.Exception 
        | _ -> invalidOp "Task has not been completed, has no Result"

    override this.Execute () =
        result <- func.Invoke()

    [<Inline>]
    member this.ContinueWith(action: System.Action<Task<'T>>) =
        this.ContinueWith(As<System.Action<Task>> action)

    [<Inline>]
    member this.ContinueWith(action: System.Action<Task<'T>>, ct) =
        this.ContinueWith(As<System.Action<Task>> action, ct)

    [<Inline>]
    member this.ContinueWith<'R>(func: System.Func<Task<'T>, 'R>) =
        this.ContinueWith(As<System.Func<Task, 'R>> func) 

    [<Inline>]
    member this.ContinueWith<'R>(func: System.Func<Task<'T>, 'R>, ct) =
        this.ContinueWith(As<System.Func<Task, 'R>> func, ct) 

    [<Inline>]
    member this.ContinueWith(action: System.Action<Task<'T>, obj>, obj: obj) =
        this.ContinueWith(System.Action<Task<'T>>(fun t -> action.Invoke(t, obj)))

    [<Inline>]
    member this.ContinueWith(action: System.Action<Task<'T>, obj>, obj: obj, ct) =
        this.ContinueWith(System.Action<Task<'T>>(fun t -> action.Invoke(t, obj)), ct)

    [<Inline>]
    member this.ContinueWith<'R>(func: System.Func<Task<'T>, obj, 'R>, obj: obj) =
        this.ContinueWith(fun t -> func.Invoke(t, obj)) 

    [<Inline>]
    member this.ContinueWith<'R>(func: System.Func<Task<'T>, obj, 'R>, obj: obj, ct) =
        this.ContinueWith((fun t -> func.Invoke(t, obj)), ct) 

    [<Inline "$this">]
    member this.ConfigureAwait(continueOnCapturedContext: bool) = X<System.Runtime.CompilerServices.ConfiguredTaskAwaitable<'T>>

[<Proxy(typeof<TaskCompletionSource<_>>)>]
[<Name "TaskCompletionSource">]
type private TaskCompletionSourceProxy<'T>() =
    let task = new TaskProxy<'T>(null, CT.None, TaskStatus.WaitingForActivation, null, JS.Undefined)

    let checkSet isSet =
        if not isSet then
            invalidOp "An attempt was made to transition a task to a final state when it had already completed."

    /// Completes the task, or returns false if it is already completed
    let tryComplete (status: TaskStatus) (exc: System.AggregateException) (res: 'T) =
        if task.IsCompleted then false else
            task?status <- status
            task?exc <- exc
            task?result <- res
            task.RunContinuations()
            true

    member this.Task = As<Task<'T>> task

    member this.SetCanceled() = checkSet (this.TrySetCanceled())

    member this.SetException(exc: exn) = checkSet (this.TrySetException exc)

    [<Name "SetExceptions">]
    member this.SetException(exs : seq<exn>) = checkSet (this.TrySetException exs)

    member this.SetResult(res: 'T) = checkSet (this.TrySetResult res)

    [<Inline>]
    member this.TrySetCanceled() = this.TrySetCanceled(CT.None)

    member this.TrySetCanceled(ct: CT) =
        if task.IsCompleted then false else
            task?token <- ct
            tryComplete TaskStatus.Canceled null (As<'T> JS.Undefined)

    member this.TrySetException(exc: exn) =
        tryComplete TaskStatus.Faulted (System.AggregateException(exc)) (As<'T> JS.Undefined)

    [<Name "TrySetExceptions">]
    member this.TrySetException(exs : seq<exn>) =
        tryComplete TaskStatus.Faulted (System.AggregateException(exs)) (As<'T> JS.Undefined)

    member this.TrySetResult(res: 'T) =
        tryComplete TaskStatus.RanToCompletion null res

[<Proxy(typeof<ValueTask>); Prototype false>]
type private ValueTaskProxy =

    [<Inline "$task">]
    new (task: Task) = {}

    [<Inline "$type('System.Threading.Tasks.Task').FromResult(null)">]
    new () = {}

    [<Inline "$type('System.Threading.Tasks.Task').FromResult(null)">]
    static member CompletedTask = X<ValueTask>

    [<Inline "$this">]
    member this.AsTask() = X<Task>

    [<Inline "$this">]
    member this.Preserve() = X<ValueTask>

    [<Inline "$this">]
    member this.ConfigureAwait(continueOnCapturedContext: bool) = X<System.Runtime.CompilerServices.ConfiguredValueTaskAwaitable>

    [<Inline "$this.status === 5">]
    member this.IsCompletedSuccessfully = X<bool>

    [<Inline "$this.status === 5 || $this.status === 7 || $this.status === 6">]
    member this.IsCompleted = X<bool>

    [<Inline "$this.status === 7">]
    member this.IsFaulted = X<bool>

    [<Inline "$this.status === 6">]
    member this.IsCanceled = X<bool>

[<Proxy(typeof<ValueTask<_>>); Prototype false>]
type private ValueTaskProxy<'T> =

    [<Inline "$task">]
    new (task: Task<'T>) = {}

    [<Inline "$type('System.Threading.Tasks.Task').FromResult($result)">]
    new (result: 'T) = {}

    [<Inline "$type('System.Threading.Tasks.Task').FromResult(null)">]
    new () = {}

    [<Inline "$this">]
    member this.AsTask() = X<Task<'T>>

    [<Inline "$this">]
    member this.Preserve() = X<ValueTask<'T>>

    [<Inline "$this">]
    member this.ConfigureAwait(continueOnCapturedContext: bool) = X<System.Runtime.CompilerServices.ConfiguredValueTaskAwaitable<'T>>

    [<Inline>]
    member this.Result = (As<Task<'T>> this).Result

    [<Inline "$this.status === 5">]
    member this.IsCompletedSuccessfully = X<bool>

    [<Inline "$this.status === 5 || $this.status === 7 || $this.status === 6">]
    member this.IsCompleted = X<bool>

    [<Inline "$this.status === 7">]
    member this.IsFaulted = X<bool>

    [<Inline "$this.status === 6">]
    member this.IsCanceled = X<bool>
