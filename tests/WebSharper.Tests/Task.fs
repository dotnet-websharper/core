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

module WebSharper.Tests.Task

open System.Threading
open System.Threading.Tasks

open WebSharper
open WebSharper.Testing

[<JavaScript>]
type TestAsyncEnumerator(n: int) =
    let mutable i = 0

    interface System.Collections.Generic.IAsyncEnumerator<int> with
        member this.Current = i

        member this.MoveNextAsync() =
            i <- i + 1
            System.Threading.Tasks.ValueTask<bool>(i <= n)

        member this.DisposeAsync() =
            System.Threading.Tasks.ValueTask.CompletedTask

[<JavaScript>]
type TestAsyncEnumerable(n: int) =
    interface System.Collections.Generic.IAsyncEnumerable<int> with
        member this.GetAsyncEnumerator(ct: System.Threading.CancellationToken) =
            upcast TestAsyncEnumerator(n)

[<JavaScript>]
let Tests =
    TestCategory "Task" {
        Test "Run" {
            let taskDone = ref false  
            let task = Task.Run(fun () -> taskDone := true)
            do! Async.AwaitTask task
            isTrue task.IsCompleted
            isFalse task.IsCanceled
            isFalse task.IsFaulted
            isTrue !taskDone

            let task2 = Task.Run(fun () -> 1 + 2)
            let! task2res = Async.AwaitTask task2
            equal task2res 3
        }

        Test "Failed" {
            let task = Task.Run(fun () -> failwith<unit> "error")
            do! async { 
                try do! Async.AwaitTask task
                with _ -> ()
            }
            isTrue task.IsCompleted
            isTrue task.IsFaulted
            isFalse task.IsCanceled
            equal task.Exception.InnerExceptions.[0].Message "error"
        }

        Test "StartAsTask" {
            let task = Async.StartAsTask (async {return 2 })
            let! taskRes = Async.AwaitTask task
            equal taskRes 2

            let task2 = Async.StartAsTask (async { failwith "error" })
            let! task2Error =
                async {
                    try
                        let! _ = Async.AwaitTask task2
                        return Some "awaiting failing task should fail"
                    with 
                    | (:? System.AggregateException as e) ->                        
                        if (e).InnerExceptions.[0].Message = "error" then
                            return None
                        else return Some "wrong error propagated"
                    | _ -> return Some "error is not AggregateException"
                }
            equal task2Error None    
        }

        Test "ContinueWith" {
            let state = ref ""
            let task = new Task(fun () -> state := "A")
            equal !state ""
            equal task.Status TaskStatus.Created
            let task2 = task.ContinueWith(fun t -> if not t.IsFaulted then state := !state + "B")
            equal task2.Status TaskStatus.WaitingForActivation
            task.Start()
            do! Async.AwaitTask task2
            isTrue task2.IsCompleted
            equal !state "AB"
        }

        Test "ContinueWith result, WhenAll, WhenAny" {
            let task1 = Task.Run(fun () -> 1)
            let! r1 = task1.ContinueWith(fun (t: Task<int>) -> t.Result + 1) |> Async.AwaitTask
            equal r1 2
            let task2 = Task.Run(fun () -> ())
            let! r2 = task2.ContinueWith((fun (t: Task) -> if t.IsCompleted then "done" else "not"), CancellationToken.None) |> Async.AwaitTask
            equal r2 "done"
            let! all = Task.WhenAll(Task.FromResult 1, Task.Run(fun () -> 2)) |> Async.AwaitTask
            equal all [| 1; 2 |]
            let! any = Task.WhenAny([| Task.FromResult 5; Task.Delay(10000).ContinueWith(fun _ -> 6) |]) |> Async.AwaitTask
            equal any.Result 5
            let first = Task.FromResult 7 :> Task
            let! anyUntyped = Task.WhenAny([| first; Task.Delay 10000 |]) |> Async.AwaitTask
            isTrue (obj.ReferenceEquals(anyUntyped, first))
            do! Task.WhenAll(Task.Run(fun () -> ()), Task.Delay 1) |> Async.AwaitTask
        }

        Test "WhenAll waits for all tasks and collects the exceptions" {
            isTrue (Task.WhenAll([||] : Task[])).IsCompleted
            let! none = Task.WhenAll([||] : Task<int>[]) |> Async.AwaitTask
            equal none [||]
            isTrue (Task.WhenAll(Task.CompletedTask, Task.CompletedTask)).IsCompleted
            let first, second, third = TaskCompletionSource<int>(), TaskCompletionSource<int>(), TaskCompletionSource<int>()
            let all = Task.WhenAll(first.Task, second.Task, third.Task)
            second.SetException(exn "b")
            first.SetException [ exn "a1"; exn "a2" ]
            do! Async.Sleep 10
            isFalse all.IsCompleted
            third.SetResult 1
            let! message = async { try let! _ = Async.AwaitTask all in return "" with e -> return e.Message }
            isTrue all.IsFaulted
            equal [ for e in all.Exception.InnerExceptions -> e.Message ] [ "a1"; "a2"; "b" ]
            notEqual message ""
            let canceled = TaskCompletionSource<int>()
            canceled.SetCanceled()
            isTrue (Task.WhenAll(canceled.Task, Task.FromResult 1)).IsCanceled
            isTrue (Task.WhenAll(canceled.Task, Task.FromException<int>(exn "c"))).IsFaulted
        }

        Test "WhenAny" {
            let done1 = Task.FromResult 1
            let! any = Task.WhenAny(Task.Delay(10000).ContinueWith(fun _ -> 2), done1) |> Async.AwaitTask
            isTrue (obj.ReferenceEquals(any, done1))
            isTrue (Task.WhenAny(TaskCompletionSource<int>().Task :> Task, Task.CompletedTask)).IsCompleted
            let later = TaskCompletionSource<int>()
            let anyLater = Task.WhenAny(TaskCompletionSource<int>().Task, later.Task)
            isFalse anyLater.IsCompleted
            later.SetException(exn "a")
            let! faulted = Async.AwaitTask anyLater
            isTrue faulted.IsFaulted
            raises (Task.WhenAny([||] : Task[]))
        }

        Test "Run with a function returning a task" {
            let! r = Task.Run<int>(fun () -> Task.FromResult 4) |> Async.AwaitTask
            equal r 4
            let state = ref 0
            do! Task.Run(fun () -> Task.Run(fun () -> state.Value <- 1)) |> Async.AwaitTask
            equal state.Value 1
        }

        Test "FromException, FromCanceled" {
            let failed = Task.FromException<int>(exn "a")
            isTrue failed.IsFaulted
            equal failed.Exception.InnerException.Message "a"
            isTrue (Task.FromException(exn "a")).IsFaulted
            let source = new CancellationTokenSource()
            source.Cancel()
            isTrue (Task.FromCanceled(source.Token)).IsCanceled
            isTrue (Task.FromCanceled<int>(source.Token)).IsCanceled
        }

        Test "TaskCompletionSource" {
            let source = TaskCompletionSource<int>()
            isTrue (source.TrySetResult 3)
            isFalse (source.TrySetResult 4)
            let! r = Async.AwaitTask source.Task
            equal r 3
            let failing = TaskCompletionSource<int>()
            failing.SetException [ exn "a"; exn "b" ]
            isTrue failing.Task.IsFaulted
            equal [ for e in failing.Task.Exception.InnerExceptions -> e.Message ] [ "a"; "b" ]
            raises (failing.SetResult 1)
            raises (failing.SetCanceled())
            raises (failing.SetException(exn "x"))
            let failing2 = TaskCompletionSource<int>()
            isTrue (failing2.TrySetException(exn "c"))
            equal failing2.Task.Exception.InnerException.Message "c"
            isFalse (failing2.TrySetException [ exn "d" ])
            let canceled = TaskCompletionSource<int>()
            isTrue (canceled.TrySetCanceled())
            isTrue canceled.Task.IsCanceled
        }

        Test "CancellationTokenSource" {
            let source = new CancellationTokenSource()
            let count = ref 0
            source.Token.Register(fun () -> count.Value <- count.Value + 1) |> ignore
            let linked = CancellationTokenSource.CreateLinkedTokenSource(source.Token, CancellationToken.None)
            isFalse linked.IsCancellationRequested
            source.Cancel()
            source.Cancel()
            equal count.Value 1
            isTrue source.IsCancellationRequested
            isTrue linked.IsCancellationRequested
            let failing = new CancellationTokenSource()
            failing.Token.Register(fun () -> failwith "a") |> ignore
            raises (failing.Cancel())
            let failingFirst = new CancellationTokenSource()
            failingFirst.Token.Register(fun () -> failwith "a") |> ignore
            raises (failingFirst.Cancel(true))
            let timed = new CancellationTokenSource()
            timed.CancelAfter 10
            do! Async.Sleep 100
            isTrue timed.IsCancellationRequested
        }

        Test "Merging and disposing in task expressions" {
            let log = ref ""
            let t =
                task {
                    let! a = Task.FromResult 1
                    and! b = Task.Run(fun () -> 2)
                    let! c = async { return 3 }
                    and! d = Task.FromResult 4
                    use r = { new System.IAsyncDisposable with member this.DisposeAsync() = log.Value <- log.Value + "D"; ValueTask.CompletedTask }
                    log.Value <- log.Value + "B"
                    return a + b + c + d
                }
            let! sum = Async.AwaitTask t
            equal sum 10
            equal log.Value "BD"
        }

        Test "Task computation expression" {
            let task1 = task { return 1 }
            let! task1Res = Async.AwaitTask task1
            equal task1Res 1
            let task2 = task { return! task1 }
            let! task2Res = Async.AwaitTask task2
            equal task2Res 1
            let task3 = task { return 2 }
            let task4 =
                task {
                    let! r1 = task1
                    let! r3 = task3
                    return r1 + r3
                }
            let! task4Res = Async.AwaitTask task4
            equal task4Res 3
        }

        Test "Task expressions with loops and exceptions" {
            let t =
                task {
                    let sum = ref 0
                    let i = ref 0
                    while i.Value < 3 do
                        let! x = Task.FromResult i.Value
                        sum.Value <- sum.Value + x
                        i.Value <- i.Value + 1
                    for j in [ 10; 20 ] do
                        let! y = Task.FromResult j
                        sum.Value <- sum.Value + y
                    try
                        failwith "err"
                    with
                    | e -> sum.Value <- sum.Value + e.Message.Length
                    return sum.Value
                }
            let! r = Async.AwaitTask t
            equal r 36
            let failing =
                task {
                    let! x = Task.FromResult 1
                    if x = 1 then failwith "boom"
                    return x
                }
            let! res = Async.Catch (Async.AwaitTask failing)
            isTrue (match res with Choice2Of2 _ -> true | _ -> false)
            isTrue failing.IsFaulted
            let nested = task { return Task.FromResult 5 }
            let! inner = Async.AwaitTask nested
            let! v = Async.AwaitTask inner
            equal v 5
        }

        Test "Async interop" {
            let async1 = async { return 1 }
            let task1 = task { return! async1 }
            let task2 =
                task {
                    let! r1 = async1
                    let! r2 = task1
                    return r1 + r2
                }
            let! task2Res = Async.AwaitTask task2
            equal task2Res 2
        }

        Test "MergeSources" {
            let taskTask =
                task {
                    let! r1 = Task.FromResult 1
                    and! r2 = Task.FromResult 2
                    return r1 + r2
                }
            let! taskTaskRes = Async.AwaitTask taskTask
            equal taskTaskRes 3

            let taskAsync =
                task {
                    let! r1 = Task.FromResult 3
                    and! r2 = async { return 4 }
                    return r1 + r2
                }
            let! taskAsyncRes = Async.AwaitTask taskAsync
            equal taskAsyncRes 7

            let asyncTask =
                task {
                    let! r1 = async { return 5 }
                    and! r2 = Task.FromResult 6
                    return r1 + r2
                }
            let! asyncTaskRes = Async.AwaitTask asyncTask
            equal asyncTaskRes 11

            let asyncAsync =
                task {
                    let! r1 = async { return 7 }
                    and! r2 = async { return 8 }
                    return r1 + r2
                }
            let! asyncAsyncRes = Async.AwaitTask asyncAsync
            equal asyncAsyncRes 15
        }

        Test "For" {
            let x = task {
                let l = ref []
                for i in 1 .. 3 do 
                    l := i :: !l
                return  !l
            }
            let! xRes = Async.AwaitTask x
            equal xRes [ 3; 2; 1 ]
        }

        Test "TryWith" {
            let ops = ref ""
            let x = task {
                try
                    ops := !ops + "A"
                    failwith "error"
                    ops := !ops + "A"
                with _ ->
                    ops := !ops + "B"
                return !ops
            }
            let! xRes = Async.AwaitTask x
            equal xRes "AB"
        }

        Test "TryFinally" {
            let ops = ref ""
            let x = task {
                try
                    try
                        ops := !ops + "A"
                        failwith "error"
                        ops := !ops + "A"
                    finally ops := !ops + "F"
                with _ -> ()
                return !ops
            }
            let! xRes = Async.AwaitTask x
            equal xRes "AF"
        }

        Test "Using" {
            let res = ref 0
            let d =
                { new System.IDisposable with
                    member x.Dispose() =
                        incr res
                }
            let x = 
                task {
                    use dd = d
                    return !res
                }
            let! xRes = Async.AwaitTask x
            equal xRes 0
            equal !res 1
        }

        Test "UsingAsync" {
            let res = ref 0
            let d =
                { new System.IAsyncDisposable with
                    member x.DisposeAsync() =
                        let disposeTask =
                            task {
                                do! Async.Sleep 1
                                incr res
                            }
                        System.Threading.Tasks.ValueTask(disposeTask :> Task)
                }
            let x =
                task {
                    use! dd = task { return d }
                    ignore dd
                    return !res
                }
            let! xRes = Async.AwaitTask x
            equal xRes 0
            equal !res 1
        }

        Test "UsingAsyncManual" {
            let res = ref 0
            let d =
                { new System.IAsyncDisposable with
                    member x.DisposeAsync() =
                        incr res
                        System.Threading.Tasks.ValueTask.CompletedTask
                }
            let x = 
                task {
                    let dd = d
                    let before = !res
                    do! Async.AwaitTask (dd.DisposeAsync().AsTask())
                    return before
                }
            let! xRes = Async.AwaitTask x
            equal xRes 0
            equal !res 1
        }

        Test "IAsyncEnumerable" {
            let seq = TestAsyncEnumerable(3)
            let x =
                task {
                    let e = (seq :> System.Collections.Generic.IAsyncEnumerable<int>).GetAsyncEnumerator(System.Threading.CancellationToken())
                    let l = ref []
                    let rec loop() = task {
                        let! has = Async.AwaitTask (e.MoveNextAsync().AsTask())
                        if has then
                            l := e.Current :: !l
                            return! loop()
                        else
                            return ()
                    }
                    do! loop()
                    do! Async.AwaitTask (e.DisposeAsync().AsTask())
                    return List.rev !l
                }
            let! res = Async.AwaitTask x
            equal res [ 1; 2; 3 ]
        }
    }
