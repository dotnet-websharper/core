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
using Microsoft.FSharp.Core;
using System;
using System.Collections.Generic;
using System.Linq;
using System.Text;
using System.Threading;
using System.Threading.Tasks;
using WebSharper.Testing;

namespace WebSharper.CSharp.Tests
{
    [JavaScript, Test("C# Task and async tests")]
    public class TaskAsync : TestCategory
    {
        public async Task<int> GetOneAsync()
        {
            var o = Task.FromResult(1);
            return await o;
        }

        [Test("Async/Await")]
        public async Task AsyncAwait()
        {
            var one = await GetOneAsync();
            Equal(one, 1);
        }

        [Inline("await Promise.resolve($x + 1)")]
        static extern int InlineAwait(int x);

        [Test("await in inline JavaScript")]
        public async Task AwaitInInline()
        {
            await Task.Delay(1);
            Equal(InlineAwait(3) * 2, 8);
        }

        static async Task<int> FailAsync(string message)
        {
            await Task.Delay(1);
            throw new InvalidOperationException(message);
        }

        [Test("ConfigureAwait")]
        public async Task ConfigureAwait()
        {
            Equal(await GetOneAsync().ConfigureAwait(false), 1);
            await Task.Delay(1).ConfigureAwait(false);
            await Task.CompletedTask.ConfigureAwait(true);
            Equal(await new ValueTask<int>(3).ConfigureAwait(false), 3);
            await new ValueTask(Task.Delay(1)).ConfigureAwait(false);
            var message = "";
            try { await FailAsync("failed").ConfigureAwait(false); }
            catch (InvalidOperationException e) { message = e.Message; }
            Equal(message, "failed");
        }

        [Test("loop inside Async")]
        public async Task AsyncLoop()
        {
            var i = 0;
            while (i < 10)
            {
                await Task.Delay(0);
                i++;
            }
            Equal(i, 10);
        }

        int Counter = 0;

        async Task IncrementWithCancel(CancellationToken ct)
        {
            for (var i = 0; i < 10; i++)
            {
                await Task.Delay(10);
                ct.ThrowIfCancellationRequested();
                Counter++;
            }
        }

        [Test("Yield")]
        public async Task Yield()
        {
            var one = await GetOneAsync();
            await Task.Yield();
            Equal(one, 1);
        }

        [Test("Task cancellation")]
        public async void TaskCancellation()
        {
            Expect(0);
            var cts = new CancellationTokenSource();
            var task = IncrementWithCancel(cts.Token);
            await Task.Delay(30);
            cts.Cancel();
            await Task.Delay(50);
            IsTrue(task.IsCanceled);
            IsTrue(Counter < 5);
        }

        [Test("Local async function with a default parameter")]
        public async Task LocalAsyncDefault()
        {
            async Task<int> Add(int a, int b = 2)
            {
                await Task.Delay(0);
                return a + b;
            }
            Equal(await Add(1), 3);
            Equal(await Add(1, 5), 6);
        }

        [Test("Local async function")]
        public async Task LocalAsync()
        {
            async Task<int> GetOneAsyncLocal()
            {
                var o = Task.FromResult(1);
                return await o;
            }

            var one = await GetOneAsyncLocal();
            Equal(one, 1);
        }

        class MyException : Exception
        {
            public MyException(string message) : base(message) { }
        }

        async Task<int> ThrowAfterAwait(string message)
        {
            await Task.Delay(0);
            throw new MyException(message);
        }

        async Task<Task<int>> NestedTask()
        {
            await Task.Delay(0);
            return Task.FromResult(2);
        }

        async Task<T> Identity<T>(T x)
        {
            await Task.Delay(0);
            return x;
        }

        int syncPart = 0;

        async Task<int> SyncPartFirst()
        {
            syncPart = 1;
            await Task.Delay(0);
            syncPart = 2;
            return syncPart;
        }

        [Test("Exceptions in async methods")]
        public async Task AsyncExceptions()
        {
            var task = ThrowAfterAwait("x");
            try
            {
                await task;
                IsTrue(false, "should throw");
            }
            catch (MyException e)
            {
                Equal(e.Message, "x");
            }
            IsTrue(task.IsFaulted);
            IsTrue(task.Exception is AggregateException);
            Equal(task.Exception.InnerExceptions[0].Message, "x");
            try
            {
                await Task.Run(new Action(() => { throw new MyException("run"); }));
                IsTrue(false, "should throw");
            }
            catch (MyException e)
            {
                Equal(e.Message, "run");
            }
            var tcs = new TaskCompletionSource<int>();
            tcs.SetCanceled();
            try
            {
                await tcs.Task;
                IsTrue(false, "should throw");
            }
            catch (OperationCanceledException)
            {
                IsTrue(tcs.Task.IsCanceled);
            }
        }

        static async Task<int> AwaitCanceled()
        {
            var tcs = new TaskCompletionSource<int>();
            tcs.SetCanceled();
            return await tcs.Task;
        }

        [Test("Canceled tasks")]
        public async Task CanceledTasks()
        {
            var res = "";
            try
            {
                await AwaitCanceled();
            }
            catch (OperationCanceledException)
            {
                res = "canceled";
            }
            catch (Exception)
            {
                res = "other";
            }
            Equal(res, "canceled");
            var task = AwaitCanceled();
            try { await task; } catch (Exception) { }
            IsTrue(task.IsCanceled);
            IsFalse(task.IsFaulted);
        }

        [Test("Canceled Task.Delay")]
        public async Task CanceledDelay()
        {
            async Task<string> Wait(CancellationToken ct)
            {
                try { await Task.Delay(100000, ct); return "completed"; }
                catch (OperationCanceledException) { return "canceled"; }
            }
            var before = new CancellationTokenSource();
            before.Cancel();
            Equal(await Wait(before.Token), "canceled", "canceled before");
            var right = new CancellationTokenSource();
            var t = Wait(right.Token);
            right.Cancel();
            Equal(await t, "canceled", "canceled right after starting");
            var later = new CancellationTokenSource();
            later.CancelAfter(20);
            Equal(await Wait(later.Token), "canceled", "canceled later");
        }

        [Test("try/finally around await")]
        public async Task AwaitInTryFinally()
        {
            var log = "";
            try
            {
                log += "a";
                await Task.Delay(0);
                log += "b";
            }
            finally
            {
                log += "c";
            }
            Equal(log, "abc");
        }

        [Test("Async results that are tasks")]
        public async Task AsyncTaskResults()
        {
            var inner = await NestedTask();
            Equal(await inner, 2);
            var t = await Identity(Task.FromResult(3));
            Equal(await t, 3);
            Equal(await Identity("s"), "s");
        }

        [Test("Async lambdas")]
        public async Task AsyncLambdas()
        {
            Func<int, Task<int>> add1 = async x => { await Task.Delay(0); return x + 1; };
            Func<Task> nothing = async () => await Task.Delay(0);
            Equal(await add1(1), 2);
            await nothing();
            IsTrue(true);
            // only a call of another function
            Func<int> five = () => 5;
            Func<Task<int>> callFive = async () => five();
            Equal(await callFive(), 5);
        }

        [Test("Synchronous part of async method")]
        public async Task AsyncSyncPart()
        {
            var t = SyncPartFirst();
            Equal(syncPart, 1);
            Equal(await t, 2);
        }

        [Test("Result")]
        public void Result()
        {
            Equal(Task.FromResult<int>(1).Result, 1);
            Raises(() => Task.FromException<int>(new Exception()).Result);
            Raises(() => new Task<int>(() => 2).Result);
        }

        [Test("Await Using/AsyncDisposable")]
        public async Task AwaitUsing()
        {
            var a = new AsyncDisposableTest();
            await using (a)
            {
                IsFalse(a.IsDisposed);
            }
            IsTrue(a.IsDisposed);
        }

        public async IAsyncEnumerable<int> TestAsyncEnumerable()
        {
            yield return 1;
            await Task.Delay(100);
            yield return 2;
        }

        [Test("Await Foreach/AsyncEnumerable")]
        public async Task AwaitForeach()
        {
            var res = new List<int>();
            await foreach (var a in TestAsyncEnumerable())
            {
                res.Add(a);
            }
            Equal(res.ToArray(), new[] { 1, 2 });
        }

        [Test("Await Foreach on a local async iterator")]
        public async Task AwaitForeachLocal()
        {
            async IAsyncEnumerable<int> Items(int from, int count = 2)
            {
                for (var i = 0; i < count; i++)
                {
                    await Task.Delay(0);
                    yield return from + i;
                }
            }
            var res = new List<int>();
            await foreach (var a in Items(1))
                res.Add(a);
            await foreach (var a in Items(5, 3))
                res.Add(a);
            Equal(res.ToArray(), new[] { 1, 2, 5, 6, 7 });
        }

        static async IAsyncEnumerable<int> CountDown(int n)
        {
            while (n > 0)
            {
                await Task.Delay(0);
                yield return n--;
            }
        }

        [Test("Await Foreach twice on an async iterator changing its parameter")]
        public async Task AwaitForeachTwice()
        {
            var res = new List<int>();
            var items = CountDown(2);
            await foreach (var a in items)
                res.Add(a);
            await foreach (var a in items)
                res.Add(a);
            Equal(res.ToArray(), new[] { 2, 1, 2, 1 });
        }

        public async Task WebWorker()
        {
            if (Remoting.ShouldRun)
            {
                var worker = new JavaScript.Worker(self =>
                {
                    self.OnMessage = e =>
                    {
                        self.PostMessage(GlobalClass.GlobalFunction((string)e.Data));
                    };
                });
                var t = new TaskCompletionSource<string>();
                worker.OnMessage = e =>
                {
                    t.SetResult("The worker replied: " + (string)e.Data);
                };
                worker.PostMessage("Hello world!");
                var res = await t.Task;
                worker.Terminate();
                Equal(res, "The worker replied: [worker] Hello world!");
            }
            else
            {
                Expect(0);
            }
        }
    }

    [JavaScript]
    public class AsyncDisposableTest : IAsyncDisposable
    {
        public bool IsDisposed { get; set; }

        public async ValueTask DisposeAsync()
        {
            await Task.Delay(100);
            IsDisposed = true;
        }
    }

    // This needs to be a separate class, otherwise the web worker bundle
    // will include QUnit as a dependency.
    [JavaScript]
    public static class GlobalClass
    {
        public static string GlobalFunction(string s)
        {
            return "[worker] " + s;
        }

    }
}
