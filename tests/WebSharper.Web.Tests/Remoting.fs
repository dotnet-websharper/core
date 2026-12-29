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

// Tests Remoting functionality, including instance and static
// remote functions, returning async, unit and sync values, and
// sending/returning unions, lists, options, scalars and records.
namespace WebSharper.Web.Tests

open WebSharper
open WebSharper.JavaScript

module Alternate =
    module Server =
        // Without the alternate path, this should give a startup-time error "Duplicate remote method found: Server/f3"
        [<Remote "Server/f3Alternate">]
        let f3 (x: int) =
            x + 2

module Server =
    open System
    open System.Threading
    open System.Threading.Tasks

    let counter1 = ref 123
    let counter2 = ref 176
    let counterM1 = ref 243
    let counterM2 = ref 367

    [<JavaScript>]
    type OptionsRecord =
        {
            [<OptionalField>] x : option<int>
            y : option<int>
        }

    [<JavaScript>]
    type RecordUnion =
        | Record of Record

    and [<JavaScript>] Record =
        {
            a : int
            b : string
        }

    [<JavaScript>]
    type UnionWithConstants =
        | [<Constant "itsastring">] UString
        | [<Constant 1436>] UInt
        | [<Constant true>] UBool
        | UNotConst

    [<JavaScript>]
    type LeadAndTrail<'a> = {
        Lead: 'a
        Trail: 'a
    }

    [<JavaScript>]
    [<NamedUnionCases (nameof SingleOrTwin)>]
    type SingleOrTwin<'a> =
        | Single of 'a
        | TwinLeadAndTrail of LeadAndTrail<'a>
    
    type SimpleUnion =
        | SimpleUnionA of int
        | SimpleUnionB of string

    [<Remote>]
    let reset1 () =
        counter1 := 123
        async.Return ()

    [<Remote>]
    let reset2 () =
        counter2 := 176
        async.Return ()

    [<Remote>]
    let resetM1 () =
        counterM1 := 243
        async.Return ()

    [<Remote>]
    let resetM2 () =
        counterM2 := 367
        async.Return ()

    [<Remote>]
    let f1 () =
        incr counter1

    [<Remote>]
    let f2 () =
        incr counter2
        async { return () }

    [<Remote>]
    let f3 (x: int) =
        x + 1

    [<Remote>]
    let f4 (x: int) =
        async { return x + 1 }

    [<Remote>]
    let f5 (x: option<int>) =
        match x with
        | None   -> 0
        | Some x -> x + 1
        |> async.Return

    [<Remote>]
    let f6 (x: string) (y: string) =
        x + y
        |> async.Return

    [<Remote>]
    let f7 (x: string, y: string) =
        x + y
        |> async.Return

    [<Remote>]
    let f8 (xy: float * float) =
        fst xy + snd xy
        |> async.Return

    [<Remote>]
    let f9 (x: list<int>) =
        List.rev x
        |> async.Return

    [<Remote>]
    let f9_1 (x: list<Record>) =
        List.rev x
        |> async.Return

    [<Remote>]
    let f10 (x: System.DateTime) =
        if System.DateTime.UtcNow - x < TimeSpan.FromMinutes 1. then
            x.AddDays 1.0
            |> async.Return
        else 
            failwith "DateTime remoting not getting current UTC time from client correctly"

    [<Remote>]
    let f26 (x: System.DateTimeOffset) days =
        if System.DateTimeOffset.UtcNow - x < TimeSpan.FromMinutes 1. then
            x.AddDays days
            |> async.Return
        else 
            failwith "DateTimeOffset remoting not getting current UTC time from client correctly"

    [<Remote>]
    let sendDTO (o: System.DateTimeOffset) =
        async.Return (o.UtcDateTime.Hour, o.Hour, o.Offset.Hours)  

    [<Remote>]
    let getDTO () =        
        let d = System.DateTime(2011, 9, 5, 14, 48, 0, System.DateTimeKind.Utc)
        let offset = System.TimeSpan.FromHours -5.
        let o = System.DateTimeOffset(d.Add(offset).Ticks, offset)
        async.Return o

    [<Remote>]
    let f11 (x: int) =
        (x, x + 1)
        |> async.Return

    [<Remote>]
    let f12 (x: System.TimeSpan) (min: float) =
        x.Add(System.TimeSpan.FromMinutes min)
        |> async.Return

    [<Remote>]
    let add2_2ToMap m =
        m |> Map.add 2 2
        |> async.Return

    [<Remote>]
    let add2_a_2ToMap m =
        m |> Map.add { a = 2; b = "a" } 2
        |> async.Return

    [<Remote>]
    let getEmptyMap() =
        async.Return Map.empty<Record, int>

    [<Remote>]
    let add2ToSet s =
        s |> Set.add 2
        |> async.Return

    [<Remote>]
    let add2_aToSet s =
        s |> Set.add { a = 2; b = "a" }
        |> async.Return

    [<Remote>]
    let getEmptySet() =
        async.Return Set.empty<Record>

    type T1 =
        | A of int
        | B of int * T1

        [<JavaScript>]
        member this.Head =
            match this with
            | A x      -> x
            | B (x, _) -> x

    [<Remote>]
    let f13 x y =
        B (x, y)
        |> async.Return

    type T2 =
        {
            X : string
        }

        [<JavaScript>]
        member this.Body =
            this.X

    [<Remote>]
    let f14 x =
        { x with X = x.X + "!" }
        |> async.Return

    [<Remote>]
    let f15 (x: string) = async.Return x

    [<Remote>]
    let f16 (r: OptionsRecord) =
        async.Return { x = r.y; y = r.x }

    [<Remote>]
    let f19 (u: UnionWithConstants) (v: UnionWithConstants) =
        async { return (v, u) }

    [<Remote>]
    let bug1439 (x: SingleOrTwin<int>) (y: string) : Async<SingleOrTwin<int option * string option>> =
        async {
            return 
                match x with
                | Single x -> Single (Some x, Some y)
                | TwinLeadAndTrail x -> 
                    TwinLeadAndTrail { 
                        Lead = (Some x.Lead, Some y)
                        Trail = (Some x.Trail, None)
                    }

        }

    [<Remote>]
    let LoginAs (username: string) =
        let ctx = Web.Remoting.GetContext()
        async {
            do! ctx.UserSession.LoginUser(username)
            return! ctx.UserSession.GetLoggedInUser()
        }

    [<Remote>]
    let LoginWithId (username: string, id: string) =
        let ctx = Web.Remoting.GetContext()
        ctx.UserSession.LoginUser(username, id)

    [<Remote>]
    let GetLoggedInUserAndId () =
        let ctx = Web.Remoting.GetContext()
        async {
            let! user = ctx.UserSession.GetLoggedInUser()
            let! id = ctx.UserSession.GetLoggedInUserId()
            return user, id
        }

    [<Remote>]
    let GetLoggedInUser () =
        async {
            do! Async.SwitchToNewThread() // test AsyncLocal behavior
            let ctx = Web.Remoting.GetContext()
            return! ctx.UserSession.GetLoggedInUser()
        }

    [<Remote>]
    let Logout () =
        let ctx = Web.Remoting.GetContext()
        async {
            do! ctx.UserSession.Logout()
            return! ctx.UserSession.GetLoggedInUser()
        }

    [<JavaScript>]
    [<System.Serializable>]
    type BaseClass() =
        let mutable x = 0
        member this.Zero = x

    [<JavaScript>]
    [<System.Serializable>]
    type DescendantClass() =
        inherit BaseClass()
        let mutable x = 1
        member this.One = x

    [<JavaScript>]
    [<System.Serializable>]
    type AutoProperty() =
        member val X = 0 with get, set

    [<Remote>]
    let f17 (x: DescendantClass) =
        if x.Zero = 0 && x.One = 1
        then Some (DescendantClass())
        else None
        |> async.Return

    [<Remote>]
    let f18 (Record x) =
        async {
            return Record { a = x.a + 1; b = x.b + "_" }
        }

    [<Remote>]
    let f20 (x: AutoProperty) =
        async {
            x.X <- x.X + 1
            return x
        }

    [<JavaScript; Struct; System.Serializable>]
    type Struct =
        val public X : int
        [<Name "yyStructTest">]
        val public YStructTest : string
        new (x, y) = { X = x; YStructTest = y }

    [<Remote>]
    let f21 (x: Struct) =
        async {
            return Struct(x.X + 1, x.YStructTest + "a")
        }

    [<Remote>]
    let f22 (a: ResizeArray<string>) =
        a.Add("test")
        async { return a }

    [<Remote>]
    let f23 (a: System.Collections.Generic.Queue<string>) =
        a.Enqueue("test")
        let d = a.Dequeue()
        async { return (d, a) }

    [<Remote>]
    let f24 (a: System.Collections.Generic.Stack<string>) =
        let d = a.Pop()
        a.Push("test")
        async { return (d, a) }

    [<Remote>]
    let f27 (xy: struct (int * int)) =
        let (struct (x, y)) = xy
        struct (x + 1, y + 1)
        |> async.Return

    [<Remote>]
    let f28 (a: {| x: int; y: int |}) =
        a.x + a.y
        |> async.Return

    [<Remote>]
    let f29 (a: {| x: int; y: {| a: int; b: int |} |}) =
        a.x + a.y.a + a.y.b
        |> async.Return

    [<Remote>]
    let f30 (x: int, y: int) =
        {| x = x; y = y |}
        |> async.Return

    [<Remote>]
    let f31 (x: int, a: int, b: int) =
        {| x = x; y = {| a = a; b = b |} |}
        |> async.Return

    [<Remote>]
    let f32 (x: SimpleUnion) =
        match x with
        | SimpleUnionA 1 -> SimpleUnionB "one"
        | x -> x
        |> async.Return

    [<Remote>]
    let f33 (x: char) =
        if x = 'a' then
            'b'
        else 
            x
        |> async.Return

    [<Remote>]
    let f34 (x: System.DateTimeKind) =
        if x = System.DateTimeKind.Unspecified then
            System.DateTimeKind.Utc
        else 
            x
        |> async.Return

    [<Remote>]
    let f35 (x: seq<int>) =
        x |> Seq.map ((+) 1)
        |> async.Return

    [<Remote>]
    let OptionToNullable (x: int option) =
        match x with
        | Some v -> System.Nullable v
        | _ -> System.Nullable() 
        |> async.Return
              
    [<Remote>]
    let NullableToOption (x: System.Nullable<int>) =
        if x.HasValue then Some x.Value else None         
        |> async.Return

    [<Remote>]
    let reverse (x: string) =
        new System.String(Array.rev (x.ToCharArray()))
        |> async.Return

    /// #1545 What happened to the calls of the methods below on the server, by an id that the test chooses.
    let callStates = System.Collections.Concurrent.ConcurrentDictionary<string, string>()

    [<Remote>]
    let CallState (id: string) =
        match callStates.TryGetValue id with
        | true, s -> s
        | _ -> "not called"
        |> async.Return

    [<Remote>]
    let WaitAsync (id: string) (ms: int) =
        async {
            use! __ = Async.OnCancel(fun () -> callStates.[id] <- "canceled")
            callStates.[id] <- "started"
            do! Async.Sleep ms
            callStates.[id] <- "completed"
            return ms
        }

    let waitTask (id: string) (ms: int) (ct: CancellationToken) =
        task {
            callStates.[id] <- "started"
            try
                do! Task.Delay(ms, ct)
                callStates.[id] <- "completed"
            with :? OperationCanceledException ->
                callStates.[id] <- "canceled"
                ct.ThrowIfCancellationRequested()
            return ms
        }

    [<Remote>]
    let WaitTask (id: string) (ms: int) (ct: CancellationToken) = waitTask id ms ct

    [<Remote>]
    let WaitTaskTupled (id: string, ms: int, ct: CancellationToken) = waitTask id ms ct

    [<Remote>]
    let WaitPlainTask (id: string, ct: CancellationToken) : Task = waitTask id 10000 ct

    [<Remote>]
    let OnlyToken (ct: CancellationToken) = Task.FromResult ct.CanBeCanceled

    [<Remote>]
    let FailingTask (ct: CancellationToken) : Task<int> = Task.FromException<int>(exn "Deliberately failing for testing.")

    [<JavaScript>]
    type MyRemotingProvider() =
        inherit Remoting.AjaxRemotingProvider()

        override this.AsyncBase(m, data) =
            Console.Log("Calling RPC with MyRemotingProvider:", m, data)
            base.AsyncBase(m, data)

    [<RemotingProvider(typeof<MyRemotingProvider>)>]
    [<AbstractClass>]
    type Handler() =

        [<Remote>]
        abstract member M1 : unit -> unit

        [<Remote>]
        abstract member M2 : unit -> Async<unit>

        [<Remote>]
        abstract member M3 : int -> Async<int>

        [<Remote>]
        abstract member M4 : int * int -> Async<int>

        [<Remote>]
        abstract member M5 : int -> int -> Async<int>

        [<Remote>]
        abstract member M6 : unit -> Async<int list>

        [<Remote>]
        abstract member M7 : string -> CancellationToken -> Task<int>

    type IntfHandler =

        [<Remote>]
        abstract member IM3 : int -> Async<int>

    type HandlerImpl() =
        inherit Handler()

        override this.M1() =
            incr counterM1

        override this.M2() =
            incr counterM2
            async.Return ()

        override this.M3 x =
            async.Return (x + 1)

        override this.M4 (a, b) =
            async.Return (a + b)

        override this.M5 a b =
            async.Return (a + b)

        override this.M6 () =
            async.Return ([1;2;3])

        override this.M7 id ct =
            waitTask id 10000 ct

    type RecordRemote =
        {
            [<Remote>]
            R1 : string -> Async<string>
            [<Remote>]
            R2 : unit -> Async<int>
            [<Remote>]
            R3 : string * int -> Async<string>
            [<Remote>]
            R4 : unit -> Async<string list>
            [<Remote>]
            R5 : int -> string -> Async<string>
            [<Remote>]
            R6 : string -> CancellationToken -> Task<int>
            [<Remote>]
            R7 : unit -> CancellationToken -> Task<bool>
        }

    let recordRemoteImpl =
        {
            R1 = fun x -> 
                async {
                    return (x + "_fromRecordRemote")
                }
            R2 = fun _ ->
                async {
                    return 42
                }
            R3 = fun (x, y) ->
                async {
                    return (x + "+" + string y)
                }
            R4 = fun () ->
                async {
                    return ["1"; "2"; "3"]
                }
            R5 = fun x y ->
                async {
                    return string x + y
                }
            R6 = fun id ct -> waitTask id 10000 ct
            R7 = fun () ct -> Task.FromResult ct.CanBeCanceled
        }

    do AddRpcHandler typeof<Handler> (HandlerImpl())

    let intfHandlerImpl =
        { new IntfHandler with
            member this.IM3 x =
                async.Return (x + 1)
        }

    do AddRpcHandler typeof<IntfHandler> intfHandlerImpl

    do AddRpcHandler typeof<RecordRemote> recordRemoteImpl

    [<Remote>]
    let count1 () = async.Return counter1.Value

    [<Remote>]
    let count2 () = async.Return counter2.Value

    [<Remote>]
    let countM1 () = async.Return counterM1.Value

    [<Remote>]
    let countM2 () = async.Return counterM2.Value

    type FloatRecord = { F: float; S: single; O: option<float> }

    [<Remote>]
    let EchoFloats (x: float) (r: FloatRecord) (a: float[]) =
        async.Return (string x + " " + string r.S, x, r, a)

    type NullableRecord = { D: System.Nullable<DateTime>; L: System.Nullable<int64>; N: System.Nullable<DateTime> }

    [<Remote>]
    let EchoNullables (d: System.Nullable<DateTime>) (r: NullableRecord) =
        async.Return (d.HasValue && d.Value = r.D.Value && not r.N.HasValue, d, r)

    type DateAndTime = { Day: DateOnly; At: TimeOnly; Until: option<TimeOnly>; Next: System.Nullable<DateOnly> }

    [<Remote>]
    let EchoDateAndTime (d: DateOnly) (t: TimeOnly) (r: DateAndTime) =
        async.Return (d.ToString("yyyy-MM-dd") + " " + t.ToString("HH:mm:ss.fffffff"), d, t, r)

    /// #1629: decimal and 64-bit integer JSON is written and read with the
    /// invariant culture, also when the server culture uses a decimal comma.
    [<Remote>]
    let JsonNumbersUnderCommaCulture () =
        let inv = System.Globalization.CultureInfo.InvariantCulture
        let culture = System.Globalization.CultureInfo.CurrentCulture
        try
            System.Globalization.CultureInfo.CurrentCulture <- System.Globalization.CultureInfo "de-DE"
            let jP = WebSharper.Core.Json.Provider.Create()
            let enc (e: WebSharper.Core.Json.Encoder<'T>) (x: 'T) = e.Encode x |> WebSharper.Core.Json.Stringify
            let parse (s: string) = WebSharper.Core.Json.Parse s
            async.Return (
                [|
                    enc (jP.GetEncoder<decimal>()) 1234.5m
                    enc (jP.GetEncoder<int64>()) -9007199254740993L
                    enc (jP.GetEncoder<uint64>()) 18446744073709551615UL
                    enc (jP.GetEncoder<bigint>()) 12345678901234567890I
                |],
                [|
                    jP.GetDecoder<decimal>().Decode(parse "\"1234.5\"").ToString(inv)
                    jP.GetDecoder<int64>().Decode(parse "\"-9007199254740993\"").ToString(inv)
                    jP.GetDecoder<uint64>().Decode(parse "\"18446744073709551615\"").ToString(inv)
                    jP.GetDecoder<bigint>().Decode(parse "\"12345678901234567890\"").ToString(inv)
                    (jP.GetDecoder<obj>().Decode(parse "1.5") :?> float).ToString(inv)
                |]
            )
        finally
            System.Globalization.CultureInfo.CurrentCulture <- culture

module Remoting =

    open WebSharper.Testing
    open System.Collections.Generic
    open System.Threading
    open System.Threading.Tasks

    [<JavaScript>]
    type OptionalRecord = { OptionalDate: Optional<System.DateTime>; Missing: Optional<System.DateTime> }

    /// An Ajax provider that can not abort requests
    [<JavaScript>]
    type NotCancellableAjaxProvider() =
        let xhr = WebSharper.Remoting.XhrProvider() :> WebSharper.Remoting.IAjaxProvider
        interface WebSharper.Remoting.IAjaxProvider with
            member this.Async url headers data ok err = xhr.Async url headers data ok err
            member this.Sync url headers data = xhr.Sync url headers data

    [<JavaScript>]
    let newCallId() = "call" + string (Math.Random())

    /// Starts the computation, the returned one gives how it ended
    [<JavaScript>]
    let asyncOutcome (a: Async<'T>) (ct: CancellationToken) =
        let source = TaskCompletionSource<string>()
        Async.StartWithContinuations(
            a,
            (fun _ -> source.SetResult "completed"),
            (fun e -> source.SetResult ("failed: " + e.Message)),
            (fun _ -> source.SetResult "canceled"),
            ct
        )
        Async.AwaitTask source.Task

    [<JavaScript>]
    let taskOutcome (t: Task) =
        t.ContinueWith(fun (t: Task) ->
            if t.IsCanceled then "canceled"
            elif t.IsFaulted then "failed: " + (Seq.head t.Exception.InnerExceptions).Message
            else "completed"
        )
        |> Async.AwaitTask

    [<JavaScript>]
    let rec waitForState id expected retries =
        async {
            let! state = Server.CallState id
            if state = expected || retries = 0 then
                return state
            else
                do! Async.Sleep 50
                return! waitForState id expected (retries - 1)
        }

    /// Cancels a remote call when the server is running it. Returns the state on the server before that,
    /// then how the call ended on the client and on the server.
    [<JavaScript>]
    let cancelRunning (call: string -> CancellationToken -> Async<string>) =
        async {
            let id = newCallId()
            let cts = new CancellationTokenSource()
            let outcome = call id cts.Token
            let! before = waitForState id "started" 60
            cts.Cancel()
            let! onClient = outcome
            let! onServer = waitForState id "canceled" 60
            return before, onClient, onServer
        }

    /// Same as cancelRunning, with an Ajax provider that can not abort: the server completes the call
    [<JavaScript>]
    let cancelWithoutAbort() =
        async {
            let original = WebSharper.Remoting.AjaxProvider
            WebSharper.Remoting.AjaxProvider <- NotCancellableAjaxProvider()
            let id = newCallId()
            let cts = new CancellationTokenSource()
            let outcome = asyncOutcome (Server.WaitAsync id 500) cts.Token
            let! before = waitForState id "started" 60
            cts.Cancel()
            let! onClient = outcome
            WebSharper.Remoting.AjaxProvider <- original
            let! onServer = waitForState id "completed" 60
            return before, onClient, onServer
        }

    [<JavaScript>]
    let Tests =
        TestCategory "Remoting" {

            Test "unit -> unit" {
                do! Server.reset1()
                do Server.f1()
                do! Async.Sleep(200)
                let! x = Server.count1()
                equal x 124
            }

            Test "unit -> Async<unit>" {
                do! Server.reset2()
                do! Server.f2()
                let! x = Server.count2()
                equal x 177
            }

            Test "int -> int" {
                equal (Server.f3 15) 16
            }

            Test "int -> int Alternate path" {
                equal (Alternate.Server.f3 15) 17
            }

            Test "int -> Async<int>" {
                let! x = Server.f4 8
                equal x 9
            }

            Test "option<int> -> Async<int>" {
                let! x = Server.f5 None
                equal x 0
                let! x = Server.f5 (Some -40)
                equal x -39
            }

            Test "#1629 decimal and 64-bit JSON under a decimal-comma server culture" {
                let! (encoded: string[]), (decoded: string[]) = Server.JsonNumbersUnderCommaCulture()
                equal encoded [| "\"1234.5\""; "\"-9007199254740993\""; "\"18446744073709551615\""; "\"12345678901234567890\"" |]
                equal decoded [| "1234.5"; "-9007199254740993"; "18446744073709551615"; "12345678901234567890"; "1.5" |]
            }

            Test "#918 NaN and infinity" {
                let r : Server.FloatRecord = { F = -infinity; S = nanf; O = Some nan }
                let! text, x, res, arr = Server.EchoFloats infinity r [| 1.5; nan; infinity |]
                equal text "Infinity NaN"
                equal x infinity
                equal res.F -infinity
                isTrue (System.Single.IsNaN res.S)
                isTrue (System.Double.IsNaN res.O.Value)
                equal arr.[0] 1.5
                isTrue (System.Double.IsNaN arr.[1])
                equal arr.[2] infinity
                equal (Json.Serialize [| 1.5; nan; -infinity |]) "[1.5,\"NaN\",\"-Infinity\"]"
                equal (Json.Deserialize<float[]> "[1.5,\"Infinity\"]") [| 1.5; infinity |]
            }

            Test "Nullable date and int64" {
                let d = System.DateTime(2021, 2, 13, 15, 4, 5, 67)
                let r : Server.NullableRecord = { D = System.Nullable d; L = System.Nullable 5L; N = System.Nullable() }
                let! ok, x, res = Server.EchoNullables (System.Nullable d) r
                isTrue ok
                equal x (System.Nullable d)
                equal res r
                equal (Json.Deserialize<Server.NullableRecord> (Json.Serialize r)) r
            }

            Test "#1235 DateOnly and TimeOnly" {
                let d = System.DateOnly(2024, 2, 29)
                let t = System.TimeOnly(13, 5, 9, 67)
                let r : Server.DateAndTime = { Day = d; At = t; Until = Some System.TimeOnly.MaxValue; Next = System.Nullable (d.AddDays 1) }
                let! s, d2, t2, r2 = Server.EchoDateAndTime d t r
                equal s "2024-02-29 13:05:09.0670000"
                equal d2 d
                equal t2 t
                equal r2 r
                let json = Json.Serialize r
                equal json """{"Day":"2024-02-29","At":"13:05:09.0670000","Until":"23:59:59.9999999","Next":"2024-03-01"}"""
                equal (Json.Deserialize<Server.DateAndTime> json) r
                let first : Server.DateAndTime = { Day = System.DateOnly.MinValue; At = System.TimeOnly(8, 30); Until = None; Next = System.Nullable() }
                let! s, d2, t2, r2 = Server.EchoDateAndTime first.Day first.At first
                equal s "0001-01-01 08:30:00.0000000"
                equal d2 first.Day
                equal r2 first
            }

            Test "Optional date in client-side JSON" {
                let r = { OptionalDate = Defined (System.DateTime(2021, 2, 13)); Missing = Undefined }
                let res = Json.Deserialize<OptionalRecord> (Json.Serialize r)
                equal res.OptionalDate r.OptionalDate
                isTrue (Optional.isUndefined res.Missing)
            }

            Test "string -> string -> Async<string>" {
                let! x = Server.f6 "a" "b"
                equal x "ab"
            }

            Test "string * string -> Async<string>" {
                let! x = Server.f7 ("a", "b")
                equal x "ab"
            }

            Test "float * float -> Async<float>" {
                let! x = Server.f8 (2.3, 4.5)
                equal x (2.3 + 4.5)
            }

            Test "list<int> -> Async<list<int>>" {
                let! x = Server.f9 [1;2;3]
                equal x [ 3; 2; 1 ]
            }

            Test "list<record> -> Async<list<record>>" {
                let! x =
                    Server.f9_1 [
                        { a = 1; b = "4" }
                        { a = 2; b = "5" }
                        { a = 3; b = "6" }
                    ]
                equal x [
                    { a = 3; b = "6" }
                    { a = 2; b = "5" }
                    { a = 1; b = "4" }
                ]
            }

            Test "DateTime -> Async<DateTime>" {
                let dt = System.DateTime.UtcNow
                let! x = Server.f10 dt
                equal x (dt.AddDays 1.0)
            }

            Test "DateTimeOffset -> Async<int * int>" {
                let d = Date(Date.UTC(2011, 9, 5, 14, 48, 0)).Self
                let o = System.DateTimeOffset(d, System.TimeSpan.FromHours -5.)
                let! utchour, hour, offset = Server.sendDTO o
                equal utchour 14
                equal hour 9 
                equal offset -5
            }

            Test "unit -> Async<DateTimeOffset>" {
                let! x = Server.getDTO()
                equal (x.DateTime.JS.GetUTCHours()) 14
                equal x.Offset.Hours -5
            }

            Test "DateTimeOffset -> Async<DateTimeOffset>" {
                let dt =  System.DateTimeOffset.UtcNow
                let! x = Server.f26 dt 0.0
                equal x dt
                let dtl = System.DateTimeOffset.Now
                let! x = Server.f26 dtl 0.0
                equal x dtl
                let! x = Server.f26 dt 1.0
                equal x (dt.AddDays 1.0)
            }

            Test "int -> Async<int * int>" {
                let! x = Server.f11 40
                equal x (40, 41)
            }

            Test "TimeSpan -> float -> Async<TimeSpan>" {
                let ts = System.TimeSpan.FromSeconds 14123.
                let! x = Server.f12 ts 1.25
                equal x (ts.Add (System.TimeSpan.FromMinutes 1.25))
            }

            Test "int -> T1 -> Async<T1>" {
                equalAsync (Server.f13 40 (Server.B (8, Server.A 9)))
                    (Server.B (40, Server.B (8, Server.A 9)))
                let! x = Server.f13 8 (Server.A 9)
                equal x.Head 8
            }

            Test "T2 -> Async<T2>" {
                equalAsync (Server.f14 { X = "X" }) { X = "X!" }
                let! x = Server.f14 {X = "X"}
                equal x.Body "X!"
            }

            Test "Null string" {
                equalAsync (Server.f15 null) null
            }

            Test "{None; Some} -> {Some; None}" {
                equalAsync (Server.f16 { x = None; y = Some 12 }) { x = Some 12; y = None }
            }

            Test "{Some; None} -> {None; Some}" {
                equalAsync (Server.f16 { x = Some 12; y = None }) { x = None; y = Some 12 }
            }

            Test "Union with constants" {
                equalAsync (Server.f19 Server.UString Server.UInt) (Server.UInt, Server.UString)
                equalAsync (Server.f19 Server.UBool Server.UNotConst) (Server.UNotConst, Server.UBool)
            }

            Test "Bug #1439" {
                equalAsync (Server.bug1439 (Server.Single 5) "hi") (Server.Single (Some 5, Some "hi"))
            }

            Test "Automatic field rename" {
                let! x = Server.f17 (Server.DescendantClass())
                isTrue (x |> Option.exists (fun x -> x.Zero = 0 && x.One = 1))
            }

            Test "Auto property" {
                let x = Server.AutoProperty()
                x.X <- 5;
                let! y = Server.f20 x
                equal y.X 6
            }

            Test "ResizeArray" {
                let! x = ResizeArray [ "Hello"; "world" ] |> Server.f22
                equal (x.ToArray()) [| "Hello"; "world"; "test" |]
            }

            Test "Queue" {
                let! x, q = Queue [ "Hello"; "world" ] |> Server.f23
                equal x "Hello"
                equal (q.ToArray()) [| "world"; "test" |]
            }

            Test "Stack" {
                let s = Stack()
                s.Push("Hello")
                s.Push("world")
                let! x, s2 = Server.f24 s
                equal x "world"
                equal (s2.Pop()) "test"
                equal (s2.Pop()) "Hello"
            }

            Test "Struct" {
                let x = Server.Struct(1, "h")
                let! y = Server.f21 x
                equal y (Server.Struct(2, "ha"))
            }

            Test "Single record in union" {
                let! (Server.Record r) = Server.f18 (Server.Record {a = 3; b = "xyz"})
                equal r.a 4
                equal r.b "xyz_"
            }

            Test "Simple union" {
                let! r = Server.f32 (Server.SimpleUnionA 1)
                let v =
                    match r with
                    | Server.SimpleUnionB x -> x
                    | _ -> ""
                equal v "one"
            }

            Test "Char" {
                let! r = Server.f33 'a'
                equal r 'b'
            }

            Test "Enum" {
                let! r = Server.f34 System.DateTimeKind.Unspecified
                equal r System.DateTimeKind.Utc
            }

            Test "Seq<int> -> Seq<int>" {
                let! r = Server.f35 (seq { 1 .. 5 })
                equal (Array.ofSeq r) [| 2 .. 6 |]
            }

            Test "Empty Map" {
                equalAsync (Server.getEmptyMap()) Map.empty
            }

            Test "Map<int,int> -> Map<int,int>" {
                equalAsync (Server.add2_2ToMap Map.empty) (Map.ofArray [| 2, 2 |])
                equalAsync (Server.add2_2ToMap (Map.ofArray [| 1, 1 |])) (Map.ofArray [| 1, 1; 2, 2 |])
            }

            Test "Map with non-trivial key type" {
                equalAsync (Server.add2_a_2ToMap Map.empty) (Map.ofArray [| { a = 2; b = "a" }, 2 |])
                equalAsync (Server.add2_a_2ToMap (Map.ofArray [| { a = 2; b = "b" }, 1 |])) (Map.ofArray [| { a = 2; b = "b" }, 1; { a = 2; b = "a" }, 2 |])
            }

            Test "Empty Set" {
                equalAsync (Server.getEmptySet()) Set.empty
            }

            Test "Set<int> -> Set<int>" {
                equalAsync (Server.add2ToSet Set.empty) (Set.ofArray [| 2 |])
                equalAsync (Server.add2ToSet (Set.ofArray [| 0; 1; 3; 4 |])) (Set.ofArray [| 0 .. 4 |])
            }

            Test "Set with non-trivial key type" {
                equalAsync (Server.add2_aToSet Set.empty) (Set.ofArray [| { a = 2; b = "a" } |])
                equalAsync (Server.add2_aToSet (Set.ofArray [| { a = 1; b = "a" } |])) (Set.ofArray [| { a = 1; b = "a" } ; { a = 2; b = "a" } |])
            }

            Test "struct (int * int) -> struct (int * int)" {
                equalAsync (Server.f27 (struct (27, 37))) (struct (28, 38))
            }

            Test "LoginUser()" {
                equalAsync (Server.LoginAs("some_test_user")) (Some "some_test_user")
                equalAsync (Server.GetLoggedInUser()) (Some "some_test_user")
                equalAsync (Server.GetLoggedInUserAndId()) (Some "some_test_user", None)
            }

            Test "#1540 LoginUser() with an id" {
                do! Server.LoginWithId("some_test_user", "42")
                equalAsync (Server.GetLoggedInUserAndId()) (Some "some_test_user", Some "42")
            }

            Test "Logout()" {
                equalAsync (Server.Logout()) None
                equalAsync (Server.GetLoggedInUser()) None
            }

//             TODO : Remote interface methods
            Test "M1" {
                do! Server.resetM1()
                do Remote<Server.Handler>.M1()
                do! Async.Sleep 200
                equalAsync (Server.countM1()) 244
            }

            Test "M2" {
                do! Server.resetM2()
                do! Remote<Server.Handler>.M2()
                equalAsync (Server.countM2()) 368
            }

            Test "M3" {
                equalAsync (Remote<Server.Handler>.M3 40) 41
            }

            Test "M4" {
                equalAsync (Remote<Server.Handler>.M4 (1, 2)) 3
            }

            Test "M5" {
                equalAsync (Remote<Server.Handler>.M5 3 6) 9
            }

            Test "M6" {
                equalAsync (Remote<Server.Handler>.M6 ()) [1;2;3]
            }

            Test "IM3" {
                equalAsync (Remote<Server.IntfHandler>.IM3 40) 41
            }

            Test "reverse" {
                equalAsync (Server.reverse "abc#quit;;") ";;tiuq#cba"
                equalAsync (Server.reverse "c#") "#c"
                equalAsync (Server.reverse "\u00EF\u00BB\u00BF") "\u00BF\u00BB\u00EF"
                equalAsync (Server.reverse "c\127\127\127#") "#\127\127\127c"
            }

            Test "Nullable" {
                equalAsync (Server.NullableToOption (System.Nullable())) None
                equalAsync (Server.NullableToOption (System.Nullable 3)) (Some 3)
                jsEqualAsync (Server.OptionToNullable None) (System.Nullable())
                equalAsync (Server.OptionToNullable (Some 3)) (System.Nullable 3)
            }

            Test "Anonymous F# records" {
                equalAsync (Server.f28 {| x = 1; y = 2 |}) 3
                equalAsync (Server.f29 {| x = 1; y = {| a = 2; b = 3 |} |}) 6
                equalAsync (Server.f30 (1, 2)) {| x = 1; y = 2 |}
                equalAsync (Server.f31 (1, 2, 3)) {| x = 1; y = {| a = 2; b = 3 |} |}
            }

            Test "Anonymous F# records from another project" {
                equalAsync (WebSharper.Sitelets.Tests.AnonRecordServer.f28 {| x = 1; y = 2 |}) 3
                equalAsync (WebSharper.Sitelets.Tests.AnonRecordServer.f29 {| x = 1; y = {| a = 2; b = 3 |} |}) 6
                equalAsync (WebSharper.Sitelets.Tests.AnonRecordServer.f30 (1, 2)) {| x = 1; y = 2 |}
                equalAsync (WebSharper.Sitelets.Tests.AnonRecordServer.f31 (1, 2, 3)) {| x = 1; y = {| a = 2; b = 3 |} |}
            }

            Test "Record remote instantiation" {
                equalAsync (Remote<Server.RecordRemote>.R1 "myTestString") "myTestString_fromRecordRemote"
                equalAsync (Remote<Server.RecordRemote>.R2 ()) 42
                equalAsync (Remote<Server.RecordRemote>.R3 ("2", 1)) "2+1"
                equalAsync (Remote<Server.RecordRemote>.R4 ()) ["1";"2";"3"]
                equalAsync (Remote<Server.RecordRemote>.R5 1 "a") "1a"
            }

            Test "#1545 Canceling an Async remote call" {
                equalAsync (cancelRunning (fun id ct -> asyncOutcome (Server.WaitAsync id 10000) ct)) ("started", "canceled", "canceled")
            }

            Test "#1545 Canceling a Task remote call" {
                equalAsync (cancelRunning (fun id ct -> taskOutcome (Server.WaitTask id 10000 ct))) ("started", "canceled", "canceled")
                equalAsync (cancelRunning (fun id ct -> taskOutcome (Server.WaitTaskTupled(id, 10000, ct)))) ("started", "canceled", "canceled")
                equalAsync (cancelRunning (fun id ct -> taskOutcome (Server.WaitPlainTask(id, ct)))) ("started", "canceled", "canceled")
            }

            Test "#1545 Canceling a remote call of an instance and a record" {
                equalAsync (cancelRunning (fun id ct -> taskOutcome (Remote<Server.Handler>.M7 id ct))) ("started", "canceled", "canceled")
                equalAsync (cancelRunning (fun id ct -> taskOutcome (Remote<Server.RecordRemote>.R6 id ct))) ("started", "canceled", "canceled")
            }

            Test "#1545 Remote calls that are not canceled" {
                let! id = async { return newCallId() }
                let cts = new CancellationTokenSource()
                let! r = Async.AwaitTask (Server.WaitTask id 10 cts.Token)
                equal r 10
                equalAsync (Server.CallState id) "completed"
                let! r = Async.AwaitTask (Server.WaitTaskTupled(id, 11, CancellationToken.None))
                equal r 11
                let! r = Async.AwaitTask (Server.OnlyToken cts.Token)
                isTrue r
                let! r = Async.AwaitTask (Remote<Server.RecordRemote>.R7 () cts.Token)
                isTrue r
                equalAsync (taskOutcome (Server.FailingTask cts.Token)) "failed: Response status is not 200: 500"
                // no effect after the call
                cts.Cancel()
                equalAsync (Server.CallState id) "completed"
            }

            Test "#1545 A remote call with a canceled token is not sent" {
                let cts = new CancellationTokenSource()
                cts.Cancel()
                let id = newCallId()
                equalAsync (taskOutcome (Server.WaitTask id 10 cts.Token)) "canceled"
                equalAsync (asyncOutcome (Server.WaitAsync id 10) cts.Token) "canceled"
                do! Async.Sleep 200
                equalAsync (Server.CallState id) "not called"
            }

            Test "#1545 Canceling with an Ajax provider that can not abort" {
                equalAsync (cancelWithoutAbort()) ("started", "canceled", "completed")
            }
        }
