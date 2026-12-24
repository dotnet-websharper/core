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

[<JavaScript>]
module Exception =
    let withInner (msg, inner) =
        let e = Error(msg)
        e?inner <- inner
        e

    /// The message, or the default one of the exception type for null, like in .NET. Used by the exception types so that
    /// they have a single constructor in JavaScript, the overloads without a message pass null.
    [<Inline>]
    let internal orDefault (message: string, defaultMessage: string) =
        if isNull message then defaultMessage else message

    let firstInner (inner: exn[]) =
        if inner.Length = 0 then null else inner.[0]

    /// The message followed by the messages of the inner exceptions, which can be any value thrown in JavaScript
    let aggregateMessage (message: string, inner: exn[]) =
        let mutable res = orDefault (message, "One or more errors occurred.")
        for e in inner do
            if not (isNull e) && not (isNull e.Message) then
                res <- res + " (" + e.Message + ")"
        res

[<Name "Error">]
[<Proxy(typeof<System.Exception>)>]
[<Type "Error">]
type private ExceptionProxy =
    [<Inline "new Error()">]
    new () = { }

    [<Inline "new Error($message)">]
    new (message: string) = { }

    [<Inline>]
    static member CtorProxy (message: string, inner: exn) = Exception.withInner (message, inner)

    member this.Message with [<Inline "$this.message">] get () = X<string>
    member this.InnerException with [<Inline "($this as any).inner">] get () = X<System.Exception>
    member this.StackTrace with [<Inline "$this.stack">] get () = X<string>

[<Proxy(typeof<MatchFailureException>)>]
[<Name "MatchFailureException">]
type private MatchFailureExceptionProxy (message: string, line: int, column: int) =
    inherit exn(message + " at " + string line + ":" + string column)

[<Proxy(typeof<System.IndexOutOfRangeException>)>]
[<Name "IndexOutOfRangeException">]
type private IndexOutOfRangeExceptionProxy(message: string) =
    inherit exn(Exception.orDefault (message, "Index was outside the bounds of the array."))

    [<Inline>]
    new () = IndexOutOfRangeExceptionProxy null

[<Proxy(typeof<System.ArithmeticException>)>]
[<Name "ArithmeticException">]
type private ArithmeticExceptionProxy(message: string) =
    inherit exn(Exception.orDefault (message, "Overflow or underflow in the arithmetic operation."))

    [<Inline>]
    new () = ArithmeticExceptionProxy null

[<Proxy(typeof<System.DivideByZeroException>)>]
[<Name "DivideByZeroException">]
type private DivideByZeroExceptionProxy(message: string) =
    inherit ArithmeticExceptionProxy(Exception.orDefault (message, "Attempted to divide by zero."))

    [<Inline>]
    new () = DivideByZeroExceptionProxy null

[<Proxy(typeof<System.NullReferenceException>)>]
[<Name "NullReferenceException">]
type private NullReferenceExceptionProxy(message: string) =
    inherit exn(Exception.orDefault (message, "Object reference not set to an instance of an object."))

    [<Inline>]
    new () = NullReferenceExceptionProxy null

[<Proxy(typeof<System.NotSupportedException>)>]
[<Name "NotSupportedException">]
type private NotSupportedExceptionProxy(message: string) =
    inherit exn(Exception.orDefault (message, "Specified method is not supported."))

    [<Inline>]
    new () = NotSupportedExceptionProxy null

[<Proxy(typeof<System.NotImplementedException>)>]
[<Name "NotImplementedException">]
type private NotImplementedExceptionProxy(message: string) =
    inherit exn(Exception.orDefault (message, "The method or operation is not implemented."))

    [<Inline>]
    new () = NotImplementedExceptionProxy null

[<Proxy(typeof<System.InvalidCastException>)>]
[<Name "InvalidCastException">]
type private InvalidCastExceptionProxy(message: string) =
    inherit exn(Exception.orDefault (message, "Specified cast is not valid."))

    [<Inline>]
    new () = InvalidCastExceptionProxy null

[<Proxy(typeof<System.OperationCanceledException>)>]
[<Name "OperationCanceledException">]
type private OperationCanceledExceptionProxy(message: string, inner: exn, ct: CT) =
    inherit exn(Exception.orDefault (message, "The operation was canceled."), inner)

    [<Inline>]
    new (ct) = OperationCanceledExceptionProxy (null, null, ct)
    [<Inline>]
    new () = OperationCanceledExceptionProxy (CT.None)
    [<Inline>]
    new (message) = OperationCanceledExceptionProxy (message, null, CT.None)
    [<Inline>]
    new (message, ct) = OperationCanceledExceptionProxy (message, null, ct)
    [<Inline>]
    new (message, inner) = OperationCanceledExceptionProxy (message, inner, CT.None)

    [<Inline>]
    member this.CancellationToken = ct

[<Proxy(typeof<System.ArgumentException>)>]
[<Name "ArgumentException">]
type private ArgumentExceptionProxy(message: string, paramName: string, innerExn: exn) =
    inherit exn(
        Exception.orDefault (message, "Value does not fall within the expected range.")
        + (if isNull paramName then "" else " (Parameter '" + paramName + "')"), innerExn)

    [<Inline>]
    new () = ArgumentExceptionProxy(null, null, null)

    [<Inline>]
    new (message: string) = ArgumentExceptionProxy(message, null, null)

    [<Inline>]
    new (message: string, innerExn: exn) = ArgumentExceptionProxy(message, null, innerExn)

    [<Inline>]
    new (message: string, paramName: string) = ArgumentExceptionProxy(message, paramName, null)

    member this.ParamName = paramName

[<Proxy(typeof<System.ArgumentOutOfRangeException>)>]
[<Name "ArgumentOutOfRangeException">]
type private ArgumentOutOfRangeExceptionProxy(paramName: string, message: string) =
    inherit ArgumentExceptionProxy(
        Exception.orDefault (message, "Specified argument was out of the range of valid values."), paramName, null)

    [<Inline>]
    new () = ArgumentOutOfRangeExceptionProxy(null, null)

    [<Inline>]
    new (paramName: string) = ArgumentOutOfRangeExceptionProxy(paramName, null)

[<Proxy(typeof<System.ArgumentNullException>)>]
[<Name "ArgumentNullException">]
type private ArgumentNullExceptionProxy(paramName: string, message: string) =
    inherit ArgumentExceptionProxy(Exception.orDefault (message, "Value cannot be null."), paramName, null)

    [<Inline>]
    new () = ArgumentNullExceptionProxy(null, null)

    [<Inline>]
    new (paramName: string) = ArgumentNullExceptionProxy(paramName, null)

[<Proxy(typeof<System.InvalidOperationException>)>]
[<Name "InvalidOperationException">]
type private InvalidOperationExceptionProxy(message: string, innerExn: exn) =
    inherit exn(
        Exception.orDefault (message, "Operation is not valid due to the current state of the object."), innerExn)

    [<Inline>]
    new () = InvalidOperationExceptionProxy(null, null)

    [<Inline>]
    new (message: string) = InvalidOperationExceptionProxy(message, null)

[<Proxy(typeof<System.AggregateException>)>]
[<Name "AggregateException">]
type private AggregateExceptionProxy(message: string, innerExceptions: exn[]) =
    inherit exn(Exception.aggregateMessage (message, innerExceptions), Exception.firstInner innerExceptions)

    [<Inline>]
    new () = AggregateExceptionProxy(null, [||])

    [<Inline>]
    new (message: string) = AggregateExceptionProxy(message, [||])

    [<Inline>]
    new (innerExceptions: exn[]) = AggregateExceptionProxy(null, innerExceptions)

    [<Inline>]
    new (innerExceptions: seq<exn>) = AggregateExceptionProxy(null, Array.ofSeq innerExceptions)

    [<Inline>]
    new (message, innerExceptions: seq<exn>) = AggregateExceptionProxy(message, Array.ofSeq innerExceptions)

    [<Inline>]
    new (message, innerException: exn) = AggregateExceptionProxy(message, [| innerException |])

    [<Inline>]
    member this.InnerExceptions 
        with get() = As<System.Collections.ObjectModel.ReadOnlyCollection<exn>> innerExceptions

[<Proxy(typeof<System.TimeoutException>)>]
[<Name "TimeoutException">]
type private TimeoutExceptionProxy(message: string) =
    inherit exn(Exception.orDefault (message, "The operation has timed out."))

    [<Inline>]
    new () = TimeoutExceptionProxy null

[<Proxy(typeof<System.FormatException>)>]
[<Name "FormatException">]
type private FormatException(message: string) =
    inherit exn(Exception.orDefault (message, "One of the identified items was in an invalid format."))

    [<Inline>]
    new () = FormatException null

[<Proxy(typeof<System.OverflowException>)>]
[<Name "OverflowException">]
type private OverflowException(message: string) =
    inherit ArithmeticExceptionProxy(Exception.orDefault (message, "Arithmetic operation resulted in an overflow."))

    [<Inline>]
    new () = OverflowException null

[<Proxy(typeof<System.Threading.Tasks.TaskCanceledException>)>]
[<Name "TaskCanceledException">]
type private TaskCanceledException(message: string, inner: exn) =
    inherit OperationCanceledExceptionProxy(Exception.orDefault (message, "A task was canceled."), inner, CT.None)

    [<Inline>]
    new () = TaskCanceledException(null, null)

    [<Inline>]
    new (message: string) = TaskCanceledException(message, null)

[<Proxy(typeof<System.Collections.Generic.KeyNotFoundException>)>]
[<Name "KeyNotFoundException">]
type private KeyNotFoundException(message: string) =
    inherit exn(Exception.orDefault (message, "The given key was not present in the dictionary."))

    [<Inline>]
    new () = KeyNotFoundException null

[<Proxy(typeof<System.Runtime.ExceptionServices.ExceptionDispatchInfo>)>]
type private ExceptionDispatchInfo =
    [<Inline>]
    static member Capture (e: exn) = As<System.Runtime.ExceptionServices.ExceptionDispatchInfo> e

    [<Inline>]
    static member Throw (e: exn): unit = raise e

    [<Inline>]
    member this.Throw(): unit = raise (As<exn> this)

    [<Inline>]
    member this.SourceException = As<exn> this
        