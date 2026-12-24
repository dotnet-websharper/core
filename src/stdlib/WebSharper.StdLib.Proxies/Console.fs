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

module internal WebSharper.Console
open WebSharper.JavaScript

type C = JavaScript.Console

[<Proxy(typeof<System.IO.TextWriter>)>]
type TextWriterProxy =
    new() = {}
    
    abstract Encoding : System.Text.Encoding
    default _.Encoding
        with get():System.Text.Encoding = null

    // As in .NET, the other overloads call the ones with a string, so a derived class has to override only those

    [<Name "Write">]
    abstract Write : string -> unit
    default _.Write(x: string) = C.Log(x)
    [<Name "WriteBool">]
    abstract Write : bool -> unit
    default this.Write(x: bool) = this.Write(string x)
    [<Name "WriteChar">]
    abstract Write : char -> unit
    default this.Write(x: char) = this.Write(string x)
    [<Name "WriteChars">]
    abstract Write : char[] -> unit
    default this.Write(x: char[]) = this.Write(System.String(x))
    [<Name "WriteCharRange">]
    abstract Write : char[] * int * int -> unit
    default this.Write(x: char[], start: int, count: int) = this.Write(System.String(x, start, count))
    [<Name "WriteInt32">]
    abstract Write : int -> unit
    default this.Write(x: int) = this.Write(string x)
    [<Name "WriteUInt32">]
    abstract Write : uint32 -> unit
    default this.Write(x: uint32) = this.Write(string x)
    [<Name "WriteInt64">]
    abstract Write : int64 -> unit
    default this.Write(x: int64) = this.Write(string x)
    [<Name "WriteUInt64">]
    abstract Write : uint64 -> unit
    default this.Write(x: uint64) = this.Write(string x)
    [<Name "WriteSingle">]
    abstract Write : single -> unit
    default this.Write(x: single) = this.Write(string x)
    [<Name "WriteDouble">]
    abstract Write : float -> unit
    default this.Write(x: float) = this.Write(string x)
    [<Name "WriteObject">]
    abstract Write : obj -> unit
    default this.Write(x: obj) = this.Write(string x)
    [<Name "WriteFormat">]
    abstract Write : string * obj[] -> unit
    default this.Write(format: string, args: obj[]) = this.Write(System.String.Format(format, args))
    [<Inline>]
    member this.Write(format: string, args: ReadOnlySpanProxy<obj>) = this.Write(format, As<obj[]> args)
    [<Name "WriteFormat1">]
    abstract Write : string * obj -> unit
    default this.Write(format: string, arg0: obj) = this.Write(System.String.Format(format, arg0))
    [<Name "WriteFormat2">]
    abstract Write : string * obj * obj -> unit
    default this.Write(format: string, arg0: obj, arg1: obj) = this.Write(System.String.Format(format, arg0, arg1))
    [<Name "WriteFormat3">]
    abstract Write : string * obj * obj * obj -> unit
    default this.Write(format: string, arg0: obj, arg1: obj, arg2: obj) = this.Write(System.String.Format(format, arg0, arg1, arg2))

    [<Name "WriteLine">]
    abstract WriteLine : string -> unit
    default _.WriteLine(x: string) = C.Log(x)
    [<Name "WriteNewLine">]
    abstract WriteLine : unit -> unit
    default this.WriteLine() = this.WriteLine("")
    [<Name "WriteLineBool">]
    abstract WriteLine : bool -> unit
    default this.WriteLine(x: bool) = this.WriteLine(string x)
    [<Name "WriteLineChar">]
    abstract WriteLine : char -> unit
    default this.WriteLine(x: char) = this.WriteLine(string x)
    [<Name "WriteLineChars">]
    abstract WriteLine : char[] -> unit
    default this.WriteLine(x: char[]) = this.WriteLine(System.String(x))
    [<Name "WriteLineCharRange">]
    abstract WriteLine : char[] * int * int -> unit
    default this.WriteLine(x: char[], start: int, count: int) = this.WriteLine(System.String(x, start, count))
    [<Name "WriteLineInt32">]
    abstract WriteLine : int -> unit
    default this.WriteLine(x: int) = this.WriteLine(string x)
    [<Name "WriteLineUInt32">]
    abstract WriteLine : uint32 -> unit
    default this.WriteLine(x: uint32) = this.WriteLine(string x)
    [<Name "WriteLineInt64">]
    abstract WriteLine : int64 -> unit
    default this.WriteLine(x: int64) = this.WriteLine(string x)
    [<Name "WriteLineUInt64">]
    abstract WriteLine : uint64 -> unit
    default this.WriteLine(x: uint64) = this.WriteLine(string x)
    [<Name "WriteLineSingle">]
    abstract WriteLine : single -> unit
    default this.WriteLine(x: single) = this.WriteLine(string x)
    [<Name "WriteLineDouble">]
    abstract WriteLine : float -> unit
    default this.WriteLine(x: float) = this.WriteLine(string x)
    [<Name "WriteLineObject">]
    abstract WriteLine : obj -> unit
    default this.WriteLine(x: obj) = this.WriteLine(string x)
    [<Name "WriteLineFormat">]
    abstract WriteLine : string * obj[] -> unit
    default this.WriteLine(format: string, args: obj[]) = this.WriteLine(System.String.Format(format, args))
    [<Inline>]
    member this.WriteLine(format: string, args: ReadOnlySpanProxy<obj>) = this.WriteLine(format, As<obj[]> args)
    [<Name "WriteLineFormat1">]
    abstract WriteLine : string * obj -> unit
    default this.WriteLine(format: string, arg0: obj) = this.WriteLine(System.String.Format(format, arg0))
    [<Name "WriteLineFormat2">]
    abstract WriteLine : string * obj * obj -> unit
    default this.WriteLine(format: string, arg0: obj, arg1: obj) = this.WriteLine(System.String.Format(format, arg0, arg1))
    [<Name "WriteLineFormat3">]
    abstract WriteLine : string * obj * obj * obj -> unit
    default this.WriteLine(format: string, arg0: obj, arg1: obj, arg2: obj) = this.WriteLine(System.String.Format(format, arg0, arg1, arg2))

[<JavaScript>]
type OutTextWriter() =
    inherit System.IO.TextWriter()

    override _.Encoding
        with get() : System.Text.Encoding = null

[<JavaScript>]
type ErrorTextWriter() =
    inherit System.IO.TextWriter()

    override _.Encoding
        with get() : System.Text.Encoding = null

    override _.Write(x: string) = C.Error(x)

    override _.WriteLine(x: string) = C.Error(x)

let [<JavaScript>] errorWriter = new ErrorTextWriter()
let [<JavaScript>] outWriter = new OutTextWriter()
[<Proxy(typeof<System.Console>)>]
type ConsoleProxy =
    
    static member Error 
        with [<Inline;JavaScript>] get() : System.IO.TextWriter = errorWriter

    static member Out 
        with [<Inline;JavaScript>] get() : System.IO.TextWriter = outWriter
    [<Inline>]
    static member WriteLine() = C.Log("")
    [<Inline>]
    static member WriteLine(x: bool) = C.Log(x)
    [<Inline>]
    static member WriteLine(x: char) = C.Log(string x)
    [<Inline>]
    static member WriteLine(x: char[]) = C.Log(System.String(x))
    [<Inline>]
    static member WriteLine(x: char[], s: int, c: int) = C.Log(System.String(Array.sub x s c))
    [<Inline>]
    static member WriteLine(x: float) = C.Log(x)
    [<Inline>]
    static member WriteLine(x: int) = C.Log(x)
    [<Inline>]
    static member WriteLine(x: int64) = C.Log(x)
    [<Inline>]
    static member WriteLine(x: obj) = C.Log(string x)
    [<Inline>]
    static member WriteLine(x: single) = C.Log(x)
    [<Inline>]
    static member WriteLine(x: string) = C.Log(x)
    [<Inline>]
    static member WriteLine(x: string, o1: obj) = C.Log(System.String.Format(x, o1))
    [<Inline>]
    static member WriteLine(x: string, o1: obj, o2: obj) = C.Log(System.String.Format(x, o1, o2))
    [<Inline>]
    static member WriteLine(x: string, o1: obj, o2: obj, o3: obj) = C.Log(System.String.Format(x, o1, o2, o3))
    [<Inline>]
    static member WriteLine(x: string, o: obj[]) =  C.Log(System.String.Format(x, o))
    [<Inline>]
    static member WriteLine(x: string, o: ReadOnlySpanProxy<obj>) = C.Log(System.String.Format(x, As<obj[]> o))
    [<Inline>]
    static member WriteLine(x: uint32) = C.Log(x)
    [<Inline>]
    static member WriteLine(x: uint64) = C.Log(x)