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
/// What code running during a compilation prints to the console (interface generators, macros, generators,
/// type providers), sent to the client of that compilation: the console of the booster is not visible.
module WebSharper.FSharp.Service.CompilationConsole

open System
open System.IO
open System.Text
open System.Threading
open WebSharper.Compiler

/// Prints whole lines to the logger of a compilation.
type private Lines(print: string -> unit) =
    let line = StringBuilder()

    member this.Append(text: string) =
        for c in text do
            match c with
            | '\n' ->
                let l = line.ToString()
                line.Clear() |> ignore
                print l
            | '\r' -> ()
            | c -> line.Append c |> ignore

    /// Prints the last line if it has no line end.
    member this.Finish() =
        if line.Length > 0 then this.Append "\n"

/// Writes to the compilation of the current thread or task, or to the original writer when there is none.
type private Writer(original: TextWriter, current: AsyncLocal<Lines option ref>) =
    inherit TextWriter()

    override this.Encoding = original.Encoding

    override this.Write(c: char) = this.Write(string c)

    override this.Write(buffer: char[], index: int, count: int) = this.Write(String(buffer, index, count))

    override this.Write(text: string) =
        if not (isNull text) then
            let compilation = current.Value
            if obj.ReferenceEquals(compilation, null) then original.Write text else
            lock compilation (fun () ->
                match compilation.Value with
                | Some lines -> lines.Append text
                // printed by something that outlives the compilation which started it
                | None -> original.Write text
            )

    override this.WriteLine(text: string) = this.Write(text + "\n")

    override this.Flush() = original.Flush()

let private out = AsyncLocal<Lines option ref>()
let private error = AsyncLocal<Lines option ref>()

/// Replaces the console writers of this process.
let install () =
    Console.SetOut(new Writer(Console.Out, out))
    Console.SetError(new Writer(Console.Error, error))

/// Runs a compilation: what it prints goes to the logger.
let redirect (logger: LoggerBase) (compile: unit -> 'T) =
    let start (target: AsyncLocal<Lines option ref>) print =
        let compilation = ref (Some (Lines print))
        target.Value <- compilation
        fun () ->
            target.Value <- Unchecked.defaultof<_>
            lock compilation (fun () ->
                let lines = compilation.Value
                compilation.Value <- None
                lines |> Option.iter (fun l -> l.Finish()))
    let finishOut = start out logger.Out
    let finishError = start error logger.Error
    try compile ()
    finally
        finishOut ()
        finishError ()
