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

module WebSharper.Compiler.FileSystem

open System.IO
open System.Text

let DefaultEncoding =
    let emitBOM = false
    let throwOnError = true
    UTF8Encoding(emitBOM, throwOnError) :> Encoding

let fileExists (file: string) =
    FileInfo(file).Exists

let dirExists (path: string) =
    DirectoryInfo(path).Exists

module OutputFiles =

    // AsyncLocal keeps concurrent compilations in the booster service apart
    let private current = System.Threading.AsyncLocal<System.Collections.Concurrent.ConcurrentDictionary<string, unit>>()

    let Start () =
        current.Value <- System.Collections.Concurrent.ConcurrentDictionary()

    let Add (path: string) =
        match current.Value with
        | null -> ()
        | files -> files.TryAdd(Path.GetFullPath path, ()) |> ignore

    let private pathComparer =
        if Path.DirectorySeparatorChar = '\\' then System.StringComparer.OrdinalIgnoreCase else System.StringComparer.Ordinal

    /// Lists the files that earlier or failed compilations wrote and the last successful one did not, for the
    /// clean target. Each line has the last write time of the file: once it changes, the file is not ours anymore.
    let private writeOldFiles (listFile: string) (files: seq<string * int64>) =
        let oldListFile = Path.ChangeExtension(listFile, ".oldfiles")
        let lines = files |> Seq.sortBy fst |> Seq.map (fun (f, time) -> string time + "|" + f) |> Array.ofSeq
        if lines.Length > 0 then File.WriteAllLines(oldListFile, lines)
        elif File.Exists oldListFile then File.Delete oldListFile

    let private writeTime (f: string) = File.GetLastWriteTimeUtc(f).Ticks

    let private readOldFiles (listFile: string) =
        let oldListFile = Path.ChangeExtension(listFile, ".oldfiles")
        if not (File.Exists oldListFile) then [||] else
        File.ReadAllLines oldListFile |> Array.choose (fun l ->
            match l.IndexOf '|' with
            | -1 -> None
            | i ->
                match System.Int64.TryParse(l.Substring(0, i)) with
                | true, time when File.Exists(l.Substring(i + 1)) && writeTime (l.Substring(i + 1)) = time -> Some (l.Substring(i + 1), time)
                | _ -> None
        )

    /// Files of the last successful compilation. None if the list was written in another folder: the project was copied or moved.
    let private readFiles (listFile: string) =
        if not (File.Exists listFile) then [||] else
        let files = File.ReadAllLines listFile
        let dir = Path.GetDirectoryName listFile
        if files |> Array.exists (fun f -> pathComparer.Equals(Path.GetDirectoryName f, dir)) then files else [||]

    let private listFileFor (assemblyFile: string) =
        Path.GetFullPath(Path.ChangeExtension(assemblyFile, ".websharper.files"))

    // Read by the WebSharperCheckOutputFiles and WebSharperClean MSBuild targets
    let Finish (assemblyFile: string) =
        match current.Value with
        | null -> ()
        | files ->
            current.Value <- null
            let listFile = listFileFor assemblyFile
            // the list contains itself, it shows that the list belongs to this folder
            files.TryAdd(listFile, ()) |> ignore
            let written = System.Collections.Generic.HashSet(files.Keys, pathComparer)
            let previous =
                if not (File.Exists listFile) then [||] else
                let listTime = writeTime listFile
                readFiles listFile
                // a file changed after the list was written is not ours anymore
                |> Array.filter (fun f -> not (written.Contains f) && File.Exists f && writeTime f <= listTime)
                |> Array.map (fun f -> f, writeTime f)
            Seq.append (readOldFiles listFile) previous
            |> Seq.filter (fst >> written.Contains >> not)
            |> Seq.distinctBy fst
            |> writeOldFiles listFile
            File.WriteAllLines(listFile, Seq.sort files.Keys)

    /// After a failed compilation: the list of the last successful one stays,
    /// the clean target finds the other files that were written.
    let Abandon (assemblyFile: string) =
        match current.Value with
        | null -> ()
        | files ->
            current.Value <- null
            let listFile = listFileFor assemblyFile
            let listed = System.Collections.Generic.HashSet(readFiles listFile, pathComparer)
            let written = files.Keys |> Seq.filter File.Exists |> Seq.map (fun f -> f, writeTime f) |> Array.ofSeq
            Seq.append written (readOldFiles listFile)
            |> Seq.filter (fst >> listed.Contains >> not)
            |> Seq.distinctBy fst
            |> writeOldFiles listFile

let PrepareFileForWriting (fullPath: string) : unit =
    let fullPath = Path.GetFullPath fullPath
    let d = Path.GetDirectoryName fullPath
    if not (dirExists d) then
        ignore (Directory.CreateDirectory d)

let EnsureBinaryFile (fullPath: string) (contents: byte []) : bool =
    PrepareFileForWriting fullPath
    OutputFiles.Add fullPath
    let inline def () =
        File.WriteAllBytes(fullPath, contents)
        true
    if fileExists fullPath
        then if File.ReadAllBytes fullPath <> contents then def () else false
        else def ()

let EnsureTextFile (fullPath: string) (contents: string) : bool =
    PrepareFileForWriting fullPath
    OutputFiles.Add fullPath
    let inline def () =
        File.WriteAllText(fullPath, contents, DefaultEncoding)
        true
    if fileExists fullPath
        then if File.ReadAllText fullPath <> contents then def () else false
        else def ()

type Binary =
    private { data: byte [] }

    member b.EnsureFile(fullPath) = EnsureBinaryFile fullPath b.data
    member b.GetBytes() = Array.copy b.data
    member b.Read() = new MemoryStream(b.data, false) :> Stream
    member b.Write(s: Stream) = s.Write(b.data, 0, b.data.Length)
    member b.WriteFile(fullPath) = b.EnsureFile(fullPath) |> ignore
    static member FromBytes(bytes) = { data = Array.copy bytes }
    static member ReadFile(fullPath) = { data = File.ReadAllBytes(fullPath) }

    static member ReadStream(stream: Stream) =
        use m = new MemoryStream()
        let buf = Array.zeroCreate (8 * 1024)
        let rec loop () =
            let k = stream.Read(buf, 0, buf.Length)
            if k > 0 then
                m.Write(buf, 0, k)
                loop ()
        loop ()
        { data = m.ToArray() }

type Content =
    | BinaryContent of Binary
    | TextContent of string

    member c.EnsureFile fullPath =
        match c with
        | BinaryContent b -> b.EnsureFile fullPath
        | TextContent s -> EnsureTextFile fullPath s

    member c.WriteFile fullPath =
        c.EnsureFile fullPath |> ignore

    static member Binary b =
        BinaryContent b

    static member ReadBinaryFile(fullPath) =
        BinaryContent (Binary.ReadFile fullPath)

    static member ReadTextFile(fullPath) =
        File.ReadAllText(fullPath, DefaultEncoding)
        |> TextContent

    static member Text t =
        TextContent t
