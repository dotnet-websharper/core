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

namespace WebSharper.Compiler

open FileSystem
module PC = WebSharper.PathConventions
module C = Commands
module Re = WebSharper.Core.Resources 
type O = WebSharper.Core.JavaScript.Output

module UnpackCommand =
    type Config =
        {
            Assemblies : list<string>
            RootDirectory : string
            UnpackSourceMap : bool
            UnpackTypeScript : bool
            UnpackTypeScriptDeclaration : bool
            DownloadResources : bool
            WebResourcesOnly : bool
            ScriptsFromCurrentAssembly : option<string>
            Loader : option<Loader>
            Logger : LoggerBase
        }

        static member Create() =
            {
                Assemblies = []
                RootDirectory = "."
                UnpackSourceMap = false
                UnpackTypeScript = false
                UnpackTypeScriptDeclaration = false
                DownloadResources = false
                WebResourcesOnly = false
                ScriptsFromCurrentAssembly = None
                Loader = None
                Logger = ConsoleLogger()
            }

    let GetErrors config =
        [
            for a in config.Assemblies do
                if C.NoFile a then
                    yield "invalid file: " + a
            if C.NoDir config.RootDirectory then
                yield "-root: invalid directory " + config.RootDirectory
        ]

    let Parse args =
        let rec proc opts xs =
            match xs with
            | [] ->
                opts
            | "-root" :: root :: xs ->
                proc { opts with RootDirectory = root } xs
            | "-sm" :: xs ->
                proc { opts with UnpackSourceMap = true } xs
            | "-ts" :: xs ->
                proc { opts with UnpackTypeScript = true } xs
            | "-dts" :: xs ->
                proc { opts with UnpackTypeScriptDeclaration = true } xs
            | x :: xs ->
                proc { opts with Assemblies = x :: opts.Assemblies } xs
        match args with
        | "-unpack" :: root :: args ->
            let def = Config.Create()
            let cfg = { proc def args with RootDirectory = root }
            match GetErrors cfg with
            | [] -> C.Parsed cfg
            | errors -> C.ParseFailed errors
        | "unpack" :: args ->
            let def = Config.Create()
            let cfg = proc def args
            match GetErrors cfg with
            | [] -> C.Parsed cfg
            | errors -> C.ParseFailed errors
        | _ -> C.NotRecognized

    let Exec env cmd =
        let errors = ResizeArray()
        let baseDir =
            let pathToSelf = typeof<Config>.Assembly.Location
            Path.GetDirectoryName(pathToSelf)
        let aR =
            AssemblyResolver.Create()
                .SearchDirectories([baseDir])
                .SearchPaths(cmd.Assemblies)
        let loader = 
            match cmd.Loader with
            | Some l ->
                l.WithAssemblyResolver(aR)
            | _ ->
                Loader.Create aR errors.Add
        let pc = PC.PathUtility.FileSystem(cmd.RootDirectory)
        let writeTextFile (output, text) =
            Content.Text(text).WriteFile(output)
        let writeBinaryFile (output, bytes) =
            Binary.FromBytes(bytes).WriteFile(output)
        System.IO.Directory.CreateDirectory cmd.RootDirectory |> ignore
        let emit text path =
            match text with
            | Some text -> writeTextFile (path, text)
            | None -> ()
        let emitWithMap text path mapping mapFileName mapPath =
            if cmd.UnpackSourceMap then
                let text =
                    text |> Option.map (fun t ->
                    match mapping with
                    | None -> t
                    | Some _ -> t + ("\n//# sourceMappingURL=" + mapFileName))
                emit text path
                emit mapping mapPath
            else
                emit text path
        let script = PC.ResourceKind.Script
        let content = PC.ResourceKind.Content

        if cmd.DownloadResources then
            cmd.Logger.DebugWrite "Starting downloading resources"
            cmd.Logger.EnterContext()
            aR.Wrap <| fun () ->
                let writeLog line = cmd.Logger.TimedStage line
                for p in cmd.Assemblies do
                    DownloadResources.DownloadResource writeLog p cmd.RootDirectory |> errors.AddRange
            cmd.Logger.ExitContext()
            cmd.Logger.TimedStage "Downloading resources"

        for p in cmd.Assemblies do
            match (try loader.LoadFile (p, false) |> Some with _ -> None) with 
            | None -> () 
            | Some a ->
            let aid = PC.AssemblyId.Create(a.Name)
            //emitWithMap a.ReadableJavaScript (pc.JavaScriptPath aid)
            //    a.MapFileForReadable (pc.MapFileName aid) (pc.MapFilePath aid)
            //emitWithMap a.CompressedJavaScript (pc.MinifiedJavaScriptPath aid)
            //    a.MapFileForCompressed (pc.MinifiedMapFileName aid) (pc.MinifiedMapFilePath aid)
            //emit a.TypeScript (pc.TypeScriptPath aid)
            //if cmd.UnpackTypeScript then
            //    emit a.TypeScriptDeclarations (pc.TypeScriptDefinitionsPath aid)
            let writeText k fn c map =
                let p = pc.EmbeddedPath(PC.EmbeddedResource.Create(k, aid, fn))
                System.IO.Directory.CreateDirectory (System.IO.Path.GetDirectoryName p) |> ignore
                let c =
                    if map && cmd.UnpackSourceMap then
                        let m = System.IO.Path.GetFileName(p) + ".map"
                        c + ("\n//# sourceMappingURL=" + m)
                    else 
                        c
                writeTextFile (p, c)
            let writeBinary k fn c =
                let p = pc.EmbeddedPath(PC.EmbeddedResource.Create(k, aid, fn))
                writeBinaryFile (p, c)
            let isCurrentAsm =
                match cmd.ScriptsFromCurrentAssembly with
                | Some ca when ca = p -> true
                | _ -> false
            let writeTypeScript () =
                let tsScripts = a.GetScripts(O.TypeScript) |> Array.ofSeq
                for r in tsScripts do
                    writeText script r.FileName r.Content false
                // declaration files of bindings; the generated modules have their types in the .ts next to them,
                // which TypeScript resolves before a .d.ts
                let tsNames = tsScripts |> Seq.map (fun r -> r.FileName) |> System.Collections.Generic.HashSet
                for r in a.GetScripts(O.TypeScriptDeclaration) do
                    let n = r.FileName
                    if not (tsNames.Contains(n.Substring(0, n.Length - ".d.ts".Length) + ".ts")) then
                        writeText script n r.Content false
            if cmd.WebResourcesOnly && not isCurrentAsm then
                for r in a.GetResScripts() do
                    writeText script r.FileName r.Content false
                // the .ts prebundles import types from the modules and the declarations of bindings
                if cmd.UnpackTypeScript then
                    writeTypeScript ()
            else
                // the JavaScript is always written, so that the project runs without compiling the TypeScript
                for r in a.GetScripts(O.JavaScript) do
                    writeText script r.FileName r.Content true
                if cmd.UnpackTypeScript then
                    writeTypeScript ()
                elif cmd.UnpackTypeScriptDeclaration then
                    for r in a.GetScripts(O.TypeScriptDeclaration) do
                        writeText script r.FileName r.Content false
            for r in a.GetContents() do
                writeBinary content r.FileName (r.GetContentData())
            if cmd.UnpackSourceMap && not (cmd.WebResourcesOnly && not isCurrentAsm) then
                for m in a.GetMapFiles(O.JavaScript) do
                    writeText script m.FileName m.Content false
                for s in a.GetSources() do
                    writeText script s.FileName s.Content false
            cmd.Logger.TimedStage ("Unpacking from " + a.Name)
        
        if errors.Count = 0 then
            C.Ok
        else
            C.Errors (List.ofSeq errors)

    let Description =
        "unpacks resources from WebSharper assemblies"

    let Usage =
        [
            "Usage: WebSharper.exe unpack [OPTIONS] assembly.dll ..."
            "-root <dir>    Path to web project root directory"
            "-sm            Unpack source maps and source files"
            //"-dts           Unpack TypeScript declaration files"
        ]
        |> String.concat System.Environment.NewLine

    let Instance =
        C.DefineCommand<Config> "unpack" Description Usage Parse Exec
