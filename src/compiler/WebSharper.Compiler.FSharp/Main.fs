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

namespace WebSharper.Compiler.FSharp

// FSharpChecker.UsesTransparentCompiler is marked experimental in FCS
#nowarn "57"

open FSharp.Compiler.CodeAnalysis
open FSharp.Compiler.Diagnostics
open WebSharper.Compiler
open WebSharper.Compiler.CommandTools
open ErrorPrinting

open System.IO

module M = WebSharper.Core.Metadata

type internal FSIFD = FSharpImplementationFileDeclaration

/// The type check of an F# compilation, used for the WebSharper translation instead of a second type check.
/// The F# compilation hands the results over after it type checks and before it optimizes. The optimizer
/// changes values of the typed tree in place (name and IsCompilerGenerated of a Val, in TryOptimizeVal),
/// and WebSharper names local variables from them, so the compilation waits in Publish until WebSharper
/// has read the tree.
type SharedTypeCheck() =
    let results = System.Threading.Tasks.TaskCompletionSource<FSharpCheckProjectResults option>(System.Threading.Tasks.TaskCreationOptions.RunContinuationsAsynchronously)
    let readEnded = new System.Threading.ManualResetEventSlim(false)

    /// None when the F# compilation ended without a type check result, for example because the type check had errors.
    member _.Results = results.Task

    member _.ReadEnded = readEnded.IsSet

    /// Called on the thread of the F# compilation. Returns when WebSharper has finished reading the results.
    member _.Publish(checkResults: FSharpCheckProjectResults) =
        results.TrySetResult(Some checkResults) |> ignore
        readEnded.Wait()

    /// Called when the F# compilation ended. A result that was not published is None.
    member _.CompilationEnded() =
        results.TrySetResult None |> ignore

    /// Lets the F# compilation continue. Safe to call more than once.
    member _.EndRead() =
        readEnded.Set()

/// Creates WebSharper compilation for an F# project
type WebSharperFSharpCompiler(?checker) =
    let checker = checker |> Option.defaultWith (fun () -> FSharpChecker.Create(keepAssemblyContents = true))

    member val UseGraphs = true with get, set
    member val UseVerifier = true with get, set

    /// The cache of reading source files, set in the booster, see ReadCache.
    member val ReadCache : ReadCache.Cache option = ReadCache.Cache.Shared with get, set
    member val WarnSettings = WarnSettings.Default with get, set

    /// Diagnostics of the last type check, when it had errors not printed by Compile, which returned None.
    member val CheckDiagnostics : FSharpDiagnostic[] = [||] with get, set

    /// The project options and results of the last F# type check, kept for the booster's agent tools.
    member val LastCheck : (FSharpProjectOptions * FSharpCheckProjectResults) option = None with get, set

    /// wrapTranslation runs around the WebSharper translation only, not the F# type check:
    /// type providers must not be loaded while an AssemblyResolver is installed, otherwise
    /// their dependencies can be loaded a second time into its collectible context.
    /// afterCheck runs when the F# type check is done (or could not start), before the translation.
    /// sharedTypeCheck, when given, is the type check of the F# compilation of the same arguments:
    /// WebSharper uses its results and does not check the project again.
    member this.Compile (prevMeta : System.Threading.Tasks.Task<option<M.Info>>, argv: string[], config: WsConfig, assemblyName, ?logger: LoggerBase, ?wrapTranslation: (unit -> WebSharper.Compiler.Compilation) -> WebSharper.Compiler.Compilation, ?afterCheck: unit -> unit, ?sharedTypeCheck: SharedTypeCheck) =
        match sharedTypeCheck with
        | None -> this.CompileCore(prevMeta, argv, config, assemblyName, logger, wrapTranslation, afterCheck, None)
        | Some shared ->
            try
                this.CompileCore(prevMeta, argv, config, assemblyName, logger, wrapTranslation, afterCheck, sharedTypeCheck)
            finally
                shared.EndRead()

    member private this.CompileCore (prevMeta : System.Threading.Tasks.Task<option<M.Info>>, argv: string[], config: WsConfig, assemblyName, logger: LoggerBase option, wrapTranslation: ((unit -> WebSharper.Compiler.Compilation) -> WebSharper.Compiler.Compilation) option, afterCheck: (unit -> unit) option, sharedTypeCheck: SharedTypeCheck option) =
        let afterCheck = defaultArg afterCheck ignore
        let path = config.ProjectFile
        let logger = logger |> Option.defaultWith (fun () -> upcast EmptyLogger())
        
        logger.DebugWrite "WebSharper compilation arguments:"
        argv |> Array.iter (sprintf "    %s" >> logger.DebugWrite)

        // argv.[0] is the compiler path or "fsc.exe", skip only that, the first argument is usually -o:
        let args = if argv.Length > 0 then argv.[1 ..] else argv

        let projectOptionsOpt =
            try
                if checker.UsesTransparentCompiler then
                    // Unlike the IncrementalBuilder, the TransparentCompiler only checks
                    // FSharpProjectOptions.SourceFiles, not source files left in the arguments.
                    let sources, otherArgs = args |> Array.partition (fun a -> not (a.StartsWith "-"))
                    { checker.GetProjectOptionsFromCommandLineArgs(path, otherArgs) with SourceFiles = sources } |> Some
                else
                checker.GetProjectOptionsFromCommandLineArgs(path, args) |> Some
            with e ->
                None

        match projectOptionsOpt with
        | None ->
            afterCheck ()
            None
        | Some projectOptions ->

        let checkProjectResultsOpt =
            try
                match sharedTypeCheck with
                | Some shared -> shared.Results.GetAwaiter().GetResult()
                | None ->
                    projectOptions
                    |> checker.ParseAndCheckProject 
                    |> Async.RunSynchronously
                    |> Some
            finally
                afterCheck ()

        match checkProjectResultsOpt with
        | None -> None
        | Some checkProjectResults ->

        logger.TimedStage "Checking project"

        if sharedTypeCheck.IsNone then
            this.LastCheck <- Some (projectOptions, checkProjectResults)

        // GetResult rethrows the task's exception preserving its stack trace
        prevMeta.GetAwaiter().GetResult()
        |> function
        | None -> None
        | Some refMeta ->

        logger.TimedStage "Waiting on merged metadata"

        if checkProjectResults.Diagnostics |> Array.exists (fun e -> e.Severity = FSharpDiagnosticSeverity.Error && not (this.WarnSettings.NoWarn.Contains e.ErrorNumber)) then
            if assemblyName = "WebSharper.StdLib" || config.ProjectType = Some BundleOnly || config.ProjectType = Some Proxy then
                PrintFSharpErrors this.WarnSettings logger checkProjectResults.Diagnostics
            else
                this.CheckDiagnostics <- checkProjectResults.Diagnostics
            None
        else

        let readCacheContext =
            this.ReadCache |> Option.map (fun cache ->
                let projectDir = config.ProjectDir
                let fullPath (f: string) = Path.GetFullPath(Path.Combine(projectDir, f))
                let settings =
                    String.concat "|" [
                        assemblyName
                        config.ProjectFile
                        string config.ProjectType
                        string config.JavaScriptScope
                        config.JavaScriptExport |> Seq.map string |> String.concat ","
                        string config.StubInterfaces
                        string config.RemotingProvider
                        string config.ProxyTargetName
                        string config.UseJavaScriptSymbol
                        string config.SingleNoJSErrors
                        string this.UseGraphs
                        string config.ReferenceReadOptions
                    ]
                let projectKey = ReadCache.ProjectKey projectOptions.OtherOptions config.References settings
                ReadCache.Context(cache, fullPath config.AssemblyFile, projectKey, projectOptions.SourceFiles |> Array.map fullPath)
            )

        // The F# compilation makes the names of the source files absolute, WebSharper's own check keeps them as given.
        let sourceFileNames =
            if sharedTypeCheck.IsNone then null else
            let names = System.Collections.Generic.Dictionary<string, string>()
            for a in args do
                if not (a.StartsWith "-") then
                    names.[Path.GetFullPath a] <- a
            names :> System.Collections.Generic.IReadOnlyDictionary<_, _>

        let read (readCache: ReadCache.Context option) (readEnded: unit -> unit) =
            let comp =
                CodeReader.sourceFileNames.Value <- sourceFileNames
                try
                    WebSharper.Compiler.FSharp.ProjectReader.transformAssemblyWith
                        logger
                        (WebSharper.Compiler.Compilation(refMeta, this.UseGraphs, SingleNoJSErrors = config.SingleNoJSErrors))
                        assemblyName
                        config
                        checkProjectResults
                        readCache
                finally
                    CodeReader.sourceFileNames.Value <- null

            readEnded ()
            WebSharper.Compiler.Translator.DotNetToJavaScript.CompileFull comp
            comp

        // WebSharperReadCacheCheck: reads replayed files again, compares the translated results
        let checkReadCache (comp: WebSharper.Compiler.Compilation) =
            match readCacheContext with
            | Some rc when rc.Cache.Check && rc.Hits > 0 ->
                let fresh = read None ignore
                let describe (c: WebSharper.Compiler.Compilation) =
                    let meta = WebSharper.Core.MetadataIO.ContentHash (c.ToCurrentMetadata(true))
                    let errors = c.Errors |> List.map (sprintf "%A") |> String.concat "\n"
                    let warnings = c.Warnings |> List.map (sprintf "%A") |> String.concat "\n"
                    meta, errors, warnings
                let (m1, e1, w1), (m2, e2, w2) = describe comp, describe fresh
                if m1 = m2 && e1 = e2 && w1 = w2 then
                    logger.Out (sprintf "WebSharper read cache check: %d replayed files give the same result" rc.Hits)
                else
                    let parts =
                        [
                            if m1 <> m2 then "metadata"
                            if e1 <> e2 then "errors"
                            if w1 <> w2 then "warnings"
                        ]
                    comp.AddWarning(None, WebSharper.Compiler.SourceWarning (sprintf "WebSharper read cache check: replaying %d files gives different %s than reading them" rc.Hits (String.concat ", " parts)))
                logger.TimedStage "Checking read cache"
            | _ -> ()

        let translate () =
            let endShared () = sharedTypeCheck |> Option.iter (fun shared -> shared.EndRead())
            let checksReadCache = readCacheContext |> Option.exists (fun rc -> rc.Cache.Check)
            let comp = read readCacheContext (if checksReadCache then ignore else endShared)
            checkReadCache comp
            endShared ()

            if this.UseVerifier then
                comp.VerifyRPCs()

            logger.TimedStage "WebSharper translation"

            comp

        match wrapTranslation with
        | Some wrap -> Some (wrap translate)
        | None -> Some (translate ())

    static member Compile (prevMeta, assemblyName, checkProjectResults: FSharpCheckProjectResults, ?useGraphs, ?config: WsConfig, ?logger: LoggerBase) =
        let useGraphs = defaultArg useGraphs true
        let refMeta =   
            match prevMeta with
            | None -> M.Info.Empty
            | Some dep -> dep  
        let logger = logger |> Option.defaultWith (fun () -> upcast EmptyLogger())
        
        let comp = 
            WebSharper.Compiler.FSharp.ProjectReader.transformAssembly
                logger
                (WebSharper.Compiler.Compilation(refMeta, useGraphs, UseLocalMacros = false))
                assemblyName
                (defaultArg config WsConfig.Empty)
                checkProjectResults

        WebSharper.Compiler.Translator.DotNetToJavaScript.CompileFull comp
            
        comp
