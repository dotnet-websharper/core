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

module WebSharper.Compiler.FSharp.Compile

open System
open System.Collections.Generic
open System.IO
open System.Reflection
open System.Threading
open WebSharper.Compiler

open WebSharper.Compiler.CommandTools
open WebSharper.Compiler.FrontEnd
module C = WebSharper.Compiler.Commands
open WebSharper.Compiler.FSharp.ErrorPrinting
open FSharp.Compiler.CodeAnalysis

/// Whether this build reaches FSharpChecker.CompileWithTypeCheckResults, which stock FCS does not have.
/// Set the ForkFcsPath property to build against an FCS that has it.
let sharedTypeCheckAvailable =
#if SHARED_TYPECHECK
    true
#else
    false
#endif

let compileSharingTypeCheck (checker: FSharpChecker) (args: string[]) (shared: SharedTypeCheck) =
#if SHARED_TYPECHECK
    checker.CompileWithTypeCheckResults(args, shared.Publish)
#else
    ignore shared
    checker.Compile args
#endif

/// Compiles a WIG project: the interface generator assembly fsc wrote is replaced by the
/// generated one, which WebSharper.Compiler.InterfaceGenerator writes.
let RunInterfaceGenerator (aR: AssemblyResolver) snk config (logger: LoggerBase) =
    let (name, asmDef, asm) = WebSharper.InterfaceGenerator.ExtensionAssembly.Load config.AssemblyFile logger        
    let cfg =
        {
            WebSharper.InterfaceGenerator.CompilerOptions.Default(name.Name) with
                AssemblyResolver = Some aR
                AssemblyVersion = name.Version
                DocPath = config.Documentation
                EmbeddedResources = config.Resources |> Seq.map fst
                ReferencePaths = config.References
                StrongNameKeyPath = snk
        }
    let cmp = WebSharper.InterfaceGenerator.Compiler.Create(logger)
    // the assembly fsc wrote gives the identity, assembly attributes and Win32 resources (file properties)
    let out = cmp.Compile(cfg, asmDef, config.AssemblyFile, asm)
    // extra.files of WIG projects go into the sidecar file
    FrontEnd.HandleExtraFiles logger true name.Name config.ProjectFile config.OutputDir false
    |> out.AddWebResources
    out.Save config.AssemblyFile
    logger.TimedStage "Writing sidecar"

let clearOutput config logger =
    try
        let intermediaryOutput = config.AssemblyFile
        if File.Exists intermediaryOutput then 
            let failedOutput = intermediaryOutput + ".failed"
            if File.Exists failedOutput then File.Delete failedOutput
            File.Move (intermediaryOutput, failedOutput)
    with _ ->
        PrintGlobalError logger "Failed to clean intermediate output!"

let createAssemblyResolver (config : WsConfig) includeCurrent =
    let compilerDir = Path.GetDirectoryName(Assembly.GetExecutingAssembly().Location)
    let paths =
        [
            for r in config.References -> Path.GetFullPath r
            if includeCurrent then
                yield Path.GetFullPath config.AssemblyFile
        ]        
    let aR =
        AssemblyResolver.Create()
            .SearchPaths(paths)
            .SearchDirectories([compilerDir])
    aR

/// Parallel compilation: the current assembly is still being emitted when the resolver is
/// created, so it is resolved lazily, after waitForCurrent (blocking until it is complete).
let createDeferredAssemblyResolver (config : WsConfig) (waitForCurrent: unit -> unit) =
    let compilerDir = Path.GetDirectoryName(Assembly.GetExecutingAssembly().Location)
    AssemblyResolver.Create()
        .SearchPaths([ for r in config.References -> Path.GetFullPath r ])
        .SearchPathDeferred(Path.GetFullPath config.AssemblyFile, waitForCurrent)
        .SearchDirectories([compilerDir])

let handleCommandResult logger config warnSettings stageName cmdRes =  
    let res =
        match cmdRes with
        | C.Ok -> 0
        | C.Errors errors ->
            if config.WarnOnly || config.DownloadResources = Some false then
                errors |> List.iter (PrintGlobalWarning warnSettings logger)
                0
            else
                errors |> List.iter (PrintGlobalError logger)
                1
    logger.ExitContext()
    logger.TimedStage stageName
    res

let fullTime (logger: LoggerBase) =
    logger.ExitContext()
    logger.TimedStage "Total compilation time"

let private runFSharpSourceGeneration (aR: Lazy<AssemblyResolver>) (logger: LoggerBase) (config : WsConfig) =
    let sourceFiles = config.CompilerArgs[1 ..] |> Array.filter (fun a -> not (a.StartsWith "-"))
    let isSupportedFile (f: string) =
        f.EndsWith ".fs" || f.EndsWith ".fsi" || f.EndsWith ".fsx" || f.EndsWith ".fsscript" || f.EndsWith ".ml" || f.EndsWith ".mli"
    let unsupportedFiles = sourceFiles |> Array.filter (fun f -> not (isSupportedFile f))
    if unsupportedFiles.Length > 0 then
        let aR = aR.Value
        aR.Wrap <| fun () ->
            let generatedFiles = ResizeArray()
            let keepUntouched = ResizeArray()
            let generatedPaths = HashSet()
            let mutable hasError = false
            let mutable needsUpdate = false
            let printError msg =
                PrintGlobalError logger msg
                hasError <- true
            let propsFile = Path.Combine(config.ProjectDir, $"obj/{Path.GetFileName(config.ProjectFile)}.websharper.props")
            let propsFileOpt, propsFileTimeStamp =
                if File.Exists propsFile then
                    try
                        let propsFileLines = File.ReadAllLines propsFile
                        propsFileLines
                        |> Seq.pairwise
                        |> Seq.choose (fun (line1, line2) ->
                            if line1.StartsWith("    <Compile Include=\"") 
                                || line2.StartsWith("      <DependentUpon>") 
                            then
                                Some (line2[21..line2.Length - 17], line1[22 .. line1.Length - 3])
                            else
                                None
                        )
                        |> Seq.groupBy fst
                        |> Seq.map (fun (filePath, dependents) ->
                            filePath, 
                            dependents |> Seq.map snd |> Array.ofSeq
                        )
                        |> Array.ofSeq
                        |> Some
                        , File.GetLastWriteTime propsFile
                    with e -> 
                        logger.Out $"Error during reading props file: {e.Message}"
                        None, DateTime.MinValue
                else
                    logger.Out $"Props file does not exist: {propsFile}"
                    None, DateTime.MinValue
            let transformedFiles =  
                let generators = System.Collections.Generic.Dictionary()
                sourceFiles |> Array.collect (fun f ->
                    if isSupportedFile f then
                        [| f |]
                    else
                        let ext = (Path.GetExtension f).TrimStart('.')
                        // search for generator type in references
                        let generator =
                            match generators.TryGetValue ext with
                            | true, g -> g
                            | _ ->
                                let genInfo =
                                    config.References |> Array.tryPick (fun r ->
                                        let asm = PEMetadata.PEAssembly.ReadFileMetadata r
                                        
                                        asm.Attributes |> Seq.tryPick (fun a -> 
                                            if a.TypeName = "WebSharper.FSharpSourceGeneratorAttribute" && string a.Arguments[0] = ext then
                                                match a.Arguments[1] with
                                                | :? PEMetadata.AttributeType as t -> Some (asm.FullName, t)
                                                | _ -> None
                                            else
                                                None
                                        )                                        
                                    )
                                if Option.isNone genInfo then
                                    printError (sprintf "No generator found for extension '%s', needs an assembly-level FSharpSourceGenerator attribute" ext)
                                let g =
                                    match genInfo with 
                                    | Some (asmName, gen) ->
                                        // load generator type with Reflection
                                        let genInstance = 
                                            let fqn =
                                                match gen with
                                                | PEMetadata.Named (Some genAsm, fullName) -> fullName + ", " + genAsm
                                                | PEMetadata.Named (None, fullName) -> fullName + ", " + asmName
                                                | t -> failwithf "Unexpected generator type: %A" t
                                            try
                                                let genType = 
                                                    Type.GetType(fqn, true)
                                                Some (Activator.CreateInstance(genType))
                                            with
                                            | :? FileLoadException as e ->
                                                printError (sprintf "Failed to create generator instance for extension '%s', type '%s': %s" ext fqn e.InnerException.Message)
                                                None
                                            | :? TargetInvocationException as e ->
                                                printError (sprintf "Failed to create generator instance for extension '%s', type '%s': %s at %s" ext fqn e.InnerException.Message e.InnerException.StackTrace)
                                                None
                                            | e -> 
                                                printError (sprintf "Failed to create generator instance for extension '%s', type '%s': %s" ext fqn e.Message)
                                                None
                                        match genInstance with
                                        | Some (:? WebSharper.ISourceGenerator as ig) -> Some ig
                                        | Some _ ->
                                            printError (sprintf "Generator type for extension '%s' must implement WebSharper.ISourceGenerator" ext)
                                            None
                                        | None -> None
                                    | None -> None
                                generators[ext] <- g
                                g
                        match generator with
                        | Some gen ->
                            let fullPath = Path.Combine(config.ProjectDir, f)
                            let prevOutputOpt =
                                propsFileOpt |> Option.bind (fun propsFile ->
                                    propsFile
                                    |> Array.tryPick (fun (pf, pOutputs) ->
                                        if pf = f then Some pOutputs else None
                                    )     
                                    |> Option.map (fun outputs ->
                                        propsFileTimeStamp, outputs
                                    )
                                )    
                            let printOut s = logger.Out (sprintf "[%s generator] %s" ext s)
                            let generateInput =
                                {
                                    RelativeFilePath = f
                                    FilePath = fullPath
                                    ProjectFilePath = config.ProjectFile
                                    Print = printOut
                                    PrintError = logger.Error
                                    PreviousOutputFiles = prevOutputOpt
                                } : WebSharper.GenerateCall
                            try
                                match gen.Generate generateInput with
                                | Some genRes ->
                                    for genFile in genRes do
                                        let genFileRel =
                                            if Path.IsPathRooted genFile then
                                                Merging.getRelativePath config.ProjectDir genFile
                                            else
                                                genFile
                                        if not (generatedPaths.Add genFile) then
                                            printError (sprintf "Duplicated output while generating F# source from input file '%s'" f)
                                        generatedFiles.Add (f, genFileRel)
                                    needsUpdate <- true
                                    genRes
                                | None ->
                                    match prevOutputOpt with
                                    | None ->
                                        printError (sprintf "There are no cached outputs and F# source generator have not returned outputs for input file '%s'" f)
                                        [||]
                                    | Some (_, prevOutput) ->
                                        for o in prevOutput do
                                            generatedFiles.Add (f, o)   
                                        prevOutput
                            with e ->
                                printError (sprintf "Error while generating F# source from input file '%s': %s at %s" f e.Message e.StackTrace)
                                [||]
                        | None ->
                            [||]                
                )
            if not hasError && needsUpdate then
                let propsFileLines =
                    seq {
                        """<?xml version="1.0" encoding="utf-8" standalone="no"?>"""
                        """<Project ToolsVersion="14.0" xmlns="http://schemas.microsoft.com/developer/msbuild/2003">"""
                        """  <ItemGroup Condition=" '$(DesignTimeBuild)' == 'true' ">"""
                        for (f, genFileRel) in generatedFiles do
                            $"""    <Compile Include="{genFileRel}">"""
                            $"""      <DependentUpon>{f}</DependentUpon>"""
                            """      <WebSharperGenerated>true</WebSharperGenerated>"""
                            """    </Compile>"""
                        """  </ItemGroup>"""
                        """</Project>"""
                    }
                File.WriteAllLines(propsFile, propsFileLines)
            logger.TimedStage "Running F# source generators"
            let otherArgs = config.CompilerArgs[1 ..] |> Array.filter (fun a -> a.StartsWith "-")
            { config with CompilerArgs = Array.concat [| [| config.CompilerArgs[0] |]; otherArgs;  transformedFiles |] }
    else
        config

let private isTypeProviderAssembly (path: string) =
    try
        PEMetadata.PEAssembly.ReadFileMetadata(path).Attributes
        |> Seq.exists (fun a -> a.TypeName = "Microsoft.FSharp.Core.CompilerServices.TypeProviderAssemblyAttribute")
    with _ -> false

/// A type provider whose instances share no provided types or other mutable state, so the two type
/// checks of a compilation can run it at the same time (#1697). Recognized by full name: a type
/// provider can declare its own copy of the attribute instead of referencing WebSharper.
let private isThreadSafeTypeProvider (path: string) =
    try
        PEMetadata.PEAssembly.ReadFileMetadata(path).Attributes
        |> Seq.exists (fun a -> a.TypeName = "WebSharper.ThreadSafeTypeProviderAttribute")
    with _ -> false

/// The F# compiler loads the design-time assembly of a type provider from the folder of its
/// runtime assembly, so a type provider referenced by its reference assembly (ref/refint
/// folder) is passed by its implementation assembly in the output folder of its project
/// (from @(ReferencePath)), where the design-time assembly is copied.
let private typeProviderImplementationArg (implementations: string[]) (arg: string) =
    let prefix =
        if arg.StartsWith "-r:" then Some "-r:"
        elif arg.StartsWith "--reference:" then Some "--reference:"
        else None
    match prefix with
    | Some prefix ->
        let path = arg.Substring(prefix.Length).Trim('"')
        let impl =
            if Sidecar.ImplementationPath path = path then path else
            let name = Path.GetFileName path
            implementations
            |> Array.tryFind (fun i -> String.Equals(Path.GetFileName i, name, StringComparison.OrdinalIgnoreCase))
            |> Option.defaultValue path
        if impl <> path && isTypeProviderAssembly impl then prefix + impl else arg
    | None -> arg

/// The type providers among the references of the F# compiler arguments. Framework reference
/// packs never contain type providers, they are not read.
let private referencedTypeProviders (compilerArgs: string[]) =
    compilerArgs |> Array.choose (fun arg ->
        let path =
            if arg.StartsWith "-r:" then Some (arg.Substring 3)
            elif arg.StartsWith "--reference:" then Some (arg.Substring 12)
            else None
        match path with
        | Some path ->
            let path = path.Trim('"')
            let isRefPack =
                path.Replace('\\', '/').Contains("/packs/")
                && (path.Contains ".App.Ref" || path.Contains "NETStandard.Library.Ref")
            if not isRefPack && isTypeProviderAssembly path then Some path else None
        | None -> None
    )

/// Runs the F# source generators for non-F# source files, returns the updated config and the
/// files of the assemblies loaded for them.
let RunFSharpSourceGeneration (logger: LoggerBase) (config : WsConfig) =
    let aR = lazy createAssemblyResolver config false
    let config = runFSharpSourceGeneration aR logger config
    config, (if aR.IsValueCreated then aR.Value.LoadedFiles else [||])

let Compile (config : WsConfig) (warnSettings: WarnSettings) (logger: LoggerBase) (checkerFactory: unit -> FSharpChecker) (tryGetMetadata: WebSharper.Core.MetadataIO.ReadOptions -> Assembly -> Result<WebSharper.Core.Metadata.Info, string> option) =
    logger.ProjectFile <- config.ProjectFile
    logger.TimingLogPath <- defaultArg config.TimingLog ""
    config.ArgWarnings |> List.iter (PrintGlobalWarning warnSettings logger)
    FileSystem.OutputFiles.Start()
    SidecarWebResources.Install()

    if config.AssemblyFile = null then
        argError "You must provide assembly output path."
    
    if config.ProjectType <> Some WIG && config.ProjectFile = null then
        argError "You must provide project file path."

    let thisName = Path.GetFileNameWithoutExtension config.AssemblyFile

    // reference assemblies (ref/refint folders) are used by fsc only: WebSharper reads sidecars
    // and executes macros and generators, for that it needs the implementation assemblies
    let config = { config with References = config.References |> Array.map Sidecar.ImplementationPath }
    let config = { config with CompilerArgs = config.CompilerArgs |> Array.map (typeProviderImplementationArg config.ReferenceImplementations) }

    let mainProxiesFile() =
        "../../../build/" + (if config.IsDebug then "Debug" else "Release") + "/Proxies.args"    

    if thisName = "WebSharper.StdLib.Proxies" then
        let config =
            { config with
                References =
                    config.References
                    |> Array.filter (fun r -> not (r.EndsWith "WebSharper.StdLib.Proxies.dll"))
            }
        let mainProxiesFile = mainProxiesFile()
        Directory.CreateDirectory(Path.GetDirectoryName(mainProxiesFile)) |> ignore
        let fixedArgs =
            config.CompilerArgs 
            |> Array.map (fun s -> 
                s.Replace(@"net11.0\.NETCoreApp,Version=v11.0.AssemblyAttributes.fs", 
                    @"netstandard2.0\.NETStandard,Version=v2.0.AssemblyAttributes.fs"
                    ).Replace(@"net11.0/.NETCoreApp,Version=v11.0.AssemblyAttributes.fs", 
                        @"netstandard2.0/.NETStandard,Version=v2.0.AssemblyAttributes.fs")
            )
        File.WriteAllLines(mainProxiesFile, fixedArgs)
        MakeDummyDll config.AssemblyFile thisName
        ReplaceReferenceAssembly logger config.ProjectDir config.CompilerArgs config.AssemblyFile
        logger.Out "Written Proxies.args"
        0 
    else
       
    logger.TimedStage "Reading configuration"
    logger.EnterContext()

    let checker = checkerFactory()
    
    let config, sourceGeneratorFiles = RunFSharpSourceGeneration logger config

    let isBundleOnly = config.ProjectType = Some BundleOnly

    // fsc was skipped as up to date, only WebSharper inputs of a library changed: the assembly
    // stays as it is, WebSharper type checks and translates again
    let translateOnly =
        config.TranslateOnly && config.CanTranslateOnly && File.Exists config.AssemblyFile
    if config.TranslateOnly && not translateOnly then
        logger.Out "WebSharper inputs changed, compiling the assembly too"

    let jsCompilerArgs =
        let ca =
            if thisName = "WebSharper.StdLib" then
                logger.Out "Reading Proxies.args"
                File.ReadAllLines(mainProxiesFile())
            else
                config.CompilerArgs    
        if not (config.UseJavaScriptSymbol |> Option.exists id) || ca |> Array.contains "--define:JAVASCRIPT" then
            ca
        else
            Array.append ca [|"--define:JAVASCRIPT"|]

    // parallelCompilation: emit the assembly (checker.Compile) on a background task while
    // WebSharper type checks and translates, joining before the assembly is read or written.
    // Reflection into the current assembly (local macros/generators, ReflectedDefinition,
    // RequireFeature, RPC verification) blocks until emission is done: the assembly resolver
    // only resolves the current assembly then (createDeferredAssemblyResolver).
    // WIG projects execute the assembly and bundle-only projects have none, so they stay serial.
    // Website, offline and service projects (projects producing runtime metadata, see isSitelet
    // below) embed it when fsc writes the assembly (--resource): fsc reads it only before
    // writing, so type checking and code generation still run in parallel with translation.
    // RPC verification needs the assembly, it runs after it is written. If translation needs the
    // assembly anyway, it is emitted without runtime metadata first, then again with it.
    let pendingRuntimeMeta =
        if config.EmbedsRuntimeMetadata then
            Some (new PendingResources.PendingResource(Path.ChangeExtension(config.AssemblyFile, ".websharper.runtime")))
        else None
    let emitArgs =
        match pendingRuntimeMeta with
        | Some p ->
            Array.append config.CompilerArgs [| "--resource:" + p.Path + "," + WebSharper.Constants.EmbeddedResources.EMBEDDED_RUNTIME_METADATA |]
        | None when config.ProjectType = Some Proxy -> jsCompilerArgs
        | None -> config.CompilerArgs
    let releaseRuntimeMeta () =
        match pendingRuntimeMeta with
        | Some p -> p.Release()
        | None -> false
    let needsEmitAgain = ref false

    let useParallel =
        (config.ParallelCompilation || pendingRuntimeMeta.IsSome) && not isBundleOnly && config.ProjectType <> Some WIG && not translateOnly

    // The F# compilation type checks the project, and WebSharper uses that check instead of its own. IL emission
    // runs in the background (useParallel), and it waits after the type check until WebSharper has read the typed
    // tree, see SharedTypeCheck. WS_SHARED_CHECK=0 turns this off.
    let sharedTypeCheck =
        if sharedTypeCheckAvailable
            && useParallel
            && config.ProjectType <> Some Proxy
            && jsCompilerArgs = config.CompilerArgs
            && Environment.GetEnvironmentVariable "WS_SHARED_CHECK" <> "0"
        then Some (SharedTypeCheck())
        else None

    // Returns the exit code and a report printing the F# compilation output. IL emission does not
    // log itself: in parallel mode its output would interleave with translation output, so the
    // report is printed by joinIlEmit, on the translation thread at a fixed place in the log.
    let runIlEmit () =
        let ilEmitStopwatch = System.Diagnostics.Stopwatch.StartNew()
        if isBundleOnly then
            MakeDummyDll config.AssemblyFile thisName
            ReplaceReferenceAssembly logger config.ProjectDir config.CompilerArgs config.AssemblyFile
            0, ignore
        elif translateOnly then
            logger.TimedStage "F# compilation skipped, only WebSharper inputs changed"
            0, ignore
        else
            let errors, exnOpt = 
                try
                    match sharedTypeCheck with
                    | Some shared ->
                        try
                            compileSharingTypeCheck checker emitArgs shared |> Async.RunSynchronously
                        finally
                            shared.CompilationEnded()
                    | None ->
                        checker.Compile(emitArgs) |> Async.RunSynchronously
                finally
                    pendingRuntimeMeta |> Option.iter (fun p -> (p :> IDisposable).Dispose())
            let elapsed = ilEmitStopwatch.Elapsed

            let report () =
                PrintFSharpErrors warnSettings logger errors

                match exnOpt with
                | Some exn when not (errors |> Array.exists (fun e -> e.Severity = FSharp.Compiler.Diagnostics.FSharpDiagnosticSeverity.Error)) ->
                    PrintGlobalError logger (sprintf "F# compilation failed: %O" exn)
                | _ -> ()

                if Option.isNone exnOpt then
                    if not (File.Exists config.AssemblyFile) then
                        argError "Output assembly not found"

                    // When reported at the join, TimedStage would measure from the last translation stage
                    if useParallel then
                        logger.TimedStageElapsed("F# compilation", elapsed)
                    else
                        logger.TimedStage "F# compilation"

            (if Option.isNone exnOpt then 0 else 1), report

    // IL emission type checks the project again, in this process, while WebSharper type checks it:
    // type providers are instantiated by both, and many of them share what they provide through
    // caches that are not thread-safe (static caches of the FSharp.Data helpers and the
    // ProvidedTypes SDK's member lists, for example in Zanaptak.TypedCssClasses), which the
    // concurrent calls corrupt (#1687). With type providers, IL emission starts only after the
    // WebSharper type check, overlapping with translation only. Type providers marked with
    // WebSharper.ThreadSafeTypeProviderAttribute or listed in ThreadSafeTypeProviders don't delay
    // it, unless SerializeTypeProviders is set (#1697).
    let delayIlEmit =
        useParallel && sharedTypeCheck.IsNone && (
            let typeProviders = referencedTypeProviders emitArgs
            let names (paths: string[]) = String.concat ", " (Array.map Path.GetFileName paths)
            let trusted =
                config.ThreadSafeTypeProviders
                |> List.map (fun n -> (if n.EndsWith(".dll", StringComparison.OrdinalIgnoreCase) then n.Substring(0, n.Length - 4) else n).ToLowerInvariant())
                |> Set.ofList
            let unsafeTypeProviders =
                if config.SerializeTypeProviders then typeProviders else
                typeProviders |> Array.filter (fun p ->
                    not (trusted.Contains (Path.GetFileNameWithoutExtension(p).ToLowerInvariant()))
                    && not (isThreadSafeTypeProvider p))
            if config.SerializeTypeProviders && typeProviders.Length > 0 then
                logger.Out (sprintf "F# compilation starts after the WebSharper type check (SerializeTypeProviders), type providers: %s" (names typeProviders))
            elif unsafeTypeProviders.Length > 0 then
                logger.Out (sprintf "F# compilation starts after the WebSharper type check, type providers not marked thread-safe: %s (see WebSharperThreadSafeTypeProviders)" (names unsafeTypeProviders))
            elif typeProviders.Length > 0 then
                logger.DebugWrite (sprintf "Thread-safe type providers referenced, F# compilation runs in parallel: %s" (names typeProviders))
            unsafeTypeProviders.Length > 0
        )

    // Not parallel: runs IL emission right here, as before.
    let ilEmitTask : System.Threading.Tasks.Task<int * (unit -> unit)> =
        if delayIlEmit then
            new System.Threading.Tasks.Task<_>(fun () -> runIlEmit ())
        elif useParallel then
            System.Threading.Tasks.Task.Run(runIlEmit)
        else
            System.Threading.Tasks.Task.FromResult(runIlEmit())

    // Starts a delayed IL emission, called after the WebSharper type check and before any wait on it.
    let startIlEmit () =
        if delayIlEmit then
            lock ilEmitTask (fun () ->
                if ilEmitTask.Status = System.Threading.Tasks.TaskStatus.Created then
                    ilEmitTask.Start(System.Threading.Tasks.TaskScheduler.Default)
            )

    let waitIlEmit () =
        startIlEmit ()
        releaseRuntimeMeta () |> ignore
        try ilEmitTask.Wait() with _ -> ()

    // Never return with IL emission still running: in the booster it would keep writing the
    // assembly while the next compilation starts. Also prints the F# compilation output, once.
    let ilEmitReported = ref false
    let joinIlEmit () =
        sharedTypeCheck |> Option.iter (fun shared -> shared.EndRead())
        waitIlEmit ()
        if not ilEmitReported.Value && ilEmitTask.Status = System.Threading.Tasks.TaskStatus.RanToCompletion then
            ilEmitReported.Value <- true
            snd ilEmitTask.Result ()

    let exitCode =
        if useParallel then
            0
        else
            joinIlEmit ()
            fst ilEmitTask.Result
            
    if exitCode <> 0 then 
        fullTime logger
        exitCode
    elif config.ProjectType = Some WIG then  
        let aR = createAssemblyResolver config true
        aR.Wrap <| fun () ->
            try 
                RunInterfaceGenerator aR config.KeyFile config logger
                ReplaceReferenceAssembly logger config.ProjectDir config.CompilerArgs config.AssemblyFile
                fullTime logger
                0
            with e ->
                fullTime logger
                PrintGlobalError logger (sprintf "Error running WIG assembly: %A" e)
                1
    else 

    let mergeDirs, exitCode =
        match config.ChangeTracking, config.OutputDir with
        | true, Some outputDir ->
            let projDir = Path.GetDirectoryName config.ProjectFile
            let baseline = Path.Combine(projDir, ".websharper/baseline")
            let outputDir = 
                match config.ProjectType with
                | Some Website ->
                    Path.Combine(outputDir, "Scripts", "WebSharper")
                | _ ->
                    outputDir
            let modified = Path.Combine(projDir, ".websharper/modified")
            let conflict = Path.Combine(projDir, ".websharper/conflict")
            let exitCode = Merging.finishMerge logger baseline outputDir modified conflict
            if exitCode = 0 then
                Merging.prepareForBuild logger baseline outputDir modified conflict
                logger.TimedStage "Making copy of output folder for merging"
                Some (baseline, outputDir, modified, conflict), 0
            else
                None, exitCode
        | _ ->
            None, 0

    if exitCode <> 0 then 
        joinIlEmit ()
        fullTime logger
        exitCode
    else
    
    // Blocks translation until IL emission is done; reports the blocked time, which is
    // overlap lost to reflection into the current assembly. The F# output is still printed
    // at the join, keeping its place in the log.
    let waitForIlEmit () =
        match sharedTypeCheck with
        | Some shared when not shared.ReadEnded ->
            // IL emission waits for the read to end, so waiting for it here would never return
            failwith "WebSharper needs the output assembly while it reads the F# type check. Set WS_SHARED_CHECK=0."
        | _ -> ()
        if not ilEmitTask.IsCompleted then
            let sw = System.Diagnostics.Stopwatch.StartNew()
            if releaseRuntimeMeta () then
                // emitted again with runtime metadata after translation
                needsEmitAgain.Value <- true
                logger.Out "Translation uses the current assembly: it is written now and again with runtime metadata"
            waitIlEmit ()
            logger.TimedStageElapsed("Waiting for F# output (reflection)", sw.Elapsed)

    let aR =
        if useParallel then
            createDeferredAssemblyResolver config waitForIlEmit
        else
            createAssemblyResolver config true
    let loader = Loader.Create aR logger.Error
    let refs = [ for r in config.References -> loader.LoadFile(r, false) ]
    logger.TimedStage "Loading referenced assemblies"
    // measured on the background task, reported on this thread after translation
    let refDecodeTime = ref TimeSpan.Zero
    let refUnionTime = ref TimeSpan.Zero
    let refReadOptions = config.ReferenceReadOptions
    let wsRefsMeta =
        System.Threading.Tasks.Task.Run(fun () ->
            let mutable refError = false
            let sw = System.Diagnostics.Stopwatch.StartNew()
            let wsRefs, metas =
                refs |> List.choose (fun r ->
                    match tryGetMetadata refReadOptions r with
                    | None -> None
                    | Some (Ok m) -> Some (r, m)
                    | Some (Error e) ->
                        refError <- true
                        PrintGlobalError logger e
                        None
                ) |> List.unzip
            refDecodeTime.Value <- sw.Elapsed
            sw.Restart()
            if refError then None
            elif List.isEmpty metas then Some ([], [], WebSharper.Core.Metadata.Info.Empty)
            else
                try
                    let union = WebSharper.Core.Metadata.Info.UnionWithoutDependencies metas
                    refUnionTime.Value <- sw.Elapsed
                    Some (
                        wsRefs, metas, union
                    )
                with e ->
                    refError <- true
                    PrintGlobalError logger (sprintf "Error merging WebSharper metadata: %A" e)
                    None
        )
    let reportRefMetaTimes () =
        if wsRefsMeta.IsCompleted then
            logger.TimedStageElapsed("Reading referenced metadata (background)", refDecodeTime.Value)
            logger.TimedStageElapsed("Merging referenced metadata (background)", refUnionTime.Value)
    
    let refMeta = 
        wsRefsMeta.ContinueWith(fun (t: System.Threading.Tasks.Task<_>) -> 
            match t.Result with 
            | Some (_, _, m) -> Some m 
            | _ -> None
        )

    let compiler = WebSharper.Compiler.FSharp.WebSharperFSharpCompiler(checker)
    compiler.WarnSettings <- warnSettings
    // verified after the assembly is written
    if pendingRuntimeMeta.IsSome then
        compiler.UseVerifier <- false

    let comp =
        try
            compiler.Compile(refMeta, jsCompilerArgs, config, thisName, logger, (fun translate -> aR.Wrap translate), startIlEmit, ?sharedTypeCheck = sharedTypeCheck)
        with _ ->
            // F# output may explain the failure, but must not replace its exception
            try joinIlEmit () with _ -> ()
            reraise ()

    reportRefMetaTimes ()

    let exitCode =
        match comp with
        | None ->
            // F# check or reference metadata errors, normally already reported by F# compilation
            joinIlEmit ()
            if ilEmitTask.Status = System.Threading.Tasks.TaskStatus.RanToCompletion && fst ilEmitTask.Result = 0 then
                PrintFSharpErrors warnSettings logger compiler.CheckDiagnostics
            1
        | Some comp ->

        // Join point: translation never needed the assembly up to here.
        // GetResult rethrows the IL emission exception preserving its stack trace
        let join () =
            startIlEmit ()
            releaseRuntimeMeta () |> ignore
            let ilExitCode = fst (ilEmitTask.GetAwaiter().GetResult())
            joinIlEmit ()
            if useParallel then
                logger.TimedStage "Waiting for F# output (join)"
            ilExitCode

        // with runtime metadata, joined when it is ready
        let deferJoin = pendingRuntimeMeta.IsSome && (List.isEmpty comp.Errors || config.WarnOnly)
        let ilExitCode = if deferJoin then 0 else join ()
        let lateExitCode = ref 0

        if ilExitCode <> 0 then
            ilExitCode
        elif not (List.isEmpty comp.Errors || config.WarnOnly) then        
            PrintWebSharperErrors config.WarnOnly config.ProjectFile warnSettings logger comp
            1
        else
    
        let getRefMeta() =
            match wsRefsMeta.Result with 
            | Some (_, _, m) -> m 
            | _ -> WebSharper.Core.Metadata.Info.Empty

        let getRefMetas() =
            match wsRefsMeta.Result with
            | Some (_, m, _) -> m
            | _ -> []

        // all of reference metadata, read again if only the library parts were read
        let getWsRefs() =
            match wsRefsMeta.Result with
            | Some (r, _, _) -> r
            | _ -> []

        // references whose code ran during the compilation
        let executedReferences() =
            ExecutedReferences config.References aR.LoadedFiles
        let sourceGeneratorReferences =
            ExecutedReferences config.References sourceGeneratorFiles

        let fullRefMetas =
            lazy
            if refReadOptions = WebSharper.Core.MetadataIO.ReadOptions.Full then
                getRefMetas()
            else
                let sw = System.Diagnostics.Stopwatch.StartNew()
                let metas =
                    match wsRefsMeta.Result with
                    | Some (wsRefs, _, _) ->
                        wsRefs |> List.choose (fun r ->
                            match tryGetMetadata WebSharper.Core.MetadataIO.ReadOptions.Full r with
                            | Some (Ok m) -> Some m
                            | Some (Error e) -> failwith e
                            | None -> None
                        )
                    | _ -> []
                logger.TimedStageElapsed("Reading full referenced metadata for extra bundles", sw.Elapsed)
                metas

        // web worker bundles need the code of references
        let getExtraBundleRefMetas() =
            if comp.CompiledExtraBundles.Count = 0 then [] else fullRefMetas.Value

        // what this compilation read from references, for its dependency list
        let depsReadOptions() =
            if fullRefMetas.IsValueCreated then WebSharper.Core.MetadataIO.ReadOptions.Full else refReadOptions

        let js, currentMeta, runtimeMeta, sources, extraBundles, textOutputs =
            let currentMeta = comp.ToCurrentMetadata(config.WarnOnly)
            if isBundleOnly then
                let currentMeta, sources = TransformMetaSources comp.AssemblyName currentMeta config.SourceMap 
                let extraBundles =
                    aR.Wrap <| fun () ->
                        Bundling.AddExtraBundles config logger (getExtraBundleRefMetas()) currentMeta refs comp comp.AssemblyName
                try
                    HandleExtraFiles logger false comp.AssemblyName config.ProjectFile config.OutputDir true |> ignore
                with e ->
                    PrintGlobalError logger (sprintf "Error processing extra.files: %A" e)
                WriteDependencies config.AssemblyFile (getWsRefs()) WebSharper.Core.MetadataIO.ReadOptions.Full (executedReferences()) sourceGeneratorReferences false
                None, currentMeta, currentMeta, sources, extraBundles, [||]
            else
                // with runtime metadata, the assembly is not written yet
                let assem =
                    if pendingRuntimeMeta.IsSome then None else
                    let a = loader.LoadFile config.AssemblyFile
                    logger.TimedStage "Loading output assembly"
                    Some a

                let extraBundles = 
                    aR.Wrap <| fun () ->
                        Bundling.AddExtraBundles config logger (getExtraBundleRefMetas()) currentMeta refs comp comp.AssemblyName

                // extra.files of libraries and web worker bundles go into the sidecar file
                let extraFiles =
                    let embed =
                        match config.ProjectType with
                        | Some (Bundle | Website | Html) -> false
                        | _ -> true
                    try
                        HandleExtraFiles logger embed comp.AssemblyName config.ProjectFile config.OutputDir (config.ProjectType = Some Bundle)
                    with e ->
                        PrintGlobalError logger (sprintf "Error processing extra.files: %A" e)
                        [||]
                let webResources = Array.append extraFiles (Bundling.ExtraBundleWebResources extraBundles)
    
                let runtimeMeta =
                    match config.ProjectType with
                    | Some (Bundle | Website | Html | Service) -> Some (config.RuntimeMetadata, getRefMetas())
                    | _ when config.DeadCodeElimination = Some true -> Some (config.RuntimeMetadata, getRefMetas())
                    | _ -> None

                let isLibrary = config.ProjectType = None 

                let isSitelet =
                    match config.ProjectType with
                    | Some Service
                    | Some Html ->
                        true
                    | Some Website
                    | _ when Option.isSome config.OutputDir ->
                        true
                    | _ -> 
                        false

                let prebundle =
                    match config.ProjectType with
                    | Some Html ->
                        true
                    | _ ->
                        config.PreBundle

                let dce =
                    config.DeadCodeElimination |> Option.defaultValue (
                        match config.ProjectType with
                        | Some Bundle -> true
                        | _ -> false
                    )

                let mode =
                    if isSitelet then
                        if prebundle then
                            CreateResourcesMode.ProdSitelet(config.RuntimeMetadata, getRefMetas(), refs)
                        else
                            CreateResourcesMode.DebugSitelet(getRefMeta(), config.RuntimeMetadata, getRefMetas())
                    elif isLibrary then
                        CreateResourcesMode.Library(getRefMeta())
                    else
                        CreateResourcesMode.Other(getRefMeta())

                let res, runtimeMetaBytes, sidecarEntries =
                    CreateOutputFor {
                        Logger = logger
                        Compilation = Some comp
                        CurrentMetadata = currentMeta
                        SourceMap = config.SourceMap
                        TypeScriptDeclaration = config.TypeScriptDeclaration
                        TypeScript = config.TypeScriptOutput
                        DeadCodeElimination = dce
                        AnalyzeClosures = config.AnalyzeClosures
                        Mode = mode
                        WebResources = webResources
                    } assem comp.AssemblyName

                // the assembly is written with the runtime metadata, then RPCs are verified
                if pendingRuntimeMeta.IsSome then
                    match runtimeMetaBytes with
                    | Some bytes -> pendingRuntimeMeta.Value.Set bytes |> ignore
                    | None ->
                        PrintGlobalError logger "Expected runtime metadata to embed into the assembly"
                        lateExitCode.Value <- 1
                    let ilExitCode = join ()
                    if ilExitCode <> 0 then
                        lateExitCode.Value <- ilExitCode
                    else
                        if needsEmitAgain.Value then
                            let errors, exnOpt = checker.Compile(emitArgs) |> Async.RunSynchronously
                            PrintFSharpErrors warnSettings logger errors
                            match exnOpt with
                            | Some exn ->
                                PrintGlobalError logger (sprintf "F# compilation failed: %O" exn)
                                lateExitCode.Value <- 1
                            | None -> ()
                            logger.TimedStage "F# compilation with runtime metadata"
                        if lateExitCode.Value = 0 then
                            aR.Wrap <| fun () -> comp.VerifyRPCs()
                            logger.TimedStage "Verifying RPCs"
                            if not (List.isEmpty comp.Errors || config.WarnOnly) then
                                lateExitCode.Value <- 1

                match config.ProjectType, config.DeadCodeElimination, config.OutputDir with
                | None, Some true, Some outputDir when lateExitCode.Value = 0 ->
                    // written by now, also with runtime metadata
                    let assem = assem |> Option.defaultWith (fun () -> loader.LoadFile config.AssemblyFile)
                    UnpackLibraryCode logger (Some comp) (getRefMeta()) currentMeta config.TypeScriptDeclaration config.TypeScriptOutput runtimeMeta (assem :: refs) webResources outputDir
                | _ -> ()
                
                PrintWebSharperErrors config.WarnOnly config.ProjectFile warnSettings logger comp

                if config.PrintJS then
                    for (fname, js) in res.JSFiles do
                        logger.Out("// " + fname)
                        logger.Out(js)

                logger.TimedStage "Printing WebSharper errors and warnings"

                // the assembly is left as fsc wrote it, except for Proxy projects
                let moduleId =
                    match assem with
                    | None ->
                        if File.Exists config.AssemblyFile then ReadModuleId config.AssemblyFile else Guid.Empty
                    | Some _ when config.ProjectType = Some Proxy ->
                        WriteProxyAssembly config.AssemblyFile config.KeyFile
                        logger.TimedStage "Writing attributes-only assembly for Proxy project"
                        ReplaceReferenceAssembly logger config.ProjectDir config.CompilerArgs config.AssemblyFile
                        ReadModuleId config.AssemblyFile
                    | Some a ->
                        a.ModuleId

                WriteSidecar config.AssemblyFile moduleId sidecarEntries
                WriteDependencies config.AssemblyFile (getWsRefs()) (depsReadOptions()) (executedReferences()) sourceGeneratorReferences config.CanTranslateOnly
                logger.TimedStage "Writing sidecar file"
                Some res.JSFiles, currentMeta, res.RuntimeMetadata |> Option.defaultValue currentMeta, res.Sources, extraBundles, res.AllTextFiles

        // writing the assembly with runtime metadata or RPC verification failed
        if lateExitCode.Value <> 0 then lateExitCode.Value else

        match config.JSOutputPath, js with
        | Some path, Some jss ->
            let asmPath = Path.Combine(path, thisName)
            Directory.CreateDirectory(asmPath) |> ignore
            if textOutputs |> Array.isEmpty || config.ProjectType <> None then
                for (fname, js) in jss do
                    let jsPath = Path.Combine(asmPath, fname)
                    let fullPath = Path.Combine(Path.GetDirectoryName config.ProjectFile, jsPath)
                    File.WriteAllText(fullPath, js)
                    FileSystem.OutputFiles.Add fullPath
            else
                for (name, content) in textOutputs do
                    if not <| name.ToLower().EndsWith ".meta" then
                        let filePath = Path.Combine(asmPath, name)
                        let fullPath = Path.Combine(Path.GetDirectoryName config.ProjectFile, filePath)
                        Directory.CreateDirectory(Path.GetDirectoryName fullPath) |> ignore
                        File.WriteAllText(fullPath, content)
                        FileSystem.OutputFiles.Add fullPath
            logger.TimedStage ("Writing code files to " + asmPath)
        | _ -> ()

        // TODO minimized output
        //match config.MinJSOutputPath, js with
        //| Some path, Some (_, minjs) ->
        //    File.WriteAllText(Path.Combine(Path.GetDirectoryName config.ProjectFile, path), minjs)
        //    logger.TimedStage ("Writing " + path)
        //| _ -> ()

        let unpack() =
            match ExecuteCommands.GetWebRoot config with
            | Some webRoot ->
                ExecuteCommands.Unpack webRoot config loader logger |> handleCommandResult logger config warnSettings "Unpacking"
            | None ->
                PrintGlobalError logger "Failed to unpack website project, no WebSharperOutputDir specified"
                1

        match config.ProjectType with
        | Some (Bundle | BundleOnly) ->
            // comp.Graph does not have graph of dependencies and we need full graph here for bundling
            let metas =
                match wsRefsMeta.Result with
                | Some (_, metas, _) -> metas
                | _ -> []
            aR.Wrap <| fun () ->
                Bundling.Bundle config logger metas currentMeta comp sources refs extraBundles
            logger.TimedStage "Bundling"
            0
        | Some Html ->
            logger.Out "Start writing offline sitelet"
            logger.EnterContext()
            let htmlRes = ExecuteCommands.Html config runtimeMeta logger |> handleCommandResult logger config warnSettings "Writing offline sitelet"
            if htmlRes = 0 then
                unpack()
            else
                htmlRes
        | Some Website ->
            unpack()
        | _ when Option.isSome config.OutputDir && config.DeadCodeElimination <> Some true ->
            unpack()
        | _ ->
            0

    let exitCode =
        if exitCode <> 0 then
            clearOutput config logger
            exitCode
        else
            match mergeDirs with 
            | Some (baseline, outputDir, modified, conflict) ->
                let exitCode = Merging.doMerge logger baseline outputDir modified conflict
                logger.TimedStage "Merging output with previously existing changes"
                exitCode
            | None -> 0

    if exitCode = 0 then
        FileSystem.OutputFiles.Finish config.AssemblyFile
    AgentSnapshot.Publish (fun () ->
        {
            Config = config
            ExitCode = exitCode
            Checker = checker
            Check = compiler.LastCheck
            Compilation = comp
            ReferenceMetadata =
                if wsRefsMeta.Status = System.Threading.Tasks.TaskStatus.RanToCompletion then
                    match wsRefsMeta.Result with
                    | Some (_, _, m) -> Some m
                    | None -> None
                else None
        }
    )
    fullTime logger
    exitCode

type ParseOptionsResult =
    | HelpOrCommand of int
    | ParsedOptions of WsConfig * WarnSettings

let ParseOptions (argv: string[]) (logger: LoggerBase) = 

    match HandleDefaultArgsAndCommands logger argv true with
    | Some r -> 
        HelpOrCommand r
    | _ ->
    
    let wsArgs = ref WsConfig.Empty
    let warn = ref WarnSettings.Default
    let refs = ResizeArray()
    let resources = ResizeArray()
    let fscArgs = ResizeArray()
    if not (argv.[0].EndsWith "fsc.exe" || argv.[0].EndsWith "fsc.dll") then
        fscArgs.Add "fsc.exe"   

    let cArgv =
        [|
            let isRNext = ref false
            for a in argv do
                match a with
                | "-r" ->
                    isRNext := true
                | _ ->
                    if !isRNext then
                        isRNext := false   
                        yield "-r:" + a
                    else
                        yield a
        |]

    let fsCodeRE = System.Text.RegularExpressions.Regex(@"^(?:FS)?([0-9]+)$")

    let parseWarnCodeSet (s: string) =
        s.Split(',')
        |> Seq.choose (fun s ->
            let m = fsCodeRE.Match(s)
            if m.Success then
                Some (int m.Groups.[1].Value)
            else
                None
        )
        |> Set
    
    for a in cArgv do
        match RecognizeWebSharperArg a !wsArgs with
        | Some na -> wsArgs := na
        | _ ->
        match a with
        | "--vserrors" ->
            warn := { !warn with VSStyleErrors = true }
            fscArgs.Add a
        | StartsWith "--doc:" d ->
            wsArgs := { !wsArgs with Documentation = Some d }
            fscArgs.Add a
        | StartsWith "-o:" o | StartsWith "--out:" o ->
            wsArgs := { !wsArgs with AssemblyFile = o }
            fscArgs.Add a
        | StartsWith "-r:" r | StartsWith "--reference:" r ->
            refs.Add r
            fscArgs.Add a
        | "--debug" | "--debug+" | "--debug:full" | "-g" | "-g+" | "-g:full" ->
            wsArgs := { !wsArgs with IsDebug = true }
            fscArgs.Add a
        | StartsWith "--resource:" r ->
            match r.Split(',') with 
            | [| res |] -> resources.Add (res, None)
            | [| res; fullName |] -> resources.Add (res, Some fullName)
            | _ -> argError ("Unexpected value --resource:" + r)
            fscArgs.Add a
        | StartsWith "--keyfile:" k ->
            wsArgs := { !wsArgs with KeyFile = Some k }
            fscArgs.Add a
        | StartsWith "--targetprofile:" p ->
            wsArgs := { !wsArgs with TargetProfile = p }
            fscArgs.Add a
        | StartsWith "--nowarn:" w ->
            warn := { !warn with NoWarn = (!warn).NoWarn + parseWarnCodeSet w }
        | StartsWith "--warn:" l ->
            warn := { !warn with WarnLevel = int l }
        | StartsWith "--warnon:" w ->
            warn := { !warn with NoWarn = (!warn).NoWarn - parseWarnCodeSet w }
        | "--warnaserror+" ->
            warn := { !warn with AllWarnAsError = true }
        | "--warnaserror-" ->
            warn := { !warn with AllWarnAsError = false }
        | StartsWith "--warnaserror:" w | StartsWith "--warnaserror+:" w ->
            warn := { !warn with WarnAsError = (!warn).WarnAsError + parseWarnCodeSet w }
        | StartsWith "--warnaserror-:" w ->
            warn := { !warn with DontWarnAsError = (!warn).DontWarnAsError + parseWarnCodeSet w }
        | StartsWith "--preferreduilang:" _ ->
            () // not handled by FSC 16.0.2
        | _ -> 
            fscArgs.Add a  
    wsArgs := 
        { !wsArgs with 
            References = refs |> Seq.distinct |> Array.ofSeq
            Resources = resources.ToArray()
            CompilerArgs = fscArgs.ToArray() 
        }
    wsArgs := SetDefaults true !wsArgs

    ParsedOptions (!wsArgs, !warn)

let CompileOnWorker config warnSettings logger checkerFactory tryGetMetadata = 
    let tcs = Tasks.TaskCompletionSource()
    let compile() = 
        try 
            tcs.SetResult (Compile config warnSettings logger checkerFactory tryGetMetadata)
        with e ->
            tcs.SetException e
    let workerThread = new Thread(compile, 16 * 1024 * 1024)
    workerThread.Start()
    // GetResult rethrows the worker thread's exception preserving its stack trace
    tcs.Task.GetAwaiter().GetResult()

let StandAloneCompile config warnSettings logger checkerFactory tryGetMetadata = 
#if DEBUG
    let exitCode = 
        Compile config warnSettings logger checkerFactory tryGetMetadata
    exitCode            
#else
    try 
        let exitCode = 
            CompileOnWorker config warnSettings logger checkerFactory tryGetMetadata
        exitCode            
    with _ ->
        clearOutput config logger
        reraise()
#endif
