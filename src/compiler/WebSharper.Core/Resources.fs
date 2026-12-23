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

module WebSharper.Core.Resources

open System
open System.IO
open System.Net
open System.Reflection

open WebSharper.Constants

module CT = ContentTypes

let private scriptVersions = System.Collections.Concurrent.ConcurrentDictionary<string, string>()

let private versionQuery (h: int) = "?h=" + string h

let ScriptVersion (webRootFolder: string) (fileName: string) =
    if String.IsNullOrEmpty webRootFolder then "" else
    let path = Path.Combine(webRootFolder, "Scripts", "WebSharper", fileName)
    scriptVersions.GetOrAdd(path, fun path ->
        if File.Exists path then
            versionQuery (AST.StableHash.data (File.ReadAllBytes path))
        else ""
    )

let WorkersVersion (webRootFolder: string) =
    if String.IsNullOrEmpty webRootFolder then "" else
    let dir = Path.Combine(webRootFolder, "Scripts", "WebSharper", "workers")
    scriptVersions.GetOrAdd(dir, fun dir ->
        if Directory.Exists dir then
            match Directory.GetFiles(dir, "*.js") |> Array.sort with
            | [||] -> ""
            | files ->
                files
                |> Seq.collect (fun f ->
                    [
                        AST.StableHash.data (Text.Encoding.UTF8.GetBytes(Path.GetFileName f))
                        AST.StableHash.data (File.ReadAllBytes f)
                    ]
                )
                |> List.ofSeq
                |> AST.StableHash.list
                |> versionQuery
        else ""
    )

type HtmlTextWriter(w: TextWriter, indent: string) =
    inherit System.IO.TextWriter(w.FormatProvider)

    let mutable tagStack = System.Collections.Generic.Stack()
    let currentAttributes = ResizeArray()

    new (w) = new HtmlTextWriter(w, "\t")

    override this.Write(c: char) = w.Write(c)
    override this.Write(s: string) = w.Write(s)
    override this.Encoding = w.Encoding

    member this.PushTag(name: string) =
        tagStack.Push(name)

    member this.PopTag() =
        if tagStack.Count = 0 then
            raise (System.InvalidOperationException("A PopEndTag was called without a corresponding PushEndTag."))
        tagStack.Pop()

    // TODO dotnet: newlines and indentation
    member this.RenderBeginTag(name: string) =
        this.PushTag(name)
        this.Write('<')
        this.Write(name)
        if currentAttributes.Count > 0 then
            for struct (name, value) in currentAttributes do
                this.WriteAttribute(name, value)
            currentAttributes.Clear()
        this.Write('>')

    member this.RenderEndTag() =
        this.WriteEndTag(this.PopTag())

    member this.WriteBeginTag(name: string) =
        this.Write("<")
        this.Write(name)

    member this.WriteFullBeginTag(name: string) =
        this.WriteBeginTag(name)
        this.Write(">")

    member this.WriteEndTag(name) =
        this.Write("</")
        this.Write(name)
        this.Write(">")

    member this.WriteEncodedText(text: string) =
        WebUtility.HtmlEncode(text, w)

    member this.AddAttribute(name: string, value: string) =
        currentAttributes.Add(struct (name, value))

    member this.WriteAttribute(name: string, value: string) =
        this.WriteAttribute(name, value, true)

    member this.WriteAttribute(name: string, value: string, encode: bool) =
        this.Write(" {0}=\"", name)
        if encode then
            WebUtility.HtmlEncode(value, w)
        else
            w.Write(value)
        this.Write("\"")

    static member SelfClosingTagEnd = " />"

    static member TagLeftChar = '>'

    static member TagRightChar = '>'

    /// Checks whether an element should be rendered as self-closing,
    /// ie. <x /> instead of <x></x>
    static member IsSelfClosingTag (name: string) =
        List.exists ((=) (name.ToLowerInvariant())) [
            "area"
            "base"
            "basefont"
            "br"
            "col"
            "embed"
            "frame"
            "hr"
            "img"
            "input"
            "isindex"
            "keygen"
            "link"
            "meta"
            "param"
            "source"
            "track"
            "wbr"
        ]

    member this.WriteStartCode(scriptBaseUrl: option<string>, ?includeScriptTag: bool, ?skipAssemblyDir: bool, ?activation: string -> unit, ?bundleNames: string[]) =
        this.WriteStartCode(scriptBaseUrl, (null: string), ?includeScriptTag = includeScriptTag, ?skipAssemblyDir = skipAssemblyDir, ?activation = activation, ?bundleNames = bundleNames)

    member this.WriteStartCode(scriptBaseUrl: option<string>, webRootFolder: string, ?includeScriptTag: bool, ?skipAssemblyDir: bool, ?activation: string -> unit, ?bundleNames: string[]) =
        let includeScriptTag = defaultArg includeScriptTag true
        let skipAssemblyDir = defaultArg skipAssemblyDir false
        let workersVersion = WorkersVersion webRootFolder
        match bundleNames with
        | Some bundles ->
            match scriptBaseUrl with
            | Some url ->
                if includeScriptTag then
                    for b in bundles do
                        this.WriteLine("""<script src="{0}{1}.js{2}"></script>""", url, b, ScriptVersion webRootFolder (b + ".js"))
                    this.WriteLine("""<script>""")
                this.WriteLine("""document.addEventListener("DOMContentLoaded", () => {""")
                this.WriteLine("""wsbundle.Runtime.ScriptBasePath = '{0}';""", url)
                if skipAssemblyDir then
                    this.WriteLine("""wsbundle.Runtime.ScriptSkipAssemblyDir = true;""")
                if workersVersion <> "" then
                    this.WriteLine("""wsbundle.Runtime.ScriptVersion = '{0}';""", workersVersion)
                match activation with
                | None -> ()
                | Some a -> a url
                this.WriteLine("});")
            | None -> ()
        | _ ->
            if includeScriptTag then
                this.WriteLine("""<script type="{0}">""", CT.Text.Module.Text)
            match scriptBaseUrl with
            | Some url -> 
                this.WriteLine("""import Runtime from "{0}WebSharper.Core.JavaScript/Runtime.js";""", url)
                this.WriteLine("""Runtime.ScriptBasePath = '{0}';""", url)
                if skipAssemblyDir then
                    this.WriteLine("""Runtime.ScriptSkipAssemblyDir = true;""")
                if workersVersion <> "" then
                    this.WriteLine("""Runtime.ScriptVersion = '{0}';""", workersVersion)
                match activation with
                | None -> ()
                | Some a -> a url
            | None -> ()
        if includeScriptTag then
            this.WriteLine("""</script>""")

    static member WriteStartCode(writer: TextWriter, scriptBaseUrl: option<string>, ?includeScriptTag: bool, ?skipAssemblyDir: bool, ?activation: string -> unit, ?bundleNames: string[]) =
        writer.WriteLine()
        use w = new HtmlTextWriter(writer)
        w.WriteStartCode(scriptBaseUrl, ?includeScriptTag = includeScriptTag, ?skipAssemblyDir = skipAssemblyDir, ?activation = activation, ?bundleNames = bundleNames)

type Rendering =
    | RenderInline of string
    | RenderLink of string
    | Skip

type MediaType =
    | Css
    | Js
    | JsModule

type RenderLocation =
    | Scripts
    | Styles
    | Meta

    static member ForMediaType t =
        match t with
        | Js | JsModule -> Scripts
        | Css -> Styles

type Context =
    {
        DefaultToHttp : bool
        ScriptBaseUrl : option<string>
        GetSetting : string -> option<string>
        GetWebResourceRendering : Type -> string -> Rendering
        WebRoot : string  
        RenderingCache : System.Collections.Concurrent.ConcurrentDictionary<IResource, (RenderLocation -> HtmlTextWriter) -> unit>
        ResourceDependencyCache : System.Collections.Concurrent.ConcurrentDictionary<Metadata.Node Set, IResource list>
    }

and IResource =
    abstract member Render : Context -> ((RenderLocation -> HtmlTextWriter) -> unit)

/// While the compiler unpacks downloadable resources, set to the function that records the files written.
let DownloadedFile = System.Threading.AsyncLocal<Action<string>>()

type IDownloadableResource =
    abstract Unpack : path:string * writeLog:(string -> unit) -> unit    
    abstract member GetImports : unit -> string[]

type IExternalScriptResource =
    inherit IResource
    abstract member Urls : Context -> string[]

let cleanLink dHttp (url: string) =
    if dHttp && url.StartsWith("//")
        then "http:" + url
        else url

let link dHttp (html: HtmlTextWriter) (url: string) =
    if not (String.IsNullOrWhiteSpace(url)) then
        html.AddAttribute("type", CT.Text.Css.Text)
        html.AddAttribute("rel", "stylesheet")
        html.AddAttribute("href", cleanLink dHttp url)
        html.RenderBeginTag "link"
        html.RenderEndTag()
        html.WriteLine()

let inlineStyle (html: HtmlTextWriter) (text: string) =
    if not (String.IsNullOrWhiteSpace(text)) then
        html.AddAttribute("type", CT.Text.Css.Text)
        html.RenderBeginTag "style"
        html.Write(text)
        html.RenderEndTag()
        html.WriteLine()

let script dHttp (html: HtmlTextWriter) isModule (url: string) =
    if not (String.IsNullOrWhiteSpace(url)) then
        html.AddAttribute("src", cleanLink dHttp url)
        html.AddAttribute("type", if isModule then CT.Text.Module.Text else CT.Text.JavaScript.Text)
        html.AddAttribute("charset", "UTF-8")
        html.RenderBeginTag "script"
        html.RenderEndTag()

let inlineScript (html: HtmlTextWriter) isModule (text: string) =
    if not (String.IsNullOrWhiteSpace(text)) then
        html.AddAttribute("type", if isModule then CT.Text.Module.Text else CT.Text.JavaScript.Text)
        html.AddAttribute("charset", "UTF-8")
        html.RenderBeginTag "script"
        html.Write(text)
        html.RenderEndTag()

type Rendering with

    member r.Emit(mkHtml: RenderLocation -> HtmlTextWriter, mt, ?defaultToHttp) =
        r.Emit(mkHtml (RenderLocation.ForMediaType mt), mt, ?defaultToHttp = defaultToHttp)

    member r.Emit(html: HtmlTextWriter, mt, ?defaultToHttp) =
        let dHttp = defaultArg defaultToHttp false
        match r with
        | Rendering.RenderInline text ->
            match mt with
            | Css -> inlineStyle html text
            | Js -> inlineScript html false text
            | JsModule -> inlineScript html true text
        | Rendering.RenderLink url ->
            match mt with
            | Css -> link dHttp html url
            | Js -> script dHttp html false url
            | JsModule -> script dHttp html true url
        | Rendering.Skip -> ()

    static member GetWebResourceRendering(ctx: Context, resource: Type, filename: string) =
        ctx.GetWebResourceRendering resource filename

    static member RenderCached(ctx: Context, resource: IResource, getWriter) =
        let render = ctx.RenderingCache.GetOrAdd(resource, valueFactory = System.Func<_,_>(fun (res: IResource) -> res.Render ctx))
        render getWriter

type Kind =
    | Basic of string
    | Complex of string * list<string>

/// Checks if the assembly of a type has a web resource that is not a manifest resource.
/// WebSharper stores extra.files and web worker bundles of libraries in their sidecar files:
/// the compiler looks them up there, website runtimes in the resource hashes of their
/// runtime metadata.
let mutable IsExternalWebResource : Type -> string -> bool = fun _ _ -> false

let tryFindWebResource (t: Type) (asmName: string) (spec: string) =
    t.Assembly.GetManifestResourceNames()
    |> Seq.tryPick (fun name ->
        if name = spec || name = asmName + "." + spec then
            Some spec
        else
            None
    )
    |> function
        | None when IsExternalWebResource t spec -> Some spec
        | r -> r

let tryGetUriFileName (u: string) =
    if u.StartsWith "http:" || u.StartsWith "https:" || u.StartsWith "//" then
        let parts = u.Split([| '/' |], StringSplitOptions.RemoveEmptyEntries)
        Array.tryLast parts
    else
        None

let EmptyResource =
   { new IResource with member this.Render _ = ignore }

type BaseResource(kind: Kind) as this =
        
    let self = this.GetType()
    let name = self.FullName
    let asm = self.Assembly
    let asmName = asm.GetName().Name

    let isLocal (ctx: Context) =
        ctx.GetSetting RUNTIMESETTING_USEDOWNLOADEDRESOURCES 
        |> Option.exists (fun s -> s.ToLowerInvariant() = "true")

    new (spec: string) =
        new BaseResource(Basic spec)

    new (b: string, x: string, [<System.ParamArray>] xs: string []) =
        new BaseResource(Complex(b, x :: List.ofArray xs))

    interface IExternalScriptResource with
        member this.Urls ctx =
            let dHttp = ctx.DefaultToHttp
            let localFolder f =
                ctx.WebRoot +  "Scripts/WebSharper/" + asmName + "/" + f
            match kind with
            | Basic spec ->
                if spec.EndsWith ".css" then [||] else
                match ctx.GetSetting name with
                | Some url -> [|url|]
                | None ->
                    match tryFindWebResource self asmName spec with
                    | Some _ -> [||]
                    | None ->
                        if isLocal ctx then
                            match tryGetUriFileName spec with
                            | Some f -> [|localFolder f|]
                            | _ -> [|spec|]
                        else
                            [|spec|]
            | Complex (b, xs) ->
                let b = defaultArg (ctx.GetSetting name) b
                let urls =
                    xs |> List.choose (fun x ->
                        let url = b.TrimEnd('/') + "/" + x.TrimStart('/')
                        if url.EndsWith ".css" then None else Some url
                    )
                let urls = 
                    if isLocal ctx then 
                        urls |> List.map (fun u ->
                            match tryGetUriFileName u with
                            | Some f -> localFolder f
                            | None -> u
                        )
                    else urls
                urls |> Array.ofList
    
    interface IResource with
        member this.Render ctx =
            let dHttp = ctx.DefaultToHttp
            let localFolder isCss f =
                ctx.WebRoot + 
                (if isCss then "Content/WebSharper/" else "Scripts/WebSharper/") + asmName + "/" + f
            match kind with
            | Basic spec ->
                let mt = 
                    if spec.EndsWith ".css" then Css 
                    elif spec.EndsWith ".mjs" then JsModule 
                    else Js
                let r =
                    match ctx.GetSetting name with
                    | Some url -> RenderLink url
                    | None ->
                        match tryFindWebResource self asmName spec with
                        | Some e -> Rendering.GetWebResourceRendering(ctx, self, e)
                        | None ->
                            if isLocal ctx then
                                match tryGetUriFileName spec with
                                | Some f ->
                                    RenderLink (localFolder (mt = Css) f)
                                | _ ->
                                    RenderLink spec
                            else
                                RenderLink spec
                fun writer -> r.Emit(writer, mt, dHttp)
            | Complex (b, xs) ->
                let b = defaultArg (ctx.GetSetting name) b
                let urls =
                    xs |> List.map (fun x ->
                        let url = b.TrimEnd('/') + "/" + x.TrimStart('/')
                        url, url.EndsWith ".css"     
                    )  
                let urls = 
                    if isLocal ctx then 
                        urls |> List.map (fun (u, isCss) ->
                            match tryGetUriFileName u with
                            | Some f ->
                                localFolder isCss f, isCss
                            | _ ->
                                u, isCss
                        )
                    else urls
                fun writer ->
                    for url, isCss in urls do
                        if isCss then
                            link dHttp (writer Styles) url
                        else script dHttp (writer Scripts) false url

    interface IDownloadableResource with
        member this.Unpack (path, writeLog) =
            let download (paths: string list) =
                let urls =
                    paths |> List.choose (fun p ->
                        let p = if p.StartsWith "//" then "http:" + p else p
                        match Uri.TryCreate(p, UriKind.Absolute) with
                        | true, uri when not uri.IsFile -> 
                            tryGetUriFileName p |> Option.map (fun f -> uri, f)
                        | _ -> None
                    )
                if List.isEmpty urls |> not then
                    use wc = new System.Net.WebClient()    
                    let cssDir = Path.Combine (path, "Content", "WebSharper", asmName)
                    let jsDir = Path.Combine (path, "Scripts", "WebSharper", asmName)
                    for url, f in urls do
                        let localDir = if f.EndsWith ".css" then cssDir else jsDir
                        let localPath = Path.Combine(localDir, f)
                        if not (Directory.Exists localDir) then
                            Directory.CreateDirectory localDir |> ignore
                        let tempLocalPath = localPath + ".download"
                        wc.DownloadFile(url, tempLocalPath)
                        if File.Exists tempLocalPath then
                            if File.Exists localPath then
                                File.Delete localPath
                            File.Move(tempLocalPath, localPath)
                            match DownloadedFile.Value with
                            | null -> ()
                            | onDownloaded -> onDownloaded.Invoke localPath
                        writeLog ("Downloading " + url.ToString())
            match kind with
            | Basic spec ->
                download [ spec ]
            | Complex (b, xs) ->
                download (xs |> List.map (fun x -> b.TrimEnd('/') + "/" + x.TrimStart('/')))

        member this.GetImports() = 
            let getPath spec =
                match tryFindWebResource self asmName spec with 
                | Some f -> "./" + asmName + "/" + f
                | _ -> spec
            
            match kind with
            | Basic spec ->
                if spec.EndsWith ".js" then
                    [| getPath spec |]
                else [||]
            | Complex (b, xs) ->
                xs |> Seq.choose (fun x ->
                    if x.EndsWith ".js" then 
                        let spec = b.TrimEnd('/') + "/" + x.TrimStart('/')
                        Some (getPath spec) 
                    else None    
                ) |> Array.ofSeq 

[<RequireQualifiedAccess>]
type BundleCss =
    {
        WebRootFolder: string
        BundleName: string
    }
    interface IResource with
        member this.Render ctx =
            let fileName = this.BundleName + ".css"
            let scriptBaseUrl = ctx.ScriptBaseUrl |> Option.defaultValue "/Scripts/WebSharper/"
            // esbuild only writes <bundle>.css when the bundle imports CSS.
            // ScriptVersion is empty when the file is missing (cached lookup);
            // link anyway when the web root is unknown, or offline, where the
            // web root is the project folder, not the output folder.
            let version = ScriptVersion this.WebRootFolder fileName
            let exists =
                version <> ""
                || String.IsNullOrEmpty this.WebRootFolder
                || ctx.GetSetting "IsOffline" = Some "true"
            if exists then
                let url = scriptBaseUrl + fileName + version
                fun writer ->
                    link ctx.DefaultToHttp (writer Styles) url
            else
                ignore

[<Sealed>]
type Runtime() =
    interface IResource with
        member this.Render ctx =
            //let name = if ctx.DebuggingEnabled then "Runtime.js" else "Runtime.min.js"
            let name = "Runtime.js"
            let t = typeof<WebSharper.Core.JavaScript.Syntax.Expression>
            let ren = Rendering.GetWebResourceRendering(ctx, t, name)
            //fun writer -> ren.Emit(writer, JsModule, ctx.DefaultToHttp)
            ignore

    static member Instance = Runtime() :> IResource
