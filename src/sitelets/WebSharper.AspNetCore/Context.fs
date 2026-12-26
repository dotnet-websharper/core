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
module WebSharper.AspNetCore.Context

open System
open System.Collections.Generic
open System.Collections.Specialized
open System.Threading.Tasks
open Microsoft.AspNetCore.Http
open Microsoft.AspNetCore.Authentication
open Microsoft.Extensions.DependencyInjection
open WebSharper.Sitelets
open WebSharper.Constants
module Res = WebSharper.Core.Resources

let private stripFinalSlash (s: string) =
    if s.EndsWith "/" then s.[..s.Length-2] else s

let private (++) (a: string) (b: string) =
    let startsWithSlash (s: string) =
        s.Length > 0
        && s.[0] = '/'
    let endsWithSlash (s: string) =
        s.Length > 0
        && s.[s.Length - 1] = '/'
    match endsWithSlash a, startsWithSlash b with
    | true, true -> a + b.Substring(1)
    | false, false -> a + "/" + b
    | _ -> a + b

let RequestUri (req: HttpRequest) =
    System.UriBuilder(
        req.Scheme,
        req.Host.Host,
        req.Host.Port.GetValueOrDefault(-1),
        req.Path.ToString(),
        req.QueryString.ToString()
    ).Uri

type private AspNetCoreRequest(req: HttpRequest) =
    inherit Http.Request()

    let method = Http.Method.OfString req.Method
    let uri = RequestUri req
    let mutable post = null
    let mutable get = null
    let mutable cookies = null
    let mutable bodyText = null : Task<string>

    override this.Method = method
    override this.Uri = uri                                     
    override this.Headers =
        seq {
            for KeyValue(k, v) in req.Headers do
                for x in v do
                    yield Http.Header.Custom k x
        }
    override this.Body = req.Body
    override this.Post = 
        if isNull post then
            post <-
                if req.HasFormContentType then 
                    { new Http.ParameterCollection with
                        member this.Item(name:string) =
                            match req.Form.TryGetValue name with
                            | true, v -> Some (string v)
                            | _ -> None
                        member this.ToList() =
                            [
                                for KeyValue(k, v) in req.Form do
                                    yield (k, string v)
                            ]    
                    }
                else
                    Http.EmptyParameters
        post
    override this.Get = 
        if isNull get then
            get <-
                { new Http.ParameterCollection with
                    member this.Item(name:string) =
                        match req.Query.TryGetValue name with
                        | true, v -> Some (string v)
                        | _ -> None
                    member this.ToList() =
                        [
                            for KeyValue(k, v) in req.Query do
                                yield (k, string v)
                        ]    
                }
        get
    override this.ServerVariables = Http.EmptyParameters
    override this.Files =
        seq {
            for f in req.Form.Files do
                yield { new Http.IPostedFile with
                    member this.Key = f.Name
                    member this.ContentLength = int f.Length
                    member this.ContentType = f.ContentType
                    member this.FileName = f.FileName
                    member this.InputStream = f.OpenReadStream()
                    member this.SaveAs(n) =
                        use fileStream = System.IO.File.Create(n)
                        use s = f.OpenReadStream()
                        s.CopyTo(fileStream)
                }
        }
    override this.Cookies =
        if isNull cookies then
            cookies <-
                { new Http.ParameterCollection with
                    member this.Item(name:string) =
                        match req.Cookies.TryGetValue name with
                        | true, v -> Some (string v)
                        | _ -> None
                    member this.ToList() =
                        [
                            for KeyValue(k, v) in req.Cookies do
                                yield (k, string v)
                        ]    
                }
        cookies
    override x.BodyText =
        if isNull bodyText then
            let i = req.Body
            if isNull i then
                bodyText <- Task.FromResult ""    
            else
                let reader = new System.IO.StreamReader(i, System.Text.Encoding.UTF8, false, 1024, leaveOpen = true)
                bodyText <- reader.ReadToEndAsync()
        bodyText
    override x.IsBodyTextCompleted =
        not (isNull bodyText) && bodyText.IsCompleted

let private buildRequest (req: HttpRequest) =
    AspNetCoreRequest req :> Http.Request

type private UserSession(httpCtx: HttpContext, options: WebSharperOptions) =
    let scheme = options.AuthenticationScheme

    let userIdClaim = System.Security.Claims.ClaimTypes.NameIdentifier

    let expiryOfPersistent persistent =
        if defaultArg persistent false
            then Some (TimeSpan.FromDays(1000.*365.))
            else None

    let loginUser (username: string) (userId: option<string>) (expiry: option<TimeSpan>) =
        let identity = System.Security.Principal.GenericIdentity(username)
        userId |> Option.iter (fun i -> identity.AddClaim(System.Security.Claims.Claim(userIdClaim, i)))
        let principal = System.Security.Principal.GenericPrincipal(identity, [||])
        let props = AuthenticationProperties()
        props.IsPersistent <- expiry.IsSome
        props.ExpiresUtc <-
            match expiry with
            | None -> Nullable()
            | Some t -> Nullable(DateTimeOffset.UtcNow.Add(t))
        httpCtx.User <- principal
        httpCtx.SignInAsync(scheme, principal, props)
        |> Async.AwaitTask

    interface WebSharper.Web.IUserSession with
        member this.GetLoggedInUser() =
            match httpCtx.User with
            | null -> None
            | u ->
                match u.Identity.Name with
                | null -> None
                | i -> Some i
            |> async.Return

        member this.GetLoggedInUserId() =
            match httpCtx.User with
            | null -> None
            | u ->
                match u.FindFirst(userIdClaim) with
                | null -> None
                | c -> Some c.Value
            |> async.Return

        member this.Logout() =
            httpCtx.User <- null
            httpCtx.SignOutAsync(scheme)
            |> Async.AwaitTask

        member this.LoginUser(username: string, ?persistent: bool) =
            loginUser username None (expiryOfPersistent persistent)

        member this.LoginUser(username: string, expiry: TimeSpan) =
            loginUser username None (Some expiry)

        member this.LoginUser(username: string, userId: string, ?persistent: bool) =
            loginUser username (Option.ofObj userId) (expiryOfPersistent persistent)

        member this.LoginUser(username: string, userId: string, expiry: TimeSpan) =
            loginUser username (Option.ofObj userId) (Some expiry)

        member this.IsAvailable = true

let private makeEnv (httpCtx: HttpContext)  =
    dict [|
        "WebSharper.AspNetCore.HttpContext", box httpCtx
    |]

let private getMeta (httpCtx: HttpContext) (cacheService: IWebSharperInitializationService) =
    match cacheService.MetadataAndGraph with
    | Some metaAndGraph -> metaAndGraph
    | None ->
        match httpCtx.RequestServices.GetService<IWebSharperMetadataService>() with
        | null ->
            failwith "Failed to find IWebSharperMetadataService, use AddWebSharper in services configuration"
        | s -> 
            s.Metadata, s.Graph

let private getJson (httpCtx: HttpContext) (cacheService: IWebSharperInitializationService) =
    match cacheService.JsonProvider with
    | Some json -> json
    | None ->
        match httpCtx.RequestServices.GetService<IWebSharperJsonProviderService>() with
        | null ->
            failwith "Failed to find IWebSharperJsonProviderService, use AddWebSharper in services configuration"
        | s -> 
            s.JsonProvider

let private makeResCtx (httpCtx: HttpContext) (options: WebSharperOptions) meta =
    let appPath = httpCtx.Request.PathBase.ToUriComponent() 
    // WebSharper is caching ResourceContext object based on appPath
    let getSetting x =
        if isNull options.Configuration then 
            None
        else
            options.Configuration.[x] |> Option.ofObj 
    appPath,
    WebSharper.Web.ResourceContext.ResourceContext appPath meta getSetting

let Make (httpCtx: HttpContext) (cacheService: IWebSharperInitializationService, sitelet: Sitelet<'T>) =
    let options = cacheService.Options
    let meta, graph = getMeta httpCtx cacheService
    let appPath, resCtx = makeResCtx httpCtx options meta
    let link x =
        match sitelet.Router.Link x with
        | None -> failwithf "Failed to link to %O" (box x)
        | Some loc when loc.IsAbsoluteUri -> string loc
        | Some loc -> appPath ++ string loc
    let req = buildRequest httpCtx.Request
    new Context<'T>(
        ApplicationPath = appPath,
        Environment = makeEnv httpCtx,
        Link = link,
        Json = getJson httpCtx cacheService,
        Metadata = meta,
        Dependencies = graph,
        ResourceContext = resCtx,
        Request = req,
        RootFolder = options.ContentRootPath,
        WebRootFolder = options.WebRootPath,
        UserSession = UserSession(httpCtx, options)
    )

let MakeSimple (httpCtx: HttpContext) (cacheService: IWebSharperInitializationService) =
    let options = cacheService.Options
    let meta, graph = getMeta httpCtx cacheService
    let appPath, resCtx = makeResCtx httpCtx options meta
    let uri = RequestUri httpCtx.Request
    { new WebSharper.Web.Context() with
        member this.ApplicationPath = appPath
        // TODO use httpCtx.Items? but it's <obj, obj>, not <string, obj>
        member this.Environment = makeEnv httpCtx
        member this.Json = getJson httpCtx cacheService
        member this.Metadata = meta
        member this.Dependencies = graph
        member this.ResourceContext = resCtx
        member this.RequestUri = uri
        member this.RootFolder = options.ContentRootPath
        member this.WebRootFolder = options.WebRootPath
        member this.UserSession = UserSession(httpCtx, options) :> _
    }

let private getOrMake<'T, 'A> make (httpCtx: HttpContext) (args: 'A) =
    match httpCtx.Items.TryGetValue(EnvKey.Context) with
    | true, x -> x :?> 'T
    | false, _ ->
        let ctx = make httpCtx args
        httpCtx.Items.[EnvKey.Context] <- ctx
        ctx

let GetOrMake httpCtx options sitelet =
    getOrMake<Context<'T>, _> Make httpCtx (options, sitelet)

let GetOrMakeSimple httpCtx options =
    getOrMake<WebSharper.Web.Context, _> MakeSimple httpCtx options

let internal getRemotingHandler (services: IServiceProvider) (t: Type) =
    let service = services.GetService(typedefof<IWebSharperRemotingService<_>>.MakeGenericType([| t |])) 
    match service with
    | :? IWebSharperRemotingService as s -> s.Handler
    | _ -> null
