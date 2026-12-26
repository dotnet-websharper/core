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

namespace WebSharper.Sitelets

open System
open System.Threading.Tasks
open WebSharper

/// Represents server responses to actions. The Page response is special-cased
/// for combinators to have access to it.
[<CompiledName "FSharpContent">]
type Content<'Endpoint> =
    | [<Obsolete "Use Content.Custom">]
      CustomContent of (Context<'Endpoint> -> Http.Response)
    | [<Obsolete "Use Content.Custom">]
      CustomContentAsync of (Context<'Endpoint> -> Async<Http.Response>)

    /// Generates an HTTP response.
    static member ToResponse<'T> : Content<'T> -> Context<'T> -> Async<Http.Response>        

    /// Boxes endpoint type.
    member Box : unit -> Content<obj>

    /// Unboxes endpoint type.
    static member Unbox : Content<obj> -> Content<'T>

    /// Creates a JSON content from the given object.
    static member Json : 'U -> Async<Content<'Endpoint>>

    /// Creates an HTML content.
    static member Page
        : ?Body: #seq<#Web.INode>
        * ?Head: #seq<#Web.INode>
        * ?Title: string
        * ?Doctype: string
        * ?Bundle: string
        -> Async<Content<'Endpoint>>

    /// Creates an HTML content.
    static member Page : Page * ?Bundle: string -> Async<Content<'Endpoint>>

    /// Creates a plain text content.
    static member Text : string * ?encoding: System.Text.Encoding -> Async<Content<'Endpoint>>

    /// Creates a content that serves a file from disk.
    static member File : path: string * ?AllowOutsideRootFolder: bool * ?ContentType: string -> Async<Content<'Endpoint>>

    /// Creates an HTML from a file, embedding a startup action.
    static member PageFromFile : path: string * [<JavaScript; ReflectedDefinition>] init: Quotations.Expr<unit -> unit> -> Async<Content<'Endpoint>>

    /// Creates a content from an object to be handled same as ASP.NET MVC, accepts string, IActionResult and serializable objects.
    static member MvcResult : result: obj -> Async<Content<'Endpoint>>

    /// Creates a custom content.
    static member Custom : Http.Response -> Async<Content<'Endpoint>>

    /// Creates a custom content.
    static member Custom
        : ?Status: Http.Status
        * ?Headers: seq<Http.Header>
        * ?WriteBody: (System.IO.Stream -> unit)
        -> Async<Content<'Endpoint>>
    
    /// Creates a custom content with async response stream writer.
    static member CustomAsync
        : ?Status: Http.Status
        * ?Headers: seq<Http.Header>
        * ?WriteBody: (System.IO.Stream -> Task)
        -> Async<Content<'Endpoint>>

/// A simple counter for generating unique IDs for Controls.
type UniqueIdSource =
    
    new : unit -> UniqueIdSource

    interface IUniqueIdSource

/// Provides combinators for modifying content.
[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module Content =

    /// Creates Content that depends on the Sitelet context.
    val FromContext : (Context<'T> -> Async<Content<'T>>) -> Async<Content<'T>>

    /// Generates an HTTP response.
    val ToResponse<'T> : Content<'T> -> Context<'T> -> Async<Http.Response>

    /// Generates an HTTP response.
    [<Obsolete "Use ToResponse">]
    val ToResponseAsync<'T> : Content<'T> -> Context<'T> -> Async<Http.Response>

    /// Wraps an asynchronous content.
    val FromAsync<'T> : Async<Content<'T>> -> Content<'T>

    /// Generates JSON content from the given object.
    [<Obsolete "Use Content.Json">]
    val JsonContent<'T, 'U> : (Context<'T> -> 'U) -> Content<'T>

    /// Generates JSON content from the given object.
    [<Obsolete "Use Content.Json">]
    val JsonContentAsync<'T, 'U> : (Context<'T> -> Async<'U>) -> Content<'T>

    /// Modify the response of a content. Transforms any
    /// content to 'CustomContent'.
    val MapResponse<'T> : (Http.Response -> Http.Response) -> Async<Content<'T>> -> Async<Content<'T>>

    /// Modify the response of a content. Transforms any
    /// content to 'CustomContent'.
    val MapResponseAsync<'T> : (Http.Response -> Async<Http.Response>) -> Async<Content<'T>> -> Async<Content<'T>>

    /// Add headers to the generated response. Transforms any
    /// content to 'CustomContent'.
    val WithHeaders<'T> : seq<Http.Header> -> Async<Content<'T>> -> Async<Content<'T>>

    /// Add a header to the generated response. Transforms any
    /// content to 'CustomContent'.
    val WithHeader<'T> : name: string -> value: string -> Async<Content<'T>> -> Async<Content<'T>>

    /// Set the Content-Type header.
    val WithContentType<'T> : string -> Async<Content<'T>> -> Async<Content<'T>>

    /// Replace the headers of the generated response. Transforms any
    /// content to 'CustomContent'.
    val SetHeaders<'T> : seq<Http.Header> -> Async<Content<'T>> -> Async<Content<'T>>

    /// Set the status of the generated response.
    /// Transforms any content to 'CustomContent'.
    val SetStatus<'T> : status: Http.Status -> Async<Content<'T>> -> Async<Content<'T>>

    /// Set the body writing function of the generated response.
    /// Transforms any content to 'CustomContent'.
    val SetBody<'T> : writeBody: (System.IO.Stream -> unit) -> Async<Content<'T>> -> Async<Content<'T>>

    /// Redirects permanently (301 Moved Permanently) to a given action.
    val RedirectPermanent<'T> : endpoint: 'T -> Async<Content<'T>>

    /// Redirects permanently (301 Moved Permanently) to a given URL.
    val RedirectPermanentToUrl : url: string -> Async<Content<'T>>

    /// Redirects temporarily (307 Redirect Temporary) to a given action.
    val RedirectTemporary<'T> : endpoint: 'T -> Async<Content<'T>>

    /// Redirects temporarily (307 Redirect Temporary) to a given URL.
    val RedirectTemporaryToUrl : url: string -> Async<Content<'T>>

    /// Constructs a 401 Unauthorized response.
    val Unauthorized<'T> : Async<Content<'T>>

    /// Constructs a 403 Forbidden response.
    val Forbidden<'T> : Async<Content<'T>>

    /// Constructs a 404 Not Found response.
    val NotFound<'T> : Async<Content<'T>>

    /// Constructs a 501 Not Implemented response.
    val NotImplemented<'T> : Async<Content<'T>>

    /// Constructs a 500 Server Error response.
    val ServerError<'T> : Async<Content<'T>>

    /// Constructs a 405 Method Not Allowed response.
    val MethodNotAllowed<'T> : Async<Content<'T>>

    /// Constructs a 200 Ok response with empty body.
    val Ok<'T> : Async<Content<'T>>

    /// Respond to a Cross-Origin checked request.
    val Cors : Cors<'EndPoint>
            -> (CorsAllows -> CorsAllows)
            -> ('EndPoint -> Async<Content<'OuterEndPoint>>)
            -> Async<Content<'OuterEndPoint>>

    /// Responds with 403 Forbidden to requests that may be cross-site request forgeries, see Sitelet.WithCsrfProtection.
    val internal ProtectFromCsrf : allowedOrigins: seq<string> -> content: Content<'T> -> Content<'T>

    /// Compiler will check the `contents` expression for any client-side calls to include in a bundle, `name` should be a constant string specifying the bundle file name without extension.
    /// The runtime will also set the given bundle to use if all required exports are found.
    val Bundle : name: string -> contents: #seq<#WebSharper.Web.INode> -> seq<WebSharper.Web.INode>

    /// Compiler will check the `contents` expression for any client-side calls to include in a bundle, `name` should be a constant string specifying the bundle file name without extension.
    /// At runtime, this has no effect, use it to wrap helper functionality needed in a bundle.
    val BundleScope : name: string -> contents: 'A -> 'A

    /// Compiler will check the `contents` expression for any client-side calls to include in all given bundles, `name` should be an array of constant strings specifying the bundle file names without extension.
    /// At runtime, this has no effect, use it to wrap helper functionality needed in multiple bundles.
    val BundleScopes : names: string[] -> contents: 'A -> 'A

    type RenderedResources =
        {
            Scripts : string
            Styles : string
            Meta : string
        }

        member Item : string -> string with get

[<System.Runtime.CompilerServices.Extension; Sealed>]
type ContextExtensions =

    [<System.Runtime.CompilerServices.Extension>]
    static member GetSeparateResourcesAndScripts
        : this: Web.Context
        * controls: seq<#IRequiresResources>
        -> Content.RenderedResources

    [<System.Runtime.CompilerServices.Extension>]
    static member GetResourcesAndScripts
        : this: Web.Context
        * controls: seq<#IRequiresResources>
        -> string

    [<System.Runtime.CompilerServices.Extension>]
    static member GetResourcesAndScripts
        : this: Web.Context
        * requires: seq<ClientCode>
        -> string

open System.Runtime.InteropServices
open System.Runtime.CompilerServices
open System.Threading.Tasks

[<CompiledName "Content"; Struct; NoEquality; NoComparison; Extension>]
type CSharpContent =

    val private c: Content<obj>

    member AsContent : Content<obj>

    static member FromContent : Content<obj> -> CSharpContent

    /// Creates a JSON content from the given object.
    static member Json<'U>
        : 'U
        -> Task<CSharpContent>

    /// Creates an HTML content.
    static member Page
        : [<Optional>] Body: Web.INode
        * [<Optional>] Head: Web.INode
        * [<Optional>] Title: string
        * [<Optional>] Doctype: string
        * [<Optional>] Bundle: string
        -> Task<CSharpContent>

    /// Creates an HTML content.
    static member Page
        : Page
        -> Task<CSharpContent>

    /// Sets bundle name to use, compiler will check the expression of `contents` to create the bundle, `name` should be a file name without extension.
    static member Bundle
        : name: string 
        * contents: Web.INode
        -> Web.INode

    /// Sets bundle name to use for any expression scope, compiler will check the expression of `contents` to create the bundle, `name` should be a file name without extension.
    static member BundleScope
        : name: string 
        * contents: 'A
        -> 'A

    /// Sets bundle names to use for any expression scope, compiler will check the expression of `contents` to create the bundles, `name` should be a file name without extension.
    static member BundleScopes
        : names: string[] 
        * contents: 'A
        -> 'A

    /// Creates a plain text content.
    static member Text
        : text: string
        * [<Optional>] Encoding: System.Text.Encoding
        -> Task<CSharpContent>

    /// Creates a content that serves a file from disk.
    static member File
        : path: string
        * [<Optional>] AllowOutsideRootFolder: bool
        * [<Optional>] ContentType: string
        -> Task<CSharpContent>

    /// Creates a content from an object to be handled same as ASP.NET MVC, accepts string, IActionResult and serializable objects.
    static member MvcResult 
        : result: obj 
        -> Task<CSharpContent>

    /// Creates a custom content.
    static member Custom
        : Http.Response
        -> Task<CSharpContent>

    /// Creates a custom content.
    static member Custom
        : [<Optional>] Status: Http.Status
        * [<Optional>] Headers: seq<Http.Header>
        * [<Optional>] WriteBody: Action<IO.Stream>
        -> Task<CSharpContent>

    /// Creates a custom content with async stream writer.
    static member CustomAsync
        : [<Optional>] Status: Http.Status
        * [<Optional>] Headers: seq<Http.Header>
        * [<Optional>] WriteBody: Func<IO.Stream, Task>
        -> Task<CSharpContent>

    /// Creates Content that depends on the Sitelet context.
    static member FromContext
        : Func<Context, Task<CSharpContent>>
        -> Task<CSharpContent>

    /// Generates an HTTP response.
    [<Extension>]
    static member ToResponse
        : CSharpContent
        * Context
        -> Task<Http.Response>

    /// Wraps an asynchronous content.
    static member FromTask
        : Task<CSharpContent>
        -> CSharpContent

    /// Modify the response of a content. Transforms any
    /// content to 'CustomContent'.
    [<Extension>]
    static member MapResponse
        : Task<CSharpContent>
        * Func<Http.Response, Http.Response>
        -> Task<CSharpContent>

    /// Modify the response of a content. Transforms any
    /// content to 'CustomContent'.
    [<Extension>]
    static member MapResponseAsync
        : Task<CSharpContent>
        * Func<Http.Response, Task<Http.Response>>
        -> Task<CSharpContent>

    /// Add headers to the generated response. Transforms any
    /// content to 'CustomContent'.
    [<Extension>]
    static member WithHeaders
        : Task<CSharpContent>
        * seq<Http.Header>
        -> Task<CSharpContent>

    /// Add headers to the generated response. Transforms any
    /// content to 'CustomContent'.
    [<Extension>]
    static member WithHeaders
        : Task<CSharpContent>
        * [<ParamArray>] headers: Http.Header[]
        -> Task<CSharpContent>

    /// Add a header to the generated response. Transforms any
    /// content to 'CustomContent'.
    [<Extension>]
    static member WithHeader
        : Task<CSharpContent>
        * name: string
        * value: string
        -> Task<CSharpContent>

    /// Set the Content-Type header.
    [<Extension>]
    static member WithContentType
        : Task<CSharpContent>
        * contentType: string
        -> Task<CSharpContent>

    /// Replace the headers of the generated response. Transforms any
    /// content to 'CustomContent'.
    [<Extension>]
    static member SetHeaders
        : Task<CSharpContent>
        * seq<Http.Header>
        -> Task<CSharpContent>

    /// Replace the headers of the generated response. Transforms any
    /// content to 'CustomContent'.
    [<Extension>]
    static member SetHeaders
        : Task<CSharpContent>
        * [<ParamArray>] headers: Http.Header[]
        -> Task<CSharpContent>

    /// Set the status of the generated response.
    /// Transforms any content to 'CustomContent'.
    [<Extension>]
    static member SetStatus
        : Task<CSharpContent>
        * Http.Status
        -> Task<CSharpContent>

    /// Set the status of the generated response.
    /// Transforms any content to 'CustomContent'.
    [<Extension>]
    static member SetStatus
        : Task<CSharpContent>
        * code: int
        * [<Optional>] message: string
        -> Task<CSharpContent>

    /// Set the body writing function of the generated response.
    /// Transforms any content to 'CustomContent'.
    [<Extension>]
    static member SetBody
        : Task<CSharpContent>
        * Action<IO.Stream>
        -> Task<CSharpContent>

    /// Redirects permanently (301 Moved Permanently) to a given endpoint.
    static member RedirectPermanent
        : obj
        -> Task<CSharpContent>

    /// Redirects permanently (301 Moved Permanently) to a given URL.
    static member RedirectPermanentToUrl
        : string
        -> Task<CSharpContent>

    /// Redirects temporarily (307 Redirect Temporary) to a given endpoint.
    static member RedirectTemporary
        : obj
        -> Task<CSharpContent>

    /// Redirects temporarily (307 Redirect Temporary) to a given URL.
    static member RedirectTemporaryToUrl
        : string
        -> Task<CSharpContent>

    /// Constructs a 401 Unauthorized response.
    static member Unauthorized
        : unit
        -> Task<CSharpContent>

    /// Constructs a 403 Forbidden response.
    static member Forbidden
        : unit
        -> Task<CSharpContent>

    /// Constructs a 404 Not Found response.
    static member NotFound
        : unit
        -> Task<CSharpContent>

    /// Constructs a 500 Server Error response.
    static member ServerError
        : unit
        -> Task<CSharpContent>

    /// Constructs a 405 Method Not Allowed response.
    static member MethodNotAllowed
        : unit
        -> Task<CSharpContent>
