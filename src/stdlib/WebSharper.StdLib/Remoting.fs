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

module WebSharper.Remoting

open WebSharper.JavaScript

module R = WebSharper.Core.Remoting

[<JavaScript>]
let mutable EndPoint = JS.Window.Location.Origin

[<JavaScript>]
let UseHttps() =
    try
        if not (JS.Window.Location.Href.StartsWith "https://") then
            EndPoint <- JS.Window.Location.Origin.Replace("http://", "https://")
            true
        else false
    with _ ->
        // This function is intended to be callable from the top-level in a module,
        // which means that it will be (unnecessarily) called on the server too
        // and throw NotImplementedException. Just silence it.
        false

type Data = string
type Headers = obj
type Url = string

[<JavaScript>]
type IAjaxProvider =
    [<Name "Async">]
    abstract member Async : Url -> Headers -> Data -> (Data -> unit) -> (exn -> unit) -> unit

    [<Name "Sync">]
    abstract member Sync : Url -> Headers -> Data -> Data

/// An IAjaxProvider that can abort its requests, used when a remote call is canceled.
/// With a provider that does not implement this, canceling a remote call only ends it on the client.
[<JavaScript>]
type ICancellableAjaxProvider =
    inherit IAjaxProvider

    /// Same as Async, but returns a function that aborts the request.
    [<Name "AsyncWithAbort">]
    abstract member AsyncWithAbort : Url -> Headers -> Data -> (Data -> unit) -> (exn -> unit) -> (unit -> unit)

[<Direct @"
    var xhr = new XMLHttpRequest();
    xhr.open('POST', $url, $async);
    if ($async == true) {
        xhr.withCredentials = true;
    }
    for (var h in $headers) {
        xhr.setRequestHeader(h, $headers[h]);
    }
    function k() {
        if (xhr.status == 200) {
            $ok(xhr.responseText)
        } else {
            var msg = 'Response status is not 200: ';
            $err(new Error(msg + xhr.status));
        }
    }
    if ('onload' in (xhr as any)) {
        xhr.onload = xhr.onerror = xhr.onabort = k;
    } else {
        xhr.onreadystatechange = function () {
            if (xhr.readyState == 4) {
                k();
            }
        };
    }
    xhr.send($data);
    return () => xhr.abort();
">]
let private ajax (async: bool) (url: Url) (headers: Headers) (data: Data)
    (ok: Data -> unit) (err: exn -> unit) = X<unit -> unit>

type XhrProvider [<JavaScript>] () =
    interface ICancellableAjaxProvider with

        [<JavaScript>]
        member this.AsyncWithAbort url headers data ok err =
            ajax true url headers data ok err

    interface IAjaxProvider with

        [<JavaScript>]
        member this.Async url headers data ok err =
            ajax true url headers data ok err |> ignore

        [<JavaScript>]
        member this.Sync url headers data =
            let res = ref Unchecked.defaultof<_>
            ajax false url headers data
                (fun x -> res := x)
                (fun e -> raise e)
            |> ignore
            !res

[<JavaScript>]
let mutable AjaxProvider = XhrProvider() :> IAjaxProvider

[<JavaScript>]
let private makeHeaders(headers: (string * string) []) =
    Array.append headers [|"content-type", "application/json"|]
    |> Array.distinctBy fst
    |> Array.map (fun (a,b) -> a => b)
    |> New
    

[<Inline>]
let private makePayload (data: obj []) =
    Json.Stringify data

[<JavaScript>]
type IRemotingProvider =
    [<Name "Sync">]
    abstract member Sync : string -> obj[] -> obj
    [<Name "Async">]
    abstract member Async : string -> obj[] -> Async<obj>
    [<Name "Task">]
    abstract member Task : string -> obj[] -> System.Threading.Tasks.Task<obj>
    [<Name "Send">]
    abstract member Send : string -> obj[] -> unit

[<JavaScript>]
[<Name "WebSharper.Remoting.AjaxRemotingProvider">]
type AjaxRemotingProvider() =
    abstract EndPoint : string
    override this.EndPoint = EndPoint

    abstract Headers : (string * string) []
    override this.Headers = [||]

    abstract AsyncBase : string * obj[] -> Async<obj> 
    override this.AsyncBase(m, data) = 
        async {
            let headers = makeHeaders this.Headers
            let payload = makePayload data
            let! token = Async.CancellationToken
            let! data =
                Async.FromContinuations (fun (ok, err, cc) ->
                    let waiting = ref true
                    let abort = ref ignore
                    let reg =
                        token.Register(fun () ->
                            if !waiting then
                                waiting := false
                                abort.Value()
                                cc (new System.OperationCanceledException(token))
                        )
                    let ok (x: Data) = 
                        if !waiting then
                            waiting := false
                            reg.Dispose()
                            ok x
                    let err (e: exn) =
                        if !waiting then
                            waiting := false
                            reg.Dispose()
                            err e
                    let url = this.EndPoint + "/" + m
                    match AjaxProvider with
                    | :? ICancellableAjaxProvider as p ->
                        abort.Value <- p.AsyncWithAbort url headers payload ok err
                    | p ->
                        p.Async url headers payload ok err)
            return Json.Parse data
        }

    interface IRemotingProvider with
        member this.Sync m data : obj =
            let data = AjaxProvider.Sync (this.EndPoint + "/" + m) (makeHeaders(this.Headers)) (makePayload data)
            Json.Parse data

        member this.Async m data : Async<obj> =
            this.AsyncBase(m, data)

        member this.Task m data : System.Threading.Tasks.Task<obj> =
            this.AsyncBase(m, data) |> Async.StartAsTask   

        member this.Send m data =
            Async.Start (Async.Ignore (this.AsyncBase(m, data)))

/// Calls a remote method returning a Task, canceled by the given token.
/// The compiler uses this for remote methods with a CancellationToken as the last parameter.
/// It starts the Async of the remoting provider, not its Task, which has no way to get the token.
[<JavaScript>]
let TaskWithCancellation (provider: IRemotingProvider, m: string, data: obj[], token: System.Threading.CancellationToken)
    : System.Threading.Tasks.Task<obj> =
    Async.StartAsTask(provider.Async m data, cancellationToken = token)
