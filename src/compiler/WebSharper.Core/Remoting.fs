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

module WebSharper.Core.Remoting

open System
open System.Collections.Generic
open System.Reflection
open System.Threading
open System.Threading.Tasks
open System.Collections.Concurrent

module FI = FastInvoke
module J = WebSharper.Core.Json
module M = WebSharper.Core.Metadata

type FST = Reflection.FSharpType
type FSV = Reflection.FSharpValue
type Headers = string -> option<string>

type IAsyncAdapter =
    abstract member Box : obj -> Async<obj>

exception InvalidAsyncException

[<Sealed>]
type AsyncAdapter<'T>() =
    interface IAsyncAdapter with
        member this.Box(x: obj) : Async<obj> =
            match x with
            | :? Async<'T> as a ->
                async {
                    let! x = a
                    return box x
                }
            | _ ->
                raise InvalidAsyncException

[<Sealed>]
type TaskAdapter<'T>() =
    interface IAsyncAdapter with
        member this.Box(x: obj) : Async<obj> =
            match x with
            | :? Task<'T> as a ->
                async {
                    let! x = Async.AwaitTask a
                    return box x
                }
            | _ ->
                raise InvalidAsyncException

/// The argument types of a curried F# function type, which is the type of a remote record field, and its result type.
let rec getFunctionElements (t: Type) =
    if FST.IsFunction t then
        let arg, ret = FST.GetFunctionElements t
        let args, res = getFunctionElements ret
        arg :: args, res
    else
        [], t

let getResultEncoder (jP: J.Provider) (m: MethodInfo) =
    let _, t = getFunctionElements m.ReturnType
    let tD = if t.IsGenericType then t.GetGenericTypeDefinition() else t
    if t.IsGenericType && tD = typedefof<Async<_>> then
        let eT = t.GetGenericArguments().[0]
        let aa =
            typedefof<AsyncAdapter<_>>.MakeGenericType(eT)
            |> Activator.CreateInstance :?> IAsyncAdapter
        let enc = jP.GetEncoder eT
        fun (x: obj) ->
            async {
                let! x = aa.Box x
                return enc.Encode x
            }
    elif t.IsGenericType && tD = typedefof<Task<_>> then
        let eT = t.GetGenericArguments().[0]
        let aa =
            typedefof<TaskAdapter<_>>.MakeGenericType(eT)
            |> Activator.CreateInstance :?> IAsyncAdapter
        let enc = jP.GetEncoder eT
        fun (x: obj) ->
            async {
                let! x = aa.Box x
                return enc.Encode x
            }
    elif tD = typeof<Task> then
        fun (x: obj) ->
            let enc = jP.GetEncoder<unit>()
            async {
                let! x = Async.AwaitIAsyncResult (unbox<Task> x)
                return enc.Encode ()
            }
    elif t = typeof<Void> || t = typeof<unit> then
        let enc = jP.GetEncoder typeof<unit>
        fun (x: obj) ->
            enc.Encode null
            |> async.Return
    else
        let enc = jP.GetEncoder t
        fun (x: obj) ->
            enc.Encode x
            |> async.Return

type Response =
    {
        Content : string
        ContentType : string
    }

type Request =
    {
        Path : string
        Body : string
        Method : string
        Headers : Headers
    }

/// Creates the argument array for the method from the arguments in the request and the cancellation token of the request.
let getParameterDecoder (jP: J.Provider) (m: MethodInfo) =
    let fieldParameters, returnType = getFunctionElements m.ReturnType
    let parameters =
        match m.GetParameters() with
        | [||] -> Array.ofList fieldParameters
        | par -> par |> Array.map (fun p -> p.ParameterType)
    // The client does not send the last CancellationToken of a method returning Task, it gets the token of the request
    let takesCancellationToken =
        parameters.Length > 0
        && Array.last parameters = typeof<CancellationToken>
        && typeof<Task>.IsAssignableFrom returnType
    let decoders =
        if takesCancellationToken then Array.sub parameters 0 (parameters.Length - 1) else parameters
        |> Array.map (fun t -> jP.GetDecoder t)
    let decode =
        match decoders with
        | [||] ->
            fun _ -> [||]
        | [| decoder |] ->
            fun x ->
                match x with
                | J.Array [j] -> [| decoder.Decode j |]
                // the argument of a remote record field of type unit -> 'T is not sent
                | J.Array [] when not fieldParameters.IsEmpty -> [| null |]
                | _ -> failwith "RPC parameter not received a single element array"
        | _ ->
            fun x ->
                match x with
                | J.Array a -> Array.map2 (fun (d: J.Decoder) i -> d.Decode i) decoders (Array.ofList a)
                | _ -> failwith "RPC parameters not received as an array"
    fun (ct: CancellationToken) x ->
        if takesCancellationToken then Array.append (decode x) [| box ct |] else decode x

exception InvalidHandlerException of Type

let staticHandlers = Dictionary<System.Type, obj>()

let AddHandler (t: System.Type) (h: obj) =
    staticHandlers.[t] <- h

let toConverter (jP: J.Provider) (handlers: Func<System.Type, obj>) (m: MethodInfo) =
    let enc = getResultEncoder jP m
    let dec = getParameterDecoder jP m
    let run = FI.Compile m
    if m.IsStatic then
        fun ct j ->
            let v = dec ct j
            run.InvokeN(v) |> enc
    else
        // Methods applying the function in a remote record field to its arguments one by one
        let fieldInvokers =
            let rec get (t: Type) =
                if FST.IsFunction t then
                    t.GetMethod("Invoke") :: get (snd (FST.GetFunctionElements t))
                else []
            get m.ReturnType |> Array.ofList
        fun ct j ->
            let t = m.DeclaringType
            let h =
                match handlers.Invoke t with
                | null -> 
                    match staticHandlers.TryGetValue t with
                    | _, h -> h
                | h -> h
            match h with
            | null -> 
                raise (InvalidHandlerException t)
            | inst ->
                let args = dec ct j
                if fieldInvokers.Length > 0 then
                    (run.Invoke1(inst), fieldInvokers, args)
                    |||> Array.fold2 (fun f invoker arg -> invoker.Invoke(f, [| arg |]))
                    |> enc
                else
                    let ps = Array.zeroCreate (args.Length + 1)
                    for i in 1 .. args.Length do
                        ps.[i] <- args.[i - 1]
                    ps.[0] <- inst
                    run.InvokeN(ps) |> enc

exception RemotingException of message: string with
    override this.Message = this.message

[<Sealed>]
type Server(info: M.Info, jP, handlers: Func<System.Type, obj>) =
    let remotePaths = info.RemoteMethods
    let d = ConcurrentDictionary()
    let tryGetAnonRecordFields typ =
        match info.Classes.TryGetValue typ with
        | true, (_, M.FSharpAnonRecordInfo fields, _) -> Some fields
        | _ -> None
    let runtimeAnonRecordFields = ConcurrentDictionary<AST.TypeDefinition, string list option>()
    let tryGetRuntimeAnonRecordFields (typ: System.Type) =
        let typ =
            if typ.IsGenericType then typ.GetGenericTypeDefinition()
            else typ
        if isNull typ.FullName || not (typ.FullName.StartsWith("<>f__AnonymousType", StringComparison.Ordinal)) then
            None
        else
            typ.GetProperties(BindingFlags.Instance ||| BindingFlags.Public)
            |> Seq.filter (fun p -> p.GetIndexParameters().Length = 0)
            |> Seq.map (fun p -> p.Name)
            |> Seq.sort
            |> List.ofSeq
            |> function
                | [] -> None
                | fields -> Some fields
    let tryGetAnonRecordFieldsForMatch typ =
        match tryGetAnonRecordFields typ with
        | Some _ as fields -> fields
        | None ->
            runtimeAnonRecordFields.GetOrAdd(typ, fun typ ->
                try
                    AST.Reflection.LoadTypeDefinition typ
                    |> tryGetRuntimeAnonRecordFields
                with _ ->
                    None
            )
    let methodMatches (expected: AST.Method) =
        let methodNeedsAnonRecordShapeLookup =
            lazy (AST.ASTHelpers.MethodHasAnonRecord tryGetAnonRecordFieldsForMatch expected)
        fun (candidate: MethodInfo) ->
            let candidate = AST.Reflection.ReadMethod candidate
            expected = candidate
            || (
                methodNeedsAnonRecordShapeLookup.Value
                && AST.ASTHelpers.MethodMatchesAnonRecordShape tryGetAnonRecordFieldsForMatch expected candidate
            )
    let loadMethod td (m: AST.Method) =
        let methodInfos = (AST.Reflection.LoadTypeDefinition td).GetMethods(AST.Reflection.AllMethodsFlags)
        try
            methodInfos
            |> Seq.find (methodMatches m)
        with _ ->
            failwithf "Could not load method %O candidates: %A" m.Value (methodInfos |> Seq.choose (fun c ->
                let cm = AST.Reflection.ReadMethod c
                if cm.Value.MethodName = m.Value.MethodName then Some (string cm.Value) else None
            ) |> Array.ofSeq)
    let getConverter (td, m) =
        toConverter jP handlers (loadMethod td m)
    let getCachedConverter p =
        match remotePaths.TryFind p with
        | None ->
            raise (RemotingException ("Remote method not found: " + p))
        | Some tdm ->
            d.GetOrAdd(tdm, valueFactory = Func<_,_>(getConverter))

    member this.IsRemotingRequest (path: string) =
        fst <| remotePaths.TryGetValue (path.TrimStart('/'))

    member this.HandleRequest(req: Request) =
        let args = 
            match req.Method with
            | "GET" -> J.Array []
            | _ -> J.Parse req.Body
        let conv = getCachedConverter (req.Path.Trim('/'))
        async {
            // The host starts this with a token that is canceled when the client closes the request.
            // An Async remote method runs with it too, one that returns a Task can take it as its last argument.
            let! ct = Async.CancellationToken
            let! x = conv ct args
            let r = J.Stringify x
            return {
                ContentType = "application/json"
                Content = r
            }
        }

    member this.JsonProvider = jP

    static member Create info jP handlers = Server(info, jP, handlers)
