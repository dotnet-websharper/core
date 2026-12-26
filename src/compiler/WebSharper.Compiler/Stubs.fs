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

module WebSharper.Compiler.Stubs

open WebSharper.Core.AST
open AttributeReader

let GetSimpleTypeName (tdef: TypeDefinition) =
    let n = tdef.Value.FullName.Split('.', '+') |> Array.last
    n.Split('`').[0]

/// The arguments of the JavaScript call. An F# option is passed as its value or undefined,
/// the items of a ParamArray are separate arguments.
let private getArgs firstHole hasParamArray (parameters: Type list) =
    let last = List.length parameters - 1
    parameters |> List.mapi (fun i arg ->
        let hole = Hole (firstHole + i)
        match arg with
        | Type.ConcreteType ct when ct.Entity = WebSharper.Core.AST.Definitions.FSharpOption ->
            Expression.Conditional(hole, ItemGet(hole, Expression.Value <| Literal.String "$0", Purity.Pure), Expression.Undefined)
        | Type.ArrayType _ when hasParamArray && i = last ->
            Spread hole
        | _ ->
            hole
    )

let GetMethodInline asmName (tAnnot: TypeAnnotation) (mAnnot: MemberAnnotation) isModuleValue isInstance hasParamArray (tdef: TypeDefinition) (mdef: Method) =
    let mutable error = None
    let mname, isGet, isSet =
        let mname = mdef.Value.MethodName
        if mname.Length < 4 then
            mname, false, false
        else
            match mname.Substring(0, 4) with
            | "get_" -> mname.Substring(4), true, false
            | "set_" -> mname.Substring(4), false, true
            | _ -> mname, false, false
    if isInstance then                                 
        let item =
            match mAnnot.Name with
            | Some n -> n 
            | _ -> mname
            |> String |> Value
        if isGet then
            if List.length mdef.Value.Parameters <> 0 then
                error <- Some "Stub property cannot take arguments"
            ItemGet(Hole 0, item, NoSideEffect)    
        elif isSet then
            if List.length mdef.Value.Parameters <> 1 then
                error <- Some "Stub property cannot take arguments"
            let arg =
                if mdef.Value.Parameters.Head.TypeDefinition = WebSharper.Core.AST.Definitions.FSharpOption then
                    Expression.Conditional(Hole 1, ItemGet(Hole 1, Expression.Value <| Literal.String "$0", Purity.Pure), Expression.Undefined)
                else
                    Hole 1
            ItemSet(Hole 0, item, arg)
        else
            Appl(ItemGet(Hole 0, item, Pure), getArgs 1 hasParamArray mdef.Value.Parameters, NonPure, None)
    else
        let useAddress f =
            match mAnnot.Import with
            | Some i ->
                Address.Import asmName i |> f
            | _ ->
                let n = 
                    match mAnnot.Name with
                    | Some n -> n
                    | _ -> mname
                let p = n.Split('.')
                match p with
                | [||] -> 
                    error <- Some "Empty string not allowed as name for member"
                    errorPlaceholder
                | [| n |] -> 
                    match tAnnot.Import with
                    | Some i ->
                        (Address.Import asmName i).Sub(n) |> f
                    | _ ->
                        match tAnnot.Name with
                        | Some cn ->
                            Address.LibAddr ((cn.Split('.') |> List.ofArray) @ [ n ]) |> f
                        | _ ->
                            Address.LibAddr ([ GetSimpleTypeName tdef; n ]) |> f
                | _ ->
                    Address.LibAddr (p |> List.ofArray) |> f
        if isGet || isModuleValue then
            useAddress GlobalAccess            
        elif isSet then
            useAddress (fun a -> GlobalAccessSet(a, Hole 0))   
        else 
            useAddress (fun a ->
                let length = if hasParamArray then None else Some mdef.Value.Parameters.Length
                Appl(GlobalAccess a, getArgs 0 hasParamArray mdef.Value.Parameters, NonPure, length)
            )
    , error

let GetConstructorInline asmName (tAnnot: TypeAnnotation) (mAnnot: MemberAnnotation) hasParamArray (tdef: TypeDefinition) (cdef: Constructor) =
    let args = getArgs 0 hasParamArray cdef.Value.CtorParameters
    match mAnnot.Import |> Option.orElse tAnnot.Import with
    | Some i ->
        let f = GlobalAccess (Address.Import asmName i)
        New(f, [], args)           
    | _ ->
        let a =
            match mAnnot.Name with
            | Some a -> a.Split('.') |> List.ofArray
            | _ -> 
                match tAnnot.Name with
                | Some a -> a.Split('.') |> List.ofArray
                | _ ->
                    [ GetSimpleTypeName tdef ]
        match a with
        | [] -> 
            Object []
        | _ ->
            let f = if a.IsEmpty then errorPlaceholder else Global a
            New(f, [], args)
