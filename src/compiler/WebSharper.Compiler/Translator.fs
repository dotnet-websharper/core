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

// Main translation module from .NET forms to JavaScript
module WebSharper.Compiler.Translator
 
open WebSharper
open WebSharper.Core
open WebSharper.Core.AST
open WebSharper.Compiler
open System.Collections.Generic

module M = WebSharper.Core.Metadata
module I = WebSharper.Core.AST.IgnoreSourcePos

/// Debug-only checker for invalid forms after transformation to have localized error.
/// Otherwise error is thrown when writing to JavaScript after packaging.
/// Collects the variables that are declared (as parameters, with declarations, in loops or catch clauses)
type CollectDeclaredIds() =
    inherit Visitor()

    let declared = System.Collections.Generic.HashSet<Id>()

    member this.Declared = declared

    // uses of variables, every other place of an Id declares it
    override this.VisitVar(_) = ()
    override this.VisitVarSet(_, e) = this.VisitExpression e
    override this.VisitId(i) = declared.Add i |> ignore

type CheckNoInvalidJSForms(comp: Compilation, isInline, name, declared: System.Collections.Generic.HashSet<Id>) as this =
    inherit TransformerWithSourcePos(comp)

    let invalidForm f = 
        this.Error("Invalid form after JavaScript translation in " + name() + ": " + f)

    /// A variable that is read or assigned but not declared, this is a compiler bug
    /// that would be a ReferenceError when the code runs
    let isUndeclared (v: Id) =
        not isInline && not v.HasStrongName && not (declared.Contains v) && not (comp.VarFieldIds.Contains v)

    let undeclared (v: Id) =
        this.Error(sprintf "Variable '%s' is used but not declared in %s, this is a WebSharper compiler bug" (defaultArg v.Name "_") (name()))

    let mutable insideLoop = false
    let mutable insideAsync = false
    let mutable nextFunctionIsAsync = false

    override this.TransformVar v =
        if isUndeclared v then undeclared v else base.TransformVar v

    override this.TransformVarSet(v, e) =
        if isUndeclared v then undeclared v else base.TransformVarSet(v, e)

    override this.TransformMutatingUnary(op, e) =
        match IgnoreExprSourcePos e with
        | Var v when isUndeclared v -> undeclared v
        | _ -> base.TransformMutatingUnary(op, e)

    override this.TransformMutatingBinary(a, op, b) =
        match IgnoreExprSourcePos a with
        | Var v when isUndeclared v -> undeclared v
        | _ -> base.TransformMutatingBinary(a, op, b)


    //override this.TransformSelf () = invalidForm "Self"
    //override this.TransformBase () = invalidForm "Base"
    override this.TransformHole a = if isInline then base.TransformHole(a) else invalidForm "Hole"
    override this.TransformFieldGet (_,_,_) = invalidForm "FieldGet"
    override this.TransformFieldSet (_,_,_,_) = invalidForm "FieldSet"
    override this.TransformLet (a, b, c) = if isInline then base.TransformLet(a, b, c) else invalidForm "Let" 
    override this.TransformLetRec (a, b) = if isInline then base.TransformLetRec(a, b) else invalidForm "LetRec"
    override this.TransformStatementExpr (a, b) = if isInline then base.TransformStatementExpr(a, b) else invalidForm "StatementExpr"
    override this.TransformAwait a = if insideAsync then base.TransformAwait a else this.Error("`await` is used outside of an async function in " + name())
    override this.TransformNamedParameter (_,_) = invalidForm "NamedParameter"
    override this.TransformRefOrOutParameter _ = invalidForm "RefOrOutParamete"
    override this.TransformCtor (_, _, _) = invalidForm "Ctor"
    override this.TransformCoalesce (_,_,_) = invalidForm "Coalesce"
    override this.TransformTypeCheck (_,_) = invalidForm "TypeCheck"
    override this.TransformCall (_, _, _, _) = invalidForm "Call"
    override this.TransformObjectExpr (_, _, _) = invalidForm "ObjectExpr"
    override this.TransformGoto _ = invalidForm "Goto" |> ExprStatement
    override this.TransformContinuation (_,_) = invalidForm "Continuation" |> ExprStatement
    override this.TransformYield _ = invalidForm "Yield" |> ExprStatement
    override this.TransformDoNotReturn () = if isInline then DoNotReturn else invalidForm "DoNotReturn" |> ExprStatement
    override this.TransformCoerce (a, b, c) = if isInline then base.TransformCoerce(a, b, c) else invalidForm "Coerce"

    override this.TransformFuncWithKind(k, f) =
        nextFunctionIsAsync <- (k = FuncKind.Async || k = FuncKind.AsyncGenerator)
        base.TransformFuncWithKind(k, f)

    override this.TransformFunction(a, arr, ret, b) =
        let l = insideLoop
        let ia = insideAsync
        insideLoop <- false
        insideAsync <- nextFunctionIsAsync
        nextFunctionIsAsync <- false
        let res = base.TransformFunction(a, arr, ret, b)
        insideLoop <- l
        insideAsync <- ia
        res

    override this.TransformFuncDeclaration(a, b, c, d, e) =
        let l = insideLoop                             
        let ia = insideAsync
        insideLoop <- false
        insideAsync <- false
        let res = base.TransformFuncDeclaration(a, b, c, d, e)
        insideLoop <- l
        insideAsync <- ia
        res

    override this.TransformClassMethod(info, a, b, c, d, e) =
        let l = insideLoop
        let ia = insideAsync
        insideLoop <- false
        insideAsync <- (info.FuncKind = FuncKind.Async || info.FuncKind = FuncKind.AsyncGenerator)
        let res = base.TransformClassMethod(info, a, b, c, d, e)
        insideLoop <- l
        insideAsync <- ia
        res

    override this.TransformClassConstructor(a, b, c, d, e) =
        let l = insideLoop
        let ia = insideAsync
        insideLoop <- false
        insideAsync <- false
        let res = base.TransformClassConstructor(a, b, c, d, e)
        insideLoop <- l
        insideAsync <- ia
        res

    override this.TransformClassStatic(a) =
        let l = insideLoop
        let ia = insideAsync
        insideLoop <- false
        insideAsync <- false
        let res = base.TransformClassStatic(a)
        insideLoop <- l
        insideAsync <- ia
        res

    override this.TransformFor(a, b, c, d) =
        let l = insideLoop
        insideLoop <- true
        let res = base.TransformFor(a, b, c, d)
        insideLoop <- l
        res

    override this.TransformForIn(a, b, c) =
        let l = insideLoop
        insideLoop <- true
        let res = base.TransformForIn(a, b, c)
        insideLoop <- l
        res

    override this.TransformForOf(a, b, c, d) =
        let l = insideLoop
        insideLoop <- true
        let res = base.TransformForOf(a, b, c, d)
        insideLoop <- l
        res

    override this.TransformWhile(a, b) =
        let l = insideLoop
        insideLoop <- true
        let res = base.TransformWhile(a, b)
        insideLoop <- l
        res

    override this.TransformDoWhile(a, b) =
        let l = insideLoop
        insideLoop <- true
        let res = base.TransformDoWhile(a, b)
        insideLoop <- l
        res

    override this.TransformSwitch(a, b) =
        let l = insideLoop
        insideLoop <- true
        let res = base.TransformSwitch(a, b)
        insideLoop <- l
        res

    override this.TransformBreak a = 
        if Option.isNone a && not insideLoop then
            invalidForm "Break outside of loop" |> ExprStatement
        else Break a

    override this.TransformContinue a = 
        if Option.isNone a && not insideLoop then
            invalidForm "Continue outside of loop" |> ExprStatement
        else Continue a
    
type RemoveLets(closureMutated) =
    inherit Transformer()

    let removeLets = removeLetsWith closureMutated

    override this.TransformExpression (a) =
        base.TransformExpression(removeLets a)
    //override this.TransformLet(a, b, c) =
    //    base.TransformLet(a, b, c) |> removeLets

type RuntimeCleaner(forced) =
    inherit Transformer()
    
    override this.TransformExpression (a) =
        base.TransformExpression(Optimizations.cleanRuntime forced a)

let private runtimeCleaner = RuntimeCleaner(false)
let private runtimeCleanerForced = RuntimeCleaner(true)

type Breaker(isInline, closureMutated) =
    inherit Transformer()

    let optimizer = Optimizer(closureMutated)

    override this.TransformStatement (a) =
#if DEBUG
        if logTransformations then
            printfn "breaker start: %s" (Debug.PrintStatement a)
#endif
        let opt = a |> optimizer.TransformStatement
        let res = if isInline then opt else BreakStatement opt
#if DEBUG
        if logTransformations then
            printfn "breaker result: %s" (Debug.PrintStatement res)
#endif
        res

type CollectEmptyVars() =
    inherit Visitor()

    let emptyVars = HashSet()

    member this.EmptyVars = emptyVars

    override this.VisitVarDeclaration(v, e) =
        if Option.isNone v.Name then
            emptyVars.Add v |> ignore
        this.VisitExpression e

    override this.VisitId(v) =
        emptyVars.Remove v |> ignore

type RemoveEmptyVars(emptyVars: HashSet<Id>) =
    inherit Transformer()

    override this.TransformVarDeclaration(v, e) =
        if emptyVars.Contains(v) then
            ExprStatement(this.TransformExpression(e))
        else
            VarDeclaration(v, this.TransformExpression(e))

let removeEmptyVarsExpr (e: Expression) =
    let c = CollectEmptyVars()
    c.VisitExpression(e)
    if c.EmptyVars.Count > 0 then
        RemoveEmptyVars(c.EmptyVars).TransformExpression(e) 
    else 
        e

let removeEmptyVarsSt (s: Statement) =
    let c = CollectEmptyVars()
    c.VisitStatement(s)
    if c.EmptyVars.Count > 0 then
        RemoveEmptyVars(c.EmptyVars).TransformStatement(s)    
    else
        s

//type CollectCurried() =
//    inherit Transformer()

//    override this.TransformFunction(args, arr, ret, body) =
//        match Function(args, arr, ret, body) with
//        | CurriedFunction(a, ret, b) ->
//            let trFunc, moreArgs, n =
//                match b with
//                | I.Return (I.Application (f, ar, { KnownLength = Some _ })) ->
//                    let moreArgsLength = ar.Length - a.Length
//                    if moreArgsLength >= 0 then
//                        let moreArgs, lastArgs = ar |> List.splitAt moreArgsLength
//                        if sameVars a lastArgs && VarsNotUsed(args).Get(Sequential moreArgs) then
//                            this.TransformExpression f, moreArgs, ar.Length
//                        else base.TransformFunction(a, true, ret, b), [], a.Length
//                    else base.TransformFunction(a, true, ret, b), [], a.Length
//                | _ -> base.TransformFunction(a, true, ret, b), [], a.Length
//            if n = 2 then
//                base.TransformFunction(args, true, ret, body)    
//            elif n < 4 || moreArgs.Length = 0 then
//                let curr =
//                    match n with
//                    | 2 -> JSRuntime.Curried2 trFunc 
//                    | 3 -> JSRuntime.Curried3 trFunc 
//                    | _ -> JSRuntime.Curried trFunc n
//                List.fold (fun f x -> Appl(f, [this.TransformExpression x], NonPure, Some 1)) curr moreArgs
//            else
//                JSRuntime.CurriedA trFunc (n - moreArgs.Length) (NewArray moreArgs)
                
//        | SimpleFunction f ->
//            f
//        | _ -> base.TransformFunction(args, arr, ret, body)   
   
//let collectCurriedTr = CollectCurried() 

//let collectCurried isCtor body =
//    // do not optimize away top function if it is a constructor
//    // function identity is important for Runtime.Ctor
//    if isCtor then
//        match body with
//        | Function(args, arr, ret, cbody) ->
//            Function (args, arr, ret, collectCurriedTr.TransformStatement cbody)
//        | _ ->
//            collectCurriedTr.TransformExpression body
//    else   
//        collectCurriedTr.TransformExpression body
    
let private delegateType, delegateRemove =
    match <@ System.Delegate.Remove(null, null) @> with
    | FSharp.Quotations.Patterns.Call (_, mi, _) ->
        Reflection.ReadTypeDefinition mi.DeclaringType,
        Reflection.ReadMethod mi
    | _ -> failwith "Expecting a Call pattern"

let private getItem n x = ItemGet(x, Value (String n), Pure)
let private getIndex n x = ItemGet(x, Value (Int n), Pure)

let private getItemNP n x = ItemGet(x, Value (String n), NonPure)

/// The value stored in an optional field for an option or voption of type `t`, undefined for None and ValueNone
let private optionalFieldValue (t: Type) value =
    let id = Id.New(mut = false)
    let hasValue =
        match t with
        | ConcreteType ct when ct.Entity = Definitions.FSharpValueOption -> getItem "$" (Var id)
        | _ -> Var id
    // the cast: a truthiness check does not narrow a ValueOption for TypeScript
    Let(id, value, Conditional(hasValue, getItem "$0" (Cast(TSType.Any, Var id)), Undefined))

let private getItemRO n isReadonly x =
    if isReadonly then
        getItem n x
    else
        ItemGet(x, Value (String n), NoSideEffect)

let private getIndexRO n isReadonly x =
    if isReadonly then
        getIndex n x
    else
        ItemGet(x, Value (Int n), NoSideEffect)

type GenericInlineResolver (generics, tsGenerics) =
    inherit Transformer()

    let gs = Array.ofSeq generics 

    let subs (t: Type) = t.SubstituteGenerics(gs)

    let subt (t: TSType) = t.SubstituteGenerics(tsGenerics)

    /// Types can be TypeScript types, from annotations in inline JavaScript
    let subsAny (t: Type) =
        match t with
        | TSType ts -> TSType (subt ts)
        | _ -> subs t

    override this.TransformId var =
        match var.TSType with
        | Some ts -> var.ToTSType(fun _ -> subt ts)
        | _ -> var.SubstituteGenerics(gs)

    override this.TransformCall (thisObj, typ, meth, args) =
        Call (
            thisObj |> Option.map this.TransformExpression, 
            Generic typ.Entity (typ.Generics |> List.map subs),
            Generic meth.Entity (meth.Generics |> List.map subs), 
            args |> List.map this.TransformExpression
        )
        
    override this.TransformCtor(typ, ctor, args) =
        Ctor (
            Generic typ.Entity (typ.Generics |> List.map subs),
            ctor, 
            args |> List.map this.TransformExpression
        )

    override this.TransformNew(e, ts, args) =
        New (
            this.TransformExpression e,
            ts |> List.map subt,
            args |> List.map this.TransformExpression
        )

    override this.TransformTraitCall(thisObj, typs, meth, args) =
        TraitCall (
            thisObj |> Option.map this.TransformExpression, 
            typs |> List.map subs,
            Generic (Method (meth.Entity.Value.SubstituteResolvedGenerics(gs))) (meth.Generics |> List.map subs), 
            args |> List.map this.TransformExpression
        )

    override this.TransformTypeCheck(expr, typ) =
        TypeCheck (
            expr |> this.TransformExpression,
            typ |> subs
        )

    override this.TransformCoalesce(expr, typ, onNullExpr) =
        Coalesce (
            expr |> this.TransformExpression,
            typ |> subs, 
            onNullExpr |> this.TransformExpression
        )

    override this.TransformCoerce(expr, fromTyp, toTyp) =
        Coerce (
            expr |> this.TransformExpression,
            fromTyp |> subs, 
            toTyp |> subs
        )

    override this.TransformApplication(func, args, info) =
        Application(
            func |> this.TransformExpression,
            args |> List.map this.TransformExpression,
            { info with
                Params = info.Params |> List.map subt
            }
        )

    override this.TransformCast(typ, expr) =
        Cast(
            typ.SubstituteGenerics(tsGenerics),
            expr |> this.TransformExpression
        )

    override this.TransformFunction(args, arr, ret, body) =
        Function(
            args |> List.map this.TransformId, 
            arr,
            ret |> Option.map subsAny, 
            body |> this.TransformStatement
        )

let private wsEnumerableArray =
    NonGeneric <| TypeDefinition {
        Assembly = "WebSharper.StdLib"
        FullName = "WebSharper.Enumerator+EnumerableArray`1"
    }

let private wsEnumerableArrayCtor = 
    Constructor {
        CtorParameters = [ ArrayType (TypeParameter 0, 1) ]
    }

let private wsEnumerableString =
     NonGeneric <| TypeDefinition {
        Assembly = "WebSharper.StdLib"
        FullName = "WebSharper.Enumerator+EnumerableString"
    }

let private wsEnumerableStringCtor =
    Constructor {
        CtorParameters = [ NonGenericType Definitions.String ]
    }

type TypeCheckKind =
    | TypeOf of string
    | IsInteger
    | InstanceOf of Address
    | IsDecimal
    | IsList
    | IsNull
    | PlainObject of bool
    | OtherTypeCheck
    | Union of list<TypeCheckKind>

let rec tryGetTypeCheck expr kind =
    match kind with
    | TypeOf t ->
        Binary (
            Unary(UnaryOperator.typeof, expr),
            BinaryOperator.``==``,
            Value (String t)
        ) |> Some
    | IsInteger ->
        // integral types: a non-integer number (1.5) is a double, not an int
        Appl(ItemGet(Global [ "Number" ], Value (String "isInteger"), Pure), [ expr ], Pure, Some 1) |> Some
    | InstanceOf a ->
        Binary(expr, BinaryOperator.instanceof, GlobalAccess a) |> Some
    | IsDecimal ->
        // the decimals of WebSharper.MathJS.Extensions are decimal.js objects, recognized by a method like in Unchecked
        let v = Id.New(mut = false)
        let comparedTo = ItemGet(Cast(TSType.Any, Var v), Value (String "comparedTo"), Pure)
        Let(v, expr,
            (Var v ^!= Value Null) ^&& (Unary(UnaryOperator.typeof, comparedTo) ^== Value (String "function"))) |> Some
    | IsList ->
        // a List<T> is an array marked by the runtime as resizable
        let v = Id.New(mut = false)
        Let(v, expr,
            Binary(Var v, BinaryOperator.instanceof, GlobalAccess (Address.Lib "Array"))
            ^&& (ItemGet(Cast(TSType.Any, Var v), Value (String "resizable"), Pure) ^=== Value (Bool true))) |> Some
    | IsNull ->
        Binary(expr, BinaryOperator.``===``, Value Null) |> Some
    | Union ts ->
        let x = Id.New(mut = false)
        let v = Var x
        let cases = ts |> List.map (tryGetTypeCheck v)   
        if cases |> List.forall Option.isSome then
            Let(x, expr, cases |> List.map Option.get |> List.reduce (^||)) |> Some
        else None
    | _ ->
        None

//let objectCreate = ItemGet(GlobalAccess (Address.Lib "Object"), Value (String "create"), Pure)

/// The functions of Runtime.js that call the members of a .NET sequence
let private runtimeEnumeration = HashSet (Seq.map Address.Runtime [ "Iter"; "Each"; "EnumerableOf"; "AsIterable" ])

type DefaultToUndefined() =
    inherit Transformer()
    
    override this.TransformCall(thisObj, typ, meth, args) =
        if Option.isNone thisObj && IsDefaultValue typ.Entity meth.Entity && List.isEmpty args then
            Undefined
        else
            base.TransformCall(thisObj, typ, meth, args)  

let defaultToUndefinedTr = DefaultToUndefined()

let applyJsOptions (jsOptions: JavaScriptOptions) expr =
    if jsOptions.HasFlag(JavaScriptOptions.DefaultToUndefined) then
        defaultToUndefinedTr.TransformExpression expr
    else 
        expr

/// Collects the variables declared by expressions such as `out var x`, and turns the declarations into assignments
type HoistNewVars() =
    inherit Transformer()

    let vars = ResizeArray<Id>()

    member this.Vars = List.ofSeq vars

    override this.TransformNewVar(v, value) =
        vars.Add v
        match value with
        | Undefined -> Undefined
        | _ -> VarSet(v, this.TransformExpression value)

    override this.TransformSequential(exprs) =
        let rest =
            exprs |> List.filter (function
                | I.NewVar(v, Undefined) -> vars.Add v; false
                | _ -> true
            )
        base.TransformSequential rest

    // declarations inside a function belong there
    override this.TransformFunction(args, arr, ret, body) = Function(args, arr, ret, body)

type HasStatementExpr() =
    inherit Visitor()

    let mutable found = false

    member this.Check(e) =
        this.VisitExpression e
        found

    override this.VisitStatementExpr(_, _) = found <- true

/// new Decimal(int[] bits)
let decimalBitsCtor =
    Constructor {
        CtorParameters = [ ArrayType(NonGenericType Definitions.Int, 1) ]
    }

type DotNetToJavaScript private (comp: Compilation, ?inProgress) =
    inherit TransformerWithSourcePos(comp)

    let inProgress = defaultArg inProgress []
    let mutable currentNode = M.AssemblyNode "" // placeholder
    let mutable currentIsInline = false
    let mutable hasDelayedTransform = false
    let mutable currentFuncArgs = None
    let mutable currentJsOpts = JavaScriptOptions.None
    let mutable currentGenerics = [||] : M.GenericParam[]
    let mutable currentCallWitnesses : list<Method * Expression> = []
    let labelCctors = Dictionary()
    let boundVars = Dictionary()

    let removeSourcePosFromInlines expr =
        if currentIsInline then removeSourcePos.TransformExpression expr else expr

    let modifyDelayedInlineInfo (info: M.CompiledMember) =
        if hasDelayedTransform then 
            let rec m info =
                match info with 
                | M.Macro (t, p, fb) -> M.Macro(t, p, fb |> Option.map m)
                | M.Inline (_, ta) -> M.Inline (false, ta)
                | _ -> info
            m info
        else info

    let isInline info =
        let rec ii m =
            match m with 
            | M.Inline _ -> true
            | M.Macro(_, _, Some f) -> ii f
            | _ -> false
        ii info.CompiledMember 

    let breakExpr e =
        let closureMutated = closureMutatedVarsExpr e
        if currentIsInline then
            e
            |> RemoveLets(closureMutated).TransformExpression
            |> Breaker(true, closureMutated).TransformExpression
        else
            let isCtor =
                match currentNode with
                | M.ConstructorNode _ -> true
                | _ -> false
            e
            |> RemoveLets(closureMutated).TransformExpression
            |> runtimeCleaner.TransformExpression
            |> Breaker(false, closureMutated).TransformExpression
            |> removeEmptyVarsExpr
            |> Cleanup.cleanupVars
            |> runtimeCleanerForced.TransformExpression
            //|> collectCurried isCtor
    
    let breakStatement e =
        let closureMutated = closureMutatedVars e
        e
        |> RemoveLets(closureMutated).TransformStatement
        |> runtimeCleaner.TransformStatement
        |> Breaker(false, closureMutated).TransformStatement
        |> removeEmptyVarsSt
        |> Cleanup.cleanupVarsSt
        |> runtimeCleanerForced.TransformStatement
        //|> collectCurriedTr.TransformStatement

    let getCurrentName() =
        match currentNode with
        | M.MethodNode (td, m) -> td.Value.FullName + "." + m.Value.MethodName
        | M.ConstructorNode (td, c) -> td.Value.FullName + "..ctor"
        | M.ImplementationNode (td, i, m) -> td.Value.FullName + ":" + i.Value.FullName + "." + m.Value.MethodName
        | M.TypeNode td -> td.Value.FullName + "..cctor"
        | M.ExtraBundleEntryPointNode(_, n) -> "worker \"" + n + "\""
        | _ -> "unknown"

    member this.CheckResult (res) =
        if hasDelayedTransform then res else
            let d = CollectDeclaredIds()
            d.VisitExpression res
            CheckNoInvalidJSForms(comp, currentIsInline, getCurrentName, d.Declared).TransformExpression res
     
    member this.CheckResult (res) =
        if hasDelayedTransform then res else
            let d = CollectDeclaredIds()
            d.VisitStatement res
            CheckNoInvalidJSForms(comp, currentIsInline, getCurrentName, d.Declared).TransformStatement res
     
    member this.Generate(g, p, m, cm, e) =
        match comp.GetGeneratorInstance(g) with
        | Some gen ->
            let genResult = 
                try
                    gen.Generate {
                        Member = m
                        Parameter = p
                        Compilation = comp
                        CompiledMember = cm
                        Expression = e
                    }
                with e -> GeneratorError (e.Message + " at " + e.StackTrace)
            let verifyFunction gres =
                match IgnoreExprSourcePos gres with 
                | Function _ -> gres
                | _ -> this.Error(sprintf "Generator not returning a function: %s" g.Value.FullName)
            let mutable cm = cm
            let rec getExpr gres = 
                match gres with
                | GeneratedQuotation q -> 
                    QuotationReader.transformExpression (QuotationReader.Environment.New(comp)) q
                    |> verifyFunction |> this.TransformExpression
                | GeneratedAST resExpr -> resExpr |> verifyFunction |> this.TransformExpression
                | GeneratedString s -> Recognize.parseGeneratedString s
                | GeneratedJavaScript js -> Recognize.parseGeneratedJavaScript js
                | GeneratorError msg ->
                    this.Error(sprintf "Generator error in %s: %s" g.Value.FullName msg)
                | GeneratorWarning (msg, gres) ->
                    this.Warning (sprintf "Generator warning in %s: %s" g.Value.FullName msg)
                    getExpr gres
                | GeneratorCompiledMemberChange (updatedCM, gres) ->
                    cm <- updatedCM
                    getExpr gres
            getExpr genResult |> breakExpr, cm
        | None ->
            if comp.UseLocalMacros then
                this.Error("Getting generator failed"), cm
            else
                this.Warning("Could not run generator in code service.")
                Undefined, cm       

    member this.CustomTypeConstructor (typ : Concrete<TypeDefinition>, i : M.CustomTypeInfo, ctor: Constructor, args) =
        match i with
        | M.FSharpRecordInfo fields ->
            this.TransformNewRecord(typ, args)
        | _ -> this.Error("Unhandled F# compiler generated constructor")
    
    member this.CustomTypeMethod (objExpr : option<Expression>, typ : Concrete<TypeDefinition>, i : M.CustomTypeInfo, meth: Concrete<Method>, args: Expression list) =
        let me = meth.Entity.Value
        let unionCase isSingleCase (c: M.FSharpUnionCaseInfo) =
            let mN = me.MethodName
            if mN.StartsWith "get_" then
                let fN = mN.[4 ..]
                let getUnionBaseType td =
                    if isSingleCase then td else
                    let n = td.FullName
                    { td with FullName = n.Substring(0, n.LastIndexOf('+')) }
                let uTyp = 
                    { typ with
                        Entity = TypeDefinition (getUnionBaseType typ.Entity.Value)
                    }
                this.TransformUnionCaseGet(objExpr.Value, uTyp, c.Name, fN)
                |> Some
            else 
                None

        match i with
        | M.DelegateInfo (di: M.DelegateInfo) ->
            match me.MethodName with
            | "Invoke" ->
                // C# fills omitted optional arguments from the delegate type's Invoke signature
                let defaults =
                    if args.Length < di.DelegateArgs.Length then
                        di.DelegateArgs |> List.skip args.Length |> List.map (fun (_, d) ->
                            match d with
                            | Some v -> this.TransformValue v
                            | None -> Undefined
                        )
                    else []
                let trArgs = (args |> List.map this.TransformExpression) @ defaults
                Appl(this.TransformExpression objExpr.Value, trArgs, NonPure, Some trArgs.Length)
            | "op_Addition" -> JSRuntime.CombineDelegates (NewArray (args |> List.map this.TransformExpression))
            | "op_Subtraction" -> this.TransformCall(None, NonGeneric delegateType, NonGeneric delegateRemove, args)
            | "op_Equality" -> 
                match args |> List.map this.TransformExpression with
                | [ d1; d2 ] ->
                    JSRuntime.DelegateEqual d1 d2
                | _ -> this.Error("Delegate equality check expects two arguments")
            | "op_Inequality" -> 
                match args |> List.map this.TransformExpression with
                | [ d1; d2 ] ->
                    Unary(UnaryOperator.``!``, JSRuntime.DelegateEqual d1 d2)
                | _ -> this.Error("Delegate equality check expects two arguments")
            | "ToString" -> Value (String typ.Entity.Value.FullName)
            | mn -> this.Error("Unrecognized delegate method: " + mn)
        | M.FSharpRecordInfo _ 
        | M.FSharpAnonRecordInfo _ ->
            match me.MethodName.[.. 2] with
            | "get" ->
                let fn = me.MethodName.[4 ..]
                this.TransformFieldGet(objExpr, typ, fn)
            | "set" -> 
                let fn = me.MethodName.[4 ..]
                this.TransformFieldSet(objExpr, typ, fn, args.Head)
            | _ -> 
                match me.MethodName with
                | "ToString" -> Value (String typ.Entity.Value.FullName)
                | _ -> this.Error("Unrecognized member of F# record type")         
        | M.FSharpUnionInfo u ->
            // union types with a single non-null case do not have
            // nested subclass subclass for the case
            let checkSingleCaseUnion =
                let numCases = u.Cases.Length
                if numCases = 1 then
                    Some u.Cases.Head
                elif (u.HasNull && numCases = 2) then
                    if u.Cases.Head.Kind = M.ConstantFSharpUnionCase Null then
                        Some u.Cases.Tail.Head
                    else
                        Some u.Cases.Head     
                else None 
                |> Option.bind (unionCase true)
            match checkSingleCaseUnion with
            | Some res -> res
            | _ ->
            let mN = me.MethodName
            let styp() =
                // substituted generic arguments are needed for erased choice
                let mgen = Array.ofList meth.Generics
                { typ with
                    Generics = typ.Generics |> List.map (fun t -> t.SubstituteGenerics(mgen))
                }
            if mN.StartsWith "get_Is" then
                let cN = mN.[6 ..]
                let u =
                    match objExpr with
                    | Some u -> u
                    | _ -> args.Head
                this.TransformUnionCaseTest(u, styp(), cN)
            elif mN = "get_Tag" then
                let u =
                    match objExpr with
                    | Some u -> u
                    | _ -> args.Head
                this.TransformUnionCaseTag(u, styp())
            elif mN.StartsWith "New" then 
                let cN = mN.[3 ..]
                this.TransformNewUnionCase(typ, cN, args)
            elif mN.StartsWith "get_" then
                if erasedUnions.Contains typ.Entity then
                    if mN = "get_Undefined" then Undefined else
                    this.TransformExpression objExpr.Value
                else
                let cN = mN.[4 ..]
                let i, c = 
                    try
                        u.Cases |> Seq.indexed |> Seq.find (fun (_, c) -> c.Name = cN)
                    with _ ->
                        failwithf "Failed to find union case %s in %s, found: %s" cN typ.Entity.Value.FullName (u.Cases |> Seq.map (fun c -> c.Name) |> String.concat ", ")

                match c.Kind with
                | M.ConstantFSharpUnionCase v -> Value v
                | M.SingletonFSharpUnionCase -> 
                    this.TransformNewUnionCase(typ, cN, args)
                | M.NormalFSharpUnionCase _ -> 
                    failwith "A union case with a property getter should not have fields"
            else
                match mN with
                | "ToString" -> Value (String typ.Entity.Value.FullName)
                | _ -> this.Error("Unrecognized F# compiler generated method for union: " + mN)                 
        | M.FSharpUnionCaseInfo c -> 
            match unionCase false c with
            | Some res -> res
            | _ -> this.Error("Unrecognized F# compiler generated method for union case: " + me.MethodName)    
        | M.EnumInfo e ->
            // operators of C# enums are defined on the enum type, replace it with the
            // underlying type in the signature so that numeric macros recognize them
            let underlying = NonGenericType e
            let rec subst t =
                match t with
                | ConcreteType ct when ct.Entity = typ.Entity -> underlying
                | ConcreteType ct when not ct.Generics.IsEmpty ->
                    ConcreteType { ct with Generics = ct.Generics |> List.map subst }
                | _ -> t
            let meth =
                { meth with
                    Entity =
                        Method {
                            me with
                                Parameters = me.Parameters |> List.map subst
                                ReturnType = subst me.ReturnType
                        }
                    Generics = meth.Generics |> List.map subst
                }
            this.TransformCall(objExpr, NonGeneric e, meth, args)
        | _ -> this.Error("Unrecognized compiler generated method: " + me.MethodName)
     
    member this.CompileMethod(info, gs, expr, typ, meth) =
        try
            currentNode <- M.MethodNode(typ, meth) 
#if DEBUG
            if meth.Value.MethodName.StartsWith "DebugCompiler" then
                printfn "Logging transformations: %s" meth.Value.MethodName
                logTransformations <- true
                printfn "Translator start: %s" (Debug.PrintExpression expr)
#endif      
            if inProgress |> List.contains currentNode then
                let msg = sprintf "Inline loop found at method %s.%s" typ.Value.FullName meth.Value.MethodName
                comp.AddError(None, SourceError msg)
                comp.FailedCompiledMethod(typ, meth)
            else
            let addr, cls = comp.TryLookupClassInfo(typ).Value
            currentGenerics <- Array.ofList (cls.Generics @ gs)
            currentIsInline <- isInline info
            currentFuncArgs <- info.Optimizations.FuncArgs
            currentJsOpts <- info.JavaScriptOptions
            let res, cm = 
                match info.Generator with
                | None ->
                    expr |> applyJsOptions currentJsOpts |> this.TransformExpression |> removeSourcePosFromInlines |> breakExpr |> this.CheckResult,
                    info.CompiledMember
                | Some (g, p) ->
                    let m = GeneratedMethod(typ, meth)
                    let gen, cm = this.Generate (g, p, m, info.CompiledMember, expr) 
                    gen |> this.CheckResult, cm
            let opts =
                { info.Optimizations with
                    IsPure = info.NotVirtual && (info.Optimizations.IsPure || (Option.isNone cls.StaticConstructor && isStronglyPureFunction res))
                } 
            comp.AddCompiledMethod(typ, meth, modifyDelayedInlineInfo cm, opts, res)
#if DEBUG
            logTransformations <- false
#endif
        with e ->
            let res = this.Error(sprintf "Unexpected error during JavaScript compilation: %s at %s" e.Message e.StackTrace)
            try
                comp.AddCompiledMethod(typ, meth, modifyDelayedInlineInfo info.CompiledMember, info.Optimizations, res)
            with _ ->
                ()

    member this.CompileImplementation(info, expr, typ, intf, meth) =
        try
            let addr, cls = comp.TryLookupClassInfo(typ).Value
            currentNode <- M.ImplementationNode(typ, intf, meth)
            currentGenerics <- comp.GetAbtractMethodGenerics intf meth
            currentIsInline <- isInline info
            let res, cm =
                match info.Generator with
                | None ->
                    expr |> applyJsOptions info.JavaScriptOptions |> this.TransformExpression |> removeSourcePosFromInlines |> breakExpr |> this.CheckResult,
                    info.CompiledMember
                | Some (g, p) ->
                    let m = GeneratedImplementation(typ, intf, meth)
                    let gen, cm = this.Generate (g, p, m, info.CompiledMember, expr)
                    gen |> this.CheckResult, cm
            comp.AddCompiledImplementation(typ, intf, meth, cm, res)
        with e ->
            let res = this.Error(sprintf "Unexpected error during JavaScript compilation: %s at %s" e.Message e.StackTrace)
            comp.AddCompiledImplementation(typ, intf, meth, info.CompiledMember, res)

    member this.CompileConstructor(info, expr, typ, ctor) =
        try
            currentNode <- M.ConstructorNode(typ, ctor)
            if inProgress |> List.contains currentNode then
                let msg = sprintf "inline loop found at constructor of %s" typ.Value.FullName
                comp.AddError(None, SourceError msg)
                comp.FailedCompiledConstructor(typ, ctor)
            else
            currentIsInline <- isInline info
            let addr, cls = comp.TryLookupClassInfo(typ).Value
            currentGenerics <- Array.ofList cls.Generics
            currentFuncArgs <- info.Optimizations.FuncArgs
            currentJsOpts <- info.JavaScriptOptions
            let res, cm =
                match info.Generator with
                | None ->
                    expr |> applyJsOptions info.JavaScriptOptions |> this.TransformExpression |> removeSourcePosFromInlines |> breakExpr |> this.CheckResult,
                    info.CompiledMember
                | Some (g, p) ->
                    let m = GeneratedConstructor(typ, ctor)
                    let gen, cm = this.Generate (g, p, m, info.CompiledMember, expr)
                    gen |> this.CheckResult, cm
            let opts =
                { info.Optimizations with
                    IsPure = info.Optimizations.IsPure || (Option.isNone cls.StaticConstructor && isStronglyPureFunction res)
                }
            comp.AddCompiledConstructor(typ, ctor, modifyDelayedInlineInfo cm, opts, res)
        with e ->
            let res = this.Error(sprintf "Unexpected error during JavaScript compilation: %s at %s" e.Message e.StackTrace)
            comp.AddCompiledConstructor(typ, ctor, modifyDelayedInlineInfo info.CompiledMember, info.Optimizations, res)

    member this.CompileStaticConstructor(expr, typ) =
        try
            currentNode <- M.TypeNode typ
            let addr, cls = comp.TryLookupClassInfo(typ).Value
            let res = this.TransformStatement expr |> breakStatement |> this.CheckResult
            comp.AddCompiledStaticConstructor(typ, res)
        with e ->
            let res = ExprStatement <| this.Error(sprintf "Unexpected error during JavaScript compilation: %s at %s" e.Message e.StackTrace)
            comp.AddCompiledStaticConstructor(typ, res)

    member this.CompileEntryPoint(stmt, node) =
        try
            currentNode <- node
            this.TransformStatement(stmt) |> breakStatement |> this.CheckResult
        with e ->
            this.Error(sprintf "Unexpected error during JavaScript compilation: %s at %s" e.Message e.StackTrace)
            |> ExprStatement

    static member CompileFull(comp: Compilation) =
        while comp.CompilingConstructors.Count > 0 do
            let (KeyValue((t, c), (i, e))) = Seq.head comp.CompilingConstructors
            let toJS = DotNetToJavaScript(comp)
            toJS.CompileConstructor(i, e, t, c)

        while comp.CompilingStaticConstructors.Count > 0 do
            let toJS = DotNetToJavaScript(comp)
            let (KeyValue(t, s)) = Seq.head comp.CompilingStaticConstructors
            toJS.CompileStaticConstructor(s, t)

        while comp.CompilingImplementations.Count > 0 do
            let (KeyValue((t, it, m), (i, e))) = Seq.head comp.CompilingImplementations
            let toJS = DotNetToJavaScript(comp)
            toJS.CompileImplementation(i, e, t, it, m)

        match comp.EntryPoint with
        | Some ep ->
            let toJS = DotNetToJavaScript(comp)
            comp.EntryPoint <- Some (toJS.TransformStatement(ep))
        | _ -> ()

        let rec compileMethods() =
            while comp.CompilingMethods.Count > 0 do
                let toJS = DotNetToJavaScript(comp)
                let (KeyValue((t, m), (i, g, e))) = Seq.head comp.CompilingMethods
                toJS.CompileMethod(i, g, e, t, m)

            while comp.CompilingExtraBundles.Count > 0 do
                let toJS = DotNetToJavaScript(comp)
                let (KeyValue(k, bundle)) = Seq.head comp.CompilingExtraBundles
                let compiledEntryPoint = toJS.CompileEntryPoint(bundle.EntryPoint, bundle.Node)
                comp.AddCompiledExtraBundle(k, compiledEntryPoint)

            // both CompileMethod can add bundles and CompileEntryPoint can add methods,
            // so we need to loop until both are exhausted.
            if comp.CompilingMethods.Count > 0 then compileMethods()

        let compileDeserializers() =
            let webSharperJson =
                TypeDefinition {
                    Assembly = "WebSharper.Core"
                    FullName = "WebSharper.TypedJson"
                } 

            let decodeMethod = 
                Method {
                    MethodName = "Decode"
                    Parameters = [ NonGenericType Definitions.Obj ]
                    ReturnType = TypeParameter 0
                    Generics = 1       
                }

            for t, pos, bundleNames in comp.TypesNeedingDeserialization do
                // call JSON macro to create deserializers
                try
                    let x = Id.New(mut = false, name = "x", typ = t)
                    let decodeExpr = ExprSourcePos(pos, Call(None, NonGeneric webSharperJson, Generic decodeMethod [ t ], [ Var x ]))
                    let toJS = DotNetToJavaScript(comp)
                    let trExpr = toJS.TransformExpression(decodeExpr)
                    let icomp = comp :> M.ICompilation
                    match icomp.GetJsonMetadataEntry(false, t) with
                    | Some (M.JsonSerializer (gtd, gm)) ->
                        comp.AddQuotedMethod(gtd, gm, bundleNames)
                    | _ -> 
                        match trExpr with
                        | I.Var _ ->
                            // identity function, no need to create a macro entry
                            ()
                        | _ ->
                            // we need to create generated code and a macro entry for the runtime to find it
                            let gtd, gm, _ = icomp.NewGenerated("DecodeJson_" + t.DisplayName)
                            let gv = icomp.NewGeneratedVar("Decoder_" + t.DisplayName)
                            let v = Var gv
                            let e = Lambda ([x], None, decodeExpr)
                            let b = Lambda ([], None, Conditional(v, v, VarSet(gv, e)))
                            icomp.AddGeneratedCode(gm, b)
                            icomp.AddJsonMetadataEntry(false, t, M.JsonSerializer (gtd, gm))
                            comp.AddQuotedMethod(gtd, gm, bundleNames)
                with e ->
                    let msg = sprintf "Error during creating deserializer for type %s: %s" t.AssemblyQualifiedName e.Message
                    comp.AddError(None, SourceError msg)

        let addBundleExports() =
            for (initiator, target, parameter, bs) in comp.BundleExports do
                let call = 
                    {
                        Initiator = initiator
                        Parameter = parameter
                        Compilation = comp
                    }        
                for etd, em in target.Exports(call) do
                    comp.AddQuotedMethod(etd, em, bs)

        compileMethods()
        compileDeserializers()
        comp.CloseMacros()
        compileMethods()
        addBundleExports()

    member this.TransformExpressionWithNode(expr, node) =
        match node with
        | Some n ->
            currentNode <- n
        | _ ->
            currentNode <- M.ExtraBundleEntryPointNode ("Expr", System.Guid.NewGuid().ToString()) // unique new node
        let wrappedExpr = Function ([], None, None, ExprStatement expr)
        let trWrappedExpr = this.TransformExpression(wrappedExpr) |> breakExpr |> this.CheckResult
        match trWrappedExpr with
        | Function([], None, _, Return body) -> body
        | Function([], None, _, ExprStatement body) -> body
        | Function([], None, _, body) -> StatementExpr (body, None)
        | e -> this.Error($"Expression transformer expected a lambda: %A{e}")

    static member CompileExpression (comp, expr, ?node) =
        DotNetToJavaScript(comp).TransformExpressionWithNode(expr, node)

    member this.AnotherNode() = DotNetToJavaScript(comp, currentNode :: inProgress)    

    member this.AddDependency(dep: M.Node) =
        comp.Graph.AddEdge(currentNode, dep)

    member this.AddTypeDependency(typ) =
        let typ = comp.FindProxied typ
        if comp.HasType typ then
            comp.Graph.AddEdge(currentNode, M.TypeNode typ)

    member this.AddConstructorDependency(typ, ctor) =
        let typ = comp.FindProxied typ
        if comp.ConstructorExistsInMetadata (typ, ctor) then
            comp.Graph.AddEdge(currentNode, M.ConstructorNode (typ, ctor))
        else
            this.AddTypeDependency(typ)

    member this.AddMethodDependency(typ, meth) =
        let typ = comp.FindProxied typ
        if comp.MethodExistsInMetadata (typ, meth) then
            if comp.IsInterface typ then
                comp.Graph.AddEdge(currentNode, M.AbstractMethodNode (typ, meth))
                if comp.IsInterfaceMethodWithImpl(typ, meth) then
                    comp.Graph.AddEdge(currentNode, M.MethodNode (typ, meth))
            else
                comp.Graph.AddEdge(currentNode, M.MethodNode (typ, meth))
        else
            if comp.HasType typ then
                comp.Graph.AddEdge(currentNode, M.TypeNode typ)

    member this.Error(err) =
        comp.AddError(this.CurrentSourcePos, err)
        errorPlaceholderWith (string err)

    override this.TransformGlobalAccess(a) =
        if comp.HasGraph && runtimeEnumeration.Contains a then
            // the runtime calls the members of IEnumerable<T> untyped
            for typ, meth in Definitions.EnumerationMethods.Value do
                this.AddMethodDependency(typ, meth)
        GlobalAccess a

    member this.OptimizeArg (opt, expr) =
        match opt with
        | NotOptimizedFuncArg 
        | OutRefArg
        | InRefArg -> expr
        | RestArg -> Spread expr
        | CurriedFuncArg currying ->
            match IgnoreExprSourcePos expr with 
            | OptimizedFSharpArg(f, CurriedFuncArg arity) when arity = currying ->
                f
            | _ ->
                let cargs = List.init currying (fun _ -> Id.New(mut = false))
                // todo get types of arguments to know about units
                Lambda(cargs, None, CurriedApplication(expr, cargs |> List.map (fun e -> false, Var e)))  
        | TupledFuncArg tupling -> 
            match expr with
            | TupledLambda (args, ret, body, _) ->
                Lambda(args, ret, body)
            | _ ->
                match IgnoreExprSourcePos expr with
                | OptimizedFSharpArg(f, TupledFuncArg arity) when arity = tupling -> 
                    f
                | _ ->
                    let args = List.init tupling (fun _ -> Id.New(mut = false))
                    Lambda(args, None, Appl(expr, [NewArray(args |> List.map Var)], NonPure, Some 1))

    override this.TransformOptimizedFSharpArg(f, opt) =
        match opt with
        | CurriedFuncArg arity ->
            let rec c args a =
                if a = 0 then
                    Appl (f, List.rev args, NonPure, Some arity)
                else
                    let x = Id.New(mut = false)
                    Lambda ([x], None, c (Var x :: args) (a - 1))
            c [] arity
        | TupledFuncArg arity ->
            let x = Id.New(mut = false)
            let args =
                List.init arity (fun i -> ItemGet(Var x, Value (Int i), Pure))
            Lambda ([x], None, Appl (f, args, NonPure, Some arity))
        | _ ->
            this.TransformExpression(f)

    member this.HandleMacroNeedsResolvedTypeArg(t, macroName) =
        match t with
        | TypeParameter i 
        | StaticTypeParameter i ->
            this.Error(sprintf "Macro '%s' requires a resolved type argument for type parameter index %d. Mark the member with the Inline attribute." macroName i)
        | LocalTypeParameter _ ->
            this.Error(sprintf "Macro '%s' would use a local type parameter. Make the inner function non-generic or move it to module level and mark it with the Inline attribute" macroName)
        | _ -> 
            this.Error(sprintf "Macro '%s' erroneusly reported MacroNeedsResolvedTypeArg on not a type parameter." macroName)

    member this.ApplyInline (expr, gen, gc: list<M.GenericParam>, args, thisObj, isCompiled, assertReturnType, retTyp) =
        let ge =
            if List.isEmpty gen then                    
                expr
            else
                let gcArr = Array.ofList gc
                let tsGen = gen |> Seq.map comp.TypeTranslator.TSTypeOf |> Array.ofSeq
                try GenericInlineResolver(gen, tsGen).TransformExpression expr
                with e -> this.Error (sprintf "Failed to resolve generics: %s Expr: %s Generics %A" e.Message (Debug.PrintExpression expr) gcArr)
        try
            // a variable declared by an argument (`out var x`) is used after the call too:
            // it must not be declared inside a block of the inlined code, such as a `try`
            let hoist = HoistNewVars()
            let args, thisObj =
                if HasStatementExpr().Check(ge) then
                    args |> List.map hoist.TransformExpression, thisObj |> Option.map hoist.TransformExpression
                else args, thisObj
            let res = Substitution(args, ?thisObj = thisObj).TransformExpression(ge)
            let trRes = if isCompiled then res else this.TransformExpression res
            let trRes =
                match hoist.Vars with
                | [] -> trRes
                | vars -> Sequential [ for v in vars do NewVar(v, Undefined); trRes ]
            if assertReturnType then
                // through `any`, an assertion to an unrelated type is an error in TypeScript
                match comp.TypeTranslator.TSTypeOf retTyp, trRes with
                | TSType.Any, _ -> Cast(TSType.Any, trRes)
                | t, Cast(TSType.Any, _) -> Cast(t, trRes)
                | t, _ -> Cast(t, Cast(TSType.Any, trRes))
            else trRes
        with _ ->
            failwithf "Error during applying inline: %s" (Debug.PrintExpression expr)

    member this.Static(typ: Concrete<TypeDefinition>, ?name: string, ?func: bool) =
        match comp.TryLookupClassInfo(typ.Entity, true) with
        | Some (a, cls) ->
            match name with
            | Some n ->
                if cls.HasWSPrototype && not (defaultArg func false) then
                    GlobalAccess (a.Sub(n))     
                else
                    GlobalAccess (a.Func(n))     
            | _ ->
                GlobalAccess a
        | _ ->
            this.Error($"Failed to resolve address for type {typ.Entity.Value.AssemblyQualifiedName}")

    member this.StaticSet(typ: Concrete<TypeDefinition>, name: string, value) =
        match comp.TryLookupClassInfo(typ.Entity, true) with
        | Some (a, _) ->
            GlobalAccessSet (a.Sub(name), value)
        | _ ->
            this.Error($"Failed to resolve address for type {typ.Entity.Value.AssemblyQualifiedName}")

    member this.CompileCall (info, gc: list<M.GenericParam>, opts: M.Optimizations, expr, thisObj, typ, meth, args, ?baseCall) =
        let opts =
            match opts.Warn with
            | Some w -> 
                this.Warning(w)
                { opts with Warn = None } // do not generate warning again on recursive calls
            | _ -> opts
        if comp.HasGraph then
            this.AddMethodDependency(typ.Entity, meth.Entity)
        let trThisObj() =
            thisObj |> Option.map (fun o ->
                let o = this.TransformExpression o
                // IComparable and IEquatable also stand for primitives, but here the receiver has the members
                match comp.TypeTranslator.TSTypeOfConcrete typ with
                | _ when comp.IsInterface typ.Entity && comp.IsInterfaceMethodWithImpl(typ.Entity, meth.Entity) ->
                    // members with a default implementation are not declared on the TypeScript interface
                    Cast(TSType.Any, o)
                | TSType.Union (_ :: rest) when rest = TypeTranslator.PrimitivesWithInterfaces ->
                    Cast(comp.TypeTranslator.TSInterfaceTypeOfConcrete typ, Cast(TSType.Any, o))
                | _ -> o
            )
        let trArgs() = 
            let ta = args
            match opts.FuncArgs with
            | Some ca ->
                (ca, ta) ||> Seq.map2 (fun ao expr ->
                    this.OptimizeArg(ao, expr) |> this.TransformExpression
                )
                |> List.ofSeq   
            | _ -> ta |> List.map this.TransformExpression
        /// Arguments of a call to a compiled member. An F# unit argument is not passed, but when the only parameter
        /// is generic (for example `Return ()`), the member has it, typed `T` in TypeScript, so pass undefined.
        let trCallArgs() =
            match args, meth.Entity.Value.Parameters with
            | [], [ TypeParameter _ | StaticTypeParameter _ | LocalTypeParameter _ ] -> [ Undefined ]
            | _ -> trArgs()
        let funcParams(includeTypGen) =
            // without generic parameter info, TypeScript infers the type arguments
            if gc.Length <> meth.Generics.Length then [] else
            // type arguments matching the declaration made by JavaScriptPackager: generic parameters with
            // a fixed type are not declared, members compiled as static take the class generics first.
            // Passing them also types tuple arguments as tuples, not arrays.
            let typeArgs (ps: list<M.GenericParam>) (ts: list<Type>) =
                let psArr = Array.ofList ps
                ts |> List.indexed |> List.choose (fun (i, t) ->
                    if i < psArr.Length && psArr.[i].Type.IsSome then None
                    else Some (comp.TypeTranslator.TSTypeOf t)
                )
            let methodArgs = typeArgs gc meth.Generics
            if includeTypGen && not typ.Generics.IsEmpty then
                let classParams =
                    match comp.TryLookupClassInfo(typ.Entity) with
                    | Some (_, cls) -> cls.Generics
                    | _ -> []
                // a count that does not match the declaration is an error in TypeScript, so infer instead
                if classParams.Length <> typ.Generics.Length then [] else
                typeArgs classParams typ.Generics @ methodArgs
            else
                methodArgs
        let staticCall func =
            // for methods compiled as static because of Prototype(false)
            let trThisArg = trThisObj()
            let length = if opts.HasRestArg then None else Some (meth.Entity.Value.Parameters.Length + Option.count trThisArg)
            ApplTyped(func, (Option.toList trThisArg) @ trCallArgs(), opts.Purity, length, funcParams true)
        match info with
        | M.Instance (name, kind, _) ->
            match baseCall with
            | Some true ->
                match kind with
                | MemberKind.Getter ->
                    Base |> getItemNP name
                | MemberKind.Setter ->
                    ItemSet(Base, Value (String name), trArgs()[0])
                | MemberKind.Simple ->
                    ApplTyped(Base |> getItem name, trCallArgs(), opts.Purity, None, funcParams false)
            | _ ->
                match kind with
                | MemberKind.Getter ->
                    trThisObj() |> Option.get |> getItemNP name
                | MemberKind.Setter ->
                    ItemSet(trThisObj() |> Option.get, Value (String name), trArgs()[0])
                | MemberKind.Simple ->
                    ApplTyped(
                        trThisObj() |> Option.get |> getItem name,
                        trCallArgs(), opts.Purity, None, funcParams false) 
        | M.Static (name, _, kind) ->
            match kind with
            | MemberKind.Getter ->
                // the optimizer takes a `GlobalAccess` for a constant
                if opts.IsPure then
                    this.Static(typ, name)
                else
                    this.Static(typ) |> getItemNP name
            | MemberKind.Setter ->
                this.StaticSet(typ, name, trArgs()[0])
            | MemberKind.Simple ->
                staticCall (this.Static(typ, name))
        | M.Func (name, _) ->
            staticCall (this.Static(typ, name, true))
        | M.GlobalFunc (address, _) ->
            staticCall (GlobalAccess address) 
        | M.Inline (isCompiled, assertReturnType) ->
            match expr with 
            | Var _ -> 
                // used for patternInput values 
                expr 
            | _ ->
                let retTyp = 
                    if assertReturnType then
                        meth.Entity.Value.ReturnType.SubstituteGenerics(Array.ofList (typ.Generics @ meth.Generics))
                    else
                        // optimization, return type is only used by ApplyInline if we have assertReturnType = true
                        VoidType
                this.ApplyInline(expr, typ.Generics @ meth.Generics, gc, trArgs(), trThisObj(), isCompiled, assertReturnType, retTyp) 
        | M.Macro (macro, parameter, fallback) ->
            let macroResult = 
                match comp.GetMacroInstance(macro) with
                | Some m ->
                    try 
                        let thisObj, args =
                            if m.NeedsTranslatedArguments then
                                Option.map this.TransformExpression thisObj, List.map this.TransformExpression args
                            else thisObj, args
                        m.TranslateCall {
                            This = thisObj
                            DefiningType = typ
                            Method = meth
                            Arguments = args
                            Parameter = parameter |> Option.map M.ParameterObject.ToObj
                            IsInline = currentIsInline
                            Compilation = comp
                            BoundVars = boundVars
                        }
                    with e -> MacroError (e.Message + " at " + e.StackTrace) 
                | _ -> 
                    if comp.UseLocalMacros then
                        MacroError "Macro type failed to load"
                    else
                        MacroWarning(
                            "Cannot run macro in code service, consider moving it to another assembly.",
                            MacroOk Undefined
                        )
            let rec getExpr mres =
                match mres with
                | MacroOk resExpr -> this.TransformExpression resExpr
                | MacroWarning (msg, mres) ->
                    this.Warning (sprintf "Macro warning in %s.TranslateCall: %s" macro.Value.FullName msg)
                    getExpr mres
                | MacroError msg ->
                    this.Error(sprintf "Macro error in %s.TranslateCall: %s" macro.Value.FullName msg)
                | MacroDependencies (nodes, mres) ->
                    if comp.HasGraph then
                        nodes |> List.iter this.AddDependency
                    getExpr mres
                | MacroFallback ->
                    match fallback with
                    | None -> 
                        this.Error(sprintf "No macro fallback found for '%s' on call %s.%s" 
                            macro.Value.FullName typ.Entity.Value.FullName meth.Entity.Value.MethodName
                        )
                    | Some f -> this.CompileCall (f, gc, opts, expr, thisObj, typ, meth, args)      
                | MacroNeedsResolvedTypeArg t -> 
                    if currentIsInline then
                        hasDelayedTransform <- true
                        let typ = Generic (comp.FindProxied typ.Entity) typ.Generics
                        Call(trThisObj(), typ, meth, trArgs())
                    else 
                        this.HandleMacroNeedsResolvedTypeArg(t, macro.Value.FullName)
                | MacroUsedBoundVar (v, mres) ->
                    boundVars.Remove v |> ignore
                    getExpr mres
            getExpr macroResult
        | M.Remote (name, h, isRecordField) ->
            let func = this.Static(typ, name, true)
            if isRecordField then
                func
            else
                ApplTyped(func, trCallArgs(), opts.Purity, Some meth.Entity.Value.Parameters.Length, funcParams true)
        | M.New _ -> failwith "Not a valid method info: Constructor"

    override this.TransformCall (thisObj, typ, meth, args) =
        let previousWitnesses = currentCallWitnesses
        let witnesses =
            this.CurrentSourcePos
            |> Option.map (fun pos -> comp.GetCallWitnesses(pos, typ.Entity, meth.Entity))
            |> Option.defaultValue []
        currentCallWitnesses <- witnesses @ previousWitnesses
        try
            this.TransformCallWithWitnesses(thisObj, typ, meth, args)
        finally
            currentCallWitnesses <- previousWitnesses

    member private this.TransformCallWithWitnesses (thisObj, typ, meth, args) =
        if typ.Entity = Definitions.Dynamic then
            match meth.Entity.Value.MethodName with
            | BinaryOpName op ->
                if args.Length <> 2 then
                    this.Error("Dynamic binary operator expecting 2 arguments")
                else
                    Binary (this.TransformExpression args.[0], op, this.TransformExpression args.[1])
            | UnaryOpName op ->
                if args.Length <> 2 then
                    this.Error("Dynamic binary operator expecting 1 argument")
                else
                    Unary (op, this.TransformExpression args.[0])
            | "op_Decrement" ->
                if args.Length <> 1 then
                    this.Error("Dynamic decrement operator expecting 1 argument")
                else
                    Binary (this.TransformExpression args.[0], BinaryOperator.``-``, Value (Int 1))
            | "op_Increment" ->
                if args.Length <> 1 then
                    this.Error("Dynamic increment operator expecting 1 argument")
                else
                    Binary (this.TransformExpression args.[0], BinaryOperator.``+``, Value (Int 1))
            | n ->
                match thisObj with
                | Some o ->
                    Appl(ItemGet(this.TransformExpression o, Value (String n), NonPure), args |> List.map this.TransformExpression, NonPure, None) 
                | _ ->
                    this.Error("Static method on dynamic object not tranlated: " + n)
        else
        match comp.LookupMethodInfo(typ.Entity, meth.Entity, currentJsOpts.HasFlag(JavaScriptOptions.NoDefaultInterfaceImplementation)) with
        | Compiled (info, opts, gc, expr) ->
            this.CompileCall(info, gc, opts, expr, thisObj, typ, meth, args)
        | Compiling (info, gc, expr) ->
            if isInline info || info.Generator.IsSome then 
                this.AnotherNode().CompileMethod(info, gc, expr, typ.Entity, meth.Entity)
                this.TransformCall (thisObj, typ, meth, args)
            else
                this.CompileCall(info.CompiledMember, gc, info.Optimizations, expr, thisObj, typ, meth, args)
        | CustomTypeMember ct ->  
            try
                this.CustomTypeMethod(thisObj, typ, ct, meth, args)
            with e ->
                this.Error(sprintf "Failed to translate compiler generated method: %s.%s - %s" typ.Entity.Value.FullName meth.Entity.Value.MethodName e.Message)
        | LookupMemberError err ->
            comp.AddError (this.CurrentSourcePos, err)
            match thisObj with 
            | Some thisObj ->
                Appl(ItemGet(this.TransformExpression thisObj, (errorPlaceholderWith (string err)), NonPure), args |> List.map this.TransformExpression, NonPure, None) 
            | _ ->
                Appl((errorPlaceholderWith (string err)), args |> List.map this.TransformExpression, NonPure, None)

    override this.TransformTraitCall(thisObj, typs, meth, args) =
        let witness =
            if thisObj.IsSome then None else
            currentCallWitnesses |> List.tryPick (fun (signature, witness) ->
                if signature = meth.Entity then Some witness else None
            )
        match witness with
        | Some witness ->
            this.TransformExpression(CurriedApplication(witness, args |> List.map (fun arg -> false, arg)))
        | None ->
        let mutable err = None
        let delay e =
            if currentIsInline then
                hasDelayedTransform <- true
                TraitCall(thisObj |> Option.map this.TransformExpression, typs, meth, args |> List.map this.TransformExpression) |> Some
            else 
                let byMacro =
                    typs |> List.tryPick (fun typ ->
                        match typ with
                        | ConcreteType ct ->
                            match comp.TryLookupClassInfo ct.Entity with
                            | Some (_, cls) when not cls.Macros.IsEmpty ->
                                try
                                    try
                                        this.FailOnError <- true
                                        this.TransformCall(thisObj, ct, meth, args) |> Some
                                    with _ -> None
                                finally
                                    this.FailOnError <- false
                            | _ -> None
                        | _ -> None
                    )
                if Option.isSome byMacro then byMacro else
                err <- match err with | Some p -> Some (p + "; " + e) | _ -> Some e
                None
        let trmv = meth.Entity.Value
        let mName = trmv.MethodName
        // F# bitwise operators on an enum: the enum is its underlying number in JavaScript
        let isEnum =
            match typs with
            | [ ConcreteType ct ] -> match comp.GetCustomType ct.Entity with M.EnumInfo _ -> true | _ -> false
            | _ -> false
        let enumOp =
            if not isEnum || thisObj.IsSome then None else
            match mName, args with
            | "op_BitwiseOr", [ a; b ] -> Some (Binary(this.TransformExpression a, BinaryOperator.``|``, this.TransformExpression b))
            | "op_BitwiseAnd", [ a; b ] -> Some (Binary(this.TransformExpression a, BinaryOperator.``&``, this.TransformExpression b))
            | "op_ExclusiveOr", [ a; b ] -> Some (Binary(this.TransformExpression a, BinaryOperator.``^``, this.TransformExpression b))
            | "op_LogicalNot", [ a ] -> Some (Unary(UnaryOperator.``~``, this.TransformExpression a))
            | _ -> None
        match enumOp with
        | Some e -> e
        | None ->
        let res =
            typs |> List.tryPick (fun typ ->
                match typ with
                | ConcreteType ct ->
                    //let trmv = trmv.SubstituteGenerics(Array.ofList (typ :: meth.Generics))
                    let methods = comp.GetMethods ct
                    let getMethods pars ret =
                        methods |> Seq.choose (fun (mtyp, m) ->
                            let tcSig = FSharpFuncType (TupleType (pars, false), ret)
                            let mv = m.Value
                            if mv.MethodName = mName then
                                let mSig = FSharpFuncType (TupleType (mv.Parameters, false), mv.ReturnType)
                                if Type.IsGenericCompatible(mSig, tcSig) then
                                    Some (mtyp, m) 
                                else
                                    None
                            else None
                        ) 
                        |> List.ofSeq
                    match getMethods trmv.Parameters trmv.ReturnType with
                    | [ (mtyp, m) ] ->
                        // the generics of the trait call are the types it is called with, the method's own
                        // type arguments come from matching its signature (type parameters of the class first)
                        let mGen =
                            let mv = m.Value
                            if mv.Generics = 0 then [] else
                            let mSig = FSharpFuncType (TupleType (mv.Parameters, false), mv.ReturnType)
                            let tcSig = FSharpFuncType (TupleType (trmv.Parameters, false), trmv.ReturnType)
                            match Type.GenericBindings(mSig, tcSig) with
                            | Some d ->
                                let n = mtyp.Generics.Length
                                List.init mv.Generics (fun i ->
                                    match d.TryGetValue(n + i) with
                                    | true, t -> t
                                    | _ -> NonGenericType Definitions.Object
                                )
                            | None -> meth.Generics
                        this.TransformCall(thisObj, mtyp, Generic m mGen, args) |> Some
                    | [] -> 
                        let targets =
                            methods |> Seq.choose (fun (_, m) ->
                                let mv = m.Value
                                if mv.MethodName = mName then
                                    let mSig = FSharpFuncType (TupleType (mv.Parameters, false), mv.ReturnType)
                                    Some (string mSig)
                                else None
                            ) 
                            |> String.concat "; "
                        let source = string (FSharpFuncType (TupleType (trmv.Parameters, false), trmv.ReturnType))
                        delay (sprintf "Could not find method for trait call: %s targets:%s source:%s" mName targets source)
                    | _ -> delay (sprintf "Ambiguity at translating trait call: %s" mName)
                | _ ->
                    delay "Using a trait call requires the Inline attribute"
            )
        match res with
        | Some ok -> ok
        | _ -> 
            match err with
            | None -> this.Error "Trait call has no source types"
            | Some e -> this.Error (e + "; types: " + (typs |> List.map string |> String.concat ", "))

    override this.TransformNewDelegate(thisObj, typ, meth) =
        // TODO: CustomTypeMember
        if comp.HasGraph then
            this.AddMethodDependency(typ.Entity, meth.Entity)
        let inlined() =
            let args = meth.Entity.Value.Parameters |> List.map (fun _ -> Id.New(mut = false))
            let call = 
                Lambda(args, None, Call(thisObj, typ, meth, args |> List.map Var))
                |> this.TransformExpression
            this.Warning("Creating delegate from inlined call, equality may not work.")
            call        
        match comp.LookupMethodInfo(typ.Entity, meth.Entity, false) with
        | Compiled (info, opts, _, _)
        | Compiling ({ CompiledMember = info; Optimizations = opts }, _, _) ->
            // the delegate gets the array as a single argument
            let withRestArg func =
                if opts.HasRestArg then
                    JSRuntime.ArrayAsRest func (opts.FuncArgs.Value.Length - 1)
                else func
            match info with 
            | M.Static (name, _, kind) ->
                match kind with
                | MemberKind.Getter ->
                    JSRuntime.GetterOf (this.Static(typ)) name
                | MemberKind.Setter ->
                    JSRuntime.SetterOf (this.Static(typ)) name      
                | MemberKind.Simple ->
                    this.Static(typ, name) |> withRestArg
            | M.Func (name, _)
            | M.Remote (name, _, _) ->
                this.Static(typ, name, true) |> withRestArg
            | M.GlobalFunc (address, _) ->
                GlobalAccess address
            | M.Instance (name, kind, _) -> 
                // Object.getOwnPropertyDescriptor(o, "a").get
                match comp.TryLookupClassInfo typ.Entity with
                | Some (addr, _) ->
                    let func =
                        match kind with
                        | MemberKind.Getter ->
                            JSRuntime.GetterOf (GlobalAccess addr |> getItem "prototype") name
                        | MemberKind.Setter ->
                            JSRuntime.SetterOf (GlobalAccess addr |> getItem "prototype") name      
                        | MemberKind.Simple ->
                            GlobalAccess addr |> getItem "prototype" |> getItem name |> withRestArg
                    JSRuntime.BindDelegate func (this.TransformExpression thisObj.Value) 
                | _ -> this.Error ("Cannot look up prototype for delegate creating")
            | M.Inline _ 
            | M.Macro _ -> inlined()
            | M.New _ -> failwith "impossible"
        | CustomTypeMember _ -> inlined()
        | LookupMemberError err -> this.Error err

    member this.CompileCtor(info, gc: list<M.GenericParam>, opts: M.Optimizations, expr, typ, ctor, args) =
        if comp.HasGraph then
            this.AddConstructorDependency(typ.Entity, ctor)
        let trArgs() = 
            match opts.FuncArgs with
            | Some ca ->
                (ca, args) ||> Seq.map2 (fun ao expr ->
                    this.OptimizeArg(ao, expr) |> this.TransformExpression
                )
                |> List.ofSeq   
            | _ -> args |> List.map this.TransformExpression
        let typAddress() =
            match comp.TryLookupClassAddressOrCustomType typ.Entity with
            | Choice1Of2 a -> a 
            | _ -> failwithf "Class address not found for %s" typ.Entity.Value.FullName
        let typParams() =
            // bindings (WIG classes) have no generic parameter info, their TypeScript classes take all type arguments,
            // for example `new Promise<void>(...)`
            if List.isEmpty gc then
                match comp.TryLookupClassInfo typ.Entity with
                | Some (_, { Type = Some TSType.Any }) -> []
                | _ -> typ.Generics |> List.map comp.TypeTranslator.TSTypeOf
            else
            let gcArr = Array.ofList gc
            typ.Generics |> List.indexed |> List.choose (fun (i, c) ->
                match gcArr.[i].Type with
                | Some _ -> None
                | _ -> Some (comp.TypeTranslator.TSTypeOf c)
            )
        match info with
        | M.New None ->
            New(GlobalAccess (typAddress()), typParams(), trArgs())
        | M.New (Some name) ->
            New(GlobalAccess (typAddress()), typParams(), Value (String name) :: trArgs())
        //| M.NewIndexed (i) ->
        //    New(GlobalAccess (typAddress()), typParams(), Value (Int i) :: trArgs())
        | M.Static (name, _, MemberKind.Simple) ->      
            // the static method has the generic parameters of the class, for example `New` of records
            let ps = typParams()
            let ps = if ps.Length = typ.Generics.Length then ps else []
            ApplTyped(this.Static(typ, name), trArgs(), opts.Purity, Some ctor.Value.CtorParameters.Length, ps)
        | M.Func (name, _) ->
            Appl(this.Static(typ, name, true), trArgs(), opts.Purity, Some ctor.Value.CtorParameters.Length)
        | M.GlobalFunc (address, _) ->
            Appl(GlobalAccess address, trArgs(), opts.Purity, Some ctor.Value.CtorParameters.Length)
        | M.Inline (isCompiled, assertReturnType) ->
            this.ApplyInline(expr, typ.Generics, gc, trArgs(), None, isCompiled, assertReturnType, ConcreteType typ) 
        | M.Macro (macro, parameter, fallback) ->
            let macroResult = 
                match comp.GetMacroInstance(macro) with
                | Some m ->
                    try
                        let args =
                            if m.NeedsTranslatedArguments then
                                List.map this.TransformExpression args
                            else args
                        m.TranslateCtor {
                            DefiningType = typ
                            Constructor = ctor
                            Arguments = args
                            Parameter = parameter |> Option.map M.ParameterObject.ToObj
                            IsInline = currentIsInline
                            Compilation = comp
                            BoundVars = boundVars
                        }
                    with e -> MacroError (e.Message + " at " + e.StackTrace)
                | _ ->
                    if comp.UseLocalMacros then
                        MacroError "Macro type failed to load"
                    else
                        MacroWarning(
                            "Cannot run macro in code service, consider moving it to another assembly.",
                            MacroOk Undefined
                        )
            let rec getExpr mres =
                match mres with
                | MacroOk resExpr -> this.TransformExpression resExpr
                | MacroWarning (msg, mres) ->
                    this.Warning (sprintf "Macro warning in %s.TranslateCall: %s" macro.Value.FullName msg)
                    getExpr mres
                | MacroError msg ->
                    this.Error(sprintf "Macro error in %s.TranslateCall: %s" macro.Value.FullName msg)
                | MacroDependencies (nodes, mres) ->
                    if comp.HasGraph then
                        nodes |> List.iter this.AddDependency
                    getExpr mres
                | MacroFallback ->
                    match fallback with
                    | None -> 
                        this.Error(sprintf "No macro fallback found for '%s' on constructor of %s" 
                            macro.Value.FullName typ.Entity.Value.FullName
                        )
                    | Some f -> this.CompileCtor (f, gc, opts, expr, typ, ctor, args)      
                | MacroNeedsResolvedTypeArg t -> 
                    if currentIsInline then
                        hasDelayedTransform <- true
                        let typ = Generic (comp.FindProxied typ.Entity) typ.Generics
                        Ctor(typ, ctor, trArgs())
                    else 
                        this.HandleMacroNeedsResolvedTypeArg(t, macro.Value.FullName)
                | MacroUsedBoundVar (v, mres) ->
                    boundVars.Remove v |> ignore
                    getExpr mres
            getExpr macroResult
        | _ -> this.Error($"Invalid metadata for constructor: %A{info}.")

    override this.TransformCopyCtor(typ, objExpr) =
        let res =
            match comp.TryLookupClassAddressOrCustomType typ with
            | Choice1Of2 a ->
                if comp.HasGraph then
                    this.AddTypeDependency typ
                //New(GlobalAccess a, [], [this.TransformExpression objExpr])
                JSRuntime.Create (GlobalAccess a) objExpr
            | _ -> this.TransformExpression objExpr
        match comp.TryLookupClassInfo typ with
        | Some (_, cls) when Option.isSome cls.Type ->
            // a union with a TypeScript type of its own (Type attribute), which is not that of the case object
            Cast(TSType.Any, res)
        | _ -> res

    member this.UnionCtor(typ, index, name, args) =
        // the arguments are translated in the branch that uses them, once:
        // `TransformCall` translates them itself, and translating them here as
        // well made nested cases (`a :: b :: c :: …`) take exponential time
        let trArgs () = args |> List.map this.TransformExpression
        let objExpr =
            match comp.TryLookupClassInfo typ.Entity with
            | Some (a, cls) ->
                let ucMethName = "New" + name
                let ucMeth = 
                    cls.Methods.Keys |> Seq.tryFind(fun m -> m.Value.MethodName = ucMethName)
                    |> Option.orElseWith (fun () ->
                        comp.CompilingMethods.Keys |> Seq.tryPick (fun (t, m) ->
                            if t = typ.Entity && m.Value.MethodName = ucMethName then
                                Some m
                            else 
                                None
                        )
                    )
                match ucMeth with
                | Some ucMeth ->
                    this.TransformCall(None, typ, NonGeneric ucMeth, args)
                | _ ->
                    if comp.HasGraph then
                        this.AddTypeDependency typ.Entity
                    let trArgs = trArgs ()
                    Appl(GlobalAccess (a.Sub(name)), trArgs, Pure, Some trArgs.Length)
            | _ ->
                Object (
                    ("$", MemberKind.Simple, Value (Int index)) ::
                    (trArgs () |> List.mapi (fun j e -> "$" + string j, MemberKind.Simple, e)) 
                )
        match comp.TypeTranslator.TSTypeOf (ConcreteType typ) with
        | TSType.Any -> objExpr
        | t -> Cast (t, objExpr)

    override this.TransformNewRecord(typ, args) =
        match comp.TryGetRecordConstructor typ.Entity with
        | Some rctor ->
            if comp.HasGraph then
                this.AddDependency(M.ConstructorNode (comp.FindProxied typ.Entity, rctor))
            this.TransformCtor(typ, rctor, args)
        | _ ->
        match comp.GetCustomType typ.Entity with
        | M.FSharpRecordInfo fields ->
            let obj = 
                (args, fields)
                ||> Seq.map2 (fun a f -> 
                    f.JSName,
                    MemberKind.Simple,
                        if f.Optional then
                            optionalFieldValue f.RecordFieldType (this.TransformExpression a)
                        else this.TransformExpression a)
                |> List.ofSeq |> Object
            let typedObj =
                match comp.TypeTranslator.TSTypeOf (ConcreteType typ) with
                | TSType.Any -> obj
                | t -> Cast (t, obj)
            let optFields = 
                fields |> List.choose (fun f -> 
                    if f.Optional then Some (Value (String f.JSName)) else None)
            if List.isEmpty optFields then typedObj
            else JSRuntime.DeleteEmptyFields typedObj optFields
        | M.FSharpAnonRecordInfo fields ->
            let obj = 
                (args, fields, typ.Generics)
                |||> Seq.map3 (fun a f g -> 
                    f,
                    MemberKind.Simple,
                        if g.IsOptional then
                            optionalFieldValue g (this.TransformExpression a)
                        else this.TransformExpression a)
                |> List.ofSeq |> Object
            let optFields = 
                (fields, typ.Generics)
                ||> List.map2 (fun f g -> 
                    if g.IsOptional then Some (Value (String f)) else None)
                |> List.choose id
            if List.isEmpty optFields then obj
            else JSRuntime.DeleteEmptyFields obj optFields
        | _ -> this.Error("Unhandled F# compiler generated constructor")

    override this.TransformNewUnionCase(typ, case, args) = 
        let td = typ.Entity
        if erasedUnions.Contains td then
            match args with
            | [] -> Undefined
            | [ a ] -> this.TransformExpression a
            | _ -> this.Error("Erased union constructor expects a single argument")
        else
        match comp.GetCustomType td with
        | M.FSharpUnionInfo u ->
            let i, c = 
                try
                    u.Cases |> Seq.indexed |> Seq.find (fun (_, c) -> c.Name = case)
                with _ ->
                    failwithf "Failed to find union case constructor %s in %s, found: %s" case td.Value.FullName (u.Cases |> Seq.map (fun c -> c.Name) |> String.concat ", ")
            match c.Kind with
            | M.ConstantFSharpUnionCase v ->
                Value v
            | M.SingletonFSharpUnionCase -> 
                match comp.TryLookupClassInfo td with
                | Some (a, cls) -> 
                    let caseField =
                        ConcreteType { typ with Generics = List.map (fun _ -> NonGenericType Definitions.Obj) typ.Generics }
                        |> Definitions.SingletonUnionCase case
                    if comp.HasGraph then
                        let ucMethName = "_unique_" + c.Name
                        let ucMeth = 
                            cls.Methods.Keys 
                            |> Seq.tryFind(fun m -> m.Value.MethodName = ucMethName)
                            |> Option.orElseWith (fun () ->
                                comp.CompilingMethods.Keys |> Seq.tryPick (fun (t, m) ->
                                    if t = typ.Entity && m.Value.MethodName = ucMethName then
                                        Some m
                                    else 
                                        None
                                )
                            )
                        match ucMeth with
                        | Some ucMeth ->
                            this.AddMethodDependency (typ.Entity, ucMeth)
                        | _ ->
                            this.AddTypeDependency typ.Entity
                        this.AddMethodDependency(td, caseField)
                    ItemGet(GlobalAccess a, Value (String case), Pure)
                | None -> this.Error("Failed to find address for singleton union case.")
            | M.NormalFSharpUnionCase _ ->
                this.UnionCtor(typ, i, c.Name, args)  
        | _ -> this.Error("Failed to translate union case creation.")

    override this.TransformUnionCaseTest(expr, typ, case) = 
        if erasedUnions.Contains typ.Entity then
            match case with 
            | "Undefined" -> this.TransformExpression expr ^=== Undefined
            | "Defined" -> this.TransformExpression expr ^!== Undefined
            | "Item" -> Unary(UnaryOperator.``!``, Binary(this.TransformExpression expr, BinaryOperator.instanceof, Global [ "Array" ]))
            | "Array" -> Binary(this.TransformExpression expr, BinaryOperator.instanceof, Global [ "Array" ])
            | _ ->
            let i = int case.[5] - 49 // int '1' is 49
            try
                let t = typ.Generics.[i]
                match this.GetTypeCheckKind t with
                | PlainObject hasNull ->
                    let prevCases =
                        List.init i (fun j ->
                            this.GetTypeCheckKind (typ.Generics.[j]) 
                        )
                    let prevCasesTranslating =
                        prevCases |> List.forall (function 
                            | TypeOf _ | IsInteger | InstanceOf _ | IsDecimal -> true 
                            | IsNull -> not hasNull  
                            | _ -> false
                        )
                    let x = Id.New (mut = false)
                    if prevCasesTranslating then 
                        if hasNull then
                            let v = Id.New(mut = false)
                            Let (v, this.TransformExpression expr,
                                (Var v ^== Value Null) ^|| (Var v |> getItem "constructor") ^=== (Global ["Object"])    
                            )
                        else
                            (this.TransformExpression expr |> getItem "constructor") ^=== (Global ["Object"])
                    else
                        this.Error (sprintf "Translating erased union test failed, case: %s, more than one plain object or null type found" case)
                | _ -> 
                    this.TransformTypeCheck(expr, t)
            with e ->
                this.Error(sprintf "Translating erased union test failed, case: %s, generics: %A"
                    case (typ.Generics |> List.map (fun t -> t.AssemblyQualifiedName)))
        else
        match comp.GetCustomType typ.Entity with
        | M.FSharpUnionInfo u ->
            let i, c = u.Cases |> Seq.indexed |> Seq.find (fun (i, c) -> c.Name = case)
            match c.Kind with
            | M.ConstantFSharpUnionCase v ->
                this.TransformExpression expr ^== Value v
            | _ -> 
                if u.HasNull then
                    let v = Id.New(mut = false)
                    Let (v, this.TransformExpression expr, 
                        (Var v ^!= Value Null) ^&& (ItemGet(Var v, Value (String "$"), Pure) ^== Value (Int i)) 
                    )
                else
                    ItemGet(this.TransformExpression expr, Value (String "$"), Pure) ^== Value (Int i)    
        | _ -> this.Error("Failed to translate union case test.")
    
    override this.TransformUnionCaseGet(expr, typ, case, field) =
        if erasedUnions.Contains typ.Entity then
            let e = this.TransformExpression expr
            // the value is the case value, but TypeScript does not narrow the union type on the case test
            // (`Number.isInteger` is no type guard): cast to the case type
            let caseTyp =
                match comp.GetCustomType typ.Entity with
                | M.FSharpUnionInfo u ->
                    match u.Cases |> List.tryFind (fun c -> c.Name = case) with
                    | Some c ->
                        match c.Kind with
                        | M.NormalFSharpUnionCase [ f ] ->
                            Some (f.UnionFieldType.SubstituteGenerics(Array.ofSeq typ.Generics))
                        | _ -> None
                    | _ -> None
                | _ ->
                    // WebSharper.JavaScript.Union`n: the case UnionjOfn holds the j-th type argument
                    if typ.Entity.Value.FullName.StartsWith "WebSharper.JavaScript.Union`" && case.StartsWith "Union" then
                        match System.Int32.TryParse(case.Substring(5, case.IndexOf "Of" - 5)) with
                        | true, j when j >= 1 && j <= typ.Generics.Length -> Some typ.Generics.[j - 1]
                        | _ -> None
                    else None
            match caseTyp |> Option.map comp.TypeTranslator.TSTypeOf with
            | None | Some TSType.Any -> e
            | Some t -> Cast(t, Cast(TSType.Any, e))
        else
        match comp.GetCustomType typ.Entity with
        | M.FSharpUnionInfo u ->
            let i, c = u.Cases |> Seq.indexed |> Seq.find (fun (_, c) -> c.Name = case)
            match c.Kind with
            | M.ConstantFSharpUnionCase _ ->
                this.Error(sprintf "Getting item of Constant union case: %s.%s" typ.Entity.Value.FullName case) 
            | M.SingletonFSharpUnionCase ->
                this.Error(sprintf "Getting item of argumentless union case: %s.%s" typ.Entity.Value.FullName case) 
            | M.NormalFSharpUnionCase fields -> 
                match fields |> List.tryFindIndex (fun f -> f.Name = field) with
                | Some i ->
                    let obj = this.TransformExpression expr
                    // the case is known here, but TypeScript does not narrow the union value,
                    // so the field is read through `any`, and the result is cast to the field type
                    let obj =
                        if u.Cases.Length < 2 then obj else
                        match obj with
                        | Cast (_, e) -> Cast (TSType.Any, e)
                        | _ -> Cast (TSType.Any, obj)
                    let getField = obj |> getItem ("$" + string i)
                    let fieldTyp = fields.[i].UnionFieldType.SubstituteGenerics(Array.ofSeq typ.Generics)                    
                    match comp.TypeTranslator.TSTypeOf fieldTyp with
                    | TSType.Any -> getField
                    | t -> Cast (t, getField)
                | _ ->
                    this.Error(sprintf "Could not find field of union case: %s.%s.%s" typ.Entity.Value.FullName case field)        
        
        | _ -> this.Error("Failed to translate union case field getter.")

    override this.TransformUnionCaseTag(expr, typ) = 
        if erasedUnions.Contains typ.Entity then
            if typ.Entity.Value.FullName = "WebSharper.JavaScript.Optional`1" then
                Conditional(this.TransformExpression expr ^=== Undefined, Value (Int 0), Value (Int 1))
            elif typ.Entity.Value.FullName = "WebSharper.JavaScript.ItemOrArray`1" then  
                Conditional(Binary(this.TransformExpression expr, BinaryOperator.instanceof, Global [ "Array" ]), Value (Int 1), Value (Int 0))
            else
                let id = Id.New(mut = false)
                let rec checkTypes i gen =
                    match gen with
                    | [ t; _ ] ->
                        Conditional(this.TransformTypeCheck(Var id, t), Value (Int i), Value (Int (i + 1))) 
                    | t :: r ->
                        Conditional(this.TransformTypeCheck(Var id, t), Value (Int i), checkTypes (i + 1) r) 
                    | _ -> this.Error "Erased union type must have 2 or more type arguments"
                Let(id, this.TransformExpression expr, checkTypes 0 typ.Generics)
        else
        match comp.GetCustomType typ.Entity with
        | M.FSharpUnionInfo u ->
            let constantCases = 
                u.Cases |> List.indexed |> List.filter (function (_, { Kind = M.ConstantFSharpUnionCase _ }) -> true | _ -> false)
            if List.isEmpty constantCases then                 
                this.TransformExpression expr |> getItem "$"
            else 
                // TODO: no default tag when all cases are constant valued
                let ev = Id.New (mut = false)
                let b = 
                    (constantCases, Var ev |> getItem "$")
                    ||> List.foldBack (fun (i, c) e -> 
                        match c.Kind with
                        | M.ConstantFSharpUnionCase v ->
                            Conditional(Var ev ^== Value v, Value (Int i), e)
                        | _ -> failwith "impossible"
                    )   
                Let (ev, this.TransformExpression expr, b)
        | _ -> this.Error("Failed to translate union case tag.")

    override this.TransformCtor(typ, ctor, args) =
        match comp.LookupConstructorInfo(typ.Entity, ctor) with
        | Compiled (info, opts, gc, expr) -> 
            this.CompileCtor(info, gc, opts, expr, typ, ctor, args)
        | Compiling (info, gc, expr) ->
            if isInline info then
                this.AnotherNode().CompileConstructor(info, expr, typ.Entity, ctor)
                this.TransformCtor(typ, ctor, args)
            else 
                this.CompileCtor(info.CompiledMember, gc, info.Optimizations, expr, typ, ctor, args)
        | CustomTypeMember ct ->  
            try
                this.CustomTypeConstructor(typ, ct, ctor, args)
            with _ ->
                this.Error("Failed to translate compiler generated constructor")
        | LookupMemberError err ->
            comp.AddError (this.CurrentSourcePos, err)
            Appl((errorPlaceholderWith (string err)), args |> List.map this.TransformExpression, NonPure, None)
                  
    override this.TransformChainedCtor(isBase, typ, ctor, args) =
        let norm = this.TransformCtor(typ, ctor, args)
        let bcall func args = 
            if isBase then 
                Appl(Base, args, NonPure, None)
            else 
                Appl(JSThis, args, NonPure, None)
        let rec chainedCall expr =
            match expr with
            | New (func, _, a) ->
                Some (bcall func a)
            // This is allowing some simple inlines
            | Let (i1, a1, New(func, _, [Var v1])) when i1 = v1 ->
                Some (bcall func [a1])
            | Let (i1, a1, Let (i2, a2, New(func, _, [Var v1; Var v2]))) when i1 = v1 && i2 = v2 ->
                Some (bcall func [a1; a2])
            | Application (func, a, _) ->
                Some (bcall func a)
            // arguments that the inline does not use, or does not pass on as they are, are evaluated before the call
            | Let (i, v, body) ->
                chainedCall body |> Option.map (fun call -> Let (i, v, call))
            | Sequential exprs when not (List.isEmpty exprs) ->
                let before, last = exprs |> List.splitAt (exprs.Length - 1)
                chainedCall last.Head |> Option.map (fun call -> Sequential (before @ [ call ]))
            | _ -> None
        let def () =
            match chainedCall norm with
            | Some call -> call
            | None ->
                let err = sprintf "Base constructor is an Inline that is not a single 'new' call: %s" (Debug.PrintExpression norm)
                comp.AddError (this.CurrentSourcePos, SourceError err)
                Appl((errorPlaceholderWith (string err)), args |> List.map this.TransformExpression, NonPure, None)
        if currentIsInline then
            norm
        else def()
        
        //let norm = this.TransformCtor(typ, ctor, args)
        //let baseAddr() =
        //    if isBase then
        //        match comp.TryLookupClassInfo(typ.Entity) with
        //        | Some (a, _) -> Some a
        //        | _ -> None
        //    else
        //        match comp.TryLookupClassInfo(typ.Entity) with
        //        | Some (_, { BaseClass = Some { Entity = bTyp } }) ->
        //            match comp.TryLookupClassInfo(bTyp) with
        //            | Some (a, _) -> Some a
        //            | _ -> None
        //        | _ -> None
        //let trBaseCall x =
        //    match thisVar with
        //    | None -> x 
        //    | Some v ->
        //        match baseAddr() with
        //        | Some a ->
        //            TransformBaseCall(fun args ->
        //                JSRuntime.Base (Var v) (GlobalAccess a) args
        //                //Appl(GlobalAccess a |> getItem "call", Var v :: args, NonPure, None)    
        //            ).TransformExpression(x)
        //        | None -> Undefined
        //let def () =
        //    let isSuper =
        //        match thisVar with
        //        | None -> 
        //            match currentNode with
        //            | M.ConstructorNode(typ, ctor) ->
        //                comp.TryLookupClassInfo typ |> Option.exists (fun (_, cls) -> Option.isSome cls.BaseClass)
        //            | _ -> false
        //        | _ -> false
        //    let bind key value body = Let (key, value, body)
        //    let bcall func args =
        //        let baseAddr = baseAddr()
        //        if isBase && Option.isSome baseAddr then
        //            //Appl(Base, args, NonPure, None)
        //            JSRuntime.Base This (GlobalAccess baseAddr.Value) args
        //        elif currentIsInline || Option.isSome thisVar then
        //            let t = match thisVar with Some v -> Var v | _ -> This
        //            Appl(func |> getItem "call", t :: args, NonPure, None)
        //        else
        //            let subs info expr =
        //                match info with
        //                | M.Inline _ ->
        //                    norm
        //                | _ ->
        //                match expr with
        //                | I.Function (cargs, _, _, cbody) ->
        //                    //let args =
        //                    //    match info with
        //                    //    | M.NewIndexed _ ->
        //                    //        // remove index parameter
        //                    //        List.tail args
        //                    //    | _ -> args
        //                    List.foldBack2 bind cargs args (StatementExpr (cbody, None)) |> Substitution([]).TransformExpression  
        //                | _ ->
        //                    failwith "Expecting a function as compiled form of constructor"
        //            match comp.LookupConstructorInfo(typ.Entity, ctor) with
        //            | Compiled (info, _, _, expr) ->
        //                subs info expr
        //            | Compiling (info, _, expr) ->
        //                this.AnotherNode().CompileConstructor(info, expr, typ.Entity, ctor)
        //                match comp.LookupConstructorInfo(typ.Entity, ctor) with
        //                | Compiled (info, _, _, expr) ->
        //                    subs info expr
        //                | _ -> failwith "should be compiled"
        //            | _ -> failwith "should be compiled"
        //    match norm with
        //    | New (func, ts, a) ->
        //        bcall func a
        //    // This is allowing some simple inlines
        //    | Let (i1, a1, New(func, ts, Var v1 :: r)) when i1 = v1 ->
        //        bcall func (a1 :: r)
        //    | Let (i1, a1, Let (i2, a2, New(func, ts, Var v1 :: Var v2 :: r))) when i1 = v1 && i2 = v2 ->
        //        bcall func (a1 :: a2 :: r)
        //    | _ ->
        //        let err = sprintf "Base constructor is an Inline that is not a single 'new' call: %s" (Debug.PrintExpression norm)
        //        comp.AddError (this.CurrentSourcePos, SourceError err)
        //        Appl(errorPlaceholder, args |> List.map this.TransformExpression, NonPure, None)
        //if currentIsInline then
        //    match thisVar with
        //    | None -> norm
        //    | Some _ -> def()
        //else def()
        //|> trBaseCall

    //override this.TransformCctor(typ) =
    //    let typ = comp.FindProxied typ
    //    if cctorCalls |> Set.contains typ then Undefined else
    //    cctorCalls <- cctorCalls |> Set.add typ
    //    match comp.CompilingStaticConstructors.TryFind typ with
    //    | Some st ->
    //        this.AnotherNode().CompileStaticConstructor(st, typ)
    //    | _ -> ()
    //    match comp.TryLookupStaticConstructorAddress typ with
    //    | Some cctor ->
    //        if comp.HasGraph then
    //            this.AddTypeDependency typ
    //        if currentIsInline then 
    //            hasDelayedTransform <- true
    //            Cctor(typ) 
    //        else
    //            Appl(GlobalAccess cctor, [], NonPure, Some 0)
    //    | None -> Undefined

    override this.TransformFunction(a, arr, ret, b) =
        Function(a, arr, ret, this.TransformStatement b)

    override this.TransformFuncDeclaration(a, b, c, d, e) =
        FuncDeclaration(a, b, c, this.TransformStatement d, e)
    
    override this.TransformCoalesce(a, b, c) =
        Binary(this.TransformExpression a, BinaryOperator.``??``, this.TransformExpression c) 

    override this.TransformObjectExpr(typ, ctor, ovr) =
        let rec getOverrideNameAndKind typ (meth: Method) fallback =
            match comp.LookupMethodInfo(typ, meth, false) with
            | Compiled (M.Instance (name, kind, _), _, _, _) 
            | Compiling ({ CompiledMember = M.Instance (name, kind, _) }, _, _) ->
                name, kind
            // a class overriding a method of System.Object has the same names
            | _ when typ = Definitions.Object && meth.Value.MethodName = "ToString" -> "toString", MemberKind.Simple
            | _ when typ = Definitions.Object -> meth.Value.MethodName, MemberKind.Simple
            | LookupMemberError err ->
                let fail() =
                    this.Error err |> ignore
                    "$$ERROR$$", MemberKind.Simple
                if not fallback then
                    match comp.TryLookupInterfaceInfo typ with
                    | Some ii ->
                        let methodByName =
                            ii.Methods.Keys |> Seq.where (fun m -> m.Value.MethodName = meth.Value.MethodName) |> Array.ofSeq
                        match methodByName with
                        | [| m |] -> getOverrideNameAndKind typ m true
                        | _ -> fail()
                    | _ ->
                        match comp.TryLookupClassInfo typ with
                        | Some (_, ci) ->
                            let methodByName =
                                ci.Methods.Keys |> Seq.where (fun m -> m.Value.MethodName = meth.Value.MethodName) |> Array.ofSeq
                            match methodByName with
                            | [| m |] -> getOverrideNameAndKind typ m true
                            | _ -> fail()
                        | _ ->
                            fail()
                else
                    fail()
            | _ -> 
                // an interface method with an inline default implementation, like those of IEnumerable<T>
                match comp.TryLookupInterfaceInfo typ |> Option.bind (fun ii -> ii.Methods.TryFind meth) with
                | Some (name, kind, _) -> name, kind
                | _ ->
                    this.Error (sprintf "Could not get name of abstract method %s.%s" typ.Value.FullName meth.Value.MethodName) |> ignore
                    "$$ERROR$$", MemberKind.Simple
        let isSequence = ovr |> List.exists (fun (t, _, _) -> t = Definitions.SeqType)
        match comp.TryLookupClassInfo(typ.TypeDefinition) with
        | Some (addr, _) when not (comp.IsInterface(typ.TypeDefinition)) ->
            let trCtor = 
                ctor |> Option.map (fun e ->
                    let trE = 
                        match e with
                        | I.Ctor (t, c, args) -> this.TransformChainedCtor(true, t, c, args)
                        | _ -> this.TransformExpression e
                    ClassConstructor([], None, Some (ExprStatement trE), TSType.Any, Modifiers.None) // TODO signature
                )
            let instanceInfo kind =
                {
                    IsStatic = false
                    Modifiers = Modifiers.None
                    IsAbstract = false
                    Kind = kind
                    FuncKind = FuncKind.Normal
                }
            let trOvr =
                ovr |> List.map (
                    fun (t, m, e) ->                    
                        let name, kind = getOverrideNameAndKind t m false
                        match e with 
                        //| FuncWithThis (thisParam, pars, ret, body) ->
                        //    let bodyWithThis = SubstituteVar(thisParam, This).TransformStatement body
                        //    ClassMethod(instanceInfo kind, name, pars, Some (this.TransformStatement bodyWithThis), TSType.Any) // TODO signature
                        | Function (pars, thisVar, ret, body) ->
                            // TODO signature
                            // the return type of a generic method is a type parameter, which an inferred type (`void` for a
                            // body that throws) would not match
                            let signature =
                                if m.Value.Generics > 0 then
                                    TSType.Function(None, [], None, TSType.Named [ "any" ])
                                else TSType.Any
                            ClassMethod(instanceInfo kind, name, pars, thisVar, Some (this.TransformStatement body), signature)
                        | _ -> failwithf "Unexpected expression for body in F# object expression: %A" e
                )
            let bgen =
                match typ with
                | ConcreteType t -> t.Generics |> List.map comp.TypeTranslator.TSTypeOf
                | _ -> []
            let iterator =
                if isSequence then
                    let getEnumerator = ItemGet(JSThis, Value (String "GetEnumerator"), Pure)
                    let body = Return (JSRuntime.IteratorOf (Appl(getEnumerator, [], NonPure, Some 0)))
                    [ ClassMethod(instanceInfo MemberKind.Simple, "[Symbol.iterator]", [], None, Some body, TSType.Any) ]
                else []
            New(ClassExpr(None, Some (GlobalAccess addr), Option.toList trCtor @ trOvr @ iterator, [], bgen), [], [])
        | _ -> 
            let obj =                
                Object (
                    ovr |> List.map (fun (t, m, e) ->
                        let name, kind = getOverrideNameAndKind t m false
                        name, kind, this.TransformExpression e
                    )
                )
            let obj = if isSequence then JSRuntime.AsIterable obj else obj
            match ctor with 
            | None -> obj        
            | Some c ->
                let trC = this.TransformExpression c
                let isPure =
                    match c with
                    | I.Ctor (t, c, args) ->
                        match comp.LookupConstructorInfo(t.Entity, c) with
                        | Compiled (_, opts, _, _) ->
                            opts.Purity = Pure
                        | _ -> false
                    | _ -> false
                if isPure then
                    obj
                else
                    let r = Id.New(mut = false, typ = typ)
                    Let (r, obj, 
                        Sequential [
                            Substitution([], Var r).TransformExpression(this.TransformExpression c)
                            Var r
                        ]
                    )  

    override this.TransformLet (a, b, c) =
        if CountVarOccurence(a).Get(c) = 1 then
            boundVars.Add(a, b)
            let trC = this.TransformExpression(c)
            if boundVars.Remove a then
                let trB = this.TransformExpression(b)
                Let(a, trB, trC)
            else trC
        else
            base.TransformLet(a, b, c)

    override this.TransformFieldGet (expr, typ, field) =
        if comp.HasGraph then
            this.AddTypeDependency typ.Entity
        match comp.LookupFieldInfo (typ.Entity, field) with
        | CompiledField (f, ro, ftyp) ->
            match f with
            | M.InstanceField fname ->
                this.TransformExpression expr.Value |> getItemRO fname ro
            | M.StaticField fname ->
                // the optimizer takes a `GlobalAccess` for a constant
                if ro then
                    this.Static(typ, fname)
                else
                    this.Static(typ) |> getItemRO fname false
            | M.OptionalField fname -> 
                JSRuntime.GetOptionalOfType ftyp (this.TransformExpression expr.Value |> getItemRO fname ro)
            | M.IndexedField i ->
                this.TransformExpression expr.Value |> getIndexRO i ro
            | M.VarField v ->
                comp.VarFieldIds.Add v |> ignore
                Var v
        | CustomTypeField ct ->
            match ct with
            | M.FSharpUnionCaseInfo case ->
                match case.Kind with
                | M.NormalFSharpUnionCase fields ->
                    let fName = "$" + string (fields |> List.findIndex (fun f -> f.Name = field))
                    this.TransformExpression expr.Value |> getItem fName
                | _ -> this.Error "Constant union case should not have fields" 
            | M.FSharpRecordInfo fields ->
                match fields |> List.tryFind (fun f -> f.Name = field) with
                | Some f ->
                    let name = f.JSName
                    if f.Optional then
                        JSRuntime.GetOptionalOfType f.RecordFieldType (this.TransformExpression expr.Value |> getItemRO name (not f.IsMutable))
                    else
                        this.TransformExpression expr.Value |> getItemRO name (not f.IsMutable)
                | _ -> this.Error(sprintf "Could not find field of F# record type: %s.%s" typ.Entity.Value.FullName field)
            | M.FSharpAnonRecordInfo fields ->
                let fOpt =
                    (fields, typ.Generics)
                    ||> List.map2 (fun f g ->
                        if f = field then Some (f, g) else None    
                    )
                    |> List.tryPick id
                match fOpt with
                | Some (name, g) ->
                    if g.IsOptional then
                        JSRuntime.GetOptionalOfType g (this.TransformExpression expr.Value |> getItem name)
                    else
                        this.TransformExpression expr.Value |> getItemRO name false
                | _ -> this.Error(sprintf "Could not find field of F# anonymous record type: %s.%s" typ.Entity.Value.FullName field)
            | M.FSharpUnionInfo _ -> this.Error "Union base type should not have fields"   
            | _ -> failwith "CustomTypeField error"          
        | PropertyField (getter, _) ->
            match getter with
            | Some m -> 
                this.TransformCall (expr, typ, NonGeneric m, [])   
            | _ -> this.Error(sprintf "Could not getter of F# field: %s.%s" typ.Entity.Value.FullName field)
        | LookupFieldError err ->
            this.Error err

    override this.TransformFieldSet (expr, typ, field, value) =
        if comp.HasGraph then
            this.AddTypeDependency typ.Entity
        match comp.LookupFieldInfo (typ.Entity, field) with
        | CompiledField (f, _, _) ->
            match f with
            | M.InstanceField fname ->
                ItemSet(this.TransformExpression expr.Value, Value (String fname), this.TransformExpression value) 
            | M.StaticField fname ->
                CombineExpressions [
                    //this.TransformCctor typ.Entity
                    this.StaticSet(typ, fname, this.TransformExpression value)
                ]
            | M.OptionalField fname -> 
                JSRuntime.SetOptional (this.TransformExpression expr.Value) (Value (String fname)) (this.TransformExpression value)
            | M.IndexedField i ->
                ItemSet(this.TransformExpression expr.Value, Value (Int i), this.TransformExpression value) 
            | M.VarField v ->
                comp.VarFieldIds.Add v |> ignore
                VarSet(v, this.TransformExpression value)
        | CustomTypeField ct ->
            match ct with
            | M.FSharpRecordInfo fields ->
                match fields |> List.tryPick (fun f -> if f.Name = field then Some (f.JSName, f.Optional) else None) with
                | Some (name, isOpt) ->
                    if isOpt then
                        JSRuntime.SetOptional (this.TransformExpression expr.Value) (Value (String name)) (this.TransformExpression value)
                    else
                        ItemSet(this.TransformExpression expr.Value, Value (String name), this.TransformExpression value)
                | _ -> this.Error(sprintf "Could not find field of F# record type: %s.%s" typ.Entity.Value.FullName field)
            | M.FSharpAnonRecordInfo fields ->
                let fOpt =
                    (fields, typ.Generics)
                    ||> List.map2 (fun f g ->
                        if f = field then Some (f, g.IsOptional) else None    
                    )
                    |> List.tryPick id
                match fOpt with
                | Some (name, isOpt) ->
                    if isOpt then
                        JSRuntime.SetOptional (this.TransformExpression expr.Value) (Value (String name)) (this.TransformExpression value)
                    else
                        ItemSet(this.TransformExpression expr.Value, Value (String name), this.TransformExpression value)
                | _ -> this.Error(sprintf "Could not find field of F# anonymous record type: %s.%s" typ.Entity.Value.FullName field)
            | M.FSharpUnionCaseInfo _ -> this.Error "Union case field should not be set" 
            | M.FSharpUnionInfo _ -> this.Error "Union base type should not have fields"   
            | _ -> failwith "CustomTypeField error"          
        | PropertyField (_, setter) ->
            match setter with
            | Some m -> 
                this.TransformCall (expr, typ, NonGeneric m, [value])   
            | _ -> this.Error(sprintf "Could not find setter of property: %s.%s" typ.Entity.Value.FullName field)
        | LookupFieldError err ->
            comp.AddError (this.CurrentSourcePos, err)
            Sequential [ this.TransformExpression value; errorPlaceholderWith (string err) ]

    member this.GetTypeCheckKind typ =
        match typ with
        | ConcreteType { Entity = t; Generics = gs } ->
            match t.Value.FullName with
            | "System.Void" ->                                                                
                TypeOf "undefined"
            | "Microsoft.FSharp.Core.Unit" ->
                IsNull  
            | "WebSharper.JavaScript.Object" ->
                TypeOf "object"
            | "WebSharper.JavaScript.Boolean"
            | "System.Boolean" ->
                TypeOf "boolean"
            | "WebSharper.JavaScript.Number"
            | "System.Char"
            | "System.Single"
            | "System.Double" ->
                TypeOf "number"
            | "System.Byte"
            | "System.SByte"
            | "System.Int16"
            | "System.Int32"
            | "System.UInt16"
            | "System.UInt32" ->
                IsInteger
            | "System.Numerics.BigInteger"
            | "System.Int64"
            | "System.UInt64" ->
                TypeOf "bigint"            
            | "System.String" ->
                TypeOf "string"
            | "System.Decimal" ->
                IsDecimal
            | "WebSharper.JavaScript.Error"
            | "System.Exception" ->
                InstanceOf (Address.Lib "Error")
            | "WebSharper.JavaScript.Array"
            | "System.Array" ->
                InstanceOf (Address.Lib "Array")
            | "System.Collections.Generic.List`1" ->
                IsList
            | "WebSharper.JavaScript.Function" ->
                TypeOf "function"
            | "WebSharper.JavaScript.Optional`1" ->
                Union [ this.GetTypeCheckKind gs.Head; TypeOf "undefined" ]
            | "WebSharper.JavaScript.Optional`1+Undefined" ->
                TypeOf "undefined"
            | "WebSharper.JavaScript.Optional`1+Defined" ->
                this.GetTypeCheckKind gs.Head
            | "WebSharper.JavaScript.ItemOrArray`1" ->
                Union [ this.GetTypeCheckKind gs.Head; InstanceOf (Address.Lib "Array") ]
            | "WebSharper.JavaScript.ItemOrArray`1+Item" ->
                TypeOf "undefined"
            | "WebSharper.JavaScript.ItemOrArray`1+Array" ->
                this.GetTypeCheckKind gs.Head
            | tN ->
                if tN.StartsWith "WebSharper.JavaScript.Union`" then
                    if tN.Length = 29 then
                        Union (gs |> List.map this.GetTypeCheckKind) 
                    else 
                        let j = int (tN.Substring(35, 1))
                        this.GetTypeCheckKind gs.[j - 1]
                else
                match comp.TryLookupClassAddressOrCustomType t with
                | Choice1Of2 a ->
                    if comp.IsInterface(t) then
                        OtherTypeCheck
                    else
                        InstanceOf a
                | Choice2Of2 ct -> 
                    match ct with
                    | M.DelegateInfo _ ->
                        TypeOf "function"
                    | M.FSharpRecordInfo _
                    | M.FSharpAnonRecordInfo _
                    | M.StructInfo ->
                        PlainObject false
                    | M.FSharpUnionInfo ui ->
                        PlainObject ui.HasNull
                    | M.FSharpUnionCaseInfo uci ->
                        PlainObject (uci.Kind = M.ConstantFSharpUnionCase Null)
                    | _ ->
                        OtherTypeCheck
        | _ ->
            OtherTypeCheck 

    override this.TransformCoerce(expr, fromTyp, toTyp) =
        let trExpr = this.TransformExpression(expr)
        let f = comp.TypeTranslator.TSTypeOf fromTyp
        let t = comp.TypeTranslator.TSTypeOf toTyp
        match f, t with
        | _ when f = t -> trExpr
        | _ ->
        if currentIsInline then
            hasDelayedTransform <- true
            Coerce(trExpr, fromTyp, toTyp)
        else
            Cast(t, trExpr) 

    override this.TransformValue (value) = 
        match value with
        | Literal.Decimal x ->
            // no JavaScript literal, created from its bits
            let bits = NewArray [ for b in System.Decimal.GetBits x -> Value (Int b) ]
            this.TransformExpression(Ctor(NonGeneric Definitions.Decimal, decimalBitsCtor, [ bits ]))
        | Literal.Single x when System.Single.IsInfinity x ->
            Global [ "Infinity" ]
        | Literal.Single x when System.Single.IsNegativeInfinity x ->
            Unary(UnaryOperator.``-``, Global [ "Infinity" ])
        | Literal.Single x when System.Single.IsNaN x ->
            Global [ "NaN" ]
        | Literal.Double x when System.Double.IsInfinity x ->
            Global [ "Infinity" ]
        | Literal.Double x when System.Double.IsNegativeInfinity x ->
            Unary(UnaryOperator.``-``, Global [ "Infinity" ])
        | Literal.Double x when System.Double.IsNaN x ->
            Global [ "NaN" ]
        | _ -> 
            Value value

    override this.TransformTypeCheck(expr, typ) =
        // a nullable with a value is the value itself
        let typ =
            match typ with
            | ConcreteType { Entity = t; Generics = [ g ] } when t.Value.FullName = "System.Nullable`1" -> g
            | _ -> typ
        match typ with
        | ConcreteType td ->
            if comp.HasGraph then
                this.AddTypeDependency td.Entity
        | _ -> ()
        let trExpr = this.TransformExpression expr
        match this.GetTypeCheckKind typ |> tryGetTypeCheck trExpr with
        | Some res -> res
        | _ ->
        match typ with
        | ConcreteType { Entity = t; Generics = gs } ->
            if erasedUnions.Contains t then Value (Bool true) else
            match t.Value.FullName with
            | "Microsoft.FSharp.Core.FSharpChoice`2"
            | "Microsoft.FSharp.Core.FSharpChoice`3"
            | "Microsoft.FSharp.Core.FSharpChoice`4"
            | "Microsoft.FSharp.Core.FSharpChoice`5"
            | "Microsoft.FSharp.Core.FSharpChoice`6"
            | "Microsoft.FSharp.Core.FSharpChoice`7" ->
                trExpr
            | tname ->
                let warnIgnoringGenerics() =
                    if not (List.isEmpty gs) then
                        this.Warning ("Type test in JavaScript translation is ignoring erased type parameter.")
                match comp.TryLookupInterfaceInfo t with
                | Some ii ->
                    warnIgnoringGenerics()
                    // TODO if we already know it's an object we could skip "object" test
                    let checkInterface t (ii: M.InterfaceInfo) e =
                        this.AddMethodDependency(t, isFunctionMethodForInterface t)
                        Appl(GlobalAccess ({ ii.Address with Address = [ isFunctionNameForInterface t ] }), [ e ], Pure, Some 1)
                    let check e =
                        // the .NET collections have only the generic GetEnumerator in JavaScript
                        match comp.TryLookupInterfaceInfo Definitions.SeqType with
                        | Some seqInfo when tname = "System.Collections.IEnumerable" ->
                            checkInterface Definitions.SeqType seqInfo e ^|| checkInterface t ii e
                        | _ -> checkInterface t ii e
                    let i = Id.New(mut = false)
                    // the collection interfaces that arrays and strings also implement
                    let builtIn =
                        match tname with
                        | "System.Collections.IEnumerable" ->
                            [ InstanceOf (Address.Lib "Array"); TypeOf "string" ]
                        | "System.Collections.Generic.IEnumerable`1" when gs = [ NonGenericType Definitions.Char ] ->
                            [ InstanceOf (Address.Lib "Array"); TypeOf "string" ]
                        | "System.Collections.Generic.IEnumerable`1"
                        | "System.Collections.ICollection"
                        | "System.Collections.Generic.ICollection`1"
                        | "System.Collections.Generic.IReadOnlyCollection`1"
                        | "System.Collections.IList"
                        | "System.Collections.Generic.IList`1"
                        | "System.Collections.Generic.IReadOnlyList`1" ->
                            [ InstanceOf (Address.Lib "Array") ]
                        | _ -> []
                        |> List.choose (tryGetTypeCheck (Var i))
                    let implements = (tryGetTypeCheck (Var i) (TypeOf "object")).Value ^&& check (Var i)
                    Let(i, trExpr, List.foldBack (^||) builtIn implements)
                | _ ->
                    match comp.TryLookupClassAddressOrCustomType t with
                    | Choice1Of2 a ->
                        warnIgnoringGenerics()
                        Binary(trExpr, BinaryOperator.instanceof, GlobalAccess a)
                    | Choice2Of2 ct -> 
                        match ct with
                        | M.FSharpUnionInfo _ ->
                            Value (Bool true)    
                        | M.FSharpUnionCaseInfo c ->
                            let tN = t.Value.FullName
                            let lastPlus = tN.LastIndexOf '+'
                            let nestedIn = tN.[.. lastPlus - 1]
                            let parentGenParams =
                                let nested = tN.[lastPlus + 1 ..]
                                match nested.IndexOf '`' with
                                | -1 -> gs
                                | i -> 
                                    // if the nested type has generic parameters, remove them from the type parameter list
                                    gs |> List.take (List.length gs - int nested.[i + 1 ..])
                            let uTyp = { Entity = TypeDefinition { t.Value with FullName = nestedIn } ; Generics = parentGenParams } 
                            let i = Id.New (mut = false)
                            match this.TransformTypeCheck(Var i, ConcreteType uTyp) with
                            | Value (Bool true) -> // in case of erased union
                               this.TransformUnionCaseTest(trExpr, uTyp, c.Name)
                            | testParent ->
                                warnIgnoringGenerics()
                                Let (i, trExpr, testParent ^&& this.TransformUnionCaseTest(Var i, uTyp, c.Name)) 
                        | _ -> 
                            this.Error(sprintf "Failed to compile a type check for type '%s'" tname)
        | TypeParameter _ | StaticTypeParameter _ -> 
            if currentIsInline then
                hasDelayedTransform <- true
                TypeCheck(trExpr, typ)
            else 
                this.Error("Using a type test on a type parameter requires the Inline attribute.")
        | ArrayType (elemTyp, _) ->
            // the element type is erased: any array matches
            match elemTyp with
            | ConcreteType { Entity = e } when e = Definitions.Obj -> ()
            | _ -> this.Warning("Type test on an array type only checks for an array in JavaScript, the element type is not checked.")
            Appl(Global [ "Array"; "isArray" ], [ trExpr ], Pure, Some 1)
        | FSharpFuncType _ -> this.Error("Type tests do not support F# function type, check against WebSharper.JavaScript.Function.")   
        | _ ->  this.Error("Failed to compile a type check.")
