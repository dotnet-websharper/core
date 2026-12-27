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

module WebSharper.Compiler.Recognize
                      
open System.Collections.Generic

open WebSharper.Core
open WebSharper.Core.AST

module I = WebSharper.Core.JavaScript.Identifier
module S = WebSharper.Core.JavaScript.Syntax
module P = WebSharper.Core.JavaScript.Parser
type SB = WebSharper.Core.JavaScript.Syntax.BinaryOperator
module M = WebSharper.Core.Metadata

module IS = IgnoreSourcePos

let GetMutableExternals (meta: M.Info) =
    let res = HashSet()

    let registerInstanceAddresses (cls: M.ClassInfo) (baseAddr: Hashed<_>) =
        for { CompiledForm = fi; ReadOnly = readOnly } in cls.Fields.Values do
            if not readOnly then
                match fi with
                | M.InstanceField n
                | M.OptionalField n ->
                    res.Add (Hashed (n :: baseAddr.Value)) |> ignore
                | _ -> () 

        let addMember (m: Method) e =
            if m.Value.MethodName.StartsWith "set_" then
                match e with
                | IS.Function(_, Some t, _, IS.ExprStatement(IS.ItemSet(IS.Var t2, IS.Value (String n), _))) when t = t2 ->
                    res.Add (Hashed (n :: baseAddr.Value)) |> ignore
                | IS.Unary(UnaryOperator.``void``, IS.ItemSet(Hole(0), IS.Value (String n), Hole(1))) ->
                    res.Add (Hashed (n :: baseAddr.Value)) |> ignore
                | _ -> ()

        for KeyValue(m, { Expression = e }) in cls.Methods do
            addMember m e
       
        for KeyValue((_, m), { Expression = e }) in cls.Implementations do
            addMember m e

    let tryRegisterInstanceAddresses typ (a: Address) =
        match typ with
        | ConcreteType ct ->
            match meta.Classes.TryGetValue ct.Entity with
            | true, (_, _, Some fcls) ->
                a.JSAddress |> Option.iter (Hashed >> registerInstanceAddresses fcls)
            | _ -> ()
        | _ -> ()
    
    for cls in meta.ClassInfos do
        //for fi, readOnly, ftyp in cls.Fields.Values do
        //    match fi with
        //    | M.StaticField a ->
        //        if not readOnly then
        //            a.JSAddress |> Option.iter (res.Add >> ignore)
        //        tryRegisterInstanceAddresses ftyp a
        //    | _ -> () 

        let addMember (m: Method) e =
            if m.Value.MethodName.StartsWith "set_" then
                match e with
                | IS.Function(_, _, _, IS.ExprStatement(IS.ItemSet(IS.GlobalAccess a, IS.Value (String n), _)))
                | IS.Unary(UnaryOperator.``void``, IS.ItemSet(IS.GlobalAccess a, IS.Value (String n), Hole(0))) ->
                    a.JSAddress |> Option.iter (fun a -> res.Add (Hashed (n :: a)) |> ignore)
                | _ -> ()
            elif m.Value.MethodName.StartsWith "get_" then
                match e with
                | IS.Function(_, _, _, IS.Return(IS.GlobalAccess a))
                | IS.GlobalAccess a ->
                    tryRegisterInstanceAddresses m.Value.ReturnType a 
                | _ -> ()

        for KeyValue(m, { Expression = e }) in cls.Methods do
            addMember m e
       
        for KeyValue((_, m), { Expression = e }) in cls.Implementations do
            addMember m e

    res

/// A step of a destructuring
type private BindingStep =
    /// Holds a value used by the next steps
    | Temporary of Id * Expression
    /// Sets a variable or member in the pattern
    | Target of S.Expression * Expression

/// The variables in a destructuring pattern
let rec private patternIds (pattern: S.Expression) : list<S.Id> =
    match S.IgnoreExprPos pattern with
    | S.Var id -> [ id ]
    | S.Binary (e, SB.``=``, _)
    | S.Spread e
    | S.ComputedMember (_, e) -> patternIds e
    | S.NewObject fields -> fields |> List.collect (fun (_, _, e) -> patternIds e)
    | S.NewArray items -> items |> List.choose id |> List.collect patternIds
    | _ -> []

/// The variables that a parameter or variable declaration creates
let private boundIds (id: S.Id) =
    match id.Pattern with
    | Some p -> patternIds p
    | None -> [ id ]

/// The variables of a declaration. In TypeScript, the type of an object literal or a class does not have the members that
/// the code adds later, a variable without a type annotation is `any` instead.
let private declaredIds (id: S.Id, value: option<S.Expression>) =
    match value |> Option.map S.IgnoreExprPos with
    | Some (S.NewObject _ | S.ClassExpr _) when id.Pattern.IsNone && id.Type.IsNone ->
        [ { id with Type = Some (S.Var (S.Id.New("any", typn = true))) } ]
    | _ -> boundIds id

/// The `let`, `const`, `class` and function declarations of a block, with a flag if it can be assigned
let private blockIds (statements: S.Statement list) =
    statements |> List.collect (fun s ->
        match S.IgnoreStatementPos s with
        | S.Vars (vs, (S.LetDecl | S.ConstDecl as kind)) ->
            vs |> List.collect declaredIds |> List.map (fun i -> i, kind = S.LetDecl)
        | S.Class (id, baseClass, _, _, members) ->
            declaredIds (id, Some (S.ClassExpr (None, None, [], members))) |> List.map (fun i -> i, true)
        | S.Function (id, _, _, _) -> [ id, true ]
        | _ -> []
    )

/// The `var` declarations inside statements, not looking into functions
let rec private varIds (statement: S.Statement) : list<S.Id> =
    let ofVars vs = vs |> List.collect declaredIds
    match statement with
    | S.StatementPos (s, _)
    | S.StatementComment (s, _)
    | S.Labelled (_, s)
    | S.Do (s, _)
    | S.While (_, s)
    | S.For (_, _, _, s)
    | S.ForIn (_, _, s)
    | S.ForOf (_, _, s, _) -> varIds s
    | S.Vars (vs, S.VarDecl) -> ofVars vs
    | S.ForVars (S.VarDecl, vs, _, _, s) -> ofVars vs @ varIds s
    | S.ForVars (_, _, _, _, s) -> varIds s
    | S.ForVarIn (id, _, _, s)
    | S.ForDeclIn (S.VarDecl, id, _, s)
    | S.ForDeclOf (S.VarDecl, id, _, s, _) -> boundIds id @ varIds s
    | S.ForDeclIn (_, _, _, s)
    | S.ForDeclOf (_, _, _, s, _) -> varIds s
    | S.Block ss -> ss |> List.collect varIds
    | S.If (_, a, b)
    | S.TryFinally (a, b) -> varIds a @ varIds b
    | S.TryWith (a, _, b, c) -> varIds a @ varIds b @ (c |> Option.map varIds |> Option.defaultValue [])
    | S.Switch (_, cases) ->
        cases |> List.collect (function S.Case (_, ss) | S.Default ss -> ss |> List.collect varIds)
    | _ -> []

type private Environment =
    {
        Vars : list<IDictionary<string, Expression>>
        /// The outermost scope of the current function, where its `var` declarations belong
        FunctionVars : IDictionary<string, Expression>
        /// All variables of the current function
        Locals : ResizeArray<Id>
        Inputs : list<Expression>
        Labels : Map<string, Id>
        This : ref<option<Id>>
        Purity : Purity
        MutableExternals : HashSet<Hashed<list<string>>>
        Import : option<Address>
        ExpectedDollarVars : string[]
        UnknownArgs : HashSet<string>
        AssemblyName : string
        /// Names of the generic parameters of the member, class generics first
        GenericNames : list<string>
    }

    static member New(thisArg, isDirect, isPure, args, ext, import, dollarVars, asm, genericNames) =
        // TODO : add  `arguments` to scope
        let mainScope =
            Option.toList thisArg @ args
            |> Seq.mapi (fun i (a: Id) ->                    
                let isThis = Some a = thisArg
                let v = Var a
                [ 
                    yield "$" + string i, v
                    match a.Name with
                    | Some n -> yield "$" + n, v
                    | _ -> ()
                    if isThis then yield "$this", v
                ] 
            ) |> Seq.concat |> dict
        let functionVars = Dictionary() :> IDictionary<_, _>
        {
            Vars = [ functionVars; mainScope ]
            FunctionVars = functionVars
            Locals = ResizeArray()
            Inputs = 
                if isDirect then [] 
                else (Option.toList thisArg @ args) |> List.map Var
            Labels = Map.empty
            This = ref thisArg
            Purity = if isPure then Pure else NonPure
            MutableExternals = ext
            Import = import
            ExpectedDollarVars = dollarVars
            UnknownArgs = HashSet()
            AssemblyName = asm
            GenericNames = genericNames
        }

    static member Empty =
        {
            Vars = []
            FunctionVars = Dictionary()
            Locals = ResizeArray()
            Inputs = []
            Labels = Map.empty
            This = ref None
            Purity = NonPure
            MutableExternals = HashSet()
            Import = None
            ExpectedDollarVars = [||]
            UnknownArgs = HashSet()
            AssemblyName = ""
            GenericNames = []
        }

    /// Scope of a function with its parameters
    member this.WithNewScope (vars: seq<S.Id * Id>, isArrow) =
        let scope = Dictionary() :> IDictionary<_, _>
        for s, i in vars do
            if s.Pattern.IsNone then scope[s.Name] <- Var i
        { this with 
            Vars = scope :: this.Vars 
            FunctionVars = scope
            Locals = ResizeArray(Seq.map snd vars)
            Labels = Map.empty
            Purity = NonPure
            This = if isArrow then this.This else ref None
        }

    /// Scope of a block inside a function
    member this.WithBlock (ids: seq<S.Id * bool>) =
        if Seq.isEmpty ids then this else
        let env = { this with Vars = (Dictionary() :> _) :: this.Vars }
        for id, mut in ids do env.NewVar(id, mut) |> ignore
        env

    /// Parses a TypeScript type annotation of inline JavaScript
    member this.ParseType(t: S.Expression) =
        match S.IgnoreExprPos t with
        | S.Var tid when tid.IsTypeName ->
            let generic n = this.GenericNames |> List.tryFindIndex ((=) n)
            try TSType.ParseWith generic tid.Name
            with TSType.TypeParseError (_, msg, _) as e -> failwith e.Message
        | _ -> failwithf "Unexpected TypeScript type: %A" t

    /// Type of an Id from a TypeScript annotation
    member this.IdType(id: S.Id) =
        id.Type |> Option.map (fun t -> TSType (this.ParseType t))

    member this.NewVar(id: S.Id, ?mut) =
        let n = id.Name
        let v = Id.New(n, mut = defaultArg mut true, ?typ = this.IdType id)
        match this.Vars with
        | [] -> failwith "no scope"
        | h :: t ->
            h[n] <- Var v
            this.Locals.Add v
            v

    /// The variable of a declaration in the current block, all are created at the start of the block
    member this.DeclaredVar(id: S.Id) =
        match this.Vars with
        | h :: _ ->
            match h.TryGetValue id.Name with
            | true, Var v -> v
            | _ -> this.NewVar id
        | [] -> failwith "no scope"

    /// The variable of a `var` declaration
    member this.FunctionVar(id: S.Id) =
        match this.FunctionVars.TryGetValue id.Name with
        | true, Var v -> v
        | _ -> failwithf "Variable not found: %s" id.Name

    member this.TryFindVar(id: S.Id) =
        let n = id.Name
        let rec findIn scope =
            match scope with
            | [] -> None
            | (h : IDictionary<_,_>) :: t ->
                match h.TryFind n with
                | Some _ as res -> res
                | _ -> findIn t
        findIn this.Vars

    member this.IsInput(expr) =
        this.Inputs |> List.contains expr

    member this.ThisVar =
        match this.This.Value with
        | Some t -> Var t
        | _ -> JSThis

exception RecognitionError

/// Checks if a specific Id is mutated
type private IsImmutable(v) =
    inherit Visitor()

    let mutable scope = 0
    let mutable notMutated = true

    override this.VisitVarSet (a, b) =
        if a = v then notMutated <- false
        else this.VisitExpression b

    override this.VisitMutatingUnary (_, a) =
        match IgnoreExprSourcePos a with
        | Var av when av = v ->
            notMutated <- false
        | _ ->
            this.VisitExpression a

    override this.VisitMutatingBinary (a, _, b) =
        match IgnoreExprSourcePos a with
        | Var av when av = v ->
            notMutated <- false
        | _ ->
            this.VisitExpression a
            this.VisitExpression b

    override this.VisitExpression(a) =
        if notMutated then base.VisitExpression(a)

    member this.Check(a) =
        this.VisitExpression(a)
        notMutated

let makePossiblyImmutable expr (v: Id) =
    if IsImmutable(v).Check(expr) then 
        let vi = Id.New(?name = v.Name, mut = false, opt = v.IsOptional, rest = v.IsRest, ?typ = v.VarType)
        ReplaceId(v, vi).TransformExpression(expr)
    else expr         

let private checkNotMutating (env: Environment) a f =
    if env.IsInput a then
        failwith "arguments of inlined functions should not be mutated"
    else f a

let private setValue (env: Environment) expr value =
    match expr with
    | GlobalAccess a ->
        match a.Address with
        | i :: m -> ItemSet(GlobalAccess { a with Address = m }, Value (String i), value)
        | _ -> failwith "cannot set the window object"
    | ItemGet (d, e, _) -> ItemSet(d, e, value)
    | Var d -> checkNotMutating env (Var d) (fun _ -> VarSet(d, value))
    | _ -> failwith "invalid form for setter"

let wsruntime = GlobalAccess (Address.RuntimeAddr [])

let jsFunctionMembers =
    System.Collections.Generic.HashSet [
        "apply"
        "bind"
        "call"
    ]

let wsRuntimeFunctions =
    System.Collections.Generic.HashSet [
        "Create"
        "Force"
        "Lazy"
        "PrintObject"
        "DeleteEmptyFields"
        "GetOptional"
        "GetValueOptional"
        "SetOptional"
        "SetOrDelete"
        "Apply"
        "Bind"
        "CreateFuncWithArgs"
        "CreateFuncWithOnlyThis"
        "CreateFuncWithThis"
        "CreateFuncWithThisArgs"
        "CreateFuncWithRest"
        "CreateFuncWithArgsRest"
        "ArrayAsRest"
        "BindDelegate"
        "CreateDelegate"
        "CombineDelegates"
        "DelegateEqual"
        "CompileError"
        "Iterate"
        "Iter"
        "Each"
        "IteratorOf"
        "EnumerableOf"
        "AsIterable"
        "ObjectRest"
        "ArrayItems"
        "ThisFunc"
        "ThisFuncOut"
        "ParamsFunc"
        "ParamsFuncOut"
        "ThisParamsFunc"
        "ThisParamsFuncOut"
        //"Curried"
        //"Curried2"
        //"Curried3"
        "UnionByType"
        "MarkResizable"
        "MarkReadOnly"
        "IdentityHash"
        "ScriptBasePath"
        "ScriptPath"
    ]

let (|JSGlobalAccess|_|) e =
    match e with
    | GlobalAccess a ->
        match a.JSAddress with
        | Some ja -> Some (a.Module, ja)
        | _ -> None
    | _ -> None

let private trI (env: Environment) (jsId: S.Id) =
    let name = if jsId.Pattern.IsSome then "p" else jsId.Name
    Id.New(name, opt = jsId.Optional, rest = jsId.Rest, ?typ = env.IdType jsId)

let private trFuncKind (k: S.FuncKind) =
    match k with
    | S.Normal -> FuncKind.Normal
    | S.Generator -> FuncKind.Generator
    | S.Async -> FuncKind.Async
    | S.AsyncGenerator -> FuncKind.AsyncGenerator

/// An optional chain split at its outermost `?.` link
type private OptionalSplit =
    {
        /// The value checked for null or undefined
        Object : S.Expression
        /// Stands for the value of Object in Chain
        Placeholder : S.Id
        /// The rest of the chain, evaluated when Object is not null or undefined
        Chain : S.Expression
        /// For a method call `x.m?.(args)`, `x` is evaluated once and passed as `this`
        ThisBinding : option<S.Id * S.Expression>
    }

let mutable private optionalCounter = 0

let rec private splitOptional (e: S.Expression) : option<OptionalSplit> =
    let fresh () =
        optionalCounter <- optionalCounter + 1
        S.Id.New ("$opt" + string optionalCounter)
    match e with
    | S.ExprPos (x, _) -> splitOptional x
    | S.Binary (x, SB.``?.``, m) ->
        let v = fresh ()
        Some { Object = x; Placeholder = v; Chain = S.Binary (S.Var v, SB.``.``, m); ThisBinding = None }
    | S.OptionalApplication (S.IgnoreEPos (S.Binary (x, SB.``.``, m)), args) ->
        let xv = fresh ()
        let v = fresh ()
        Some {
            Object = S.Binary (S.Var xv, SB.``.``, m)
            Placeholder = v
            Chain = S.Application (S.Binary (S.Var v, SB.``.``, S.Constant (S.String "call")), [], S.Var xv :: args)
            ThisBinding = Some (xv, x)
        }
    | S.OptionalApplication (x, args) ->
        let v = fresh ()
        Some { Object = x; Placeholder = v; Chain = S.Application (S.Var v, [], args); ThisBinding = None }
    | S.Binary (x, SB.``.``, m) ->
        splitOptional x |> Option.map (fun s -> { s with Chain = S.Binary (s.Chain, SB.``.``, m) })
    | S.Application (x, ts, args) ->
        splitOptional x |> Option.map (fun s -> { s with Chain = S.Application (s.Chain, ts, args) })
    | S.TemplateLiteral (Some x, p, h) ->
        splitOptional x |> Option.map (fun s -> { s with Chain = S.TemplateLiteral (Some s.Chain, p, h) })
    | _ -> None

/// Checks if `arguments`, `new.target` or `super` is used
type private UsesArguments() =
    inherit Visitor()
    let mutable found = false
    member this.Found = found
    override this.VisitGlobalAccess a =
        match a.Module, List.tryLast a.Address with
        | StandardLibrary, Some ("arguments" | "new") -> found <- true
        | _ -> ()
    override this.VisitBase() = found <- true

/// Finds the `var` declarations that a `let` in the same place could not replace: the variable is declared again,
/// used outside of the block of its declaration or before it, or captured by a function inside a loop,
/// where every iteration would have its own `let` variable.
type private VarsToHoist(vars: HashSet<Id>) =
    inherit Visitor()

    let found = HashSet<Id>()
    let declared = HashSet<Id>()
    let mutable visible = Map.empty<Id, int> // loop depth of the declaration
    let mutable loopDepth = 0
    let mutable functionDepth = 0

    let declare v =
        if vars.Contains v then
            if not (declared.Add v) then found.Add v |> ignore
            visible <- visible |> Map.add v loopDepth

    let outerScopes = Stack()
    let enter () = outerScopes.Push visible
    let leave () = visible <- outerScopes.Pop()

    let enterLoop () =
        enter ()
        loopDepth <- loopDepth + 1

    let leaveLoop () =
        loopDepth <- loopDepth - 1
        leave ()

    let enterFunction () =
        enter ()
        functionDepth <- functionDepth + 1

    let leaveFunction () =
        functionDepth <- functionDepth - 1
        leave ()

    member this.Find s =
        this.VisitStatement s
        found

    override this.VisitId v =
        if vars.Contains v then
            match visible.TryFind v with
            | Some depth when functionDepth = 0 || depth = 0 -> ()
            | _ -> found.Add v |> ignore

    override this.VisitVarDeclaration(v, e) =
        this.VisitExpression e
        declare v
        // `var x;` keeps the value from the previous iteration
        if loopDepth > 0 && e = Undefined && vars.Contains v then found.Add v |> ignore

    override this.VisitNewVar(v, e) =
        this.VisitExpression e
        declare v

    override this.VisitBlock ss =
        enter ()
        base.VisitBlock ss
        leave ()

    override this.VisitWhile(a, b) =
        enterLoop ()
        base.VisitWhile(a, b)
        leaveLoop ()

    override this.VisitDoWhile(a, b) =
        enterLoop ()
        base.VisitDoWhile(a, b)
        leaveLoop ()

    override this.VisitFor(a, b, c, d) =
        enterLoop ()
        base.VisitFor(a, b, c, d)
        leaveLoop ()

    override this.VisitForIn(v, a, b) =
        this.VisitExpression a
        enterLoop ()
        declare v
        this.VisitStatement b
        leaveLoop ()

    override this.VisitForOf(v, a, b, _) =
        this.VisitExpression a
        enterLoop ()
        declare v
        this.VisitStatement b
        leaveLoop ()

    // a block of a single statement is only the statement
    member private this.VisitBlocks(statements) =
        for s in statements do
            enter ()
            this.VisitStatement s
            leave ()

    override this.VisitIf(a, b, c) =
        this.VisitExpression a
        this.VisitBlocks [ b; c ]

    override this.VisitTryWith(a, _, b) = this.VisitBlocks [ a; b ]

    override this.VisitTryFinally(a, b) = this.VisitBlocks [ a; b ]

    override this.VisitFunction(a, b, c, d) =
        enterFunction ()
        base.VisitFunction(a, b, c, d)
        leaveFunction ()

    override this.VisitFuncDeclaration(a, b, c, d, e) =
        enterFunction ()
        base.VisitFuncDeclaration(a, b, c, d, e)
        leaveFunction ()

    override this.VisitClassExpr(a, b, c, d, e) =
        enterFunction ()
        base.VisitClassExpr(a, b, c, d, e)
        leaveFunction ()

/// Replaces declarations of variables with assignments
type private DeclarationsToAssignments(vars: HashSet<Id>) =
    inherit Transformer()

    let loop (v: Id) body =
        let item = Id.New(?name = v.Name, mut = false)
        item, Block [ VarSetStatement(v, Var item); body ]

    override this.TransformVarDeclaration(v, e) =
        if vars.Contains v then
            if e = Undefined then Empty else VarSetStatement(v, this.TransformExpression e)
        else base.TransformVarDeclaration(v, e)

    override this.TransformNewVar(v, e) =
        if vars.Contains v then
            if e = Undefined then Undefined else VarSet(v, this.TransformExpression e)
        else base.TransformNewVar(v, e)

    override this.TransformForIn(v, e, body) =
        if vars.Contains v then
            let item, body = loop v (this.TransformStatement body)
            ForIn(item, this.TransformExpression e, body)
        else base.TransformForIn(v, e, body)

    override this.TransformForOf(v, e, body, isAwait) =
        if vars.Contains v then
            let item, body = loop v (this.TransformStatement body)
            ForOf(item, this.TransformExpression e, body, isAwait)
        else base.TransformForOf(v, e, body, isAwait)

/// Variables declared in the initializer of a `for` loop are either all hoisted or none
type private ForInitializers(hoisted: HashSet<Id>) =
    inherit Visitor()

    override this.VisitFor(a, b, c, d) =
        match a with
        | Some (NewVars vs) when vs |> List.exists (fst >> hoisted.Contains) ->
            for v, _ in vs do hoisted.Add v |> ignore
        | _ -> ()
        base.VisitFor(a, b, c, d)

/// The `this` variable of a non-arrow function if its body uses `this` or `arguments`.
/// Otherwise the function can be written as an arrow function.
let private usedThis (env: Environment) (body: Statement) =
    match env.This.Value with
    | Some t ->
        let usesArgs = UsesArguments()
        usesArgs.VisitStatement body
        if usesArgs.Found || CountVarOccurence(t).GetForStatement(body) > 0 then Some t else None
    | None -> None

/// Parameters of a function and the environment of its body
let private functionScope (env: Environment) (pars: S.Id list) isArrow =
    // parameters after one with a default value have to be optional in TypeScript
    let firstDefault = pars |> List.tryFindIndex (fun p -> p.DefaultValue.IsSome)
    let vars =
        pars |> List.mapi (fun i p ->
            let isOptional = match firstDefault with Some d -> i >= d && not p.Rest | None -> false
            trI env (if isOptional then { p with Optional = true } else p)
        )
    let innerEnv = env.WithNewScope(Seq.zip pars vars, isArrow)
    for p in pars do
        if p.Pattern.IsSome then
            for id in boundIds p do innerEnv.NewVar id |> ignore
    vars, innerEnv

let private memberName (id: S.Id) =
    if id.IsPrivate then PrivateName.Create id.Name else id.Name

/// Key of a member access: names of private members are only valid here
let private (|PrivateKey|_|) (key: S.Expression) =
    match S.IgnoreExprPos key with
    | S.Var id when id.IsPrivate -> Some (Value (String (memberName id)))
    | _ -> None

let rec private transformExpression (env: Environment) (expr: S.Expression) : Expression =
    let inline trE e = transformExpression env e
    let checkNotMutating a f =
        if env.IsInput a then
            failwith "arguments of inlined functions should not be mutated"
        else f a
    // evaluates the object and key of a member once
    let withMember o k f =
        let ov = Id.New(mut = false)
        match k with
        | Value _ when o = JSThis -> f o k
        | Value _ -> Let (ov, o, f (Var ov) k)
        | _ ->
            let kv = Id.New(mut = false)
            Let (ov, o, Let (kv, k, f (Var ov) (Var kv)))
    let mbin a op c =
        checkNotMutating (trE a) (fun ta -> MutatingBinary(ta, op, trE c)) 
    let mun a op =
        checkNotMutating (trE a) (fun ta -> MutatingUnary(op, ta))
    // a op= c, where op is a logical operator: a op (a = c), evaluating the target once
    let logicalAssign a op c =
        match trE a with
        | ItemGet (o, k, p) ->
            withMember o k (fun o k -> Binary (ItemGet (o, k, p), op, ItemSet (o, k, trE c)))
        | ta ->
            checkNotMutating ta (fun ta -> Binary (ta, op, setValue env ta (trE c)))
    let optionalSplit =
        match expr with
        | S.Binary (_, (SB.``.`` | SB.``?.``), _)
        | S.Application _
        | S.OptionalApplication _
        | S.TemplateLiteral (Some _, _, _) -> splitOptional expr
        | _ -> None
    match optionalSplit with
    | Some s ->
        let scope = env.Vars.Head
        let thisBinding =
            s.ThisBinding |> Option.map (fun (xv, x) ->
                let tx = trE x
                let v = Id.New(mut = false)
                scope.[xv.Name] <- Var v
                v, tx
            )
        let trO = trE s.Object
        let pv = Id.New(mut = false)
        scope.[s.Placeholder.Name] <- Var pv
        let res = OptionalChain (trO, pv, trE s.Chain)
        match thisBinding with
        | Some (v, tx) -> Let (v, tx, res)
        | None -> res
    | None ->
    match expr with
    | S.Yield (a, d) -> YieldExpr (Option.map trE a, d)
    | S.Await a -> Await (trE a)
    | S.Spread a -> Spread (trE a)
    | S.TemplateLiteral (tag, parts, holes) -> TemplateString (Option.map trE tag, parts, List.map trE holes)
    | S.ComputedMember _ -> failwith "Computed member name outside of object literal"
    | S.Application (a, [], b) ->
        let trA =
            match trE a with
            | ItemGet (a, b, _) -> ItemGet (a, b, Pure)
            | trA -> trA
        match trA with
        | Var t when t = Id.SourceType() ->
            match b |> List.map trE with
            | [ Value (String n) ] ->
                GlobalAccess (Address.TypeDefaultExport { Assembly = env.AssemblyName; TypeName = n})
            | [ Value (String a); Value (String n) ] ->
                GlobalAccess (Address.TypeDefaultExport { Assembly = a; TypeName = n})
            | _ ->
                failwithf "$type in inlines can be only used with one or two string arguments, specifying type name in current assembly or assembly name and type name"
        | _->
            Appl (trA, b |> List.map trE, env.Purity, None) 
    | S.Binary (a, b, c) ->
        match b with    
        | SB.``!=``     -> Binary(trE a, BinaryOperator.``!=``, trE c)
        | SB.``!==``    -> Binary(trE a, BinaryOperator.``!==``, trE c)
        | SB.``%``      -> Binary(trE a, BinaryOperator.``%``, trE c)
        | SB.``%=``     -> mbin a MutatingBinaryOperator.``%=`` c
        | SB.``&``      -> Binary(trE a, BinaryOperator.``&``, trE c)
        | SB.``&&``     -> Binary(trE a, BinaryOperator.``&&``, trE c)
        | SB.``&=``     -> mbin a MutatingBinaryOperator.``&=`` c
        | SB.``*``      -> Binary(trE a, BinaryOperator.``*``, trE c)
        | SB.``**``     -> Binary(trE a, BinaryOperator.``**``, trE c)
        | SB.``*=``     -> mbin a MutatingBinaryOperator.``*=`` c
        | SB.``+``      -> Binary(trE a, BinaryOperator.``+``, trE c)
        | SB.``+=``     -> mbin a MutatingBinaryOperator.``+=`` c
        | SB.``,``      -> Sequential [trE a; trE c]
        | SB.``-``      -> Binary(trE a, BinaryOperator.``-``, trE c)
        | SB.``-=``     -> mbin a MutatingBinaryOperator.``-=`` c
        | SB.``.``      -> 
            let trA = trE a
            let trC =
                match c with
                | PrivateKey n -> n
                | _ -> trE c
            if trA = wsruntime then
                match trC with
                | Value (String f) ->
                    if wsRuntimeFunctions.Contains f then
                        GlobalAccess (Address.Runtime f)
                    else
                        failwithf "Unrecognized WSRuntime function: %s" f
                | _ -> failwith "expected a function of WSRuntime"     
            else
                match trA, trC with
                | JSGlobalAccess (m, a), Value (String b) when not (I.IsObjectMember b || jsFunctionMembers.Contains b)  ->
                    let ga = Hashed (b :: a)
                    if env.MutableExternals.Contains ga then 
                        ItemGet(trA, trC, env.Purity)
                    else
                        GlobalAccess { Module = m; Address = b :: a }
                | _, Value (String "length") when env.Purity = NonPure ->
                    // arrays can grow, so it depends on when it is read, but reading it changes nothing
                    ItemGet(trA, trC, NoSideEffect)
                | _ ->
                    ItemGet(trA, trC, env.Purity) 
        | SB.``/``      -> Binary(trE a, BinaryOperator.``/``, trE c)
        | SB.``/=``     -> mbin a MutatingBinaryOperator.``/=`` c
        | SB.``<``      -> Binary(trE a, BinaryOperator.``<``, trE c)
        | SB.``<<``     -> Binary(trE a, BinaryOperator.``<<``, trE c)
        | SB.``<<=``    -> mbin a MutatingBinaryOperator.``<<=`` c
        | SB.``<=``     -> Binary(trE a, BinaryOperator.``<=``, trE c)
        | SB.``=``      ->
            match S.IgnoreExprPos a with
            | S.NewObject _ | S.NewArray _ -> assignPattern env true a c
            | S.Var id when id.Optional ->
                failwithf "Default value of '%s' in an object literal is only allowed in a destructuring pattern" id.Name
            | _ -> setValue env (trE a) (trE c)
        | SB.``==``     -> Binary(trE a, BinaryOperator.``==``, trE c)
        | SB.``===``    -> Binary(trE a, BinaryOperator.``===``, trE c)
        | SB.``>``      -> Binary(trE a, BinaryOperator.``>``, trE c)
        | SB.``>>``     -> Binary(trE a, BinaryOperator.``>>``, trE c)
        | SB.``>=``     -> Binary(trE a, BinaryOperator.``>=``, trE c)
        | SB.``>>=``    -> mbin a MutatingBinaryOperator.``>>=`` c
        | SB.``>>>``    -> Binary(trE a, BinaryOperator.``>>>``, trE c)
        | SB.``>>>=``   -> mbin a MutatingBinaryOperator.``>>>=`` c
        | SB.``^``      -> Binary(trE a, BinaryOperator.``^``, trE c)
        | SB.``^=``     -> mbin a MutatingBinaryOperator.``^=`` c
        | SB.``in``     ->
            let trA =
                match a with
                | PrivateKey n -> n
                | _ -> trE a
            Binary(trA, BinaryOperator.``in``, trE c)
        | SB.instanceof -> Binary(trE a, BinaryOperator.instanceof, trE c)
        | SB.``|``      -> Binary(trE a, BinaryOperator.``|``, trE c)
        | SB.``|=``     -> mbin a MutatingBinaryOperator.``|=`` c
        | SB.``||``     -> Binary(trE a, BinaryOperator.``||``, trE c)
        | SB.``??``     -> Binary(trE a, BinaryOperator.``??``, trE c)
        | SB.``??=``    -> mbin a MutatingBinaryOperator.``??=`` c
        | SB.``&&=``    -> logicalAssign a BinaryOperator.``&&`` c
        | SB.``||=``    -> logicalAssign a BinaryOperator.``||`` c
        | SB.``**=``    ->
            match trE a with
            | ItemGet (o, k, p) ->
                withMember o k (fun o k -> ItemSet (o, k, Binary (ItemGet (o, k, p), BinaryOperator.``**``, trE c)))
            | ta -> checkNotMutating ta (fun ta -> setValue env ta (Binary (ta, BinaryOperator.``**``, trE c)))
        | _ -> failwith "unrecognized binary operator"
    | S.Conditional (a, b, c) ->
        Conditional (trE a, trE b, trE c)
    | S.Constant a -> 
        match a with
        | S.False -> Bool false
        | S.Null -> Null
        | S.Number n -> JSNumber n
        | S.String x -> String x
        | S.True -> Bool true
        |> Value
    | S.Lambda (a, b, c, d, kind) ->
        // the name of a function expression is only visible inside
        let env, f =
            match a with
            | Some a ->
                let env = env.WithBlock [ a, true ]
                env, Some (env.DeclaredVar a)
            | None -> env, None
        let vars, innerEnv = functionScope env b d
        f |> Option.iter innerEnv.Locals.Add
        // a non-arrow function has its own `this`, and stays a non-arrow function
        if not d then innerEnv.This.Value <- Some (Id.NewThis())
        let trBody = transformFunctionBody innerEnv b vars c
        let thisVar = if d then None else usedThis innerEnv trBody
        let fres =
            match f, kind with
            | None, S.Normal -> 
                Function (vars, thisVar, None, trBody)
            | None, _ -> 
                FuncWithKind (trFuncKind kind, Function (vars, thisVar, None, trBody))
            | Some f, S.Normal -> 
                StatementExpr(FuncDeclaration(f, vars, thisVar, trBody, []), Some f)
            | Some f, _ -> 
                let func = FuncWithKind (trFuncKind kind, Function (vars, thisVar, None, trBody))
                StatementExpr(VarDeclaration(f, func), Some f)
        innerEnv.Locals |> Seq.fold makePossiblyImmutable fres
    | S.New (a, [], b) -> 
        New(trE a, [], List.map trE b)
    | S.NewArray a -> NewArray (a |> List.map (function Some i -> trE i | _ -> Undefined))
    | S.NewObject a when a |> List.exists (fun (_, _, v) -> match S.IgnoreExprPos v with S.Spread _ | S.ComputedMember _ -> true | _ -> false) ->
        // { a: 1, ...b, [c]: 2 } -> Object.assign({ a: 1 }, b), o[c] = 2
        let isSpecial (_, _, v) = match S.IgnoreExprPos v with S.Spread _ | S.ComputedMember _ -> true | _ -> false
        let first = a |> List.takeWhile (isSpecial >> not)
        let rest = a |> List.skipWhile (isSpecial >> not)
        // typed `any`: the members added later are not on the type of the first part
        let o = Id.New("o", mut = false, typ = TSType TSType.Any)
        let ofObject name args =
            Appl (ItemGet (Global [ "Object" ], Value (String name), Pure), Var o :: args, NonPure, None)
        let addMember key accessor value =
            let accessorOf name =
                ofObject "defineProperty" [
                    key
                    Object [
                        name, MemberKind.Simple, trE value
                        "enumerable", MemberKind.Simple, Value (Bool true)
                        "configurable", MemberKind.Simple, Value (Bool true)
                    ]
                ]
            match accessor with
            | S.Accessor.Get -> accessorOf "get"
            | S.Accessor.Set -> accessorOf "set"
            | S.Accessor.Simple -> ItemSet (Var o, key, trE value)
        let ops =
            rest |> List.map (fun (n, k, v) ->
                match S.IgnoreExprPos v with
                | S.Spread x -> ofObject "assign" [ trE x ]
                | S.ComputedMember (key, value) -> addMember (trE key) k value
                | _ -> addMember (Value (String n)) k v
            )
        Let (o, trE (S.NewObject first), Sequential (ops @ [ Var o ]))
    | S.NewObject a ->
        let trKind k =
            match k with
            | S.Accessor.Get -> MemberKind.Getter
            | S.Accessor.Set -> MemberKind.Setter
            | S.Accessor.Simple -> MemberKind.Simple
        Object(a |> List.map (fun (b, k, c) -> b, trKind k, trE c))
    | S.NewRegex a -> 
        let closingSlash = a.LastIndexOf '/'
        let flags =
            match a.[closingSlash + 1 ..] with
            | "" -> []
            | f -> [ Value (String f) ]
        New (Global ["RegExp"], [], Value (String a.[1 .. closingSlash - 1]) :: flags)
    | S.Postfix (a, b) ->
        match b with
        | S.PostfixOperator.``++`` -> mun a MutatingUnaryOperator.``()++``
        | S.PostfixOperator.``--`` -> mun a MutatingUnaryOperator.``()--``
        | _ -> failwith "unrecognized postfix operator"
    | S.This -> env.ThisVar
    | S.Super -> Base
    | S.ClassExpr (name, baseClass, _, members) -> transformClass env name baseClass members
    | S.ImportFunc -> Var (Id.Import())
    | S.Unary (a, b) ->
        match a with
        | S.UnaryOperator.``!`` -> Unary(UnaryOperator.``!``, trE b)
        | S.UnaryOperator.``+`` -> Unary(UnaryOperator.``+``, trE b)
        | S.UnaryOperator.``++`` -> mun b MutatingUnaryOperator.``++()``
        | S.UnaryOperator.``-`` -> Unary(UnaryOperator.``-``, trE b)
        | S.UnaryOperator.``--`` -> mun b MutatingUnaryOperator.``--()``
        | S.UnaryOperator.delete -> mun b MutatingUnaryOperator.delete
        | S.UnaryOperator.typeof -> Unary(UnaryOperator.typeof, trE b)
        | S.UnaryOperator.``void`` -> Unary(UnaryOperator.``void``, trE b)
        | S.UnaryOperator.``~`` -> Unary(UnaryOperator.``~``, trE b)
        | _ -> failwith "unrecognized unary operator"
    | S.Var a ->
        match a.Name with
        | "$global" -> Var (Id.Global())
        | "window" 
        | "self"
        | "globalThis" -> 
            match env.TryFindVar a with
            | Some e -> e
            | None -> Var (Id.Global())
        | "$wsruntime" -> wsruntime
        | "$type" -> Var (Id.SourceType())
        | "$import" ->
            match env.Import with
            | Some i ->
                GlobalAccess i
            | None ->
                failwith "Import attribute not found for use of $import in Inline."
        | "$importFile" ->
            match env.Import with
            | Some i ->
                SideeffectingImport i
            | None ->
                failwith "Import attribute not found for use of $importFile in Inline."
        //| "arguments" -> Arguments
        | "undefined" -> Undefined
        | n ->
        match env.TryFindVar a with
        | Some e -> e
        | None -> 
            if a.Name.StartsWith("$") && a.Name <> "$" && not (env.ExpectedDollarVars |> Array.contains a.Name) then
                env.UnknownArgs.Add a.Name |> ignore
            Global [ n ]
    | S.Cast (t, e) ->
        Cast (env.ParseType t, trE e)
    | e ->     
        failwithf "Failed to recognize: %A" e
//    | S.Postfix (a, b) ->
//        match b with
//        | S.PostfixOperator.``++`` -> 

/// Finds the steps of assigning the parts of a value to the variables and members in a destructuring pattern.
/// `isStable`: the value is a variable that the steps cannot change. `isArray`: the value is known to be an array.
and private destructure (env: Environment) (pattern: S.Expression) (value: Expression) isStable isArray : list<BindingStep> =
    let inline trE e = transformExpression env e
    let steps = ResizeArray()
    let initialValue = value
    let temporary name e isStable =
        match e with
        | Var _ when isStable -> e
        | Value _ -> e
        | _ ->
            let v = Id.New(name, mut = false)
            steps.Add (Temporary (v, e))
            Var v
    let rec bind (pattern: S.Expression) value isStable =
        match S.IgnoreExprPos pattern with
        | S.Binary (pattern, SB.``=``, defaultValue) ->
            let v = temporary "v" value isStable
            bind pattern (Conditional (Binary (v, BinaryOperator.``===``, Undefined), trE defaultValue, v)) false
        | S.NewObject fields ->
            let o = temporary "o" value isStable
            let hasRest = fields |> List.exists (fun (_, _, v) -> match S.IgnoreExprPos v with S.Spread _ -> true | _ -> false)
            let keys = ResizeArray()
            for name, accessor, field in fields do
                match S.IgnoreExprPos field, accessor with
                | S.Spread rest, _ -> bind rest (JSRuntime.ObjectRest o (NewArray (List.ofSeq keys))) false
                | S.ComputedMember (key, field), S.Simple ->
                    let key = if hasRest then temporary "k" (trE key) false else trE key
                    keys.Add key
                    bind field (ItemGet (o, key, env.Purity)) false
                | _, S.Simple ->
                    let key = Value (String name)
                    keys.Add key
                    bind field (ItemGet (o, key, env.Purity)) false
                | _ -> failwith "Unexpected getter or setter in a destructuring pattern"
        | S.NewArray items ->
            let targets, rest =
                match List.tryLast items with
                | Some (Some (S.IgnoreEPos (S.Spread rest))) -> items |> List.take (items.Length - 1), Some rest
                | _ -> items, None
            match value with
            | NewArray values when rest.IsNone && not (values |> List.exists (function IgnoreSourcePos.Spread _ -> true | _ -> false)) ->
                let values = values |> List.map (fun v -> temporary "v" v false)
                targets |> List.iteri (fun i target ->
                    target |> Option.iter (fun target -> bind target (values |> List.tryItem i |> Option.defaultValue Undefined) true)
                )
            | _ ->
                let count = targets.Length
                let a =
                    if (count = 0 && rest.IsNone) || (isArray && obj.ReferenceEquals(value, initialValue)) then temporary "a" value isStable
                    else temporary "a" (JSRuntime.ArrayItems value (if rest.IsSome then None else Some count)) false
                targets |> List.iteri (fun i target ->
                    target |> Option.iter (fun target -> bind target (ItemGet (a, Value (Int i), env.Purity)) false)
                )
                rest |> Option.iter (fun rest ->
                    bind rest (Appl (ItemGet (a, Value (String "slice"), Pure), [ Value (Int count) ], NonPure, None)) false
                )
        | S.Var _
        | S.Binary (_, SB.``.``, _) -> steps.Add (Target (pattern, value))
        | _ -> failwith "Invalid target in a destructuring pattern"
    bind pattern value isStable
    List.ofSeq steps

/// Destructuring assignment `[a, b] = value` as an expression
and private assignPattern (env: Environment) needsResult (pattern: S.Expression) (value: S.Expression) : Expression =
    let v = Id.New("v", mut = false)
    let trValue = transformExpression env value
    let steps, result =
        match trValue with
        | NewArray _ when not needsResult -> destructure env pattern trValue false true, []
        | _ ->
            let isArray = match trValue with NewArray _ -> true | _ -> false
            Temporary (v, trValue) :: destructure env pattern (Var v) true isArray, [ Var v ]
    let rec build steps =
        match steps with
        | Temporary (v, e) :: rest -> [ Let (v, e, build rest |> toSequential) ]
        | Target (target, e) :: rest -> setValue env (transformExpression env target) e :: build rest
        | [] -> if needsResult then result else []
    and toSequential es =
        match es with
        | [] -> Undefined
        | [ e ] -> e
        | _ -> Sequential es
    build steps |> toSequential

/// Finds the variables declared by a pattern or a single variable
and private declare (env: Environment) (kind: S.DeclKind) (id: S.Id) (value: Expression) isStable : list<Id * Expression> =
    let variable id = if kind = S.VarDecl then env.FunctionVar id else env.DeclaredVar id
    match id.Pattern with
    | None -> [ variable id, value ]
    | Some pattern ->
        destructure env pattern value isStable false |> List.map (function
            | Temporary (v, e) -> v, e
            | Target (S.IgnoreEPos (S.Var id), e) -> variable id, e
            | _ -> failwith "Invalid target in a destructuring declaration"
        )

/// Variables declared by a parameter, a loop or `catch`, `value` is the variable holding the item
and private declareFrom env kind (id: S.Id) (value: Id) : Statement list =
    if id.Pattern.IsNone then [] else
    declare env kind id (Var value) true |> List.map VarDeclaration

/// Body of a function, starting with setting the default values and destructuring of the parameters
and private transformFunctionBody (env: Environment) (pars: S.Id list) (vars: Id list) (body: S.Statement list) : Statement =
    let parStatements =
        List.zip pars vars |> List.collect (fun (p, v) ->
            [
                match p.DefaultValue with
                | Some d ->
                    If (Binary (Var v, BinaryOperator.``===``, Undefined), ExprStatement (VarSet (v, transformExpression env d)), Empty)
                | None -> ()
                yield! declareFrom env S.LetDecl p v
            ]
        )
    CombineStatements (parStatements @ [ transformBody env body ])

/// All statements of a function or an inline, `var` declarations belong to its whole body
and private transformBody (env: Environment) (body: S.Statement list) : Statement =
    let isParameter = HashSet env.FunctionVars.Keys
    let vars =
        body |> List.collect varIds |> List.distinctBy (fun id -> id.Name) |> List.choose (fun id ->
            if isParameter.Contains id.Name then None else Some (env.NewVar id)
        )
    for id, mut in blockIds body do env.NewVar(id, mut) |> ignore
    let trBody = transformStatements env body |> CombineStatements
    // a parameter declared again as `var` keeps its value
    let parameters =
        body |> List.collect varIds |> List.choose (fun id ->
            if isParameter.Contains id.Name then Some (env.FunctionVar id) else None
        )
    if List.isEmpty vars && List.isEmpty parameters then trBody else
    let toHoist = VarsToHoist(HashSet vars).Find trBody
    ForInitializers(toHoist).VisitStatement trBody
    let hoisted = vars |> List.filter toHoist.Contains |> List.map (fun v -> VarDeclaration (v, Undefined))
    toHoist.UnionWith parameters
    if toHoist.Count = 0 then trBody else
    CombineStatements (hoisted @ [ DeclarationsToAssignments(toHoist).TransformStatement trBody ])

/// Statements of a block, in the environment that has its declarations.
/// Function declarations are moved to the start of the block if they are used before.
and private transformStatements (env: Environment) (statements: S.Statement list) : Statement list =
    let res = ResizeArray()
    let mutable functions = 0
    for s in statements do
        let trS = transformStatement env s
        match S.IgnoreStatementPos s, trS with
        | S.Function _, (FuncDeclaration (f, _, _, _, _) | VarDeclaration (f, _))
            when res |> Seq.exists (fun s -> CountVarOccurence(f).GetForStatement s > 0) ->
            res.Insert(functions, trS)
            functions <- functions + 1
        | _ -> res.Add trS
    List.ofSeq res

and private transformBlock (env: Environment) (statements: S.Statement list) : Statement =
    transformStatements (env.WithBlock (blockIds statements)) statements |> CombineStatements

/// Class expression, the name is only visible inside
and private transformClass (env: Environment) (name: option<S.Id>) (baseClass: option<S.Expression * list<S.Id>>) (members: S.Member list) : Expression =
    let env, classId =
        match name with
        | Some n ->
            let env = env.WithBlock [ n, false ]
            env, Some (env.DeclaredVar n)
        | None -> env, None
    let fieldEnv () = env.WithNewScope([], false)
    let func pars body =
        let vars, innerEnv = functionScope env pars false
        innerEnv.This.Value <- Some (Id.NewThis())
        let trBody = transformFunctionBody innerEnv pars vars body
        vars, usedThis innerEnv trBody, trBody
    let trMembers =
        members |> List.map (fun m ->
            match m with
            | S.Method (isStatic, _, _, accessor, name, pars, body, kind) ->
                let vars, thisVar, trBody = func pars (defaultArg body [])
                let info =
                    {
                        IsStatic = isStatic
                        Modifiers = Modifiers.None
                        IsAbstract = false
                        Kind =
                            match accessor with
                            | S.Accessor.Get -> MemberKind.Getter
                            | S.Accessor.Set -> MemberKind.Setter
                            | S.Accessor.Simple -> MemberKind.Simple
                        FuncKind = trFuncKind kind
                    }
                ClassMethod (info, memberName name, vars, thisVar, Some trBody, TSType.Any)
            | S.Constructor (_, pars, body) ->
                let vars, thisVar, trBody = func (List.map fst pars) (defaultArg body [])
                ClassConstructor (vars |> List.map (fun v -> v, Modifiers.None), thisVar, Some trBody, TSType.Any, Modifiers.None)
            | S.Property (isStatic, _, name, value) ->
                let info =
                    {
                        IsStatic = isStatic
                        Modifiers = Modifiers.None
                        IsOptional = name.Optional
                    }
                let typ = name.Type |> Option.map env.ParseType |> Option.defaultValue TSType.Any
                ClassProperty (info, memberName name, typ, value |> Option.map (transformExpression (fieldEnv ())))
            | S.Static body ->
                ClassStatic (transformBody (fieldEnv ()) body)
        )
    // TypeScript needs a declaration for all fields, these allow any name
    let indexSignature isStatic =
        ClassProperty ({ IsStatic = isStatic; Modifiers = Modifiers.None; IsOptional = false }, ClassMemberName.IndexSignature, TSType.Named [ "any" ], None)
    let trMembers = indexSignature false :: indexSignature true :: trMembers
    ClassExpr (classId, baseClass |> Option.map (fst >> transformExpression env), trMembers, [], [])

and private transformStatement (env: Environment) (statement: S.Statement) : Statement =
    let inline trE e = transformExpression env e
    let inline trS s = transformStatement env s
    match statement with
    | S.StatementPos(a, b) -> trS a
    | S.Block a -> transformBlock env a
    | S.Break a   -> Break (a |> Option.map (fun l -> env.Labels.[l]))
    | S.Continue a -> Continue (a |> Option.map (fun l -> env.Labels.[l]))
    | S.Class (a, _, b, _, c) ->
        let v = env.DeclaredVar a
        match transformClass env (Some a) b c with
        | ClassExpr (Some inner, b, members, g, bg) as cls ->
            // static fields and blocks run before the variable is set, they need the name of the class itself
            let usedInside =
                Option.toList b |> List.exists (fun b -> CountVarOccurence(inner).Get b > 0) ||
                members |> List.exists (function
                    | ClassStatic _
                    | ClassProperty ({ IsStatic = true }, _, _, _) as m -> CountVarOccurence(inner).GetForStatement m > 0
                    | _ -> false
                )
            let cls =
                if usedInside then cls
                else ReplaceId(inner, v).TransformExpression (ClassExpr (None, b, members, g, bg))
            VarDeclaration (v, cls)
        | cls -> VarDeclaration (v, cls)
    | S.Declare a ->
        failwith "Currently unsupported: TS declare in inline"   
    | S.DeclareGlobal a ->
        failwith "Currently unsupported: TS declare global in inline"   
    | S.Debugger -> Debugger
    | S.Do (a, b) -> DoWhile (trS a, trE b)
    | S.Empty -> Empty
    | S.Export (a, b) ->
        failwith "Currently unsupported: JS export in inline"   
    | S.ExportAlias (a, b) ->
        failwith "Currently unsupported: JS export in inline"   
    | S.For (a, b, c, d) -> 
        For (Option.map trE a, Option.map trE b, Option.map trE c, trS d)
    | S.ForIn (a, b, c) ->
        let i = Id.New("i", mut = false)
        ForIn(i, trE b, Block [ ExprStatement (assignItem env a i); trS c ])
    | S.ForVarIn (a, b, c, d) -> 
        // an initial value could be only seen if there is nothing to iterate, and it is not allowed in strict mode
        if b.IsSome then failwith "Initializer not allowed in for...in."
        trS (S.ForDeclIn (S.VarDecl, a, c, d))
    | S.ForVars (kind, a, b, c, d) -> 
        let env =
            if kind = S.VarDecl then env
            else env.WithBlock (a |> List.collect (fst >> boundIds) |> List.map (fun i -> i, kind = S.LetDecl))
        let inline trE e = transformExpression env e
        let inline trS s = transformStatement env s
        let decls =
            a |> List.collect (fun (i, v) ->
                declare env kind i (match v with Some v -> trE v | _ -> Undefined) false |> List.map NewVar
            )
        let trA =
            match decls with
            | [] -> None
            | [ x ] -> Some x
            | xs -> Some (Sequential xs)
        For (trA, Option.map trE b, Option.map trE c, trS d)
    | S.If (a, b, c) -> If (trE a, trS b, trS c)
    | S.Ignore (S.IgnoreEPos (S.Binary (S.IgnoreEPos (S.NewObject _ | S.NewArray _) as pattern, SB.``=``, value))) ->
        ExprStatement (assignPattern env false pattern value)
    | S.Ignore a -> ExprStatement (trE a)    
    | S.Import (a, b, c, d) ->
        failwith "Currently unsupported: JS import in inline"   
    | S.ImportAlias (a, b) ->
        failwith "Currently unsupported: JS import in inline"   
    | S.ImportAll (a, b) ->
        failwith "Currently unsupported: JS import in inline"   
    | S.Interface (a, b, c) ->
        failwith "Currently unsupported: TS interface in inline"   
    | S.Labelled (a, b)  ->
        let l = Id.New a
        Labeled (l, transformStatement { env with Labels = env.Labels.Add(a, l) } b)
    | S.Namespace (a, b) ->
        failwith "Currently unsupported: TS namespace in inline"   
    | S.Return a -> Return (match a with Some v -> trE v | _ -> Undefined)
    | S.Switch (a, b) -> 
        // the cases share a block
        let trA = trE a
        let caseEnv = env.WithBlock (b |> List.collect (function S.Case (_, ss) | S.Default ss -> blockIds ss))
        Switch(trA, b |> List.map (function 
            | S.Case (c, cs) -> Some (transformExpression caseEnv c), Block (transformStatements caseEnv cs) 
            | S.Default d -> None, Block (transformStatements caseEnv d)
        ))
    | S.Throw a -> Throw (trE a)
    | S.TryFinally (a, b) -> TryFinally (trS a, trS b)
    | S.TryWith (a, b, c, d) -> 
        let catchEnv = env.WithBlock (boundIds b |> List.map (fun i -> i, true))
        let v = if b.Pattern.IsSome then Id.New("e", mut = false) else catchEnv.DeclaredVar b
        let trC = CombineStatements (declareFrom catchEnv S.LetDecl b v @ [ transformStatement catchEnv c ])
        let tw = TryWith (trS a, Some v, trC)
        match d with
        | None -> tw
        | Some d -> TryFinally (tw, trS d)
    | S.TypeAlias (a, b) ->
        failwith "Currently unsupported: TS type alias in inline"   
    | S.Vars (a, kind) ->
        let decl (var, value) =
            declare env kind var (match value with Some v -> trE v | None -> Undefined) false |> List.map VarDeclaration
        match a |> List.collect decl with
        | [ d ] -> d
        | ds -> CombineStatements ds
    | S.While (a, b) -> While (trE a, trS b)
    | S.With (a, b) -> failwith "Unsupported: JS with statement"
    | S.ForOf (a, b, c, isAwait) ->
        let v = Id.New("x", mut = false)
        ForOf (v, trE b, Block [ ExprStatement (assignItem env a v); trS c ], isAwait)
    | S.ForDeclOf (kind, a, b, c, isAwait) ->
        let v, body = transformLoop env kind a c
        ForOf (v, trE b, body, isAwait)
    | S.ForDeclIn (kind, a, b, c) ->
        let v, body = transformLoop env kind a c
        ForIn (v, trE b, body)
    | S.Function (a, b, c, kind) ->
        let f = env.DeclaredVar a
        let vars, innerEnv = functionScope env b false
        innerEnv.This.Value <- Some (Id.NewThis())
        let trBody =
            match c with
            | Some c -> transformFunctionBody innerEnv b vars c
            | _ -> Empty
        match kind with
        | S.Normal ->
            FuncDeclaration(f, vars, usedThis innerEnv trBody, trBody, [])
        | _ ->
            VarDeclaration(f, FuncWithKind (trFuncKind kind, Function (vars, usedThis innerEnv trBody, None, trBody)))
    | S.StatementComment _ -> failwith "impossible, comments are not parsed"

/// Variable and body of a `for (const x of xs)` or `for (const x in xs)` loop
and private transformLoop (env: Environment) kind (id: S.Id) (body: S.Statement) : Id * Statement =
    let env =
        if kind = S.VarDecl then env
        else env.WithBlock (boundIds id |> List.map (fun i -> i, kind = S.LetDecl))
    if id.Pattern.IsSome then
        let v = Id.New("x", mut = false)
        v, CombineStatements (declareFrom env kind id v @ [ transformStatement env body ])
    else
        (if kind = S.VarDecl then env.FunctionVar id else env.DeclaredVar id), transformStatement env body

/// Assigns the item of a `for (x of xs)` loop without a declaration
and private assignItem (env: Environment) (target: S.Expression) (item: Id) : Expression =
    match S.IgnoreExprPos target with
    | S.NewObject _ | S.NewArray _ ->
        let name = "$item"
        let env = env.WithBlock [ S.Id.New name, false ]
        env.Vars.Head[name] <- Var item
        assignPattern env false target (S.Var (S.Id.New name))
    | _ -> setValue env (transformExpression env target) (Var item)

/// Finds what the body of an inline uses outside of its nested functions
type private InlinedStatementsVisitor() =
    inherit Visitor()

    member val HasReturn = false with get, set
    member val HasAwait = false with get, set
    member val HasYield = false with get, set

    override this.VisitReturn(e) =
        this.HasReturn <- true
        this.VisitExpression e
    override this.VisitAwait(e) =
        this.HasAwait <- true
        this.VisitExpression e
    override this.VisitYieldExpr(e, d) =
        this.HasYield <- true
        base.VisitYieldExpr(e, d)
    override this.VisitForOf(a, b, c, isAwait) =
        if isAwait then this.HasAwait <- true
        base.VisitForOf(a, b, c, isAwait)
    override this.VisitFunction(_, _, _, _) = ()
    override this.VisitFuncDeclaration(_, _, _, _, _) = ()
    override this.VisitClassExpr(_, _, _, _, _) = ()

let private hasReturn s =
    let v = InlinedStatementsVisitor()
    v.VisitStatement s
    v.HasReturn

/// Moves the statements after an `if` with a `return` into its other branch, so that nothing follows a `return`.
/// The result is None if this is not possible, for example for a `return` in a loop.
let rec private returnsLast (s: Statement) : option<Statement> =
    let rec exits s =
        match IgnoreStatementSourcePos s with
        | Return _
        | Throw _ -> true
        | Block ss -> List.exists exits ss
        | If (_, a, b) -> exits a && exits b
        | _ -> false
    match IgnoreStatementSourcePos s with
    | s when not (hasReturn s) -> Some s
    | Return _ -> Some s
    | Block [] -> Some s
    | Block [ a ] -> returnsLast a
    | Block (a :: rest) ->
        if not (hasReturn a) then
            returnsLast (Block rest) |> Option.map (function
                | Block rest -> Block (a :: rest)
                | rest -> CombineStatements [ a; rest ]
            )
        elif exits a then
            returnsLast a
        else
            match IgnoreStatementSourcePos a with
            | If (c, t, e) when exits t -> returnsLast (If (c, t, CombineStatements (e :: rest)))
            | If (c, t, e) when exits e -> returnsLast (If (c, CombineStatements (t :: rest), e))
            | Block ss -> returnsLast (Block (ss @ rest))
            | _ -> None
    | If (c, a, b) ->
        match returnsLast a, returnsLast b with
        | Some a, Some b -> Some (If (c, a, b))
        | _ -> None
    | TryWith (a, v, b) ->
        match returnsLast a, returnsLast b with
        | Some a, Some b -> Some (TryWith (a, v, b))
        | _ -> None
    | TryFinally (a, b) when not (hasReturn b) ->
        returnsLast a |> Option.map (fun a -> TryFinally (a, b))
    | _ -> None

type InlinedStatementsTransformer() =
    inherit StatementTransformer()
    
    let mutable returnVar = None

    override this.TransformReturn(expr) =
        let rv =
            match returnVar with
            | None -> 
                let rv = Id.New("r")
                returnVar <- Some rv
                rv
            | Some rv -> rv
        
        VarSetStatement(rv, expr)

    // these have their own `return` statements
    override this.TransformFuncDeclaration(a, b, c, d, e) = FuncDeclaration(a, b, c, d, e)
    override this.TransformClass(a, b, c, d, e, f) = Class(a, b, c, d, e, f)
    
    member this.Run(st) =
        match returnsLast st with
        | Some st ->
            let res = this.TransformStatement(st)
            StatementExpr(res, returnVar)
        | None ->
            let v = InlinedStatementsVisitor()
            v.VisitStatement st
            let func = Function([], None, None, st)
            if v.HasYield then
                failwith "An inline using `yield` can only have a `return` at its end."
            elif v.HasAwait then
                Await (Appl(FuncWithKind (FuncKind.Async, func), [], NonPure, Some 0))
            else
                Appl(func, [], NonPure, Some 0)
                
type ParseResult =
    {
        Expr: Expression
        Warnings: string list
    }

let createInline ext thisArg args isPure import dollarVars assemblyName genericNames inlineString =        
    let parsed = 
        try inlineString |> P.Source.FromString |> P.ParseExpression |> Choice1Of2
        with _ -> inlineString |> P.Source.FromString |> P.ParseProgram |> Choice2Of2 
    let env = Environment.New(thisArg, false, isPure, args, ext, import, dollarVars, assemblyName, genericNames)
    let b =
        match parsed with
        | Choice1Of2 e ->
            e |> transformExpression env
        | Choice2Of2 p ->
            p
            |> transformBody env
            |> InlinedStatementsTransformer().Run
    {
        Expr = makeExprInline (Option.toList thisArg @ args) b
        Warnings =
            [
                if env.UnknownArgs.Count > 0 then
                    yield "Dollar-prefixed variable(s) in inline JavaScript don't correspond to an argument: "
                        + String.concat ", " env.UnknownArgs
            ]
    }

/// Checks for expressions that have to be broken into statements
type private NeedsBreaking() =
    inherit Visitor()
    let mutable found = false
    member this.Check(s) =
        this.VisitStatement s
        found
    override this.VisitLet(_, _, _) = found <- true
    override this.VisitStatementExpr(_, _) = found <- true
    override this.VisitExpression e = if not found then base.VisitExpression e

let parseDirect ext thisArg args dollarVars assemblyName genericNames jsString =
    let parsed = 
        try jsString |> P.Source.FromString |> P.ParseExpression |> Choice1Of2
        with _ -> jsString |> P.Source.FromString |> P.ParseProgram |> Choice2Of2 
    let env = Environment.New(thisArg, true, false, args, ext, None, dollarVars, assemblyName, genericNames)
    let body =
        match parsed with
        | Choice1Of2 e ->
            e |> transformExpression env |> Return 
        | Choice2Of2 p ->
            p |> transformBody env
    let outside = InlinedStatementsVisitor()
    outside.VisitStatement body
    if outside.HasAwait then failwith "`await` can be only used in an async function."
    if outside.HasYield then failwith "`yield` can be only used in a generator function."
    // direct members are otherwise not changed by the compiler
    let body = if NeedsBreaking().Check body then Breaker.BreakStatement body else body
    {
        Expr = Function(args, thisArg, None, body)
        Warnings =
            [
                if env.UnknownArgs.Count > 0 then
                    yield "Dollar-prefixed variable(s) in direct JavaScript don't correspond to an argument: "
                        + String.concat ", " env.UnknownArgs
            ]
    }

let parseGeneratedJavaScript e =
    e |> transformExpression Environment.Empty

let parseGeneratedString s =
    s |> P.Source.FromString
    |> P.ParseExpression
    |> parseGeneratedJavaScript

