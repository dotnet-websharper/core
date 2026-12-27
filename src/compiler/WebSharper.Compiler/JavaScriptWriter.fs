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

// Transforms WebSharper.Core.AST into WebSharper.JavaScript.Syntax
// used for writing .js files
module WebSharper.Compiler.JavaScriptWriter

module J = WebSharper.Core.JavaScript.Syntax
module I = WebSharper.Core.JavaScript.Identifier

open WebSharper.Core
open WebSharper.Core.AST
open System.Collections.Generic

type P = WebSharper.Core.JavaScript.Preferences
type O = WebSharper.Core.JavaScript.Output

type Environment =
    {
        Preference : P
        Output: O
        mutable ScopeNames : Set<string>
        mutable VisibleGlobals : Set<string>
        mutable CompactVars : int
        mutable ScopeIds : Map<Id, string>
        //ScopeVars : ResizeArray<string>
        OuterScope : bool
        IsJSX : bool ref
        /// Variables assigned anywhere in the program, others are written as `const`
        Reassigned : HashSet<Id>
        /// TypeScript only: the written types of variables and parameters
        DeclaredTypes : Dictionary<Id, string>
        /// TypeScript only: the types that `this` is known to have, its class with the base class and the interfaces
        mutable ThisTypes : Set<string>
    }
    static member New(pref, ?mode) =
        {
            Preference = pref    
            Output = mode |> Option.defaultValue O.JavaScript
            ScopeNames = Set [ "window"; "self"; "globalThis"; "import"; "_" ]
            VisibleGlobals = Set [ "window"; "self"; "globalThis"; "import" ]
            CompactVars = 0 
            ScopeIds = Map [ Id.Global(), "globalThis"; Id.Import(), "import" ]
            //ScopeVars = ResizeArray()
            OuterScope = true
            IsJSX = ref false
            Reassigned = HashSet()
            DeclaredTypes = Dictionary()
            ThisTypes = Set.empty
        }

    member this.NewInner() =
        {
            Preference = this.Preference    
            Output = this.Output
            ScopeNames = this.ScopeNames
            VisibleGlobals = this.VisibleGlobals
            CompactVars = this.CompactVars
            ScopeIds = this.ScopeIds
            //ScopeVars = ResizeArray()
            OuterScope = false
            IsJSX = this.IsJSX
            Reassigned = this.Reassigned
            DeclaredTypes = this.DeclaredTypes
            ThisTypes = this.ThisTypes
        }

    /// Declaration kind for a variable declared with a value
    member this.DeclKind(id: Id) =
        if id.IsMutable && this.Reassigned.Contains id then J.LetDecl else J.ConstDecl

    /// Declaration kind for a variable declared without a value: assigned later in code,
    /// but a `.d.ts` only declares the exported value (for example a nullary union case)
    member this.UndefinedDeclKind =
        if this.Output = O.TypeScriptDeclaration then J.ConstDecl else J.LetDecl
        
let undef = J.Unary(J.UnaryOperator.``void``, J.Constant (J.Literal.Number "0"))

/// In a function returning void, `return x` is written as `x; return;`: the value of a statement in tail
/// position, for example an assignment, would be checked against void by TypeScript. Nested functions are left as is.
let voidReturns (body: Statement) =
    { new Transformer() with
        override this.TransformFunction (a, t, r, b) = Function (a, t, r, b)
        override this.TransformFuncDeclaration (a, b, c, d, e) = FuncDeclaration (a, b, c, d, e)
        override this.TransformClass (a, b, c, d, e, f) = Class (a, b, c, d, e, f)
        override this.TransformReturn e =
            match e with
            | IgnoreSourcePos.Undefined
            | IgnoreSourcePos.Unary (UnaryOperator.``void``, _) -> Return e
            | _ -> Return (Unary (UnaryOperator.``void``, e))
    }.TransformStatement body

let globalThis = J.Var (J.Id.New "globalThis")

let undefVar (id: Id) =
//#if DEBUG
    J.Id.New ("MISSINGVAR" + I.MakeValid (defaultArg id.Name "_"))
//#else
//    failwithf "Undefined variable during writing JavaScript: %s" (string id)
//#endif

let transformId (env: Environment) (id: Id) =
    if id.HasStrongName then J.Id.New id.Name.Value else
    try 
        J.Id.New (Map.find id env.ScopeIds) 
    with _ -> 
        undefVar id

/// Keeps the type written on a declared variable or parameter, to leave out assertions of the same type.
/// An optional parameter can also be undefined.
let noteType (env: Environment) (id: Id) (i: J.Id) =
    if env.Output = O.TypeScript then
        match i.Type with
        | Some (J.Var t) when not (i.Optional || i.Rest) -> env.DeclaredTypes[id] <- t.Name
        | _ -> env.DeclaredTypes.Remove id |> ignore
    i

/// `const x: T<U> = new T<U>()` does not need the type
let inferredType (value: J.Expression) (i: J.Id) =
    match i.Type, J.IgnoreExprPos value with
    | Some (J.Var t), J.New (J.IgnoreEPos (J.Var c), g, _) ->
        let created = if List.isEmpty g then c.Name else c.Name + "<" + (g |> List.map (fun g -> g.Name) |> String.concat ", ") + ">"
        if t.Name = created then { i with Type = None } else i
    | _ -> i

/// A variable with its initial value
let varWithValue env id (i: J.Id) value =
    noteType env id i |> inferredType value, Some value

let formatter = WebSharper.Core.JavaScript.Identifier.MakeFormatter()

let getCompactName (env: Environment) =
    let mutable name = formatter env.CompactVars   
    env.CompactVars <- env.CompactVars + 1   
    while I.IsReserved name || env.ScopeNames |> Set.contains name || env.VisibleGlobals |> Set.contains name do
        name <- formatter env.CompactVars   
        env.CompactVars <- env.CompactVars + 1   
    name

let rec registerTSType (env: Environment) (tt: TSType) =
    match tt with
    | TSType.Named (n :: _) -> 
        if StandardLibNames.Set.Contains n then
            env.ScopeNames <- env.ScopeNames |> Set.add n
    | TSType.Generic (t, g) -> 
        registerTSType env t
        g |> List.iter (registerTSType env)
    | TSType.Function (this, args, rest, ret) -> 
        this |> Option.iter (registerTSType env)
        args |> List.iter (fun (t, _) -> registerTSType env t)
        rest |> Option.iter (registerTSType env)
        registerTSType env ret
    | TSType.New (args, ret) -> 
        args |> List.iter (registerTSType env)
        registerTSType env ret 
    | TSType.Tuple ts 
    | TSType.Union ts
    | TSType.Intersection ts -> 
        ts |> List.iter (registerTSType env)
    | TSType.Constraint (t, ts) -> 
        registerTSType env t
        ts |> List.iter (registerTSType env)
    | TSType.TypeGuard (_, t) -> 
        registerTSType env t
    | TSType.ObjectOf t ->
        registerTSType env t
    | TSType.TypeLiteral mems ->
        mems |> List.iter (fun (_, _, t) -> registerTSType env t)
    | _ -> ()

let defineId (env: Environment) (id: Id) =
    let name =
        if id.HasStrongName then
            let name = id.Name.Value 
            env.ScopeNames <- env.ScopeNames |> Set.add name
            env.VisibleGlobals <- env.VisibleGlobals |> Set.remove name
            name
        else
            if env.Preference = P.Compact then
                let name = getCompactName env    
                env.ScopeIds <- env.ScopeIds |> Map.add id name
                //if addToDecl then env.ScopeVars.Add(name)
                name 
            else 
                let vars = env.ScopeNames
                let mutable name = (I.MakeValid (defaultArg id.Name "_1"))
                while env.ScopeNames |> Set.contains name || env.VisibleGlobals |> Set.contains name do
                    name <- Resolve.newName name 
                env.ScopeNames <- vars |> Set.add name
                env.ScopeIds <- env.ScopeIds |> Map.add id name
                //if addToDecl then env.ScopeVars.Add(name)
                name
    if env.Output <> O.JavaScript then
        match id.TSType with
        | Some tt -> registerTSType env tt
        | _ -> ()
    let opt = env.Output <> O.JavaScript && id.IsOptional
    // a TypeScript `this` parameter, written as is (not escaped as a keyword)
    let isThisParam = id.HasStrongName && name = "this"
    J.Id.New(name, opt = opt, rest = id.IsRest, typn = isThisParam)

let defineImportedId (env: Environment) (id: Id) =
    let iname = id.Name.Value
    env.ScopeNames <- env.ScopeNames |> Set.add iname
    if env.Preference = P.Compact then
        let name = getCompactName env    
        env.ScopeIds <- env.ScopeIds |> Map.add id name
    else 
        env.ScopeIds <- env.ScopeIds |> Map.add id iname
       
let invalidForm c =
    failwithf "invalid form at writing JavaScript: %s" c

type CollectVariables(env: Environment) =
    inherit StatementVisitor()

    override this.VisitFuncDeclaration(f, _, _, _, _) =
        defineId env f |> ignore    

    override this.VisitVarDeclaration(v, _) =
        defineId env v |> ignore

    override this.VisitInterface(i, _, _, _) =
        defineId env i |> ignore

    override this.VisitClass(c, _, _, _, _, _) =
        defineId env c |> ignore

    override this.VisitAlias(a, _, _) =
        defineId env a |> ignore

    override this.VisitExportDecl(_, s) =
        match s with 
        | Import(None, None, namedImports, _) ->
            namedImports |> List.iter (snd >> defineId env >> ignore)
        | _ ->
            this.VisitStatement(s)
    
    override this.VisitImport(d, f, n, m) =
        if m = "" then
            // global values used
            let jsNames = n |> Seq.map fst |> Set
            env.ScopeNames <- Set.union env.ScopeNames jsNames
            env.VisibleGlobals <- Set.union env.VisibleGlobals jsNames

/// Collects variables that are assigned after their declaration
type CollectReassigned(env: Environment) =
    inherit Visitor()

    override this.VisitVarSet(v, e) =
        env.Reassigned.Add v |> ignore
        this.VisitExpression e

    override this.VisitMutatingBinary(a, op, b) =
        match a with
        | IgnoreSourcePos.Var v -> env.Reassigned.Add v |> ignore
        | _ -> ()
        base.VisitMutatingBinary(a, op, b)

    override this.VisitMutatingUnary(op, a) =
        match a with
        | IgnoreSourcePos.Var v -> env.Reassigned.Add v |> ignore
        | _ -> ()
        base.VisitMutatingUnary(op, a)

type RegisterTSTypes(env: Environment) =
    inherit Visitor()

    override this.VisitFuncDeclaration(_, _, _, b, gs) =
        gs |> List.iter (registerTSType env)

    override this.VisitFuncSignature(_, _, _, gs) =
        gs |> List.iter (registerTSType env)

    override this.VisitInterface(_, _, _, gs) =
        gs |> List.iter (registerTSType env)

    override this.VisitClass(_, _, ims, mems, gs, bgs) =
        ims |> List.iter (registerTSType env)
        gs |> List.iter (registerTSType env)
        bgs |> List.iter (registerTSType env)
        mems |> List.iter this.VisitStatement

    override this.VisitAlias(_, gs, o) =
        gs |> List.iter (registerTSType env)
        registerTSType env o

    override this.VisitClassMethod (_, _, _, _, _, t) = 
        registerTSType env t    

    override this.VisitClassConstructor (_, _, _, t, _) =
        registerTSType env t    

    override this.VisitClassProperty (_, _, t, _) =
        registerTSType env t    

let flattenJS s =
    let res = ResizeArray()
    let rec add a =
        match J.IgnoreStatementPos a with
        | J.Block b -> b |> List.iter add
        | J.Empty -> ()
        | _ -> res.Add a
    s |> Seq.iter add
    List.ofSeq res    

let flattenFuncBody s =
    let res = ResizeArray()
    let mutable go = true
    let rec add a =
        if go then 
            match J.IgnoreStatementPos a with
            | J.Block b -> b |> List.iter add
            | J.Empty -> ()
            | J.Return None ->
                go <- false
            | J.Return _ ->
                go <- false
                res.Add a
            | J.Throw _ ->
                go <- false
                res.Add a
            | _ -> res.Add a
    add s
    List.ofSeq res    

let block s = J.Block (flattenJS s)

let transformFuncKind k =
    match k with
    | FuncKind.Normal -> J.Normal
    | FuncKind.Generator -> J.Generator
    | FuncKind.Async -> J.Async
    | FuncKind.AsyncGenerator -> J.AsyncGenerator

/// Checks if `this` of the enclosing scope is used, not looking into non-arrow functions
type private UsesJSThis() =
    inherit Visitor()

    let mutable found = false

    member this.Found = found

    override this.VisitJSThis() = found <- true
    override this.VisitFunction(_, thisVar, _, body) =
        if Option.isNone thisVar then this.VisitStatement body
    override this.VisitFuncDeclaration(_, _, _, _, _) = ()
    override this.VisitClassExpr(_, _, _, _, _) = ()

    static member Check (s: Statement) =
        let v = UsesJSThis()
        v.VisitStatement s
        v.Found

/// Collects the variables used and declared in an expression or statement
type private CollectIds() =
    inherit Visitor()

    let used = HashSet<Id>()
    let declared = HashSet<Id>()

    member this.Used = used
    member this.Declared = declared

    override this.VisitId i = used.Add i |> ignore
    override this.VisitVarDeclaration(v, e) =
        declared.Add v |> ignore
        base.VisitVarDeclaration(v, e)
    override this.VisitNewVar(v, e) =
        declared.Add v |> ignore
        base.VisitNewVar(v, e)
    override this.VisitFuncDeclaration(f, a, t, b, g) =
        declared.Add f |> ignore
        base.VisitFuncDeclaration(f, a, t, b, g)

/// Moves default value assignments of parameters at the start of a function body,
/// `x = x === undefined ? v : x` or `if (x === undefined) x = v`, to JavaScript default parameter values.
/// A default value can use only parameters before it and variables from outside of the function.
let extractParamDefaults (args: Id list) (body: Statement) : Dictionary<Id, Expression> * Statement =
    let defaults = Dictionary<Id, Expression>()
    if List.isEmpty args then defaults, body else
    let rec flatten (s: Statement) =
        match s with
        | Block ss -> ss |> List.collect flatten
        | ExprStatement (IgnoreSourcePos.Sequential es) -> es |> List.map ExprStatement
        | Return (IgnoreSourcePos.Sequential (_ :: _ :: _ as es)) ->
            let r = List.rev es
            (List.rev r.Tail |> List.map ExprStatement) @ [ Return r.Head ]
        | _ -> [ s ]
    let tryDefault (s: Statement) =
        match s with
        | IgnoreSourcePos.ExprStatement (IgnoreSourcePos.VarSet (p, IgnoreSourcePos.Conditional (IgnoreSourcePos.Binary (IgnoreSourcePos.Var p2, BinaryOperator.``===``, IgnoreSourcePos.Undefined), d, IgnoreSourcePos.Var p3)))
            when p = p2 && p = p3 -> Some (p, d)
        | IgnoreSourcePos.If (IgnoreSourcePos.Binary (IgnoreSourcePos.Var p, BinaryOperator.``===``, IgnoreSourcePos.Undefined), IgnoreSourcePos.ExprStatement (IgnoreSourcePos.VarSet (p2, d)), IgnoreSourcePos.Empty)
            when p = p2 -> Some (p, d)
        | _ -> None
    let statements = flatten body
    let bodyIds = CollectIds()
    bodyIds.VisitStatement body
    let rec take (sts: Statement list) =
        match sts with
        | s :: rest ->
            match tryDefault s with
            | Some (p, d) when List.contains p args && not (defaults.ContainsKey p) ->
                let later = args |> List.skipWhile (fun a -> a <> p) |> HashSet
                let dIds = CollectIds()
                dIds.VisitExpression d
                if dIds.Used |> Seq.exists (fun i -> later.Contains i || bodyIds.Declared.Contains i) then sts
                else
                    defaults.Add(p, d)
                    take rest
            | _ -> sts
        | [] -> []
    let rest = take statements
    if defaults.Count = 0 then defaults, body
    else defaults, Block rest

let transformMemberKind k =
    match k with
    | MemberKind.Getter -> J.Get
    | MemberKind.Setter -> J.Set
    | MemberKind.Simple -> J.Simple

/// An operand of an equality check that TypeScript compares by its literal value or identity, and rejects the check if it
/// always has the same result (`-1 == 0`, `NaN === x`, `[1] === [1]`). It needs a cast to `any`.
let private isLiteralOperand (e: J.Expression) =
    match J.IgnoreExprPos e with
    | J.Constant J.Null -> false
    | J.Constant _
    | J.Unary ((J.UnaryOperator.``-`` | J.UnaryOperator.``+``), J.IgnoreEPos (J.Constant _))
    | J.NewArray _ | J.NewObject _ | J.NewRegex _ | J.Lambda _ | J.ClassExpr _ -> true
    | J.Var id -> id.Name = "NaN"
    | _ -> false

let private isNaN (e: J.Expression) =
    match J.IgnoreExprPos e with
    | J.Constant (J.Number "NaN") -> true
    | J.Var id -> id.Name = "NaN"
    | _ -> false

/// Arithmetic, bitwise and comparison operators: their result is never null or undefined
let private (|ValueOperator|_|) op =
    match op with
    | J.BinaryOperator.``+`` | J.BinaryOperator.``-`` | J.BinaryOperator.``*`` | J.BinaryOperator.``/`` | J.BinaryOperator.``%``
    | J.BinaryOperator.``|`` | J.BinaryOperator.``&`` | J.BinaryOperator.``^`` 
    | J.BinaryOperator.``<<`` | J.BinaryOperator.``>>`` | J.BinaryOperator.``>>>``
    | J.BinaryOperator.``==`` | J.BinaryOperator.``!=`` | J.BinaryOperator.``===`` | J.BinaryOperator.``!==``
    | J.BinaryOperator.``<`` | J.BinaryOperator.``<=`` | J.BinaryOperator.``>`` | J.BinaryOperator.``>=``
    | J.BinaryOperator.``in`` | J.BinaryOperator.``instanceof`` -> Some ()
    | _ -> None

/// Whether an expression is always (Some true) or never (Some false) null or undefined by its form alone, also under
/// casts. TypeScript rejects `??` after such an expression.
let rec private alwaysNullish (e: J.Expression) =
    match J.IgnoreExprPos e with
    | J.Cast (_, x) -> alwaysNullish x
    | J.Constant J.Null
    | J.Unary (J.UnaryOperator.``void``, J.IgnoreEPos (J.Constant _)) -> Some true
    | J.Constant _ 
    | J.NewArray _ | J.NewObject _ | J.NewRegex _ | J.Lambda _ | J.ClassExpr _ | J.New _ | J.TemplateLiteral (None, _, _) 
    | J.Unary ((J.UnaryOperator.``-`` | J.UnaryOperator.``+`` | J.UnaryOperator.``!`` | J.UnaryOperator.``~`` | J.UnaryOperator.``typeof``), _) 
    | J.Binary (_, ValueOperator, _) -> Some false
    | J.Conditional (_, a, b) ->
        match alwaysNullish a, alwaysNullish b with
        | Some a, Some b when a = b -> Some a
        | _ -> None
    | _ -> None

/// Accessibility and readonly modifiers of class members, TypeScript only
let tsModifiers (env: Environment) (m: Modifiers) =
    if env.Output = O.JavaScript then Modifiers.None else m

let rec transformExpr (env: Environment) (expr: Expression) : J.Expression =
    let inline trE x = transformExpr env x
    let inline trI x = transformId env x
    match expr with
    | Undefined -> undef
    | JSThis -> J.This
    | Base -> J.Super
    | Var importId when importId = Id.Import() -> J.ImportFunc
    | Var id -> J.Var (trI id)
    | Value v ->
        match v with
        | Null     -> J.Literal.Null |> J.Constant
        | Bool   v -> (if v then J.Literal.True else J.Literal.False) |> J.Constant
        | Byte   v -> J.Number (string v) |> J.Constant
        | Char   v -> J.String (string v) |> J.Constant
        | Double v -> J.Number (string v) |> J.Constant
        | Int    v -> J.Number (string v) |> J.Constant
        | Int16  v -> J.Number (string v) |> J.Constant
        | Int64  v -> J.Number (string v + "n") |> J.Constant
        | SByte  v -> J.Number (string v) |> J.Constant
        | Single v -> J.Number (string v) |> J.Constant
        | String (PrivateName.PrivateName n) -> J.Var (J.Id.New(n, priv = true))
        | String v -> J.String v |> J.Constant
        | UInt16 v -> J.Number (string v) |> J.Constant
        | UInt32 v -> J.Number (string v) |> J.Constant
        | UInt64 v -> J.Number (string v + "n") |> J.Constant
        | ByteArray v -> J.NewArray [ for b in v -> Some (J.Constant (J.Number (string b))) ]
        | UInt16Array v -> J.NewArray [ for b in v -> Some (J.Constant (J.Number (string b))) ]
        | JSNumber s -> J.Number s |> J.Constant
        | Decimal _ -> failwith "Cannot write Decimal directly to JavaScript output"
    | Application (ItemGet (IgnoreSourcePos.NewArray (_ :: _) as arr, Value (String "concat"), _), [ rest ], _) when env.Output = O.TypeScript ->
        // the arguments before those of a ParamArray can have other types than the rest
        let arr = J.Cast(transformType env TSType.Any, trE arr)
        J.Application (J.Binary(arr, J.BinaryOperator.``.``, J.Constant (J.String "concat")), [], [ trE rest ])
    | Application (e, ps, i) -> J.Application (trE e, transformGenerics env i.Params, ps |> List.map trE)
    | VarSet (id, e) -> J.Binary(J.Var (trI id), J.BinaryOperator.``=``, trE e)   
    | ExprSourcePos (pos, e) -> 
        let jpos =
            {
                File = pos.FileName
                Line = fst pos.Start
                Column = snd pos.Start
                EndLine = fst pos.End
                EndColumn = snd pos.End
            } : J.SourcePos
        J.ExprPos (trE e, jpos)
    | Function (ids, thisVar, _, b) ->
        let defaults, b = extractParamDefaults ids b
        let innerEnv = env.NewInner()
        if thisVar.IsSome then innerEnv.ThisTypes <- Set.empty
        let args = getUsedArgs ids b innerEnv |> withDefaults innerEnv ids defaults
        CollectVariables(innerEnv).VisitStatement(b)
        let body = b |> transformStatement innerEnv |> flattenFuncBody
        let body =
            match body, IgnoreStatementSourcePos b with
            | [], Return IgnoreSourcePos.Undefined when env.Output = O.TypeScript ->
                // `() => { }` would be typed as returning void, where a value is expected
                [ J.Return (Some undef) ]
            | _ -> body
        //let useStrict =
        //    if env.OuterScope then
        //        [ J.Ignore (J.Constant (J.String "use strict")) ]
        //    else []

        J.Lambda(None, args, flattenJS body, thisVar.IsNone, J.Normal)
    | FuncWithKind (k, f) ->
        match IgnoreSourcePos.(|Function|_|) f, trE f with
        | Some (_, thisVar, _, body), J.IgnoreEPos (J.Lambda (n, args, b, isArrow, _)) ->
            let k = transformFuncKind k
            if isArrow && k.HasGenerator then
                // generators cannot be arrow functions, keep `this` of the enclosing scope
                let gen = J.Lambda (n, args, b, false, k)
                if UsesJSThis.Check body then
                    J.Application(J.Binary(gen, J.BinaryOperator.``.``, J.Constant (J.String "bind")), [], [ J.This ])
                else gen
            else
                J.Lambda (n, args, b, isArrow, k)
        | _ -> failwithf "FuncWithKind should contain a function: %s" (Debug.PrintExpression f)
    | YieldExpr (e, isDelegating) ->
        J.Yield (Option.map trE e, isDelegating)
    | Await e ->
        J.Await (trE e)
    | Spread e ->
        J.Spread (trE e)
    | TemplateString (tag, parts, holes) ->
        J.TemplateLiteral (Option.map trE tag, parts, List.map trE holes)
    | OptionalChain (o, v, chain) ->
        let trO = transformAccessTarget env o
        let vId = defineId env v
        let trChain = trE chain
        let isRoot x =
            match J.IgnoreExprPos x with
            | J.Var i -> i.Name = vId.Name
            | _ -> false
        // make the access on the variable optional: `v.a.b` -> `o?.a.b`
        let rec optional x =
            match x with
            | J.ExprPos (x, p) -> optional x |> Option.map (fun x -> J.ExprPos (x, p))
            | J.Binary (a, J.BinaryOperator.``.``, m) ->
                if isRoot a then Some (J.Binary (trO, J.BinaryOperator.``?.``, m))
                else optional a |> Option.map (fun a -> J.Binary (a, J.BinaryOperator.``.``, m))
            | J.Application (a, ts, args) ->
                if isRoot a then Some (J.OptionalApplication (trO, args))
                else optional a |> Option.map (fun a -> J.Application (a, ts, args))
            | _ -> None
        match (if CountVarOccurence(v).Get(chain) = 1 then optional trChain else None) with
        | Some res -> res
        | None ->
            // ((v) => v == null ? undefined : chain)(o)
            let body = J.Conditional(J.Binary(J.Var vId, J.BinaryOperator.``==``, J.Constant J.Null), undef, trChain)
            J.Application(J.Lambda(None, [ vId ], [ J.Return (Some body) ], true, J.Normal), [], [ trO ])
    | ItemGet (x, y, _) 
        -> (transformAccessTarget env x).[trE y]
    | Binary (x, (BinaryOperator.``===`` | BinaryOperator.``!==`` | BinaryOperator.``==`` | BinaryOperator.``!=`` as y), z)
        when env.Output = O.TypeScript ->
        let a = trE x
        let b = trE z
        let asAny e = J.Cast(transformType env TSType.Any, e)
        let isObject e = match J.IgnoreExprPos e with J.Constant _ | J.Unary _ | J.Var _ -> false | _ -> isLiteralOperand e
        let castA = isNaN a || isObject a || (isLiteralOperand a && isLiteralOperand b)
        let castB = isNaN b || isObject b
        let op =
            match y with
            | BinaryOperator.``===`` -> J.BinaryOperator.``===``
            | BinaryOperator.``!==`` -> J.BinaryOperator.``!==``
            | BinaryOperator.``==`` -> J.BinaryOperator.``==``
            | _ -> J.BinaryOperator.``!=``
        J.Binary((if castA then asAny a else a), op, (if castB then asAny b else b))
    | Binary (x, BinaryOperator.``??``, z) when env.Output = O.TypeScript ->
        let a = trE x
        match alwaysNullish a with
        | Some true -> trE z
        | Some false -> a
        | None -> J.Binary(a, J.BinaryOperator.``??``, trE z)
    | Binary (x, y, z) ->
        match y with
        | BinaryOperator.``!==``        -> J.Binary(trE x, J.BinaryOperator.``!==``       , trE z)
        | BinaryOperator.``!=``         -> J.Binary(trE x, J.BinaryOperator.``!=``        , trE z)
        | BinaryOperator.``%``          -> J.Binary(trE x, J.BinaryOperator.``%``         , trE z)
        | BinaryOperator.``&&``         -> J.Binary(trE x, J.BinaryOperator.``&&``        , trE z)
        | BinaryOperator.``&``          -> J.Binary(trE x, J.BinaryOperator.``&``         , trE z)
        | BinaryOperator.``*``          -> J.Binary(trE x, J.BinaryOperator.``*``         , trE z)
        | BinaryOperator.``**``         -> J.Binary(trE x, J.BinaryOperator.``**``        , trE z)
        | BinaryOperator.``+``          -> J.Binary(trE x, J.BinaryOperator.``+``         , trE z)
        | BinaryOperator.``-``          -> J.Binary(trE x, J.BinaryOperator.``-``         , trE z)
        | BinaryOperator.``/``          -> J.Binary(trE x, J.BinaryOperator.``/``         , trE z)
        | BinaryOperator.``<<``         -> J.Binary(trE x, J.BinaryOperator.``<<``        , trE z)
        | BinaryOperator.``<=``         -> J.Binary(trE x, J.BinaryOperator.``<=``        , trE z)
        | BinaryOperator.``<``          -> J.Binary(trE x, J.BinaryOperator.``<``         , trE z)
        | BinaryOperator.``===``        -> J.Binary(trE x, J.BinaryOperator.``===``       , trE z)
        | BinaryOperator.``==``         -> J.Binary(trE x, J.BinaryOperator.``==``        , trE z)
        | BinaryOperator.``>=``         -> J.Binary(trE x, J.BinaryOperator.``>=``        , trE z)
        | BinaryOperator.``>>>``        -> J.Binary(trE x, J.BinaryOperator.``>>>``       , trE z)
        | BinaryOperator.``>>``         -> J.Binary(trE x, J.BinaryOperator.``>>``        , trE z)
        | BinaryOperator.``>``          -> J.Binary(trE x, J.BinaryOperator.``>``         , trE z)
        | BinaryOperator.``^``          -> J.Binary(trE x, J.BinaryOperator.``^``         , trE z)
        | BinaryOperator.``in``         -> J.Binary(trE x, J.BinaryOperator.``in``        , trE z)
        | BinaryOperator.``instanceof`` -> J.Binary(trE x, J.BinaryOperator.``instanceof``, trE z)
        | BinaryOperator.``|``          -> J.Binary(trE x, J.BinaryOperator.``|``         , trE z)
        | BinaryOperator.``||``         -> J.Binary(trE x, J.BinaryOperator.``||``        , trE z)
        | BinaryOperator.``??``         -> J.Binary(trE x, J.BinaryOperator.``??``        , trE z)
        | _ -> failwith "invalid BinaryOperator enum value"
    | ItemSet(x, y, z) -> (trE x).[trE y] ^= trE z
    | MutatingBinary(x, y, z) ->
        match y with
        | MutatingBinaryOperator.``=``    -> J.Binary(trE x, J.BinaryOperator.``=``    , trE z)
        | MutatingBinaryOperator.``+=``   -> J.Binary(trE x, J.BinaryOperator.``+=``   , trE z)
        | MutatingBinaryOperator.``-=``   -> J.Binary(trE x, J.BinaryOperator.``-=``   , trE z)
        | MutatingBinaryOperator.``*=``   -> J.Binary(trE x, J.BinaryOperator.``*=``   , trE z)
        | MutatingBinaryOperator.``/=``   -> J.Binary(trE x, J.BinaryOperator.``/=``   , trE z)
        | MutatingBinaryOperator.``%=``   -> J.Binary(trE x, J.BinaryOperator.``%=``   , trE z)
        | MutatingBinaryOperator.``&=``   -> J.Binary(trE x, J.BinaryOperator.``&=``   , trE z)
        | MutatingBinaryOperator.``^=``   -> J.Binary(trE x, J.BinaryOperator.``^=``   , trE z)
        | MutatingBinaryOperator.``|=``   -> J.Binary(trE x, J.BinaryOperator.``|=``   , trE z)
        | MutatingBinaryOperator.``<<=``  -> J.Binary(trE x, J.BinaryOperator.``<<=``  , trE z)
        | MutatingBinaryOperator.``>>=``  -> J.Binary(trE x, J.BinaryOperator.``>>=``  , trE z)
        | MutatingBinaryOperator.``>>>=`` -> J.Binary(trE x, J.BinaryOperator.``>>>=`` , trE z)
        | MutatingBinaryOperator.``??=``  -> J.Binary(trE x, J.BinaryOperator.``??=`` , trE z)
        | _ -> failwith "invalid MutatingBinaryOperator enum value"
    | Object fs -> 
        J.NewObject (
            fs |> List.map (fun (k, mk, v) -> 
                match mk with
                | MemberKind.Getter 
                | MemberKind.Setter ->
                    match v with 
                    | IgnoreSourcePos.Function _ -> ()
                    | _ -> failwithf "getter/setter in object expression is not a function: %s" (Debug.PrintExpression v)
                | _ -> ()
                let trV = 
                    match mk, trE v with
                    | (MemberKind.Getter | MemberKind.Setter), J.IgnoreEPos (J.Lambda (n, args, b, true, kind)) ->
                        // accessors are written as methods
                        J.Lambda (n, args, b, false, kind)
                    // a `null` field would get the type `null`: reading a member of it is an error in TypeScript
                    | MemberKind.Simple, trV when env.Output = O.TypeScript && (match v with IgnoreSourcePos.Value Null -> true | _ -> false) ->
                        J.Cast(transformType env TSType.Any, trV)
                    | _, trV -> trV
                k, transformMemberKind mk, trV
            )
        )
    | New (x, ts, y) -> J.New(trE x, transformGenerics env ts, y |> List.map trE)
    | Sequential x ->
        let x =
            match List.rev x with 
            | [] | [_] -> x
            | h :: t ->
                h :: (t |> List.map (function (IgnoreSourcePos.Unary(UnaryOperator.``void``, a)) | a -> a))  
                |> List.rev
        x |> List.map trE |> List.reduce (fun a b -> J.Binary(a, J.BinaryOperator.``,``, b))
    | Conditional (cond, then_, else_) ->
        J.Conditional(trE cond, trE then_, trE else_)
    | NewArray arr -> J.NewArray (List.map (trE >> Some) arr)
    | Unary(x, y) ->
        match x with
        | UnaryOperator.``!``    -> J.Unary(J.UnaryOperator.``!``, trE y)
        | UnaryOperator.``void`` -> J.Unary(J.UnaryOperator.``void``, trE y)
        | UnaryOperator.``+``    -> J.Unary(J.UnaryOperator.``+``, trE y)
        | UnaryOperator.``-``    -> J.Unary(J.UnaryOperator.``-``, trE y)
        | UnaryOperator.``~``    -> J.Unary(J.UnaryOperator.``~``, trE y)
        | UnaryOperator.typeof   -> J.Unary(J.UnaryOperator.typeof, trE y)
        | _ -> failwith "invalid UnaryOperator enum value"
    | MutatingUnary(x, y) ->
        match x with
        | MutatingUnaryOperator.``()++`` -> J.Postfix(trE y, J.PostfixOperator.``++``)
        | MutatingUnaryOperator.``()--`` -> J.Postfix(trE y, J.PostfixOperator.``--``)
        | MutatingUnaryOperator.``++()`` -> J.Unary(J.UnaryOperator.``++``, trE y)
        | MutatingUnaryOperator.``--()`` -> J.Unary(J.UnaryOperator.``--``, trE y)
        | MutatingUnaryOperator.delete   -> J.Unary(J.UnaryOperator.delete, trE y)
        | _ -> failwith "invalid MutatingUnaryOperator enum value"
    | Cast (t, e) when env.Output = O.TypeScript ->
        let rec hasType name e =
            match e with
            | IgnoreSourcePos.Var v ->
                match env.DeclaredTypes.TryGetValue v with
                | true, declared -> declared = name
                | _ -> false
            | IgnoreSourcePos.JSThis -> env.ThisTypes.Contains name
            | IgnoreSourcePos.Cast (c, _) -> (transformTypeName env false c).Name = name
            | _ -> false
        let rec ignoreCasts e =
            match e with
            | IgnoreSourcePos.Cast (_, e) -> ignoreCasts e
            | _ -> e
        let typ = transformTypeName env false t
        match e with
        | _ when typ.Name <> "any" && hasType typ.Name e -> trE e
        | IgnoreSourcePos.Cast (TSType.Any, inner) when typ.Name <> "any" ->
            if hasType typ.Name inner then
                trE inner
            else
                // `((x as T)as any)as U` is `(x as any)as U`
                let inner = ignoreCasts inner
                if hasType typ.Name inner then trE inner
                else J.Cast(J.Var typ, J.Cast(transformType env TSType.Any, trE inner))
        | _ -> J.Cast(J.Var typ, trE e)
    | Cast (t, e) ->
        J.Cast(transformType env t, trE e)
    | ClassExpr (n, b, m, g, bg) ->
        let innerEnv = env.NewInner()
        let jn = n |> Option.map (fun n -> (defineId innerEnv n).WithGenerics(transformGenericParams env g))
        let trB =
            match b with
            | Some b -> 
                Some (trE b, transformGenerics env bg)
            | None -> None
        J.ClassExpr(jn, trB, [], transformMembers innerEnv m)
    | GlobalAccess a ->
        match a.Module with     
        | ImportedModule g when g.IsGlobal() ->
            match List.rev a.Address with
            | [] ->
                //J.Var (J.Id.New "exports")
                failwith "top scope of current module not accessible directly"
            | h :: t ->
                List.fold (fun e n ->
                    e.[J.Constant (J.String n)]
                ) (J.Var (J.Id.New h)) t
        | ImportedModule v ->
            List.foldBack (fun n e -> 
                e.[J.Constant (J.String n)]
            ) a.Address (J.Var (trI v))
        | StandardLibrary | ImportedFile _ ->
            match List.rev a.Address with
            | [] -> globalThis
            | h :: t ->
                let ha =
                    if h = "new" then
                        // `new.target`
                        J.Var (J.Id.New("new", typn = true))
                    elif h = "arguments" then
                        J.Var (J.Id.New h)
                    elif env.VisibleGlobals.Contains(h) then
                        J.Var (J.Id.New h)
                    else
                        globalThis.[J.Constant (J.String h)]
                List.fold (fun e n ->
                    e.[J.Constant (J.String n)]
                ) ha t
        | NpmPackage _
        | JavaScriptModule _
        | DotNetType _ -> 
            J.Var (J.Id.New "IMPORT_ERROR")
            //failwithf "Addresses must be resolved to ImportedModule before writing JavaScript: %s from %s"
            //    (a.Address.Value |> List.rev |> String.concat ".") m
    | GlobalAccessSet (a, v) ->
        trE (GlobalAccess a) ^= trE v
    | Verbatim (a, b, isJSX) ->
        env.IsJSX.Value <- env.IsJSX.Value || isJSX
        J.Verbatim(a, b |> List.map trE)
    | _ -> 
        invalidForm (GetUnionCaseName expr)

and transformStatement (env: Environment) (statement: Statement) : J.Statement =
    let inline trE x = transformExpr env x
    let inline trS x = transformStatement env x
    /// The body of a loop or branch, a declaration must be in a block
    let trBody x =
        match trS x with
        | J.IgnoreSPos (J.Vars _ | J.Function _ | J.Class _) as s -> J.Block [ s ]
        | s -> s
    let inline trT x = transformType env x
    let sequential s effect =
        match List.rev s with
        | h :: t -> effect h :: List.map ExprStatement t |> List.rev          
        | [] -> []
    let sequentialE s =
        sequential s (function IgnoreSourcePos.Unary(UnaryOperator.``void``, e) | e -> ExprStatement e)    
    let flatten s =
        let res = ResizeArray()
        let varDeclarationPrefix (s: Statement list) : list<Id * Expression> * Statement list =
            let rec collect acc rest =
                match rest with
                | h :: t ->
                    match IgnoreStatementSourcePos h with
                    | VarDeclaration (id, e) -> collect ((id, e) :: acc) t
                    | _ -> List.rev acc, rest
                | [] -> List.rev acc, []
            collect [] s
        let writeVarDeclarations (decls: list<Id * Expression>) =
            let undefined, withValues =
                decls
                |> List.partition (fun (_, e) ->
                    match e with
                    | IgnoreSourcePos.Undefined -> true
                    | _ -> false
                )
            [
                match undefined with
                | [] -> ()
                | xs ->
                    yield J.Vars(xs |> List.map (fun (id, _) -> transformIdTyped env id |> noteType env id, None), env.UndefinedDeclKind)
                for id, e in withValues do
                    yield J.Vars([varWithValue env id (transformIdDecl env id e) (trE e)], env.DeclKind id)
            ]
        let rec addBlock s =
            let decls, rest = varDeclarationPrefix s
            match decls with
            | _ :: _ :: _ ->
                writeVarDeclarations decls |> List.iter res.Add
                rest |> List.iter add
            | _ ->
                s |> List.iter add
        and add a =
            match IgnoreStatementSourcePos a with 
            | Block b -> addBlock b
            | Empty 
            | ExprStatement IgnoreSourcePos.Undefined -> ()
            | ExprStatement (IgnoreSourcePos.Sequential s) ->
                sequentialE s |> List.iter add
            | ExprStatement (IgnoreSourcePos.Conditional(a, b, c)) ->
                match b, c with
                | IgnoreSourcePos.Undefined, IgnoreSourcePos.Undefined ->
                    ()
                | IgnoreSourcePos.Undefined, _ ->
                    If(a, Empty, ExprStatement c) |> add 
                | _, IgnoreSourcePos.Undefined ->
                    If(a, ExprStatement b, Empty) |> add 
                | _ ->
                    If(a, ExprStatement b, ExprStatement c) |> add
            | Return (IgnoreSourcePos.Sequential s) ->
                sequential s Return |> List.iter add
            | Throw (IgnoreSourcePos.Sequential s) ->
                sequential s Throw |> List.iter add
            | _ -> 
                res.Add(trS a)
        s |> List.filter (function
            | IgnoreSourcePos.Empty 
            | IgnoreSourcePos.ExprStatement IgnoreSourcePos.Undefined -> false
            | _ -> true
        ) |> addBlock
        let mutable skip = false
        res |> Seq.filter (fun s ->
            if skip then
                match J.IgnoreStatementPos s with
                | J.Function _ | J.Vars _ -> 
                    true
                | J.Labelled _ ->
                    skip <- false 
                    true
                | _ ->
                    false
            else
                match J.IgnoreStatementPos s with
                | J.Return _ | J.Throw _ | J.Break _ | J.Continue _ -> 
                    skip <- true
                | _ -> ()
                true
        ) |> List.ofSeq
    let flattenS s =
        match IgnoreStatementSourcePos s with
        | Block s -> flatten s
        | _ -> [ trS s ]
    match statement with
    | Empty -> J.Empty
    | Break(a) -> J.Break (a |> Option.map (fun l -> l.Name.Value))
    | Continue(a) -> J.Continue (a |> Option.map (fun l -> l.Name.Value))
    | ExprStatement (IgnoreSourcePos.Unary(UnaryOperator.``void``, (IgnoreSourcePos.Sequential s)))
    | ExprStatement (IgnoreSourcePos.Sequential s) -> block (sequentialE s |> List.map trS)
    | ExprStatement (IgnoreSourcePos.Unary(UnaryOperator.``void``, e))
    | ExprStatement e -> J.Ignore(trE e)
    | Block s -> block (flatten s)
    | StatementSourcePos (pos, s) -> 
        let jpos =
            {
                File = pos.FileName
                Line = fst pos.Start
                Column = snd pos.Start
                EndLine = fst pos.End
                EndColumn = snd pos.End
            } : J.SourcePos
        J.StatementPos (trS s, jpos)
    | If(a, b, c) -> 
        J.If(trE a, trBody b, trBody c)
    | Return (IgnoreSourcePos.Unary(UnaryOperator.``void``, a)) -> block [ J.Ignore(trE a); J.Return None ]
    | Return (IgnoreSourcePos.Sequential s) -> block (sequential s Return |> List.map trS)
    | Return IgnoreSourcePos.Undefined -> J.Return None
    | Return a -> J.Return (Some (trE a))
    | VarDeclaration (id, e) ->
        match e with
        | IgnoreSourcePos.Undefined -> 
            J.Vars([transformIdTyped env id |> noteType env id, None], env.UndefinedDeclKind)
            //J.Empty 
        //| IgnoreSourcePos.Application(Var importId, args, { Purity = NonPure; KnownLength = Some 0 }) when importId = Id.Import() ->
        //    match args with
        //    | [ Value (String from) ] ->
        //        J.Import(None, defineId env false id, from)  
        //    | [ Value (String export); Value (String from) ] ->
        //        J.Import(Some export, defineId env false id, from)  
        //    | _ -> failwith "unrecognized args for import"
        | _ -> 
            J.Vars([varWithValue env id (transformIdDecl env id e) (trE e)], env.DeclKind id)
            //J.Ignore(J.Binary(J.Var (transformId env id), J.BinaryOperator.``=``, trE e))
    | FuncDeclaration (x, ids, t, b, g) ->
        let x =
            match x.TSType, ids with
            | Some (TSType.TypeGuard (_, gt)), [ p ] ->
                // the guard names the parameter, which a bundle declares with a new id
                x.WithType(Some (TSType (TSType.TypeGuard (p, gt))))
            | _ -> x
        let jsgen = g |> transformGenericParams env
        let defaults, b = extractParamDefaults ids b
        let innerEnv = env.NewInner()
        innerEnv.ThisTypes <- Set.empty
        let args = getUsedArgs ids b innerEnv |> withDefaults innerEnv ids defaults
        let id = transformIdTyped innerEnv x
        let id = id.WithGenerics(jsgen)
        let b =
            // the type of the function's id is its return type
            match x.TSType with
            | Some TSType.Void when env.Output = O.TypeScript -> voidReturns b
            | _ -> b
        CollectVariables(innerEnv).VisitStatement(b)
        let body =
            match b |> transformStatement innerEnv with
            | J.Block b -> 
                match List.rev b with
                | J.Return None :: more -> List.rev more
                | _ -> b
            | J.Empty
            | J.Return None -> []
            | b -> [ b ]
        J.Function(id, args, (if env.Output = O.TypeScriptDeclaration then None else Some (flattenJS body)), J.Normal)
    | FuncSignature (x, ids, t, g) ->
        let jsgen = g |> transformGenericParams env
        let innerEnv = env.NewInner()
        let args = ids |> List.map (defineIdTyped innerEnv)
        let id = transformIdTyped innerEnv x
        let id = id.WithGenerics(jsgen)
        J.Function(id, args, None, J.Normal)
    | While(a, b) -> 
        J.While (trE a, trBody b)
    | Debugger ->
        J.Debugger
    | DoWhile(a, b) ->
        J.Do (trBody a, trE b)
    | For(a, b, c, d) -> 
        match a with 
        | Some (NewVars setters) ->
            let trV =
                List.zip
                    (setters |> List.map (fst >> defineId env))
                    (setters |> List.map (snd >> Option.map trE))
            J.ForVars(J.LetDecl, trV, Option.map trE b, Option.map trE c, trBody d)
        | _ ->
            J.For(Option.map trE a, Option.map trE b, Option.map trE c, trBody d)
    | Switch(a, b) -> 
        J.Switch(trE a, 
            b |> List.map (fun (l, s) -> 
                match l with 
                | Some l -> J.SwitchElement.Case (trE l, flattenS s) 
                | _ -> J.SwitchElement.Default (flattenS s)
            )
        )
    | Throw (IgnoreSourcePos.Sequential s) -> block (sequential s Throw |> List.map trS)
    | Throw(a) -> J.Throw (trE a)
    | Labeled(a, b) -> 
        J.Labelled(a.Name.Value, trBody b)
    | TryWith(a, b, c) -> 
        J.TryWith(trS a, defineId env (match b with Some b -> b | _ -> Id.New()), trS c, None)
    | TryFinally(a, b) ->
        J.TryFinally(trS a, trS b)
    | Import(None, _, _, "") ->
        J.Empty
    | Import(None, None, [], d) ->
        J.ImportAll(None, d)               
    | Import(a, Some b, ((_ :: _) as c), d) ->
        let nonLib (i: Id) =
            match i.Name with 
            | Some n when StandardLibNames.Set.Contains n -> i.Name <- Some (n + "_1")
            | _ -> ()
            i
        // import * and named exports cannot be on same statement, separate them
        J.Block [
            J.ImportAll(b |> nonLib |> defineId env |> Some, d)            
            J.Import(
                a |> Option.map (nonLib >> defineId env), 
                None, 
                c |> List.map (fun (n, x) -> n, x |> nonLib |> defineId env),
                d)
        ]
    | Import(a, b, c, d) ->
        J.Import(
            a |> Option.map (defineId env), 
            b |> Option.map (defineId env), 
            c |> List.map (fun (n, x) -> n, defineId env x),
            d)
    | ExportDecl (a, Import(None, None, b, c)) ->
        J.Export (a,
            J.Import(
                None, 
                None, 
                b |> List.map (fun (n, x) -> n, transformId env x),
                c)
        )
    | ExportDecl (a, b) ->
        J.Export (a, trS b)
    | Declare a ->
        J.Declare (trS a)
    | ForIn(a, b, c) ->
        let kind = if env.Reassigned.Contains a then J.LetDecl else J.ConstDecl
        J.ForDeclIn(kind, defineId env a, trE b, trBody c)
    | ForOf(a, b, c, isAwait) ->
        let kind = if env.Reassigned.Contains a then J.LetDecl else J.ConstDecl
        J.ForDeclOf(kind, defineId env a, trE b, trBody c, isAwait)
    | XmlComment a ->
        J.StatementComment (J.Empty, a)
    | Class (n, b, i, m, g, bg) ->
        let jn = (transformId env n).WithGenerics(transformGenericParams env g)
        let innerEnv = env.NewInner()
        let isAbstract =
            env.Output <> O.JavaScript &&
            m |> List.exists (function
                | ClassMethod ({ IsAbstract = true }, _, _, _, _, _) -> true
                | _ -> false
            )
        let trB =
            match b with
            | Some b -> 
                Some (trE b, transformGenerics env bg)
            | None -> None
        if env.Output = O.TypeScript then
            let generic (name: string) (g: string list) = if List.isEmpty g then name else name + "<" + String.concat ", " g + ">"
            innerEnv.ThisTypes <-
                Set [
                    // without constraints
                    generic jn.Name (g |> List.map (fun t -> (transformTypeName env false t).Name))
                    match trB with
                    | Some (J.IgnoreEPos (J.Var b), bg) -> generic b.Name (bg |> List.map (fun t -> t.Name))
                    | _ -> ()
                    for t in i -> (transformTypeName env false t).Name
                ]
        J.Class(jn, isAbstract, trB, List.map (transformType env) i, transformMembers innerEnv m)
    | Interface (n, e, m, g) ->
        let jn = (transformId env n).WithGenerics(transformGenericParams env g)
        J.Interface(jn, List.map trT e, List.map (transformMember env) m)
    | Alias (a, g, t) ->
        let trA = (transformId env a).WithGenerics(transformGenericParams env g)  
        J.TypeAlias(trA, trT t)
    | XmlComment a ->
        J.StatementComment (J.Empty, a)
    | _ -> 
        invalidForm (GetUnionCaseName statement)

/// The object of a member access: a `null` literal there is an error in TypeScript, unless typed `any`
and transformAccessTarget (env: Environment) (x: Expression) =
    match env.Output, x with
    | O.TypeScript, IgnoreSourcePos.Value Null ->
        J.Cast(transformType env TSType.Any, transformExpr env x)
    | _ -> transformExpr env x

and transformGenerics (env: Environment) (g: TSType list) =
    if env.Output = O.JavaScript then
        []
    else
        g |> List.map (transformTypeName env false)    

/// Generic parameters of a declaration, with their constraints
and transformGenericParams (env: Environment) (g: TSType list) =
    if env.Output = O.JavaScript then
        []
    else
        g |> List.map (transformTypeName env true)

and transformTypeName (env: Environment) (isDeclaringParameter: bool) (typ: TSType) : J.Id =
    let inline trN x = (transformTypeName env false x).Name
    match typ with
    | TSType.Any -> "any"
    | TSType.Named ["Array"] ->
        "any[]"
    | TSType.Named n -> 
        n |> String.concat "."
    | TSType.Generic (TSType.Named ["Array"], [ TSType.Named _ as n ]) ->
        trN n + "[]"
    | TSType.Generic (TSType.Named ["Array"], [ t ]) ->
        "(" + trN t + ")[]"
    // a type that is not available, such as one left out by dead code elimination
    | TSType.Generic (TSType.Any, _) -> "any"
    | TSType.Generic (t, g) -> (trN t) + "<" + (g |> Seq.map (trN) |> String.concat ", ")  + ">"
    | TSType.Imported (i, n) -> (transformId env i).Name :: n |> String.concat "."
    | TSType.Importing _ -> "TODO_TYPE" //failwith "TypeScript type from an unresolved module"
    | TSType.Function (t, a, e, r)  -> 
        let this = t |> Option.map (fun t -> "this: " + trN t) 
        let args = a |> List.mapi (fun i (t, o) -> string ('a' + char i) + (if o then "?:" else ":") + trN t)
        let rest = e |> Option.map (fun t -> "...rest: (" + trN t + ")[]")  
        "((" + (Seq.concat [ Option.toList this; args; Option.toList rest ]  |> String.concat ", ") + ") => " + trN r + ")"
    | TSType.New (a, r)  -> 
        "new (" + (a |> Seq.mapi (fun i t -> string ('a' + char i) + ":" + trN t) |> String.concat ", ") + ")"
        + " => " + trN r
    | TSType.Tuple ts -> "[" + (ts |> Seq.map (trN) |> String.concat ", ") + "]"
    | TSType.Union cs -> "(" + (cs |> Seq.map (trN) |> String.concat " | ") + ")"
    | TSType.Intersection cs -> "(" + (cs |> Seq.map (trN) |> String.concat " & ") + ")"
    | TSType.Param n -> "T" + string n
    | TSType.Constraint (t, g) ->
        if isDeclaringParameter
        then trN t + " extends " + (g |> Seq.map trN |> String.concat ", ")
        else trN t
    | TSType.TypeGuard (i, t) ->
        (transformId env i).Name + " is " + trN t
    | TSType.ObjectOf t ->
        "{[a:string]:" + trN t + "}"
    | TSType.TypeLiteral o ->
        "{" + (
            o |> List.map (fun (n, k, t)  ->
                n + ":" + trN t 
            )
            |> String.concat ","
        ) + "}"
    | TSType.Typeof i ->
        "typeof " + (transformId env i).Name
    |> fun n -> J.Id.New(n, typn = true)

and transformType (env: Environment) (typ: TSType) =
    transformTypeName env false typ |> J.Var

and defineIdTyped env id =
    let i = defineId env id
    match id.TSType with
    | None when env.Output = O.TypeScriptDeclaration ->
        // a declaration file states `any` explicitly: `strict` consumers reject an implicit any (TS7006)
        i |> withType env (if i.Rest then TSType.ArrayOf TSType.Any else TSType.Any)
    | None -> i
    | Some t -> i |> withType env t

and transformIdTyped env x =
    let i = transformId env x 
    match x.TSType with
    | None -> i
    | Some t -> i |> withType env t

/// A declared variable with its initial value. In TypeScript, `const x = 3` has the literal type `3`, so comparing
/// it to another literal constant is an error: an untyped constant with a literal value gets the type of the literal.
and transformIdDecl env (x: Id) (value: Expression) =
    match env.Output, value with
    | O.TypeScript, IgnoreSourcePos.Value v when Option.isNone x.TSType ->
        let t =
            match v with
            | Bool _ -> Some "boolean"
            | String _ | Char _ -> Some "string"
            | Int64 _ | UInt64 _ -> Some "bigint"
            | Byte _ | SByte _ | Int16 _ | UInt16 _ | Int _ | UInt32 _ | Double _ | Single _ | JSNumber _ -> Some "number"
            | Null | Decimal _ | ByteArray _ | UInt16Array _ -> None
        match t with
        | Some t -> transformIdTyped env (x.WithType(Some (TSType (TSType.Named [ t ]))))
        | None -> transformIdTyped env x
    // `any` is not written on parameters, but on a variable with a value it keeps TypeScript from inferring a
    // narrower type from the value (C# `dynamic`)
    | O.TypeScript, _ when x.TSType = Some TSType.Any ->
        transformId env x |> withTypeAny env TSType.Any
    | _ -> transformIdTyped env x

and withDefaults env (ids: Id list) (defaults: Dictionary<Id, Expression>) (args: J.Id list) =
    if defaults.Count = 0 then args else
    List.zip (List.take args.Length ids) args
    |> List.map (fun (i, a) ->
        match defaults.TryGetValue i with
        | true, d when a.Name = (transformId env i).Name ->
            // an unused parameter is optional in TypeScript, a default value makes it optional already
            let a = if env.Output = O.TypeScript then { a with Optional = false } else a
            a.WithDefault(transformExpr env d)
        | _ -> a
    )

and getUsedArgs (args: Id list) b env = 
    if List.isEmpty args then [] else
    if env.Output = O.TypeScriptDeclaration then args |> List.map (defineIdTyped env) else
    let unusedArgs = CollectUnusedVars(args).GetSt(b)
    let argNum =
        args |> Seq.mapi (fun i a -> if unusedArgs.Contains a then 0 else i + 1) |> Seq.max
    if env.Output = O.TypeScript then
        // TypeScript checks argument counts against the declared parameters: keep the unused ones,
        // the trailing ones optional and untyped (callers may leave them out, their type may not be in scope)
        args |> List.mapi (fun i a ->
            if i < argNum then defineIdTyped env a |> noteType env a else
            let j = defineId env a
            if j.Rest then j else { j with Optional = true }
        )
    else
    args |> List.take argNum |> List.map (fun a -> 
        if unusedArgs.Contains a then 
            defineIdTyped env (Id.New())
        else 
            defineIdTyped env a
    ) 

and withType (env: Environment) (typ: TSType) (i: J.Id) : J.Id =
    if env.Output = O.JavaScript then
        i
    else
        match typ with
        // a declaration file states `any` explicitly: `strict` consumers reject an implicit any (TS7006, TS7033)
        | TSType.Any when env.Output <> O.TypeScriptDeclaration -> i
        | _ -> i.WithType(transformType env typ)

and withTypeAny (env: Environment) (typ: TSType) (i: J.Id) =
    i.WithType(transformType env typ)

and getGenericParams (env: Environment) (typ: TSType) =
    match typ with
    | TSType.Generic (t, []) -> t, []
    | TSType.Generic (t, g) -> t, g |> List.map (transformTypeName env true)
    | _ -> typ, []

/// The name of a class member and if it is private
and memberName (name: string) =
    match name with
    | PrivateName.PrivateName n -> n, true
    | _ -> name, false

and transformMembers (env: Environment) (members: Statement list) : J.Member list =
    members |> List.choose (function
        | ClassProperty (_, ClassMemberName.IndexSignature, _, _) when env.Output = O.JavaScript -> None
        | m -> Some (transformMember env m)
    )

and transformMember (env: Environment) (mem: Statement) : J.Member =
    let inline trE x = transformExpr env x
    let inline trS x = transformStatement env x
    match mem with
    | ClassMethod (s, n, p, _, b, t) ->
        let defaults, b =
            match b with
            | Some b -> 
                let d, b = extractParamDefaults p b
                d, Some b
            | None -> Dictionary(), None
        let innerEnv = env.NewInner()
        if s.IsStatic then innerEnv.ThisTypes <- Set.empty
        let t, jsgen =
            match t with
            | TSType.Generic (t, g) -> t, g |> List.map (transformTypeName env true)
            | _ -> t, []
        let args, tr =
            match t with 
            | TSType.Function (_, ta, trest, tr) -> 
                p |> List.mapi (fun i a -> 
                    let ia = defineId innerEnv a 
                    if ta.Length > i then
                        ia |> withType env (fst ta[i]) |> noteType innerEnv a
                    else
                        ia
                ) 
                , tr
            | _ ->
                p |> List.map (defineId innerEnv)
                , t
        let args = args |> withDefaults innerEnv p defaults
        let args =
            match t with
            | TSType.Function (Some thisT, _, _, _) when env.Output = O.TypeScriptDeclaration ->
                // a member reading `this` that is called on a value of another type
                (J.Id.New("this", typn = true) |> withType env thisT) :: args
            | _ -> args
        let tr =
            match s.Kind with
            | MemberKind.Setter -> TSType.Any
            | _ -> tr
        let body = 
            b |> Option.map (fun b -> 
                let b =
                    match tr with
                    | TSType.Void when env.Output = O.TypeScript -> voidReturns b
                    | _ -> b
                CollectVariables(innerEnv).VisitStatement(b)
                flattenJS [ b |> transformStatement innerEnv ]
            )
        let n, priv = memberName n
        let id =
            match s.Kind with
            | MemberKind.Setter -> J.Id.New(n, gen = jsgen, priv = priv) // a set accessor has no return type annotation
            | _ -> J.Id.New(n, gen = jsgen, priv = priv) |> withType env tr 
        let acc = transformMemberKind s.Kind
        let isAbstract =
            env.Output <> O.JavaScript && s.IsAbstract
        J.Method(s.IsStatic, isAbstract, tsModifiers env s.Modifiers, acc, id, args, body, transformFuncKind s.FuncKind)   
    | ClassConstructor (p, _, b, t, m) ->
        let innerEnv = env.NewInner()
        let args =
            match t with 
            | TSType.New (ta, _) -> 
                p |> List.mapi (fun i (a, m) -> 
                    let ia = defineId innerEnv a 
                    if ta.Length > i then
                        ia |> withType env ta[i] |> noteType innerEnv a, m
                    else
                        ia, m
                ) 
            | _ ->
                p |> List.map (fun (a, m) -> defineId innerEnv a, m)
        let body = 
            b |> Option.map (fun b -> 
                CollectVariables(innerEnv).VisitStatement(b)
                flattenJS [ b |> transformStatement innerEnv ]
            )
        J.Constructor(tsModifiers env m, args, body)   
    | ClassProperty (s, n, t, v) ->
        let opt = env.Output <> O.JavaScript && s.IsOptional
        let m = tsModifiers env s.Modifiers
        let n, priv = memberName n
        let id =
            // the type of a private field is an implementation detail, a declaration can leave it out
            if env.Output = O.TypeScriptDeclaration && m.HasFlag Modifiers.Private then J.Id.New(n)
            else J.Id.New(n, opt = opt, priv = priv) |> withType env t
        J.Property (s.IsStatic, m, id, v |> Option.map (transformExpr env))
    | ClassStatic (b) ->
        let innerEnv = env.NewInner()
        innerEnv.ThisTypes <- Set.empty
        let body = 
            CollectVariables(innerEnv).VisitStatement(b)
            flattenJS [ b |> transformStatement innerEnv ]
        J.Static body
    | _ -> 
        invalidForm (GetUnionCaseName mem)

let transformProgram output pref statements =
    if List.isEmpty statements then [], false else
    let env = Environment.New(pref, output)
    //let cnames = CollectStrongNames(env)
    //statements |> List.iter cnames.VisitStatement
    if env.Output <> O.JavaScript then
        let typs = RegisterTSTypes(env)
        statements |> List.iter typs.VisitStatement
    let cvars = CollectVariables(env)
    statements |> List.iter cvars.VisitStatement
    let reassigned = CollectReassigned(env)
    statements |> List.iter reassigned.VisitStatement
    //J.Ignore (J.Constant (J.String "use strict")) ::
    (statements |> List.map (transformStatement env) |> flattenJS), env.IsJSX.Value

let transformProgramAndAddrMap output pref (addrMap: IDictionary<Address, Id>) statements =
    if List.isEmpty statements then [], false, dict [] else
    let env = Environment.New(pref, output)
    if env.Output <> O.JavaScript then
        let typs = RegisterTSTypes(env)
        statements |> List.iter typs.VisitStatement
    let cvars = CollectVariables(env)
    statements |> List.iter cvars.VisitStatement
    let reassigned = CollectReassigned(env)
    statements |> List.iter reassigned.VisitStatement
    (statements |> List.map (transformStatement env) |> flattenJS), 
    env.IsJSX.Value, 
    (addrMap |> Dict.map (fun id -> (transformId env id).Name))
